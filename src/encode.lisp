;;;; src/encode.lisp — Brotli compressed encoder (entropy-coded meta-blocks).
;;;;
;;;; A real compressor: greedy LZ77 (hash-chain match finder) producing
;;;; insert-and-copy commands, then canonical (length-limited) Huffman coding of
;;;; the literal / command / distance alphabets.  One literal/command/distance
;;;; tree each (NBLTYPES = 1, no context maps, NPOSTFIX = NDIRECT = 0); distances
;;;; use the ring buffer's "last distance" (code 0) when they repeat.  The output
;;;; is a standard brotli stream, decodable by the reference (node/python).
;;;; COMPRESS falls back to stored meta-blocks when entropy coding wouldn't help.
(in-package #:brotli-pure)

;;; ---- canonical code construction --------------------------------------

(defun canonical-codes (lengths n)
  "Codes per symbol for code LENGTHS, matching BUILD-HUFF/READ-HUFF (codes are
emitted MSB-first; DEFLATE canonical assignment)."
  (let ((count (make-array (1+ +max-bits+) :initial-element 0))
        (next (make-array (1+ +max-bits+) :initial-element 0))
        (codes (make-array n :element-type 'fixnum :initial-element 0)))
    (dotimes (s n) (let ((l (aref lengths s))) (when (plusp l) (incf (aref count l)))))
    (let ((code 0))
      (loop for bits from 1 to +max-bits+ do
        (setf code (ash (+ code (aref count (1- bits))) 1)
              (aref next bits) code)))
    (dotimes (s n)
      (let ((l (aref lengths s)))
        (when (plusp l) (setf (aref codes s) (aref next l)) (incf (aref next l)))))
    codes))

(defun limit-lengths (lengths freqs n maxlen)
  "Clamp code LENGTHS to <= MAXLEN, restoring the Kraft equality, then reassign
lengths to symbols by frequency (most frequent -> shortest)."
  (let ((count (make-array 64 :initial-element 0)) (maxl 0))
    (dotimes (s n) (let ((ll (aref lengths s))) (when (plusp ll) (incf (aref count ll)) (setf maxl (max maxl ll)))))
    (when (> maxl maxlen)
      (loop for ll from (1+ maxlen) to maxl do
        (incf (aref count maxlen) (aref count ll)) (setf (aref count ll) 0))
      (let ((total 0))
        (loop for ll from 1 to maxlen do (incf total (ash (aref count ll) (- maxlen ll))))
        (loop while (> total (ash 1 maxlen)) do
          (decf (aref count maxlen))
          (let ((bits (1- maxlen)))
            (loop while (zerop (aref count bits)) do (decf bits))
            (decf (aref count bits))
            (incf (aref count (1+ bits)) 2))
          (decf total)))
      (let ((syms (sort (loop for s below n when (plusp (aref lengths s)) collect s)
                        (lambda (x y) (or (> (aref freqs x) (aref freqs y))
                                          (and (= (aref freqs x) (aref freqs y)) (< x y))))))
            (idx 0))
        (setf syms (coerce syms 'vector))
        (loop for ll from 1 to maxlen do
          (dotimes (i (aref count ll))
            (setf (aref lengths (aref syms idx)) ll) (incf idx)))))))

(defun build-code-lengths (freqs n maxlen)
  "Optimal canonical code lengths (<= MAXLEN) for FREQS.  Assumes >= 2 nonzero.
Huffman's algorithm with two queues: the leaves sorted by frequency, and the
merged nodes, which come out in nondecreasing order."
  (declare (type (integer 2 1024) n))
  (let* ((k (loop for s below n count (plusp (aref freqs s))))
         (syms (make-array k :element-type 'fixnum))
         (nodes (1- (* 2 k)))
         (weight (make-array nodes :element-type 'fixnum))
         (parent (make-array nodes :element-type 'fixnum :initial-element 0))
         (depth (make-array nodes :element-type 'fixnum :initial-element 0))
         (lengths (make-array n :initial-element 0)))
    (declare (type fixnum k nodes))
    ;; Sort by frequency, then symbol: pack both into one fixnum key.
    (let ((i 0))
      (declare (type fixnum i))
      (dotimes (s n)
        (let ((f (aref freqs s)))
          (when (plusp f) (setf (aref syms i) (logior (ash f 10) s)) (incf i)))))
    (setf syms (sort syms #'<))
    (dotimes (i k)
      (let ((key (aref syms i)))
        (setf (aref weight i) (ash key -10) (aref syms i) (logand key 1023))))
    ;; Leaves are 0..K-1; merged nodes K..NODES-1, in the order made.
    (let ((leaf 0) (merged k))
      (declare (type fixnum leaf merged))
      (flet ((take (next)
               (declare (type fixnum next))
               (if (and (< leaf k) (or (>= merged next) (<= (aref weight leaf) (aref weight merged))))
                   (prog1 leaf (incf leaf))
                   (prog1 merged (incf merged)))))
        (loop for next of-type fixnum from k below nodes do
          (let ((a (take next)) (b (take next)))
            (setf (aref weight next) (+ (aref weight a) (aref weight b))
                  (aref parent a) next (aref parent b) next)))))
    (loop for i of-type fixnum from (- nodes 2) downto 0
          do (setf (aref depth i) (1+ (aref depth (aref parent i)))))
    (dotimes (i k) (setf (aref lengths (aref syms i)) (max 1 (aref depth i))))
    (limit-lengths lengths freqs n maxlen)
    lengths))

;;; ---- encoder tree (single-symbol -> simple code, else complex) --------

;;; RCODES holds each code bit-reversed, so that writing it LSB-first (one
;;; WBITS call) puts its bits in the stream MSB-first, as READ-HUFF reads them.
(defstruct etree lengths rcodes single)

(declaim (inline reverse-bits))
(defun reverse-bits (code len)
  "The low LEN bits of CODE in reverse order."
  (declare (type (unsigned-byte 16) code) (type (integer 0 16) len))
  (let ((r 0))
    (declare (type (unsigned-byte 16) r))
    (dotimes (i len r)
      (setf r (logior (ash r 1) (logand (ash code (- i)) 1))))))

(defun build-etree (freqs size maxbits)
  (let ((nz (loop for s below size when (plusp (aref freqs s)) collect s)))
    (if (<= (length nz) 1)
        (make-etree :single (if nz (first nz) 0))
        (let* ((lengths (build-code-lengths freqs size maxbits))
               (rcodes (canonical-codes lengths size)))
          (declare (type (simple-array fixnum (*)) rcodes))
          (dotimes (s size)
            (setf (aref rcodes s) (reverse-bits (aref rcodes s) (aref lengths s))))
          (make-etree :lengths lengths :rcodes rcodes)))))

(defun emit-bits-msb (w code len)
  "Write the low LEN bits of CODE, most significant first."
  (b:wbits w (reverse-bits code len) len))

(defun etree-emit (w et sym)
  (declare (type fixnum sym))
  (unless (etree-single et)
    (b:wbits w (aref (the (simple-array fixnum (*)) (etree-rcodes et)) sym)
             (aref (the simple-vector (etree-lengths et)) sym))))

;;; ---- prefix-code description writer (inverse of READ-PREFIX-CODE) ------

(defun write-clcl-len (w v)
  "Emit one code-length-code length V (0-5) with the fixed code (inverse of
READ-CLCL): bits written in read order."
  (ecase v
    (0 (b:wbits w 0 1) (b:wbits w 0 1))
    (3 (b:wbits w 0 1) (b:wbits w 1 1))
    (4 (b:wbits w 1 1) (b:wbits w 0 1))
    (2 (b:wbits w 1 1) (b:wbits w 1 1) (b:wbits w 0 1))
    (1 (b:wbits w 1 1) (b:wbits w 1 1) (b:wbits w 1 1) (b:wbits w 0 1))
    (5 (b:wbits w 1 1) (b:wbits w 1 1) (b:wbits w 1 1) (b:wbits w 1 1))))

(defun clcl-lengths (clfreq)
  "Code-length-code lengths (0-5) forming a COMPLETE code with >= 2 symbols."
  (let ((nz (loop for s below 18 when (plusp (aref clfreq s)) collect s))
        (l (make-array 18 :initial-element 0)))
    (cond
      ((null nz) (setf (aref l 0) 1 (aref l 1) 1))
      ((= 1 (length nz))
       (let ((s (first nz))) (setf (aref l s) 1 (aref l (if (= s 0) 1 0)) 1)))
      (t (setf l (build-code-lengths clfreq 18 5))))
    l))

(defun rle-tokens (lengths m)
  "The code lengths LENGTHS[0..M] as tokens (CODE . EXTRA) for a complex
prefix code: lengths 0-15 as themselves, runs with the repeat codes 16
(repeat the previous nonzero length) and 17 (repeat zero), as the reference
encoder writes them (BrotliWriteHuffmanTree)."
  (let ((tokens '()) (previous 8) (i 0))
    (labels ((emit (code extra) (push (cons code extra) tokens))
             (run (code bits reps)
               ;; Consecutive repeat codes compound, so the run is written
               ;; most significant part first.
               (let ((parts '()) (r (- reps 3)))
                 (loop (push (cons code (logand r (1- (ash 1 bits)))) parts)
                       (setf r (ash r (- bits)))
                       (when (zerop r) (return))
                       (decf r))
                 (dolist (part parts) (push part tokens))))
             (zeros (reps)
               (when (= reps 11) (emit 0 0) (decf reps))
               (if (< reps 3)
                   (dotimes (k reps) (emit 0 0))
                   (run 17 3 reps)))
             (repeats (value reps)
               (when (/= previous value) (emit value 0) (decf reps))
               (when (= reps 7) (emit value 0) (decf reps))
               (if (< reps 3)
                   (dotimes (k reps) (emit value 0))
                   (run 16 2 reps))))
      (loop while (<= i m) do
        (let* ((value (aref lengths i))
               (reps (loop for k from i to m while (= (aref lengths k) value) count t)))
          (if (zerop value)
              (zeros reps)
              (progn (repeats value reps) (setf previous value)))
          (incf i reps))))
    (nreverse tokens)))

(defun write-complex-code (w lengths size)
  "Write a complex prefix-code description for code LENGTHS (>= 2 symbols),
with runs of equal lengths in the repeat codes 16 and 17."
  (b:wbits w 0 2)                                        ; KIND=0 -> complex, HSKIP=0
  (let* ((m (loop for s from (1- size) downto 0 when (plusp (aref lengths s)) return s))
         (tokens (rle-tokens lengths m))
         (clfreq (make-array 18 :initial-element 0)))
    (dolist (token tokens) (incf (aref clfreq (car token))))
    (let* ((cll (clcl-lengths clfreq))
           (clcodes (canonical-codes cll 18))
           (lastL (loop for i from 17 downto 0
                        when (plusp (aref cll (aref +clcl-order+ i))) return i)))
      (loop for i from 0 to lastL do (write-clcl-len w (aref cll (aref +clcl-order+ i))))
      (dolist (token tokens)
        (emit-bits-msb w (aref clcodes (car token)) (aref cll (car token)))
        (case (car token)
          (16 (b:wbits w (cdr token) 2))
          (17 (b:wbits w (cdr token) 3)))))))

(defun simple-code-order (lengths size)
  "When code LENGTHS (2-4 symbols) fit a simple prefix code (RFC 7932 section
3.4), return (values symbols tree-select): the symbols in the order the
decoder assigns lengths to them.  Otherwise NIL."
  (let ((syms '()) (count 0))
    (declare (type fixnum count))
    (dotimes (s size)
      (when (plusp (aref lengths s))
        (when (> (incf count) 4) (return-from simple-code-order nil))
        (push s syms)))
    (setf syms (nreverse syms))
    (when (<= 2 count 4)
      (let* ((sorted (stable-sort (copy-list syms) #'< :key (lambda (s) (aref lengths s))))
             (shape (mapcar (lambda (s) (aref lengths s)) sorted)))
        (cond ((equal shape '(1 1)) (values sorted nil))
              ((equal shape '(1 2 2)) (values sorted nil))
              ((equal shape '(2 2 2 2)) (values sorted 0))
              ((equal shape '(1 2 3 3)) (values sorted 1)))))))

(defun write-etree (w et size)
  (if (etree-single et)
      (progn (b:wbits w 1 2) (b:wbits w 0 2) (b:wbits w (etree-single et) (alphabet-bits size)))
      (multiple-value-bind (syms tree-select) (simple-code-order (etree-lengths et) size)
        (if syms
            ;; A simple code: HSKIP = 1, NSYM - 1, the symbols, and for four
            ;; symbols the tree-select bit.  It costs a few bits where a
            ;; complex code costs its whole code-length description.
            (progn (b:wbits w 1 2)
                   (b:wbits w (1- (length syms)) 2)
                   (dolist (s syms) (b:wbits w s (alphabet-bits size)))
                   (when tree-select (b:wbits w tree-select 1)))
            (write-complex-code w (etree-lengths et) size)))))

;;; ---- command / distance code computation ------------------------------

(defparameter +celltab+ #(#(2 3 6) #(4 5 8) #(7 9 10)))   ; [ins-range][copy-range] -> cmd cell

(defun length-code (len base bits)
  "Largest code C with BASE[C] <= LEN; returns (values C extra-val extra-bits)."
  (loop for c from (1- (length base)) downto 0
        when (>= len (aref base c))
          do (return (values c (- len (aref base c)) (aref bits c)))))

(defun cmd-symbol (icode ccode)
  (let* ((ir (cond ((< icode 8) 0) ((< icode 16) 1) (t 2)))
         (cr (cond ((< ccode 8) 0) ((< ccode 16) 1) (t 2)))
         (cell (aref (aref +celltab+ ir) cr)))
    (+ (* cell 64) (ash (- icode (* ir 8)) 3) (- ccode (* cr 8)))))

(defun encode-distance (d)
  "Distance D (>=1) -> (values dcode dextra-val dextra-bits) for NPOSTFIX=NDIRECT=0.
With x = D + 3, the top two bits of x are 1 and the code's bit B, and the
NBITS bits below them are the extra bits (RFC 7932 section 4)."
  (declare (type (integer 1 #.(ash 1 26)) d))
  (let* ((x (+ d 3))
         (nbits (- (integer-length x) 2))
         (b (logand (ash x (- nbits)) 1)))
    (values (+ 16 (* 2 (1- nbits)) b) (ldb (byte nbits 0) x) nbits)))

;;; ---- LZ77 (greedy hash-chain match finder) ----------------------------

(defun %hash4 (data i hmask)
  (let ((v (logior (aref data i) (ash (aref data (+ i 1)) 8)
                   (ash (aref data (+ i 2)) 16) (ash (aref data (+ i 3)) 24))))
    (logand (ash (logand (* v 2654435761) #xffffffff) -15) hmask)))

(defun %match-len (data a b n)
  (let ((len 0) (maxl (- n b)))
    (loop while (and (< len maxl) (= (aref data (+ a len)) (aref data (+ b len)))) do (incf len))
    len))

(defun lz77 (data window)
  "Return a list of commands (insert-len lit-start copy-len distance); copy-len 0
marks a trailing insert-only command."
  (let* ((n (length data)) (min-match 4))
    (if (< n min-match)
        (if (zerop n) '() (list (list n 0 0 0)))
        ;; A hash table about twice the input, up to 2^17 heads: a small
        ;; input doesn't pay for a large table.
        (let* ((hbits (max 10 (min 17 (1+ (integer-length n))))) (hmask (1- (ash 1 hbits)))
               (head (make-array (ash 1 hbits) :element-type 'fixnum :initial-element -1))
               (prev (make-array n :element-type 'fixnum :initial-element -1))
               (cmds '()) (lit-start 0) (p 0) (max-chain 128) (last (- n min-match)))
          (flet ((ins (q) (let ((h (%hash4 data q hmask)))
                            (setf (aref prev q) (aref head h) (aref head h) q))))
            (loop while (<= p last) do
              (let* ((h (%hash4 data p hmask)) (cand (aref head h))
                     (best-len 0) (best-dist 0) (chain max-chain))
                (loop while (and (>= cand 0) (> chain 0)) do
                  (when (> (- p cand) window) (return))
                  (let ((ml (%match-len data cand p n)))
                    (when (> ml best-len) (setf best-len ml best-dist (- p cand))))
                  (setf cand (aref prev cand)) (decf chain))
                (ins p)
                (if (>= best-len min-match)
                    (progn
                      (push (list (- p lit-start) lit-start best-len best-dist) cmds)
                      (loop for q from (1+ p) below (min (+ p best-len) (1+ last)) do (ins q))
                      (incf p best-len) (setf lit-start p))
                    (incf p)))))
          (when (< lit-start n) (push (list (- n lit-start) lit-start 0 0) cmds))
          (nreverse cmds)))))

;;; ---- compressed meta-block --------------------------------------------

(defstruct cmdrec ins lit-start cpy csym ixv ixb cxv cxb has-dist dcode dxv dxb)

(defvar *cmpdata*)   ; the input being compressed (bound during PLAN-COMMANDS / emit)

(defun plan-commands (cmds)
  "Turn raw LZ77 commands into CMDRECs and tally literal/command/distance freqs.
Returns (values records litfreq cmdfreq distfreq)."
  (let ((litfreq (make-array 256 :element-type 'fixnum :initial-element 0))
        (cmdfreq (make-array 704 :element-type 'fixnum :initial-element 0))
        (distfreq (make-array 64 :element-type 'fixnum :initial-element 0))
        (data *cmpdata*)
        (recs '()) (last-dist 0))
    (declare (type b:octets data) (type fixnum last-dist))
    (dolist (c cmds)
      (destructuring-bind (ins lit-start cpy dist) c
        (multiple-value-bind (icode ixv ixb) (length-code ins +ins-base+ +ins-bits+)
          (let ((copyp (plusp cpy)))
            (multiple-value-bind (ccode cxv cxb)
                (if copyp (length-code cpy +cpy-base+ +cpy-bits+) (values 0 0 0))
              (let ((csym (cmd-symbol icode ccode)) (dcode 0) (dxv 0) (dxb 0) (has-dist nil))
                (incf (aref cmdfreq csym))
                (loop for i of-type fixnum from lit-start below (+ lit-start ins)
                      do (incf (aref litfreq (aref data i))))
                (when copyp
                  (setf has-dist t)
                  (if (= dist last-dist)
                      (setf dcode 0)
                      (progn (multiple-value-setq (dcode dxv dxb) (encode-distance dist))
                             (setf last-dist dist)))
                  (incf (aref distfreq dcode)))
                (push (make-cmdrec :ins ins :lit-start lit-start :cpy cpy :csym csym
                                   :ixv ixv :ixb ixb :cxv cxv :cxb cxb
                                   :has-dist has-dist :dcode dcode :dxv dxv :dxb dxb)
                      recs)))))))
    (values (nreverse recs) litfreq cmdfreq distfreq)))

(defun write-mlen-header (w n last)
  (let* ((m1 (1- n)) (nib (cond ((<= m1 #xFFFF) 4) ((<= m1 #xFFFFF) 5) (t 6))))
    (b:wbits w (if last 1 0) 1)                          ; ISLAST
    (when last (b:wbits w 0 1))                          ; ISLASTEMPTY=0
    (b:wbits w (- nib 4) 2)                              ; MNIBBLES
    (b:wbits w m1 (* 4 nib))                             ; MLEN-1
    (unless last (b:wbits w 0 1))))                      ; ISUNCOMPRESSED=0

(defun compress-entropy (input)
  "Entropy-coded brotli stream for INPUT (single meta-block, n <= 2^24).
Returns OCTETS, or NIL if INPUT is too large for one meta-block."
  (let* ((data (b:to-octets input)) (n (length data)))
    (when (> n #.(ash 1 24)) (return-from compress-entropy nil))
    (let ((w (b:make-bwr))
          (wbits (min 24 (max 10 (integer-length (max 1 n))))))
      (write-wbits w wbits)
      (if (zerop n)
          (progn (b:wbits w 1 1) (b:wbits w 1 1))        ; empty last meta-block
          (let ((*cmpdata* data)
                (window (- (ash 1 (min 24 (max 10 (integer-length (max 1 n))))) 16)))
            (multiple-value-bind (recs litf cmdf distf) (plan-commands (lz77 data window))
              (let ((lit (build-etree litf 256 15))
                    (cmd (build-etree cmdf 704 15))
                    (dist (build-etree distf 64 15)))
                (write-mlen-header w n t)
                (b:wbits w 0 1) (b:wbits w 0 1) (b:wbits w 0 1)   ; NBLTYPES L/I/D = 1
                (b:wbits w 0 2)                                   ; NPOSTFIX=0
                (b:wbits w 0 4)                                   ; NDIRECT=0
                (b:wbits w 0 2)                                   ; context mode (literal type 0)
                (b:wbits w 0 1) (b:wbits w 0 1)                   ; NTREESL=1, NTREESD=1
                (write-etree w lit 256)
                (write-etree w cmd 704)
                (write-etree w dist 64)
                (dolist (r recs)
                  (etree-emit w cmd (cmdrec-csym r))
                  (b:wbits w (cmdrec-ixv r) (cmdrec-ixb r))
                  (b:wbits w (cmdrec-cxv r) (cmdrec-cxb r))
                  (loop for i from (cmdrec-lit-start r) below (+ (cmdrec-lit-start r) (cmdrec-ins r))
                        do (etree-emit w lit (aref data i)))
                  (when (cmdrec-has-dist r)
                    (etree-emit w dist (cmdrec-dcode r))
                    (b:wbits w (cmdrec-dxv r) (cmdrec-dxb r))))))))
      (b:w-align w)
      (b:to-octets (b:bwr-out w)))))

(defun compress (input)
  "Compress INPUT to a brotli stream.  Uses entropy-coded meta-blocks (LZ77 +
Huffman), falling back to stored meta-blocks when that wouldn't be smaller."
  (let ((c (compress-entropy input)) (s (compress-stored input)))
    (if (and c (<= (length c) (length s))) c s)))
