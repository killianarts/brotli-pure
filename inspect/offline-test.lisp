;;;; inspect/offline-test.lisp — brotli-pure offline gate.
;;;;
;;;; Six parts, no external tools needed at run time:
;;;;   1. DECODE vs the reference: inspect/vectors/<name>.qNwM.br are real brotli
;;;;      streams produced by the reference encoder (python brotli, qualities 5
;;;;      & 11, windows 10 & 22); each must decode byte-for-byte to <name>.raw.
;;;;      These exercise compressed meta-blocks — prefix codes, context maps,
;;;;      the distance ring buffer, and the static dictionary + transforms.
;;;;   2. SELF round-trip: our entropy-coding encoder's output (LZ77 + Huffman)
;;;;      must decode back to the original; it is independently confirmed
;;;;      reference-decodable by node + python brotli (see inspect/differential.sh).
;;;;   3. STREAM: each prefix of the stream encoder's flushes, closed with an
;;;;      empty last meta-block, decodes to the input so far.
;;;;   4. Prefix-code descriptions: code lengths written with the 16/17 repeat
;;;;      codes read back, through the decoder's reader, as the same code.
;;;;   5. Simple prefix codes: trees of 1 to 4 symbols, in both 4-symbol
;;;;      shapes, read back through the decoder's reader.
;;;;   6. STREAM distance cache: short distance codes span meta-blocks, and a
;;;;      stored meta-block leaves the decoder's last distances unchanged.
(defpackage #:brotli-pure.test (:use #:cl) (:local-nicknames (#:br #:brotli-pure)) (:export #:run))
(in-package #:brotli-pure.test)
(defvar *p* 0) (defvar *f* 0)
(defun ok (name g) (if g (progn (incf *p*) (format t "  ok   ~a~%" name)) (progn (incf *f*) (format t "  FAIL ~a~%" name))))
(defun so (s) (map '(simple-array (unsigned-byte 8) (*)) #'char-code s))

(defun slurp (path)
  (with-open-file (s path :element-type '(unsigned-byte 8) :if-does-not-exist nil)
    (when s
      (let ((b (make-array (file-length s) :element-type '(unsigned-byte 8))))
        (read-sequence b s) b))))

(defun vectors-dir () (asdf:system-relative-pathname "brotli-pure" "inspect/vectors/"))

(defun test-decode ()
  "Decode every committed reference .br stream; compare to its .raw original.
The .raw name is the prefix before the first dot of the .br name."
  (format t "~%decode vs reference brotli (compressed meta-blocks):~%")
  (dolist (br (sort (directory (merge-pathnames "*.br" (vectors-dir))) #'string< :key #'namestring))
    (let* ((nm (pathname-name br))
           (base (subseq nm 0 (position #\. nm)))
           (raw (slurp (merge-pathnames (format nil "~a.raw" base) (vectors-dir)))))
      (when raw
        (ok (format nil "~a (~d B)" nm (length raw))
            (ignore-errors (equalp (br:decompress (slurp br)) raw)))))))

(defun test-roundtrip ()
  (format t "~%self round-trip (our compress -> our decompress):~%")
  (flet ((rt (label data) (ok (format nil "~a (~d B)" label (length data))
                              (ignore-errors (equalp (br:decompress (br:compress data)) data)))))
    (rt "empty" (so ""))
    (rt "tiny" (so "hi"))
    (rt "text" (so (with-output-to-string (s) (dotimes (i 80) (write-string "the quick brown fox. " s)))))
    (let ((v (make-array 200000 :element-type '(unsigned-byte 8))))
      (dotimes (i 200000) (setf (aref v i) (mod (* i 7) 256)))
      (rt "200k" v))
    (let ((v (make-array 50 :element-type '(unsigned-byte 8))))   ; all byte values incl 0
      (dotimes (i 50) (setf (aref v i) (mod (* i 5) 256)))
      (rt "binary" v))))

(defun cat-octets (parts)
  (let ((out (make-array (reduce #'+ parts :key #'length) :element-type '(unsigned-byte 8)))
        (i 0))
    (dolist (p parts out) (replace out p :start1 i) (incf i (length p)))))

(defun lcg-octets (seed n fn)
  "N octets, each (FN x) for a fresh pseudo-random 16-bit X."
  (let ((out (make-array n :element-type '(unsigned-byte 8))) (x seed))
    (dotimes (i n out)
      (setf x (mod (+ (* x 1103515245) 12345) 2147483648)
            (aref out i) (funcall fn (ldb (byte 16 8) x))))))

(defun random-octets (seed n) (lcg-octets seed n (lambda (x) (ldb (byte 8 0) x))))

(defun text-octets (seed n)
  "N bytes of word salad from a small vocabulary: compressible, not periodic."
  (let ((words #("the " "quick " "brown " "fox " "jumps " "over " "lazy " "dog " "<li>" "</li>"))
        (out (make-array n :element-type '(unsigned-byte 8)))
        (x seed) (i 0))
    (loop while (< i n) do
      (setf x (mod (+ (* x 1103515245) 12345) 2147483648))
      (loop for ch across (aref words (mod (ash x -16) (length words)))
            while (< i n) do (setf (aref out i) (char-code ch)) (incf i)))
    out))

(defparameter +last-empty+
  (make-array 1 :element-type '(unsigned-byte 8) :initial-contents '(3))
  "ISLAST and ISLASTEMPTY on a byte boundary: what COMPRESS-FINISH appends.")

(defun stream-ok-p (inputs &rest keys)
  "Compress INPUTS, one flush each, with a stream encoder made from KEYS.
True when every prefix of flushes, closed with an empty last meta-block,
decodes to the inputs so far, and the finished stream decodes to all of them."
  (let ((enc (apply #'br:make-stream-encoder keys))
        (sent '()) (fed '()))
    (dolist (in inputs)
      (push (br:compress-flush enc in) sent)
      (push in fed)
      (unless (equalp (br:decompress (cat-octets (reverse (cons +last-empty+ sent))))
                      (cat-octets (reverse fed)))
        (return-from stream-ok-p nil)))
    (equalp (br:decompress (cat-octets (reverse (cons (br:compress-finish enc) sent))))
            (cat-octets inputs))))

(defun test-stream ()
  "Streaming: every flush decodes on its own, and matches reach earlier flushes."
  (format t "~%stream encoder (compress-flush / compress-finish):~%")
  (flet ((rt (label inputs &rest keys)
           (ok (format nil "~a (~d flushes, ~d B)" label (length inputs) (reduce #'+ inputs :key #'length))
               (ignore-errors (apply #'stream-ok-p inputs keys)))))
    (rt "no flushes" '())
    (rt "one empty flush" (list (so "")))
    (rt "small events" (loop for i below 40 collect (so (format nil "data: {\"n\":~d,\"msg\":\"hello\"}~%~%" i))))
    (rt "empty flushes between" (list (so "abcdabcdabcd") (so "") (so "abcdabcd") (so "")))
    (rt "text" (loop for s from 1 to 8 collect (text-octets s 3000)))
    (rt "150k flush" (list (text-octets 9 150000) (text-octets 10 20000)))
    (rt "wbits 10, repeats farther than the window"
        (let ((a (text-octets 11 1500))) (list a (random-octets 12 1500) a a))
        :wbits 10)
    (rt "wbits 10, 4k flushes" (loop for s from 1 to 6 collect (text-octets s 4096)) :wbits 10)
    (rt "hash-bits 8" (loop for s from 1 to 4 collect (text-octets s 5000)) :hash-bits 8)
    (dolist (ways '(1 2 4))
      (rt (format nil "hash-ways ~d" ways) (loop for s from 1 to 4 collect (text-octets s 5000))
          :hash-ways ways)
      (rt (format nil "wbits 10, hash-ways ~d, repeats farther than the window" ways)
          (let ((a (text-octets 11 1500))) (list a (random-octets 12 1500) a a))
          :wbits 10 :hash-ways ways))
    (ok "hash-ways 3 is refused"
        (handler-case (progn (br:make-stream-encoder :hash-ways 3) nil) (error () t)))
    (rt "two-letter alphabet" (loop for s from 1 to 6 collect (lcg-octets s 2000 (lambda (x) (+ 97 (mod x 2))))))
    (let ((r (random-octets 1 5000)))
      (rt "random, then repeated" (list r r)))
    ;; Random bytes match nothing but the earlier flush, so the repeat is a
    ;; single command reaching back into it.
    (let* ((enc (br:make-stream-encoder))
           (event (random-octets 3 2000))
           (first (length (br:compress-flush enc event)))
           (second (length (br:compress-flush enc event))))
      (ok (format nil "repeat of a 2000 B flush costs ~d B (first ~d B)" second first)
          (< second 40)))
    (ok "flush after finish signals brotli-error"
        (let ((enc (br:make-stream-encoder)))
          (br:compress-finish enc)
          (handler-case (progn (br:compress-flush enc (so "x")) nil)
            (br:brotli-error () t))))
    (ok "finish twice returns no more bytes"
        (let ((enc (br:make-stream-encoder)))
          (br:compress-finish enc)
          (zerop (length (br:compress-finish enc)))))
    ;; One history buffer of twice the window: a flush larger than that
    ;; grows it for the flush only.
    (dolist (wbits '(10 15))
      (let* ((window (- (ash 1 wbits) 16)) (n (floor (* 5 window) 2)))
        (rt (format nil "WBITS ~d, flushes of 2.5 windows" wbits)
            (list (text-octets 3 n) (random-octets 4 n) (text-octets 3 n) (text-octets 5 100))
            :wbits wbits)
        (ok (format nil "WBITS ~d, the buffer shrinks back to 2 windows" wbits)
            (let ((enc (br:make-stream-encoder :wbits wbits)))
              (br:compress-flush enc (text-octets 3 n))
              (<= (length (br::stream-encoder-buf enc)) (* 2 window))))))
    (ok "a stored meta-block's size is %STORED-SIZE"
        ;; A fresh encoder each: inputs from one generator share content.
        (every (lambda (n)
                 (let ((enc (br:make-stream-encoder)))
                   (br:compress-flush enc (so ""))      ; the stream header
                   (= (length (br:compress-flush enc (random-octets n n))) (br::%stored-size n))))
               '(1 15 16 17 255 256 4096 65535 65536 65537 300000)))))
(defun code-round-trips-p (freqs size)
  "Build code lengths from FREQS, write them as a complex prefix code, and
read them back with the decoder's reader: the same canonical code?"
  (let* ((lengths (br::build-code-lengths freqs size 15))
         (w (brotli-pure.bitio:make-bwr)))
    (br::write-complex-code w lengths size)
    (brotli-pure.bitio:wbits w 0 8)                      ; slack for the reader
    (let ((got (br::read-prefix-code (brotli-pure.bitio:make-brd
                                      (brotli-pure.bitio:to-octets (brotli-pure.bitio:bwr-out w)))
                                     size))
          (want (br::build-huff lengths size)))
      (and (equalp (br::huff-count got) (br::huff-count want))
           (equalp (br::huff-symbol got) (br::huff-symbol want))))))

(defun test-code-lengths ()
  "Prefix-code descriptions with runs: repeat codes 16 and 17, compounded."
  (format t "~%prefix-code descriptions (code lengths with 16/17 repeats):~%")
  (flet ((freqs (size fn) (let ((v (make-array size :initial-element 0)))
                            (dotimes (s size v) (setf (aref v s) (funcall fn s)))))
         (code (label size freqs) (ok label (ignore-errors (code-round-trips-p freqs size)))))
    (code "two symbols 700 apart (zeros run of 698)"
          704 (freqs 704 (lambda (s) (if (member s '(0 699)) 5 0))))
    (code "three far-apart symbols" 704 (freqs 704 (lambda (s) (if (member s '(3 300 703)) (1+ s) 0))))
    (code "uniform 256 (one long run of 8s)" 256 (freqs 256 (constantly 1)))
    (code "uniform 128 then zeros" 256 (freqs 256 (lambda (s) (if (< s 128) 1 0))))
    (code "every other symbol" 256 (freqs 256 (lambda (s) (if (evenp s) 1 0))))
    (code "every 12th symbol (zero runs of 11)" 256 (freqs 256 (lambda (s) (if (zerop (mod s 12)) 1 0))))
    (code "every 8th symbol (zero runs of 7)" 256 (freqs 256 (lambda (s) (if (zerop (mod s 8)) 1 0))))
    (code "skewed" 256 (freqs 256 (lambda (s) (1+ (floor 100000 (expt (1+ s) 2))))))
    (code "steps of 8 equal frequencies" 704 (freqs 704 (lambda (s) (ash 1 (floor s 64)))))
    (code "distance alphabet, two codes" 64 (freqs 64 (lambda (s) (if (member s '(0 40)) 1 0))))
    (let ((x 7))
      (dotimes (k 20)
        (code (format nil "random frequencies ~d" k) 704
              (freqs 704 (lambda (s) (declare (ignore s))
                           (setf x (mod (+ (* x 1103515245) 12345) 2147483648))
                           (if (< (ldb (byte 8 16) x) 200) 0 (ldb (byte 10 8) x))))))))
  (flet ((tokens (lengths) (br::rle-tokens (coerce lengths 'vector) (1- (length lengths))))
         (compounded (tokens code)
           (loop for (a b) on tokens thereis (and b (eql (car a) code) (eql (car b) code)))))
    (let ((ts (tokens (append '(1) (make-list 698 :initial-element 0) '(1)))))
      (ok (format nil "a run of 698 zeros is ~d tokens, compound 17s" (length ts))
          (and (<= (length ts) 6) (compounded ts 17))))
    (let ((ts (tokens (make-list 256 :initial-element 8))))
      (ok (format nil "a run of 256 eights is ~d tokens, compound 16s" (length ts))
          (and (<= (length ts) 6) (compounded ts 16)))))
  (flet ((rt (label data) (ok (format nil "~a (~d B)" label (length data))
                              (ignore-errors (equalp (br:decompress (br:compress data)) data)))))
    (rt "bytes 0 and 255 only" (let ((v (make-array 3000 :element-type '(unsigned-byte 8))))
                                 (dotimes (i 3000 v) (setf (aref v i) (if (logbitp 0 (floor (* i i) 7)) 255 0)))))
    (rt "200 symbols evenly" (let ((v (make-array 20000 :element-type '(unsigned-byte 8))) (x 3))
                               (dotimes (i 20000 v)
                                 (setf x (mod (+ (* x 1103515245) 12345) 2147483648)
                                       (aref v i) (+ 30 (mod (ash x -16) 200))))))))

(defun tree-round-trips-p (freqs size &optional expect-nsym)
  "Write the encoder tree for FREQS with WRITE-ETREE and read it back with
READ-PREFIX-CODE.  True when the decoder gets the same code and, given
EXPECT-NSYM, the description is a simple code of that many symbols."
  (let* ((et (br::build-etree freqs size 15))
         (w (brotli-pure.bitio:make-bwr)))
    (br::write-etree w et size)
    (brotli-pure.bitio:wbits w 0 8)
    (let* ((bytes (brotli-pure.bitio:to-octets (brotli-pure.bitio:bwr-out w)))
           (got (br::read-prefix-code (brotli-pure.bitio:make-brd bytes) size)))
      (and (or (null expect-nsym)
               (and (= 1 (ldb (byte 2 0) (aref bytes 0)))                 ; HSKIP = 1: simple
                    (= (1- expect-nsym) (ldb (byte 2 2) (aref bytes 0))))) ; NSYM - 1
           (if (br::etree-single et)
               (eql (br::huff-single got) (br::etree-single et))
               (let ((want (br::build-huff (br::etree-lengths et) size)))
                 (and (equalp (br::huff-count got) (br::huff-count want))
                      (equalp (br::huff-symbol got) (br::huff-symbol want)))))))))

(defun test-simple-codes ()
  "Simple prefix codes: 1 to 4 symbols, both 4-symbol shapes."
  (format t "~%simple prefix codes (1-4 symbols):~%")
  (flet ((freqs (size alist) (let ((v (make-array size :initial-element 0)))
                               (loop for (s . f) in alist do (setf (aref v s) f))
                               v)))
    (loop for size in '(256 704 64) do
      (loop for (label nsym alist) in
            `(("1 symbol" 1 ((5 . 9)))
              ("2 symbols" 2 ((3 . 1) (,(- size 1) . 7)))
              ("3 symbols (1,2,2)" 3 ((0 . 10) (17 . 3) (,(- size 2) . 4)))
              ("4 symbols (2,2,2,2)" 4 ((1 . 5) (2 . 5) (40 . 5) (,(- size 1) . 5)))
              ("4 symbols (1,2,3,3)" 4 ((9 . 40) (4 . 20) (30 . 7) (,(- size 3) . 6))))
            do (ok (format nil "~a, alphabet ~d" label size)
                   (ignore-errors (tree-round-trips-p (freqs size alist) size nsym))))))
  (ok "5 symbols use a complex code"
      (ignore-errors
       (let ((v (make-array 256 :initial-element 0)))
         (dolist (s '(1 2 3 4 5)) (setf (aref v s) s))
         (tree-round-trips-p v 256))))
  (flet ((rt (label data) (ok (format nil "~a (~d B)" label (length data))
                              (ignore-errors (equalp (br:decompress (br:compress data)) data))))
         (bytes-of (n syms) (lcg-octets 5 n (lambda (x) (nth (mod x (length syms)) syms)))))
    (rt "2 distinct bytes" (bytes-of 3000 '(0 255)))
    (rt "3 distinct bytes" (bytes-of 3000 '(10 20 200)))
    (rt "4 distinct bytes, even" (bytes-of 3000 '(1 2 3 4)))
    (rt "4 distinct bytes, skewed" (bytes-of 3000 '(65 65 65 65 66 66 67 68)))
    (ok "stream of 2-4 symbol flushes"
        (ignore-errors (stream-ok-p (list (bytes-of 200 '(97 98)) (bytes-of 300 '(97 98 99))
                                          (bytes-of 400 '(1 2 3 4)) (bytes-of 50 '(120))))))))

(defun test-distance-cache ()
  "The stream encoder's copy of the decoder's last four distances: it spans
meta-blocks, and a stored meta-block leaves it as it was."
  (format t "~%stream distance cache (short codes across meta-blocks):~%")
  (let* ((row (so "<tr><td class=\"name\">x</td><td class=\"qty\">1</td></tr>"))
         (rows (lambda (seed n) (cat-octets (loop for i below n collect row collect (random-octets (+ seed i) 3)))))
         (enc (br:make-stream-encoder :wbits 15))
         (inputs (list (funcall rows 1 20) (random-octets 7 300) (funcall rows 30 20)
                       (random-octets 8 200) (random-octets 9 100) (funcall rows 60 25)
                       (so "") (funcall rows 90 5)))
         (sent (mapcar (lambda (in) (br:compress-flush enc in)) inputs))
         (stored (loop for in in inputs for out in sent
                       count (and (plusp (length in)) (= (length out) (br::%stored-size (length in)))))))
    (ok (format nil "~d of ~d flushes went stored" stored (length inputs)) (>= stored 2))
    (ok "the cache moved off its initial distances"
        (not (equalp (br::stream-encoder-ring enc) #(16 15 11 4 4))))
    (ok "each prefix decodes, stored and compressed meta-blocks mixed"
        (ignore-errors (stream-ok-p inputs)))
    (ok "WBITS 10, the same mix" (ignore-errors (stream-ok-p inputs :wbits 10))))
  (ok "a distance cache code for every short code (all 16 reachable)"
      (let ((ring (make-array 5 :element-type 'fixnum :initial-contents '(16 15 11 4 4))))
        (equal (loop for d in '(4 11 15 16 3 5 2 6 1 7 10 12 9 13 8 14)
                     collect (br::%ring-code ring d))
               (loop for c below 16 collect c))))
  ;; Tiny flushes that repeat earlier text: some go stored although their
  ;; compressed form used new distances, which the decoder then never sees.
  (let ((stored-with-dist 0))
    (dolist (wbits '(15 10))
      (dotimes (seed 40)
        (let* ((x (+ 1000 seed))
               (text (text-octets seed 2000))
               (inputs (loop repeat 60
                             collect (let* ((n (1+ (mod (setf x (mod (+ (* x 69069) 1) 4294967296)) 24)))
                                            (at (mod (ash x -8) (- 2000 n))))
                                       (subseq text at (+ at n)))))
               (enc (br:make-stream-encoder :wbits wbits)))
          (dolist (in inputs)
            (let ((before (copy-seq (br::stream-encoder-ring enc)))
                  (out (br:compress-flush enc in)))
              (when (and (plusp (length in)) (>= (length out) (br::%stored-size (length in)))
                         (equalp before (br::stream-encoder-ring enc)))
                (incf stored-with-dist))))
          (unless (ignore-errors (stream-ok-p inputs :wbits wbits))
            (ok (format nil "tiny repeating flushes, seed ~d, WBITS ~d" seed wbits) nil)))))
    (ok (format nil "80 streams of 60 tiny repeating flushes (~d stored)" stored-with-dist) t))
  )

(defun run ()
  (setf *p* 0 *f* 0)
  (format t "~&=== brotli-pure offline gate ===~%")
  (test-decode)
  (test-roundtrip)
  (test-stream)
  (test-code-lengths)
  (test-simple-codes)
  (test-distance-cache)
  (format t "~%=== ~d passed, ~d failed ===~%" *p* *f*)
  (when (plusp *f*) (error "brotli-pure: ~d failures" *f*))
  t)
