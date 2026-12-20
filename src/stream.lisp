;;;; src/stream.lisp — a streaming Brotli compressor that flushes on demand.
;;;;
;;;; One stream spans every call.  MAKE-STREAM-ENCODER fixes the window
;;;; (WBITS).  Each COMPRESS-FLUSH turns the octets it is given into one
;;;; meta-block and returns it, byte-aligned, so that a decoder can produce
;;;; everything flushed so far.  Matches may reach back into earlier flushes,
;;;; up to the window.  COMPRESS-FINISH ends the stream.
;;;;
;;;; A compressed meta-block that isn't last ends mid-byte; an empty metadata
;;;; meta-block after it pads to a byte boundary, as the reference encoder's
;;;; flush does.  A meta-block with MLEN = 0 can't be encoded, so a stored
;;;; meta-block can't serve as the padding.  When a flush is too small for
;;;; its prefix codes to pay off, it goes as a stored (uncompressed)
;;;; meta-block, which is byte-aligned already.
;;;;
;;;; The decoder's last four distances persist across meta-blocks, and the
;;;; encoder tracks them: a recent distance goes as a short code, or with no
;;;; distance symbol at all (command cells 0 and 1).  A stored meta-block
;;;; leaves them unchanged, so the encoder keeps its updated copy only when
;;;; the compressed meta-block goes out.
;;;;
;;;; History and the bytes being compressed share one buffer that grows to at
;;;; most twice the window; a flush appends to it in place, and the last
;;;; window's bytes slide to its start when it is full.  A flush larger than
;;;; the window grows the buffer for that flush only.
;;;;
;;;; Memory per encoder: a buffer of up to twice the window, plus a hash
;;;; table of HASH-WAYS * 2^HASH-BITS fixnums.

(in-package #:brotli-pure)

(defstruct (stream-encoder (:constructor %make-stream-encoder))
  (wbits 15 :type (integer 10 24))
  ;; The farthest a match may reach back: the window less 16, per RFC 7932.
  (window 32752 :type fixnum)
  ;; History, then the bytes being compressed: BUF[0:FILL].  BUF[0] is
  ;; stream position BASE.
  (buf (make-array 0 :element-type '(unsigned-byte 8)) :type b:octets)
  (fill 0 :type fixnum)
  (base 0 :type fixnum)
  ;; Stream positions of 4-byte sequences: HASH-WAYS per hash, the latest
  ;; first; -1 for none.
  (hash-bits 12 :type (integer 8 20))
  (hash-ways 2 :type (member 1 2 4))
  (table nil :type (or null (simple-array fixnum (*))))
  (position 0 :type fixnum)
  ;; The decoder's last four distances, laid out as DECOMPRESS keeps them:
  ;; four slots and a rolling write index.  They persist across meta-blocks.
  (ring (make-array 5 :element-type 'fixnum :initial-contents '(16 15 11 4 4))
   :type (simple-array fixnum (5)))
  (header-sent nil)
  (finished nil))

(defun make-stream-encoder (&key (wbits 15) (hash-bits 12) (hash-ways 2))
  "A streaming encoder with a window of 2^WBITS - 16 bytes.  A decoder needs
that much memory; 15 is a 32 KiB window.  The match finder keeps HASH-WAYS
(1, 2 or 4) positions for each of 2^HASH-BITS hashes and takes the longest
match among them: more ways find more matches, at some speed and 8 bytes a
position."
  (check-type wbits (integer 10 24))
  (check-type hash-bits (integer 8 20))
  (check-type hash-ways (member 1 2 4))
  (%make-stream-encoder :wbits wbits
                        :window (- (ash 1 wbits) 16)
                        :hash-bits hash-bits
                        :hash-ways hash-ways
                        :table (make-array (* hash-ways (ash 1 hash-bits)) :element-type 'fixnum
                                                                           :initial-element -1)))

(defun %write-empty-metadata (w)
  "An empty metadata meta-block, then padding to a byte boundary: a flush."
  (b:wbits w 0 1)                                       ; ISLAST = 0
  (b:wbits w 3 2)                                       ; MNIBBLES = 0 (metadata)
  (b:wbits w 0 1)                                       ; reserved
  (b:wbits w 0 2)                                       ; MSKIPBYTES = 0
  (b:w-align w))

(defun %stream-header (enc)
  "The window header, padded with an empty metadata meta-block, so that every
meta-block after it starts on a byte."
  (let ((w (b:make-bwr)))
    (write-wbits w (stream-encoder-wbits enc))
    (%write-empty-metadata w)
    (b:to-octets (b:bwr-out w))))

(declaim (inline %stream-hash))
(defun %stream-hash (data i shift mask)
  (declare (type b:octets data) (type fixnum i shift mask)
           (optimize speed (safety 0)))
  (logand (ash (logand (* (logior (aref data i) (ash (aref data (+ i 1)) 8)
                                  (ash (aref data (+ i 2)) 16) (ash (aref data (+ i 3)) 24))
                          2654435761)
                       #xffffffff)
               (- shift))
          mask))

(defun %stream-lz77 (enc buf start end base)
  "Greedy LZ77 over BUF[START:END], where BUF[0:START] is history and BUF[0]
is stream position BASE.  Each hash keeps HASH-WAYS positions, the latest
first, and the longest match among them wins.  Returns commands as LZ77
does: (insert-len lit-start copy-len distance), lit-start an index into BUF."
  (declare (type b:octets buf) (type fixnum start end base) (optimize speed))
  (let* ((table (stream-encoder-table enc))
         (hash-bits (stream-encoder-hash-bits enc))
         (shift (- 32 hash-bits))
         (mask (1- (ash 1 hash-bits)))
         (window (stream-encoder-window enc))
         (ways (stream-encoder-hash-ways enc))
         (cmds '()) (lit-start start) (p start) (last (- end 4)))
    (declare (type (simple-array fixnum (*)) table) (type fixnum shift mask window lit-start p last)
             (type (integer 1 4) ways))
    (loop while (<= p last) do
      (let* ((h (* ways (%stream-hash buf p shift mask)))
             (here (+ base p))
             (c -1) (len 0))
        (declare (type fixnum h here c len))
        (dotimes (w ways)
          (let* ((cand (aref table (+ h w))) (cc (- cand base)))
            (declare (type fixnum cand cc))
            (when (and (>= cand base) (< cc p) (<= (- here cand) window)
                       (= (aref buf cc) (aref buf p)) (= (aref buf (+ cc 1)) (aref buf (+ p 1)))
                       (= (aref buf (+ cc 2)) (aref buf (+ p 2))) (= (aref buf (+ cc 3)) (aref buf (+ p 3))))
              (let ((l 4))
                (declare (type fixnum l))
                (loop while (and (< (+ p l) end) (= (aref buf (+ cc l)) (aref buf (+ p l))))
                      do (incf l))
                (when (> l len) (setf len l c cc))))))
        (loop for w of-type fixnum from (1- ways) downto 1
              do (setf (aref table (+ h w)) (aref table (+ h w -1))))
        (setf (aref table h) here)
        (if (>= c 0)
            (progn
              (push (list (- p lit-start) lit-start len (- p c)) cmds)
              (loop for q of-type fixnum from (1+ p) below (min (+ p len) (1+ last))
                    do (let ((hh (* ways (%stream-hash buf q shift mask))))
                         (declare (type fixnum hh))
                         (loop for w of-type fixnum from (1- ways) downto 1
                               do (setf (aref table (+ hh w)) (aref table (+ hh w -1))))
                         (setf (aref table hh) (+ base q))))
              (incf p len)
              (setf lit-start p))
            (incf p))))
    (when (< lit-start end)
      (push (list (- end lit-start) lit-start 0 0) cmds))
    (nreverse cmds)))

(defun %ring-code (ring dist)
  "The distance short code (0-15) whose distance is DIST, given the decoder's
RING, or NIL."
  (declare (type (simple-array fixnum (5)) ring) (type fixnum dist)
           (optimize speed))
  (let* ((idx (aref ring 4))
         (last (aref ring (logand (+ idx 3) 3)))
         (delta (- dist last)))
    (declare (type fixnum idx last delta))
    (cond ((zerop delta) 0)
          ((= dist (aref ring (logand (+ idx 2) 3))) 1)
          ((= dist (aref ring (logand (+ idx 1) 3))) 2)
          ((= dist (aref ring (logand idx 3))) 3)
          ;; Codes 4-9: the last distance -1, +1, -2, +2, -3, +3.
          ((<= -3 delta 3) (+ 2 (* 2 (abs delta)) (if (plusp delta) 1 0)))
          ;; Codes 10-15: the same around the second-to-last distance.
          (t (let ((delta2 (- dist (aref ring (logand (+ idx 2) 3)))))
               (declare (type fixnum delta2))
               (when (<= -3 delta2 3)
                 (+ 8 (* 2 (abs delta2)) (if (plusp delta2) 1 0))))))))

(defun %ring-push (ring dist)
  (declare (type (simple-array fixnum (5)) ring))
  (setf (aref ring (logand (aref ring 4) 3)) dist)
  (incf (aref ring 4)))

(defun %plan-stream-commands (cmds ring)
  "PLAN-COMMANDS for a stream: distances go as short codes against RING (the
decoder's last four distances, updated in place as the decoder will), and a
copy at the last distance with a short insert and copy goes in a command
cell whose distance is implicit (cells 0 and 1).  Returns (values records
litfreq cmdfreq distfreq)."
  (let ((litfreq (make-array 256 :element-type 'fixnum :initial-element 0))
        (cmdfreq (make-array 704 :element-type 'fixnum :initial-element 0))
        (distfreq (make-array 64 :element-type 'fixnum :initial-element 0))
        (data *cmpdata*)
        (recs '()))
    (declare (type b:octets data))
    (dolist (c cmds)
      (destructuring-bind (ins lit-start cpy dist) c
        (declare (type fixnum ins lit-start cpy dist))
        (loop for i of-type fixnum from lit-start below (+ lit-start ins)
              do (incf (aref litfreq (aref data i))))
        (multiple-value-bind (icode ixv ixb) (length-code ins +ins-base+ +ins-bits+)
          (if (zerop cpy)
              ;; The trailing insert: the meta-block ends before its copy.
              (let ((csym (cmd-symbol icode 0)))
                (incf (aref cmdfreq csym))
                (push (make-cmdrec :ins ins :lit-start lit-start :cpy 0 :csym csym
                                   :ixv ixv :ixb ixb :cxv 0 :cxb 0 :has-dist nil)
                      recs))
              (multiple-value-bind (ccode cxv cxb) (length-code cpy +cpy-base+ +cpy-bits+)
                (let ((code (%ring-code ring dist)) (csym 0) (dcode 0) (dxv 0) (dxb 0) (has-dist t))
                  (cond ((and (eql code 0) (< icode 8) (< ccode 16))
                         (setf csym (+ (if (< ccode 8) 0 64) (ash icode 3) (logand ccode 7))
                               has-dist nil))
                        (code
                         (setf csym (cmd-symbol icode ccode) dcode code)
                         (unless (zerop code) (%ring-push ring dist)))
                        (t
                         (setf csym (cmd-symbol icode ccode))
                         (multiple-value-setq (dcode dxv dxb) (encode-distance dist))
                         (%ring-push ring dist)))
                  (incf (aref cmdfreq csym))
                  (when has-dist (incf (aref distfreq dcode)))
                  (push (make-cmdrec :ins ins :lit-start lit-start :cpy cpy :csym csym
                                     :ixv ixv :ixb ixb :cxv cxv :cxb cxb
                                     :has-dist has-dist :dcode dcode :dxv dxv :dxb dxb)
                        recs)))))))
    (values (nreverse recs) litfreq cmdfreq distfreq)))

(defun %compressed-meta-block (buf cmds n ring)
  "A compressed, non-last meta-block of N bytes from CMDS over BUF, then a
flush, as octets.  RING, the decoder's last distances before it, is updated
in place to the decoder's state after it."
  (let ((w (b:make-bwr)) (*cmpdata* buf))
    (multiple-value-bind (recs litf cmdf distf) (%plan-stream-commands cmds ring)
      (let ((lit (build-etree litf 256 15))
            (cmd (build-etree cmdf 704 15))
            (dist (build-etree distf 64 15)))
        (write-mlen-header w n nil)
        (b:wbits w 0 1) (b:wbits w 0 1) (b:wbits w 0 1)  ; NBLTYPES L/I/D = 1
        (b:wbits w 0 2)                                  ; NPOSTFIX = 0
        (b:wbits w 0 4)                                  ; NDIRECT = 0
        (b:wbits w 0 2)                                  ; literal context mode
        (b:wbits w 0 1) (b:wbits w 0 1)                  ; NTREESL = NTREESD = 1
        (write-etree w lit 256)
        (write-etree w cmd 704)
        (write-etree w dist 64)
        (dolist (r recs)
          (etree-emit w cmd (cmdrec-csym r))
          (b:wbits w (cmdrec-ixv r) (cmdrec-ixb r))
          (b:wbits w (cmdrec-cxv r) (cmdrec-cxb r))
          (loop for i from (cmdrec-lit-start r) below (+ (cmdrec-lit-start r) (cmdrec-ins r))
                do (etree-emit w lit (aref buf i)))
          (when (cmdrec-has-dist r)
            (etree-emit w dist (cmdrec-dcode r))
            (b:wbits w (cmdrec-dxv r) (cmdrec-dxb r))))))
    (%write-empty-metadata w)
    (b:to-octets (b:bwr-out w))))

(defun %stored-meta-block (buf start n)
  "BUF[START:START+N] as stored, non-last meta-blocks, as octets."
  (let ((w (b:make-bwr)) (pos start) (end (+ start n)))
    (loop while (< pos end) do
      (let* ((chunk (min (- end pos) +mlen-max+))
             (m1 (1- chunk))
             (nib (cond ((<= m1 #xFFFF) 4) ((<= m1 #xFFFFF) 5) (t 6))))
        (b:wbits w 0 1)                                  ; ISLAST = 0
        (b:wbits w (- nib 4) 2)                          ; MNIBBLES
        (b:wbits w m1 (* 4 nib))                         ; MLEN - 1
        (b:wbits w 1 1)                                  ; ISUNCOMPRESSED
        (b:w-align w)
        (b:w-bytes w (subseq buf pos (+ pos chunk)))
        (incf pos chunk)))
    (b:to-octets (b:bwr-out w))))

(defun %stored-size (n)
  "Bytes of a stored meta-block of N bytes (1 <= N < 2^24) that starts on a
byte: ISLAST, MNIBBLES, MLEN - 1 and ISUNCOMPRESSED, padded, then the data."
  (let ((nib (cond ((<= (1- n) #xFFFF) 4) ((<= (1- n) #xFFFFF) 5) (t 6))))
    (+ (ceiling (+ 4 (* 4 nib)) 8) n)))

(defun %stream-room (enc n)
  "Make room in ENC's buffer for N more bytes: slide the last window's bytes
to its start, or grow it.  It grows past twice the window only when N alone
needs that; %STREAM-TRIM shrinks it back."
  (let* ((buf (stream-encoder-buf enc))
         (fill (stream-encoder-fill enc))
         (window (stream-encoder-window enc))
         (cap (* 2 window)))
    (when (> (+ fill n) (length buf))
      (when (and (> (+ fill n) cap) (> fill window))
        (let ((drop (- fill window)))
          (replace buf buf :start2 drop :end2 fill)
          (incf (stream-encoder-base enc) drop)
          (setf fill window (stream-encoder-fill enc) window)))
      (when (> (+ fill n) (length buf))
        (let ((new (make-array (max (+ fill n) (min cap (max (* 2 (length buf)) 4096)))
                               :element-type '(unsigned-byte 8))))
          (replace new buf :end2 fill)
          (setf (stream-encoder-buf enc) new))))))

(defun %stream-trim (enc)
  "After a flush larger than the window, keep only the last window's bytes in
a buffer of twice the window."
  (let* ((buf (stream-encoder-buf enc))
         (window (stream-encoder-window enc))
         (cap (* 2 window)))
    (when (> (length buf) cap)
      (let* ((fill (stream-encoder-fill enc))
             (keep (min fill window))
             (new (make-array cap :element-type '(unsigned-byte 8))))
        (replace new buf :start2 (- fill keep) :end2 fill)
        (incf (stream-encoder-base enc) (- fill keep))
        (setf (stream-encoder-buf enc) new
              (stream-encoder-fill enc) keep)))))

(defun compress-flush (enc octets)
  "Compress OCTETS as the next part of ENC's stream, and return the bytes to
send now: on the first call, the stream header too.  Everything returned so
far decodes without waiting for more."
  (when (stream-encoder-finished enc)
    (berr "compress-flush after compress-finish"))
  (let* ((input (b:to-octets octets))
         (n (length input))
         (parts '()))
    (unless (stream-encoder-header-sent enc)
      (push (%stream-header enc) parts)
      (setf (stream-encoder-header-sent enc) t))
    ;; One meta-block holds less than 2^24 bytes.
    (loop for from from 0 below n by +mlen-max+
          for count = (min +mlen-max+ (- n from))
          do (%stream-room enc count)
             (let* ((buf (stream-encoder-buf enc))
                    (start (stream-encoder-fill enc))
                    (cmds (progn (replace buf input :start1 start :start2 from :end2 (+ from count))
                                 (%stream-lz77 enc buf start (+ start count) (stream-encoder-base enc))))
                    ;; A stored meta-block leaves the decoder's distances as they
                    ;; were, so the new ones count only if this one goes out.
                    (ring (copy-seq (stream-encoder-ring enc)))
                    (compressed (%compressed-meta-block buf cmds count ring)))
               (if (< (length compressed) (%stored-size count))
                   (progn (push compressed parts)
                          (setf (stream-encoder-ring enc) ring))
                   (push (%stored-meta-block buf start count) parts))
               (setf (stream-encoder-fill enc) (+ start count))
               (incf (stream-encoder-position enc) count)))
    (%stream-trim enc)
    (if (and parts (null (cdr parts)))
        (first parts)
        (apply #'concatenate 'b:octets (nreverse parts)))))

(defun compress-finish (enc)
  "End ENC's stream with an empty last meta-block, and return the bytes to
send."
  (if (stream-encoder-finished enc)
      (make-array 0 :element-type '(unsigned-byte 8))
      (let ((w (b:make-bwr))
            (header (unless (stream-encoder-header-sent enc)
                      (setf (stream-encoder-header-sent enc) t)
                      (%stream-header enc))))
        (b:wbits w 1 1)                                  ; ISLAST
        (b:wbits w 1 1)                                  ; ISLASTEMPTY
        (b:w-align w)
        (setf (stream-encoder-finished enc) t
              (stream-encoder-buf enc) (make-array 0 :element-type '(unsigned-byte 8))
              (stream-encoder-fill enc) 0
              (stream-encoder-table enc) nil)
        (concatenate 'b:octets (or header #()) (b:to-octets (b:bwr-out w))))))
