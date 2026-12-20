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
;;;; History and the bytes being compressed share one buffer that grows to at
;;;; most twice the window; a flush appends to it in place, and the last
;;;; window's bytes slide to its start when it is full.  A flush larger than
;;;; the window grows the buffer for that flush only.
;;;;
;;;; Memory per encoder: a buffer of up to twice the window, plus a hash
;;;; table of 2^HASH-BITS fixnums.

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
  (hash-bits 12 :type (integer 8 20))
  (table nil :type (or null (simple-array fixnum (*))))
  (position 0 :type fixnum)
  (header-sent nil)
  (finished nil))

(defun make-stream-encoder (&key (wbits 15) (hash-bits 12))
  "A streaming encoder with a window of 2^WBITS - 16 bytes.  A decoder needs
that much memory; 15 is a 32 KiB window."
  (check-type wbits (integer 10 24))
  (check-type hash-bits (integer 8 20))
  (%make-stream-encoder :wbits wbits
                        :window (- (ash 1 wbits) 16)
                        :hash-bits hash-bits
                        :table (make-array (ash 1 hash-bits) :element-type 'fixnum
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
is stream position BASE.  Returns commands as LZ77 does: (insert-len
lit-start copy-len distance), lit-start an index into BUF."
  (declare (type b:octets buf) (type fixnum start end base) (optimize speed))
  (let* ((table (stream-encoder-table enc))
         (hash-bits (stream-encoder-hash-bits enc))
         (shift (- 32 hash-bits))
         (mask (1- (ash 1 hash-bits)))
         (window (stream-encoder-window enc))
         (cmds '()) (lit-start start) (p start) (last (- end 4)))
    (declare (type (simple-array fixnum (*)) table) (type fixnum shift mask window lit-start p last))
    (loop while (<= p last) do
      (let* ((h (%stream-hash buf p shift mask))
             (cand (aref table h))
             (here (+ base p))
             (c (- cand base)))
        (declare (type fixnum h cand here c))
        (setf (aref table h) here)
        (if (and (>= cand base) (< c p) (<= (- here cand) window)
                 (= (aref buf c) (aref buf p)) (= (aref buf (+ c 1)) (aref buf (+ p 1)))
                 (= (aref buf (+ c 2)) (aref buf (+ p 2))) (= (aref buf (+ c 3)) (aref buf (+ p 3))))
            (let ((len 4))
              (declare (type fixnum len))
              (loop while (and (< (+ p len) end) (= (aref buf (+ c len)) (aref buf (+ p len))))
                    do (incf len))
              (push (list (- p lit-start) lit-start len (- p c)) cmds)
              (loop for q of-type fixnum from (1+ p) below (min (+ p len) (1+ last))
                    do (setf (aref table (%stream-hash buf q shift mask)) (+ base q)))
              (incf p len)
              (setf lit-start p))
            (incf p))))
    (when (< lit-start end)
      (push (list (- end lit-start) lit-start 0 0) cmds))
    (nreverse cmds)))

(defun %compressed-meta-block (buf cmds n)
  "A compressed, non-last meta-block of N bytes from CMDS over BUF, then a
flush, as octets."
  (let ((w (b:make-bwr)) (*cmpdata* buf))
    (multiple-value-bind (recs litf cmdf distf) (plan-commands cmds)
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
                    (compressed (%compressed-meta-block buf cmds count)))
               (push (if (< (length compressed) (%stored-size count))
                         compressed
                         (%stored-meta-block buf start count))
                     parts)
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
