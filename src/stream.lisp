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
;;;; Memory per encoder: the window of history, plus a hash table of
;;;; 2^HASH-BITS fixnums.

(in-package #:brotli-pure)

(defstruct (stream-encoder (:constructor %make-stream-encoder))
  (wbits 15 :type (integer 10 24))
  ;; The farthest a match may reach back: the window less 16, per RFC 7932.
  (window 32752 :type fixnum)
  (history (make-array 0 :element-type '(unsigned-byte 8)) :type b:octets)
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
    (when (plusp n)
      (let* ((history (stream-encoder-history enc))
             (hlen (length history))
             (buf (make-array (+ hlen n) :element-type '(unsigned-byte 8)))
             (base (- (stream-encoder-position enc) hlen)))
        (replace buf history)
        (replace buf input :start1 hlen)
        ;; One meta-block holds at most 2^24 bytes.
        (loop for start from hlen below (+ hlen n) by +mlen-max+
              for count = (min +mlen-max+ (- (+ hlen n) start))
              do (let* ((cmds (%stream-lz77 enc buf start (+ start count) base))
                        (compressed (%compressed-meta-block buf cmds count))
                        (stored (%stored-meta-block buf start count)))
                   (push (if (< (length compressed) (length stored)) compressed stored) parts)))
        (incf (stream-encoder-position enc) n)
        (let ((keep (min (length buf) (stream-encoder-window enc))))
          (setf (stream-encoder-history enc) (subseq buf (- (length buf) keep))))))
    (apply #'concatenate 'b:octets (nreverse parts))))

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
              (stream-encoder-history enc) (make-array 0 :element-type '(unsigned-byte 8))
              (stream-encoder-table enc) nil)
        (concatenate 'b:octets (or header #()) (b:to-octets (b:bwr-out w))))))
