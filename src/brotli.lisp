;;;; src/brotli.lisp — Brotli stream framing + uncompressed meta-blocks.
;;;;
;;;; Implemented: the window (WBITS) header, the meta-block loop, metadata
;;;; meta-blocks (skipped), and UNCOMPRESSED (stored) meta-blocks both ways.
;;;; Compressed meta-blocks (prefix codes / context maps / static dictionary)
;;;; are staged — DECOMPRESS signals on them; the dictionary is vendored under
;;;; data/ for that work.  Verified against the brotli reference (node/python).
(in-package #:brotli-pure)

(define-condition brotli-error (error)
  ((msg :initarg :msg :reader brotli-error-msg))
  (:report (lambda (c s) (format s "brotli: ~a" (brotli-error-msg c)))))
(defun berr (fmt &rest a) (error 'brotli-error :msg (apply #'format nil fmt a)))

;;; ---- WBITS (window) header (RFC 7932 9.1) -----------------------------
(defun read-wbits (r)
  (if (zerop (b:rbit r)) 16
      (let ((n (b:rbits r 3)))
        (if (plusp n) (+ 17 n)
            (let ((m (b:rbits r 3))) (if (zerop m) 17 (+ 8 m)))))))

(defun write-wbits (w wbits)
  (cond ((= wbits 16) (b:wbits w 0 1))
        ((<= 18 wbits 24) (b:wbits w 1 1) (b:wbits w (- wbits 17) 3))
        ((= wbits 17) (b:wbits w 1 1) (b:wbits w 0 3) (b:wbits w 0 3))
        ((<= 10 wbits 16) (b:wbits w 1 1) (b:wbits w 0 3) (b:wbits w (- wbits 8) 3))
        (t (berr "unsupported WBITS ~d" wbits))))

;;; ---- decompress -------------------------------------------------------
(defun %out () (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
(defun %append (out src)
  (let ((fp (fill-pointer out)) (n (length src)))
    (when (> (+ fp n) (array-dimension out 0))
      (adjust-array out (max (+ fp n) (* 2 (array-dimension out 0)))))
    (setf (fill-pointer out) (+ fp n))
    (replace out src :start1 fp)))

(defun decompress (input)
  "Decode a brotli stream.  Returns OCTETS.  (Uncompressed meta-blocks only for
now; compressed meta-blocks signal BROTLI-ERROR.)"
  (let ((r (b:make-brd (b:to-octets input))) (out (%out)))
    (read-wbits r)
    (loop named blocks do
      (let ((islast (b:rbit r)))
        (when (and (= islast 1) (= (b:rbit r) 1)) (return-from blocks))   ; ISLAST + ISLASTEMPTY
        (let ((mnib (b:rbits r 2)))
          (cond
            ((= mnib 3)                                                   ; metadata meta-block
             (when (plusp (b:rbit r)) (berr "reserved bit set"))
             (let ((sb (b:rbits r 2)))
               (if (zerop sb)
                   (b:r-align r)
                   (let ((len (1+ (b:rbits r (* 8 sb))))) (b:r-align r) (b:r-bytes r len)))))
            (t
             (let ((mlen (1+ (b:rbits r (* 4 (+ mnib 4))))))
               (cond
                 ((= islast 1) (berr "compressed meta-blocks not yet supported"))
                 ((= (b:rbit r) 1) (b:r-align r) (%append out (b:r-bytes r mlen)))   ; ISUNCOMPRESSED
                 (t (berr "compressed meta-blocks not yet supported")))))))))
    (b:to-octets out)))

;;; ---- compress (uncompressed/stored meta-blocks) -----------------------
(defconstant +mlen-max+ #xFFFFFF)   ; 6 nibbles

(defun compress (input)
  "Encode INPUT as a valid brotli stream of uncompressed meta-blocks.
Reference-decodable; stored (no actual compression)."
  (let* ((data (b:to-octets input)) (n (length data)) (w (b:make-bwr)))
    (write-wbits w 16)
    (if (zerop n)
        (progn (b:wbits w 1 1) (b:wbits w 1 1))                          ; ISLAST + ISLASTEMPTY
        (let ((pos 0))
          (loop while (< pos n) do
            (let* ((chunk (min (- n pos) +mlen-max+))
                   (m1 (1- chunk))
                   (nib (cond ((<= m1 #xFFFF) 4) ((<= m1 #xFFFFF) 5) (t 6))))
              (b:wbits w 0 1)                                            ; ISLAST=0
              (b:wbits w (- nib 4) 2)                                    ; MNIBBLES
              (b:wbits w m1 (* 4 nib))                                   ; MLEN-1
              (b:wbits w 1 1)                                            ; ISUNCOMPRESSED
              (b:w-align w)
              (b:w-bytes w (subseq data pos (+ pos chunk)))
              (incf pos chunk)))
          (b:wbits w 1 1) (b:wbits w 1 1)))                             ; final empty last block
    (b:w-align w)
    (b:to-octets (b:bwr-out w))))
