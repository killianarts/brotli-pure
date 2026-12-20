;;;; src/bitio.lisp — brotli bit I/O: LSB-first (low bit of each byte first),
;;;; same convention as DEFLATE.
(in-package #:brotli-pure.bitio)
(deftype octets () '(simple-array (unsigned-byte 8) (*)))
(defun to-octets (s) (if (typep s 'octets) s (coerce s '(simple-array (unsigned-byte 8) (*)))))

(defstruct (brd (:constructor make-brd (bytes &optional (pos 0) (end (length bytes)))))
  (bytes nil :type octets) (pos 0 :type fixnum) (end 0 :type fixnum) (bit 0 :type fixnum))
(defun r-eof-p (r) (and (>= (brd-pos r) (brd-end r)) (zerop (brd-bit r))))
(defun rbits (r n)
  "Read N bits, LSB-first, as an integer."
  (let ((v 0) (got 0))
    (loop while (< got n) do
      (when (>= (brd-pos r) (brd-end r)) (error "brotli: end of input"))
      (let* ((avail (- 8 (brd-bit r))) (take (min avail (- n got)))
             (chunk (ldb (byte take (brd-bit r)) (aref (brd-bytes r) (brd-pos r)))))
        (setf v (logior v (ash chunk got))) (incf got take) (incf (brd-bit r) take)
        (when (= (brd-bit r) 8) (setf (brd-bit r) 0) (incf (brd-pos r)))))
    v))
(defun rbit (r) (rbits r 1))
(defun r-align (r) (when (plusp (brd-bit r)) (setf (brd-bit r) 0) (incf (brd-pos r))))
(defun r-bytes (r n)
  (let ((out (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n out) (setf (aref out i) (aref (brd-bytes r) (brd-pos r))) (incf (brd-pos r)))))

(defstruct (bwr (:constructor make-bwr))
  (out (make-array 64 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
  ;; Fewer than 8 bits wait here between calls, so ACC stays below 2^(7+N).
  (acc 0 :type (unsigned-byte 62)) (nbits 0 :type fixnum))
(defun wbits (w v n)
  "Write the low N bits of V (N <= 32), LSB-first."
  (declare (type bwr w) (type (integer 0 32) n) (type unsigned-byte v)
           (optimize speed))
  (let ((acc (logior (bwr-acc w) (ash (ldb (byte n 0) v) (bwr-nbits w))))
        (nbits (+ (bwr-nbits w) n))
        (out (bwr-out w)))
    (declare (type (unsigned-byte 62) acc) (type fixnum nbits))
    (loop while (>= nbits 8) do
      (vector-push-extend (logand acc #xff) out)
      (setf acc (ash acc -8)) (decf nbits 8))
    (setf (bwr-acc w) acc (bwr-nbits w) nbits)
    nil))
(defun w-align (w)
  (when (plusp (bwr-nbits w))
    (vector-push-extend (logand (bwr-acc w) #xff) (bwr-out w))
    (setf (bwr-acc w) 0 (bwr-nbits w) 0)))
(defun w-bytes (w vec) (loop for x across vec do (vector-push-extend x (bwr-out w))))
