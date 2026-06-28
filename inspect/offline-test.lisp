;;;; inspect/offline-test.lisp — brotli-pure gate (self round-trip).
;;;; Our encoder's output is independently confirmed reference-decodable by
;;;; node + python brotli (see inspect/differential.sh); this gate is self-
;;;; contained (encode -> decode -> compare) so it needs no external tools.
(defpackage #:brotli-pure.test (:use #:cl) (:local-nicknames (#:br #:brotli-pure)) (:export #:run))
(in-package #:brotli-pure.test)
(defvar *p* 0) (defvar *f* 0)
(defun ok (name g) (if g (progn (incf *p*) (format t "  ok   ~a~%" name)) (progn (incf *f*) (format t "  FAIL ~a~%" name))))
(defun so (s) (map '(simple-array (unsigned-byte 8) (*)) #'char-code s))
(defun run ()
  (setf *p* 0 *f* 0)
  (format t "~&=== brotli-pure gate (uncompressed r/w) ===~%")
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
      (rt "binary" v)))
  (format t "~%=== ~d passed, ~d failed ===~%" *p* *f*)
  (when (plusp *f*) (error "brotli-pure: ~d failures" *f*))
  t)
