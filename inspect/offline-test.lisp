;;;; inspect/offline-test.lisp — brotli-pure offline gate.
;;;;
;;;; Three parts, no external tools needed at run time:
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
          (zerop (length (br:compress-finish enc)))))))

(defun run ()
  (setf *p* 0 *f* 0)
  (format t "~&=== brotli-pure offline gate ===~%")
  (test-decode)
  (test-roundtrip)
  (test-stream)
  (format t "~%=== ~d passed, ~d failed ===~%" *p* *f*)
  (when (plusp *f*) (error "brotli-pure: ~d failures" *f*))
  t)
