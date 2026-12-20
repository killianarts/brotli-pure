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
;;;;   3. Prefix-code descriptions: code lengths written with the 16/17 repeat
;;;;      codes read back, through the decoder's reader, as the same code.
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

(defun run ()
  (setf *p* 0 *f* 0)
  (format t "~&=== brotli-pure offline gate ===~%")
  (test-decode)
  (test-roundtrip)
  (test-code-lengths)
  (format t "~%=== ~d passed, ~d failed ===~%" *p* *f*)
  (when (plusp *f*) (error "brotli-pure: ~d failures" *f*))
  t)
