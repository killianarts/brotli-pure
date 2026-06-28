(defsystem "brotli-pure"
  :description "A from-scratch Brotli codec in pure Common Lisp (no FFI).
                Stream/meta-block framing + uncompressed blocks implemented;
                the compressed path (prefix codes, context maps, static
                dictionary) is staged.  The 122 KB static dictionary is vendored."
  :version "0.0.1" :author "ynniv" :license "MIT"
  :depends-on ()
  :serial t
  :components ((:module "src" :serial t
                :components ((:file "packages")
                             (:file "bitio")     ; LSB-first bit reader + writer (brotli/deflate style)
                             (:file "brotli"))))   ; stream framing + uncompressed meta-blocks (+ dispatch)
  :in-order-to ((test-op (test-op "brotli-pure/test"))))

(defsystem "brotli-pure/test"
  :depends-on ("brotli-pure")
  :components ((:module "inspect" :components ((:file "offline-test"))))
  :perform (test-op (o c) (uiop:symbol-call :brotli-pure.test :run)))
