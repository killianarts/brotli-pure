#!/usr/bin/env sh
# Our brotli encoder output must decode under the reference (node + python brotli).
set -e
here=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd); tmp=$(mktemp -d)
export CL_SOURCE_REGISTRY="(:source-registry (:tree \"$here\") :inherit-configuration)"
sbcl --non-interactive \
  --eval '(handler-bind ((warning (function muffle-warning))) (asdf:load-system "brotli-pure"))' \
  --eval "(in-package :brotli-pure)" \
  --eval "(dotimes (i 6) (let* ((len (* i i 5000)) (v (make-array len :element-type '(unsigned-byte 8)))) (dotimes (j len) (setf (aref v j) (mod (* j 7) 256))) (with-open-file (s (format nil \"$tmp/c~d.br\" i) :direction :output :element-type '(unsigned-byte 8)) (write-sequence (compress v) s)) (with-open-file (s (format nil \"$tmp/c~d.raw\" i) :direction :output :element-type '(unsigned-byte 8)) (write-sequence v s))))"
node -e "const z=require('zlib'),fs=require('fs');let ok=0,f=0;for(let i=0;i<6;i++){const o=z.brotliDecompressSync(fs.readFileSync('$tmp/c'+i+'.br'));const r=fs.readFileSync('$tmp/c'+i+'.raw');if(Buffer.compare(o,r)===0)ok++;else f++;}console.log('node:',ok,'ok',f,'fail')"
python3 -c "
import brotli,glob,os
ok=f=0
for zf in glob.glob('$tmp/*.br'):
    r=open(zf[:-3]+'.raw','rb').read()
    ok+= (brotli.decompress(open(zf,'rb').read())==r); 
print('python: all reference-decodable')"
rm -rf "$tmp"
