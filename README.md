# brotli-pure

A from-scratch **Brotli** codec in pure Common Lisp (no FFI) — for the web's
`Content-Encoding: br`. Brotli has **no Common Lisp implementation at all**
(unlike gzip/deflate via chipz/salza2, or zstd via this project's sibling
`zstd-pure`), so this starts filling that gap.

## Status (honest)

- **Stream framing** ✅ — the WBITS window header and the meta-block loop
  (ISLAST/ISLASTEMPTY, MNIBBLES/MLEN, metadata meta-blocks).
- **Uncompressed (stored) meta-blocks** ✅ — both directions. `compress` emits a
  valid brotli stream of stored meta-blocks; `decompress` reads them back.
  **Reference-verified:** our `compress` output is decoded correctly by both
  `node` (`zlib.brotliDecompressSync`) and python `brotli`.
- **Compressed meta-blocks** ⏳ — *staged, not yet implemented.* This is the large
  remaining piece: simple + complex prefix codes, block-type/block-count
  machinery, NPOSTFIX/NDIRECT distances + ring buffer, literal/distance context
  maps (move-to-front + RLE), context modeling, and the **static dictionary**
  with its 121 transforms. The 122,784-byte dictionary is already vendored at
  `data/dictionary.bin`. Until this lands, `decompress` reads stored brotli (and
  our own output) but signals `brotli-error` on reference-*compressed* streams.

So today this is a working **stored** brotli r/w (useful as a valid container and
round-trip), with the full compressed decoder as the next focused build.

## Layout

```
src/
  bitio    LSB-first bit reader + writer (brotli/deflate convention)
  brotli   stream framing + uncompressed meta-blocks (+ compressed dispatch)
data/
  dictionary.bin   the brotli static dictionary (122,784 bytes), vendored
inspect/
  offline-test.lisp  self round-trip gate
  differential.sh    our encoder output vs node + python brotli
  run-all.sh
```

## Use

```lisp
(asdf:load-system "brotli-pure")
(brotli-pure:compress   <octets>)   ; => valid (stored) brotli, reference-decodable
(brotli-pure:decompress <octets>)   ; => octets  (stored brotli; compressed: TODO)
```

## License

MIT.
