## Description

`compress.lzma` implements the LZMA compression formats in pure V:

- raw LZMA1 streams
- the `.lzma` "alone" container
- the `.xz` container (LZMA2-compressed blocks, with CRC32/CRC64/SHA-256 checks)

The `.7z` container is not supported; use the 7z tool for that.

Note: `compress.lz` also has functions named `compress_lzma` and
`decompress_lzma`. They implement a custom LZMA-like LZ77 stream (`VLZ1`),
not the LZMA format, and are not interchangeable with this module.

## Decoding from memory

```v
import compress.lzma

compressed_bytes := lzma.compress('hello'.bytes())!
decoded := lzma.decompress(compressed_bytes)!
assert decoded == 'hello'.bytes()
```

`.xz` and `.lzma` streams are detected automatically. A reader can also be
opened explicitly:

```v
import compress.lzma

mut r := lzma.open(lzma.compress('hello'.bytes())!, format: .alone)
assert r.read_all()! == 'hello'.bytes()
```

Raw LZMA1 streams carry no header, so their properties must be supplied:

```v
import compress.lzma

mut w := lzma.create(format: .raw)
w.write('hello'.bytes())!
raw_payload := w.finish()!
decoded := lzma.decompress(raw_payload,
	format:        .raw
	properties:    lzma.Properties{}
	expected_size: 5
)!
assert decoded == 'hello'.bytes()
```

## Encoding to memory

```v
import compress.lzma

mut w := lzma.create()
w.write('hello '.bytes())!
w.write('world'.bytes())!
encoded := w.finish()!

assert lzma.decompress(encoded)! == 'hello world'.bytes()
```