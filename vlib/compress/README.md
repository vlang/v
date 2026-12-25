## Description

`compress` is a namespace for (multiple) compression algorithms supported by V.

At the moment, the following compression algorithms are implemented:

- `compress.bzip2`
- `compress.brotli`
- `compress.deflate`
- `compress.gzip`
- `compress.lz` supporting the following variations:
  - lz4
  - lz77
  - lz78
  - lzjb
  - lzma
  - lzma2
  - lzss
  - lzw
- `compress.lzma` supporting `.lzma` alone, `.xz` (LZMA2) and raw LZMA1
- `compress.snappy`
- `compress.szip`
- `compress.zlib`
- `compress.zstd`

## Handling untrusted input

Every decompressor in this tree can be driven by hostile input: a compressed
stream is small, and what it expands to is chosen by whoever made it. A
"decompression bomb" is a valid stream that expands to far more memory than a
program expects. The modules below are safe by default only where the text says
so; for data of unknown origin, always name a maximum.

### Choosing an entry point

| Module | Unbounded entry point | Bounded alternative |
| --- | --- | --- |
| `compress.deflate` | `decompress` | `decompress_bounded` |
| `compress.deflate` | `decompress_zlib` | `decompress_zlib_bounded` |
| `compress.deflate` | `decompress_gzip` | `decompress_gzip_bounded` |
| `compress.deflate` | - | `decompress_raw_bounded`, `decompress_raw_with_callback` |
| `compress.deflate` | - | `decompress_with_callback` |
| `compress.zlib` | `decompress` | `decompress_bounded`, `decompress_with_callback` |
| `compress.gzip` | `decompress` | `decompress_bounded`, `decompress_with_callback` |
| `compress.szip` | - | `open` applies `Limits`; `open_with_limits`; `untrusted_limits()`; `extract_entry_streaming` |
| `compress.zstd` | `decompress` is capped at 1 GiB of declared size | `DecompressParams.max_output_size` |
| `compress.snappy` | `decode_stream` is incremental | `decompress_bounded`; `StreamDecoder.max_block_size` |
| `compress.brotli` | `decompress` | `decompress_bounded`, `decompress_with_callback` |
| `compress.bzip2` | `decompress` with the default params | `DecompressParams.max_output_size` |
| `compress.lz` | `decompress` | declared lengths are validated per format; see below |
| `compress.lzma` | - | `OpenParams.memlimit` (64 MiB default) bounds dictionary + output |

### Notes per module

- **deflate / zlib / gzip**: `decompress_bounded` fails with
  `OutputLimitExceeded` as soon as the output would pass `limit`. The cap is
  cumulative across gzip members. On success the trailer (adler32, crc32 and
  size) is validated; when the callback aborts, the trailer is not read.
  `max_safe_inflate_output_len()` returns the largest limit that the callback
  path can enforce safely.
- **szip**: an archive is attacker-controlled data whose headers announce how
  many entries it has and how much each expands to. `Limits` bounds entries,
  sizes, ratios and header fields, and every announcement is checked before it
  is acted on. The defaults are generous; use `untrusted_limits()` or your own
  `Limits` for archives of unknown origin.
- **zstd**: the one-shot decoder refuses a frame that declares more than
  `DecompressParams.max_output_size` bytes (1 GiB when it is 0), and it needs
  the declared content size at all. Streaming through `DCtx` is incremental and
  has no per-call cap.
- **snappy**: a block declares its uncompressed length; it is bounded by the
  remaining input times the format's maximum expansion before anything is
  allocated, and `decompress_bounded` adds a caller cap. `StreamDecoder` bounds
  each chunk with `max_block_size` (0 keeps only the built-in bound).
- **brotli**: `decompress_bounded` aborts the decoder when the next chunk would
  pass `limit`.
- **bzip2**: `max_output_size` is checked before each decoded block is
  appended, cumulatively across concatenated streams. 0 means unlimited.
- **lz**: each format's declared length is checked against a true per-byte
  upper bound before it sizes an allocation. lz78 and lzw output can grow
  quadratically with the input by design, so a crafted stream can still consume
  a lot of memory while decoding; cap what you feed them.
- **lzma**: `open` takes `OpenParams`; `memlimit` caps the dictionary plus
  decoded output (64 MiB by default) for `.lzma`, `.xz` and raw LZMA1.

### Writing a bounded consumer

Prefer the callback entry points when you can process data incrementally:
return the chunk length to continue and `0` to abort. Decide the maximum
before decoding, not after, and remember that a limit is only useful if it is
smaller than what the process can actually allocate.
