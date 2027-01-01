## Description

`zip` reads and writes ZIP archives in memory using Store and Deflate. It uses
`compress.deflate` for raw RFC 1951 inflate/deflate and `hash.crc32` for
checksums. ZIP64 end of central directory records and ZIP64 extra fields are
supported when reading; writing is limited to the classic 32-bit format.

### Reading

`reader` parses the central directory and validates every member name, declared
size and compression ratio before any payload is decompressed. `extract`
verifies the local header, the exact decompressed size and the CRC-32 checksum.
Deflate output is bounded by `decompress_raw_bounded` so a hostile stream cannot
allocate more than the declared entry size.

```v
import archive.zip

fn main() {
	data := zip.write([
		zip.WriteEntry{'hello.txt', 'hello'.bytes()}
		zip.WriteEntry{'dir/data.bin', [u8(0), 1, 2]}
	])!
	a := zip.reader(data)!
	println(a.entries())
	println(a.extract('hello.txt')!)
}
```

### Safety limits

`reader_with_limits` accepts a `zip.Limits` struct:

- `max_entry_size` (default 256 MiB) bounds each declared uncompressed size;
- `max_total_size` (default 1 GiB) bounds the sum of declared sizes;
- `max_ratio` (default 200) bounds uncompressed / compressed bytes per Deflate
  entry, once its compressed size reaches `min_ratio_input` (default 4096);
- `max_entries` (default 100000) and `max_name_len` (default 4096) bound the
  number and length of central directory records.

Paths are normalized to `/` and checked at parse time: absolute paths, `..`
components, NUL bytes and Windows drive letters or alternate data streams are
rejected. Encrypted entries and unknown compression methods are rejected too.

### Writing

`write` builds an archive with Deflate (falling back to Store when compression
does not shrink an entry). `new_writer(.store)` selects Store explicitly,
`write_entry` adds one member and `finish` returns the complete archive.

```v
import archive.zip

fn main() {
	mut w := zip.new_writer(.deflate)
	w.write_entry('dir/', []u8{})!
	w.write_entry('dir/hello.txt', 'hello'.bytes())!
	bytes := w.finish()!
	println(bytes.len)
}
```
