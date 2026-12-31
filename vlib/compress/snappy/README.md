## Description

`compress.snappy` implements the [Snappy](https://github.com/google/snappy)
compression format.

- `compress(data)` and `decompress(data)` handle a whole buffer; decompression
  can return an error. `decompress_bounded(data, max_output_size)` additionally
  rejects a declared output length above the caller's cap before allocating.
- `encode_stream(data)` and `decode_stream(data)` use the framed stream
  format, while `StreamEncoder` and `StreamDecoder` implement it incrementally
  as `io` readers and writers. Even a stream with no payload needs a stream
  identifier before `StreamDecoder.close()` can succeed.
- `crc32c(data)` is the checksum used by the stream format.

```v
import compress.snappy

fn main() {
	data := 'hello hello hello hello'.bytes()
	compressed := snappy.compress(data)
	restored := snappy.decompress(compressed) or { panic(err) }
	assert restored == data
	assert snappy.crc32c(data) != 0
}
```
