## Description

`compress.zstd` is a module that assists in the compression and
decompression of binary data using `zstd` compression.

## Examples

Decode a `.zst` file from disk:

```v
import os
import compress.zstd

fn main() {
	compressed := os.read_bytes('document.zst') or { panic(err) }
	decompressed := zstd.decompress(compressed) or { panic(err) }
	println(decompressed.bytestr())
}
```

One-shot decompression caps the declared content size at 1 GiB, so crafted
frames cannot force huge allocations. Pass `max_output_size` to `decompress`
(or `load_array`) to change the cap, e.g.
`zstd.decompress(compressed, max_output_size: 64 * 1024 * 1024)`.

For streaming, `new_in_buffer(data)` and `new_out_buffer(mut data)` build the
`InBuffer`/`OutBuffer` headers from slices, so `size` cannot exceed the memory
the caller owns. The slices must stay alive while the buffers are in use.

For a runnable example in this repository, see
[examples/read_zstd_file.v](examples/read_zstd_file.v).

`zstd_files_and_tcc_compile_test.v` is a test file. Run it with
`v test zstd_files_and_tcc_compile_test.v`, not with `v zstd_files_and_tcc_compile_test.v`.
