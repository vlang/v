## Description

`image.decoders.decoder` detects an image format and dispatches to the right
decoder:

- `sniff(data)` returns the format name from the magic bytes.
- `decode(data)` returns the first frame as a `common.Image`.
- `decode_animation(data)` returns GIF, APNG and WebP frames or TIFF pages as a `common.Animation`.
  Static images return a single frame.
- `decode_file(path)` reads and decodes a file.

```v
import image.decoders.decoder

fn main() {
	png_header := [u8(0x89), 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]
	println(decoder.sniff(png_header))
}
```
