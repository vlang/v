## Description

`image.decoders.common` holds the types and helpers shared by the image
decoders:

- `Image{width, height, rgba}` - a decoded image as 8-bit RGBA pixels;
  `rgba.len == width * height * 4`.
- `Frame{image, delay_ms, disposal}` and `Animation{frames, loop_count}` - for
  animated formats; a `loop_count` of 0 means forever.
- `BitReader` - reads bit-packed data, created with `new_bitreader_msb(data)`
  or `new_bitreader_lsb(data)`, with `read_bits(n)`, `align_bytes()` and
  `remaining()`.

```v
import image.decoders.common

fn main() {
	mut r := common.new_bitreader_msb([u8(0b1010_1100)])
	value := r.read_bits(4) or { panic(err) }
	println(value)
	r.align_bytes()
}
```
