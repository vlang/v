## Description

`image.decoders.png` decodes PNG images.
Indexed images can have a palette with just one color.

- `decode(data)` returns the image as a `common.Image`. The compressed stream can mix
  Huffman-coded and stored DEFLATE blocks.
- `decode_animation(data)` returns all frames as a `common.Animation` for
  animated PNGs. A zero frame delay denominator defaults to 100 (hundredths of a second).
- `decode_color_corrected(data, target_gamma)` applies gamma correction for a
  target display gamma.

```v
import image.decoders.png
import os

fn main() {
	data := os.read_bytes('image.png') or { return }
	img := png.decode(data) or { panic(err) }
	println('${img.width}x${img.height}')
}
```
