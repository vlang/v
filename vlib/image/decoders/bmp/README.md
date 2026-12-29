## Description

`image.decoders.bmp` decodes BMP images. `decode(data)` takes the raw bytes of
a BMP file and returns a `common.Image`, or an error for malformed input.
The 12-byte core header stores width and height as unsigned 16-bit values.
RLE4 and RLE8 deltas are unsigned. Pixels skipped by a delta, an end of line, or
an end of bitmap use the first palette color.

```v
import image.decoders.bmp
import os

fn main() {
	data := os.read_bytes('image.bmp') or { return }
	img := bmp.decode(data) or { panic(err) }
	println('${img.width}x${img.height}')
}
```

For RLE4 and RLE8 images, `00 00` advances to the next row and `00 01` ends the bitmap.
