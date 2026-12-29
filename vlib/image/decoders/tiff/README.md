## Description

`image.decoders.tiff` decodes TIFF images. `decode(data)` returns the first
page as a `common.Image`, and `decode_pages(data)` returns every page as a
`common.Animation`. If a page omits `BitsPerSample`, each sample uses one bit.
PackBits and LZW blocks support byte-padded rows of 1-, 2- and 4-bit samples.
RGB and grayscale pages return straight alpha. The decoder unpremultiplies associated
colors and ignores unspecified extra samples.
The decoder reverses horizontal differencing (`Predictor = 2`) in strips and tiles,
for both interleaved and separate color components.
The decoder skips unused metadata tags. It treats unsigned and undefined samples as
unsigned integers and returns an error for signed and floating-point samples.

```v
import image.decoders.tiff
import os

fn main() {
	data := os.read_bytes('image.tiff') or { return }
	img := tiff.decode(data) or { panic(err) }
	println('${img.width}x${img.height}')
}
```
