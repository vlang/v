## Description

`image.decoders.tiff` decodes TIFF images. `decode(data)` returns the first
page as a `common.Image`, and `decode_pages(data)` returns every page as a
`common.Animation`. If a page omits `BitsPerSample`, each sample uses one bit.

```v
import image.decoders.tiff
import os

fn main() {
	data := os.read_bytes('image.tiff') or { return }
	img := tiff.decode(data) or { panic(err) }
	println('${img.width}x${img.height}')
}
```
