## Description

`image.decoders.jpeg` decodes JPEG images. `decode(data)` takes the raw bytes
of a JPEG file and returns a `common.Image`, or an error for malformed input.

```v
import image.decoders.jpeg
import os

fn main() {
	data := os.read_bytes('image.jpg') or { return }
	img := jpeg.decode(data) or { panic(err) }
	println('${img.width}x${img.height}')
}
```
