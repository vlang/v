## Description

`image.decoders.webp` decodes WebP images.
The decoder ignores reserved bits and bytes in VP8X and ALPH headers.
A lossy VP8 image without an ALPH chunk is opaque even if VP8X sets the alpha flag.

- `decode(data)` returns the image as a `common.Image`.
- `decode_with(data, options)` scales and crops: `Options{scale_w, scale_h,
  crop, crop_x, crop_y, crop_w, crop_h}`, where a scale of 0 keeps the aspect
  ratio.
- `decode_animation(data)` returns a `WebPAnimation`.
- `decode_metadata(data)` returns `Metadata{icc_profile, exif, xmp}`.
- `new_webp_player(data)` returns a `&WebpPlayer` for frame-by-frame playback.

```v
import image.decoders.webp
import os

fn main() {
	data := os.read_bytes('image.webp') or { return }
	img := webp.decode(data) or { panic(err) }
	println('${img.width}x${img.height}')
}
```
