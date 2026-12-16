## Description

`image.color` provides the color types and conversions used by the image
decoders. `Color` is the common interface over `RGBA`, `RGBA64`, `NRGBA`,
`NRGBA64`, `Alpha`, `Alpha16`, `Gray`, `Gray16`, `YCbCr`, `NYCbCrA` and `CMYK`,
each with a `Model` value (`rgba_model`, `gray_model`, ...).

Conversion helpers include `to_gray`, `to_gray16`, `to_alpha`, `to_alpha16`,
`to_nrgba`, `to_nrgba64`, `to_nycbcra`, `to_cmyk`, `rgb_to_ycbcr`,
`rgb_to_cmyk`, `cmyk_to_rgb`, `constant_model` and the Oklab helpers
`linear_srgb_to_oklab` and `oklab_to_linear_srgb`. The constants `black`,
`white`, `transparent` and `opaque` are provided.

```v
import image.color

fn main() {
	c := color.Color(color.RGBA{
		r: 255
		g: 0
		b: 0
		a: 255
	})
	println(color.to_gray(c))
	println(color.to_alpha(c))
	println(color.to_cmyk(c))
}
```
