module main

import stbi

fn main() {
	// A zero-width source makes stb reject the resize after allocating the destination.
	img := stbi.Image{
		width:       0
		height:      1
		nr_channels: 4
	}
	stbi.resize_uint8(img, 2, 2) or {
		assert err.msg() == 'stbi_image failed to resize file'
		return
	}
	panic('expected resize to fail')
}
