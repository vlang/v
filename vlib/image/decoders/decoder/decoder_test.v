/**********************************************************************
*
* Tests for the image decoder dispatcher
*
* Copyright (c) 2026 Dario Deledda. All rights reserved.
* Use of this source code is governed by an MIT license
* that can be found in the LICENSE file.
*
**********************************************************************/

module decoder

import os

fn test_decode_animation_falls_back_for_static_png() ! {
	data := os.read_bytes(@DIR + '/../png/testdata/test_rgb_8.png')!
	anim := decode_animation(data)!
	defer {
		for frame in anim.frames {
			unsafe { frame.image.rgba.free() }
		}
		unsafe { anim.frames.free() }
	}
	assert anim.frames.len == 1, 'frames=${anim.frames.len}'
	assert anim.frames[0].image.width > 0
}

fn test_decode_animation_uses_png_animation() ! {
	data := os.read_bytes(@DIR + '/../png/testdata/apng_dispose_background_rgba_8.png')!
	anim := decode_animation(data)!
	defer {
		for frame in anim.frames {
			unsafe { frame.image.rgba.free() }
		}
		unsafe { anim.frames.free() }
	}
	assert anim.frames.len == 2, 'frames=${anim.frames.len}'
}

fn test_decode_animation_uses_webp_animation() ! {
	data := os.read_bytes(@DIR + '/../webp/testdata/animated_2frame.webp')!
	anim := decode_animation(data)!
	defer {
		for frame in anim.frames {
			unsafe { frame.image.rgba.free() }
		}
		unsafe { anim.frames.free() }
	}
	assert anim.frames.len == 2, 'frames=${anim.frames.len}'
	assert anim.frames[0].image.width > 0
}

fn test_decode_animation_falls_back_for_jpeg() ! {
	data := os.read_bytes(@DIR + '/../jpeg/testdata/base.jpg')!
	anim := decode_animation(data)!
	defer {
		for frame in anim.frames {
			unsafe { frame.image.rgba.free() }
		}
		unsafe { anim.frames.free() }
	}
	assert anim.frames.len == 1, 'frames=${anim.frames.len}'
}
