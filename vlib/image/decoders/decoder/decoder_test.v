module decoder

import os

fn fixture(path string) ![]u8 {
	return os.read_bytes(os.join_path(@DIR, '..', path))
}

fn test_static_animation() ! {
	for path in ['bmp/testdata/core12_idx8.bmp', 'png/testdata/test_rgb_8.png',
		'webp/testdata/lossless_solid_8.webp'] {
		data := fixture(path)!
		anim := decode_animation(data)!
		assert anim.frames.len == 1
		assert anim.frames[0].image == decode(data)!
	}
}

fn test_multi_frame_animation() ! {
	png_anim := decode_animation(fixture('png/testdata/apng_two_frames_rgba_8.png')!)!
	assert png_anim.frames.len == 2
	assert png_anim.frames[1].delay_ms == 200
	webp_anim := decode_animation(fixture('webp/testdata/animated_3frame_loop2.webp')!)!
	assert webp_anim.loop_count == 2
	assert webp_anim.frames.map(it.delay_ms) == [50, 60, 70]
	assert webp_anim.frames[1].image.rgba == fixture('webp/testdata/animated_3frame_loop2_f1.rgba')!
	pages := decode_animation(fixture('tiff/testdata/multipage_2.tif')!)!
	assert pages.frames.len == 2
}

fn test_unknown_animation_format() {
	decode_animation([]u8{}) or { return }
	assert false
}
