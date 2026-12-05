module ttf

import os

fn test_save_as_ppm_releases_temporary_strings() {
	path := 'ttf_ppm_save_ownership_${os.getpid()}.ppm'
	defer {
		os.rm(path) or { panic(err) }
		unsafe { path.free() }
	}
	mut bmp := BitMap{
		buf:      unsafe { vcalloc(16) }
		buf_size: 16
		width:    2
		height:   2
		color:    0x010203FF
		bg_color: 0x0A0B0C0D
	}
	defer {
		unsafe {
			free(bmp.buf)
			bmp.tr_matrix.free()
			bmp.ch_matrix.free()
			bmp.filler.free()
		}
	}
	assert bmp.plot(1, 1, u32(0xAB))
	original := bmp.buf
	bmp.save_as_ppm(path)
	text := os.read_file(path) or { panic(err) }
	defer {
		unsafe { text.free() }
	}
	assert text == 'P3\n2 2\n255\n10 11 12 10 11 12 10 11 12 1 2 3 '
	assert bmp.buf == original
	assert unsafe { bmp.buf[0] } == 0
	assert unsafe { bmp.buf[12] } == 0xAB
}
