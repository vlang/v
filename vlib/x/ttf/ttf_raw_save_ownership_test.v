module ttf

import os

fn test_save_raw_data_releases_temporary_bytes() {
	path := 'ttf_raw_save_ownership_${os.getpid()}.bin'
	defer {
		os.rm(path) or { panic(err) }
		unsafe { path.free() }
	}
	mut bmp := BitMap{
		buf:      unsafe { vcalloc(16) }
		buf_size: 16
		width:    2
		height:   2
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
	bmp.save_raw_data(path)
	data := os.read_bytes(path) or { panic(err) }
	defer {
		unsafe { data.free() }
	}
	assert data.len == 4
	assert data[0] == 0
	assert data[3] == 0xAB
	assert unsafe { bmp.buf[12] } == 0xAB
}
