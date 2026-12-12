import x.ttf
import os

fn raw_bmp() ttf.BitMap {
	return ttf.BitMap{ buf: unsafe { vcalloc(8 * 4 * 4) }, buf_size: 8 * 4 * 4, width: 8, height: 4 }
}

fn free_test_bitmap(bmp &ttf.BitMap) {
	unsafe {
		for i in 0 .. bmp.filler.len { bmp.filler[i].free() }
		bmp.filler.free()
		bmp.tr_matrix.free()
		bmp.ch_matrix.free()
		if bmp.buf != nil { free(bmp.buf) }
	}
}

@[manualfree]
fn test_get_raw_bytes_takes_one_byte_per_pixel() {
	mut bmp := raw_bmp()
	defer { free_test_bitmap(&bmp) }
	bmp.plot(3, 2, u32(0x9A))
	raw := bmp.get_raw_bytes()
	defer {
		unsafe { raw.free() }
	}
	assert raw.len == bmp.buf_size / 4
	assert raw.len == 8 * 4
	assert raw[3 + 2 * 8] == 0x9A
	assert raw[0] == 0
}

@[manualfree]
fn test_save_raw_data_writes_the_same_bytes_as_get_raw_bytes() {
	mut bmp := raw_bmp()
	defer { free_test_bitmap(&bmp) }
	bmp.plot(0, 0, u32(0x5A))
	bmp.plot(7, 3, u32(0x11))
	path := 'ttf_raw_save_ownership_${os.getpid()}.bin'
	defer {
		os.rm(path) or { panic(err) }
		unsafe { path.free() }
	}
	bmp.save_raw_data(path)
	saved := os.read_bytes(path) or { panic('could not read the raw back: ${err}') }
	defer {
		unsafe { saved.free() }
	}
	raw := bmp.get_raw_bytes()
	defer {
		unsafe { raw.free() }
	}
	assert saved == raw
	assert saved.len == 32
}
