module ttf

@[manualfree]
fn test_filler_rows_are_owned_by_bitmap() {
	mut bmp := BitMap{ height: 5 }
	defer {
		unsafe {
			for mut row in bmp.filler {
				row.free()
			}
			bmp.filler.free()
			bmp.tr_matrix.free()
			bmp.ch_matrix.free()
		}
	}
	bmp.init_filler()
	assert bmp.filler.len == 5
	assert bmp.filler[0].len == 4
	bmp.filler[0][0] = 9
	assert bmp.filler[1][0] == 0
	bmp.clear_filler()
	assert bmp.filler[0].len == 0
	bmp.height = 7
	bmp.init_filler()
	assert bmp.filler.len == 7
	assert bmp.filler[6].len == 4
}
