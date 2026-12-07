// These operations do not need a font. Keep the actual filler row allocation,
// append and sorting paths while isolating the test-owned comparison arrays.
import x.ttf

fn new_filler_fixture() ttf.BitMap {
	return ttf.BitMap{
		width:    8
		height:   4
		buf:      unsafe { vcalloc(8 * 4 * 4) }
		buf_size: 8 * 4 * 4
	}
}

fn free_filler_fixture(bmp &ttf.BitMap) {
	unsafe {
		for i in 0 .. bmp.filler.len {
			bmp.filler[i].free()
		}
		bmp.filler.free()
		bmp.tr_matrix.free()
		bmp.ch_matrix.free()
		free(bmp.buf)
	}
}

fn filler_pixel(bmp &ttf.BitMap, x int, y int) u8 {
	return unsafe { bmp.buf[(x + y * bmp.width) * bmp.bp] }
}

fn filler_inked_pixels(bmp &ttf.BitMap) int {
	mut n := 0
	for i in 0 .. bmp.buf_size / bmp.bp {
		if unsafe { bmp.buf[i * bmp.bp] } > 0 {
			n++
		}
	}
	return n
}

@[manualfree]
fn test_fixture_initial_filler_rows() {
	mut bmp := new_filler_fixture()
	defer { free_filler_fixture(&bmp) }
	bmp.init_filler()
	assert bmp.filler.len == 4
	expected := [0, 0, 0, 0]
	defer {
		unsafe { expected.free() }
	}
	assert bmp.filler[0] == expected
	bmp.init_filler()
	bmp.init_filler()
	assert bmp.filler.len == 4
}

@[manualfree]
fn test_fixture_horizontal_span() {
	mut bmp := new_filler_fixture()
	defer { free_filler_fixture(&bmp) }
	bmp.init_filler()
	bmp.clear_filler()
	bmp.fline(1, 0, 5, 0, u32(0xFF))
	expected := [1, 5]
	defer {
		unsafe { expected.free() }
	}
	assert bmp.filler[0] == expected
	bmp.fline(1, 10, 1, 40, u32(0xFF))
	assert bmp.filler.len == 4
}

@[manualfree]
fn test_fixture_offscreen_span() {
	mut bmp := new_filler_fixture()
	defer { free_filler_fixture(&bmp) }
	bmp.init_filler()
	bmp.clear_filler()
	bmp.fline(-5, 0, 3, 0, u32(0xFF))
	expected := [-5, 3]
	defer {
		unsafe { expected.free() }
	}
	assert bmp.filler[0] == expected
}

@[manualfree]
fn test_fixture_sort_span() {
	mut bmp := new_filler_fixture()
	defer { free_filler_fixture(&bmp) }
	bmp.init_filler()
	bmp.clear_filler()
	edges := [5, 1]
	defer {
		unsafe { edges.free() }
	}
	bmp.filler[0] << edges
	bmp.exec_filler()
	assert filler_pixel(&bmp, 2, 0) == 0xFF
	assert filler_pixel(&bmp, 3, 0) == 0xFF
	assert filler_pixel(&bmp, 4, 0) == 0xFF
	assert filler_pixel(&bmp, 1, 0) == 0
	assert filler_pixel(&bmp, 5, 0) == 0
}

@[manualfree]
fn test_fixture_odd_edges() {
	mut bmp := new_filler_fixture()
	defer { free_filler_fixture(&bmp) }
	bmp.init_filler()
	bmp.clear_filler()
	edges := [0, 3, 99]
	defer {
		unsafe { edges.free() }
	}
	bmp.filler[0] << edges
	bmp.exec_filler()
	assert filler_inked_pixels(&bmp) == 0
}

@[manualfree]
fn test_fixture_inverted_span() {
	mut bmp := new_filler_fixture()
	defer { free_filler_fixture(&bmp) }
	bmp.init_filler()
	bmp.clear_filler()
	edges := [5, 5]
	defer {
		unsafe { edges.free() }
	}
	bmp.filler[0] << edges
	bmp.exec_filler()
	assert filler_inked_pixels(&bmp) == 0
}
