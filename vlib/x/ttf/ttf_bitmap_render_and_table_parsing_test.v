// Coverage for `x/ttf`'s renderer and its colour helpers.
//
// `ttf_test.v` exercises `draw_text` once, against a golden bitmap, and asserts
// nothing about the drawing primitives themselves. This file covers the rest:
// `BitMap`'s transforms, the filler (scanline) buffer, the four draw styles,
// the text layout entry points, and the pure colour functions in `common.v`.
//
// The bitmap is small and hand sized so a pixel can be named directly. Colours
// are written as `0xRRGGBBAA`; `plot` stores only the low byte, so a plotted
// colour `0x000000AB` leaves `0xAB` in the buffer. Every expected byte below
// was read off the running library.
module ttf

import math
import os

const fixture_bytes = $embed_file('ttf_test_data.bin')

fn load_font() TTF_File {
	mut tf := TTF_File{}
	mut bytes := fixture_bytes
	tf.buf = unsafe { bytes.data().vbytes(fixture_bytes.len) }
	tf.init()
	return tf
}

// Bitmap and table tests share this font. Text layout needs its own kerning state.
const bitmap_font = load_font()

fn new_bmp(tf &TTF_File, w int, h int) BitMap {
	font_size := 20
	device_dpi := 72
	// 20 pt at 72 dpi against a 2048 unit em: 20/2048 exactly.
	scale := f32(font_size * device_dpi) / f32(72 * int(tf.units_per_em))
	return BitMap{
		tf:       unsafe { tf }
		// The checks count inked pixels, so the buffer must start blank: malloc only
		// returns zeroed memory when the GC allocates it, not with `-gc none`.
		buf:      unsafe { vcalloc(w * h * 4) }
		buf_size: w * h * 4
		scale:    scale
		width:    w
		height:   h
		style:    .filled
	}
}

// px returns the single byte `plot` writes for the pixel at `x`, `y`.
fn px(bmp BitMap, x int, y int) u8 {
	return unsafe { *(bmp.buf + (x + y * bmp.width) * bmp.bp) }
}

fn inked_pixels(bmp BitMap) int {
	mut n := 0
	for i in 0 .. bmp.buf_size / bmp.bp {
		if unsafe { *(bmp.buf + i * bmp.bp) } > 0 {
			n++
		}
	}
	return n
}

fn ink_extent(bmp BitMap) (int, int) {
	mut lo := -1
	mut hi := -1
	for y in 0 .. bmp.height {
		for x in 0 .. bmp.width {
			if px(bmp, x, y) > 0 {
				if lo == -1 {
					lo = x
				}
				hi = x
			}
		}
	}
	return lo, hi
}

fn ink_rows(bmp BitMap) int {
	mut n := 0
	for y in 0 .. bmp.height {
		for x in 0 .. bmp.width {
			if px(bmp, x, y) > 0 {
				n++
				break
			}
		}
	}
	return n
}

// ---------------------------------------------------------------------
// BitMap defaults
// ---------------------------------------------------------------------

fn test_bit_map_defaults() {
	bmp := BitMap{}
	assert bmp.width == 1
	assert bmp.height == 1
	assert bmp.bp == 4
	assert bmp.bg_color == 0xFFFFFF00
	assert bmp.color == 0x000000FF
	assert bmp.scale == 1.0
	assert bmp.scale_x == 1.0
	assert bmp.scale_y == 1.0
	assert bmp.angle == 0.0
	assert bmp.space_cw == 1.0
	assert bmp.space_mult == 0.0
	assert bmp.style == .filled
	assert bmp.align == .left
	assert bmp.justify == false
	assert bmp.justify_fill_ratio == 0.5
	assert bmp.use_font_metrics == false
	assert bmp.filler.len == 0
	// The transform matrices start as the identity in 3x2 layout.
	assert bmp.tr_matrix == [f32(1), 0, 0, 0, 1, 0, 0, 0, 0]
	assert bmp.ch_matrix == [f32(1), 0, 0, 0, 1, 0, 0, 0, 0]
}

// ---------------------------------------------------------------------
// clear and plot
// ---------------------------------------------------------------------

fn test_clear_zeroes_the_whole_buffer() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.plot(0, 0, u32(0xFF))
	bmp.plot(7, 3, u32(0xFF))
	bmp.clear()
	for i in 0 .. bmp.buf_size {
		assert unsafe { *(bmp.buf + i) } == 0, 'clear must zero byte ${i}'
	}
}

fn test_plot_writes_only_the_alpha_byte() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	assert bmp.plot(0, 0, u32(0xFFFFFFFF)) == true
	// `plot` writes `u8(c & 0xFF)`, so the colour's other channels are lost.
	assert px(bmp, 0, 0) == 0xFF
	bmp.plot(1, 0, u32(0x123456AB))
	assert px(bmp, 1, 0) == 0xAB
}

fn test_plot_rejects_coordinates_outside_the_buffer() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	assert bmp.plot(-1, 0, u32(0xFF)) == false
	assert bmp.plot(8, 0, u32(0xFF)) == false
	assert bmp.plot(0, -1, u32(0xFF)) == false
	assert bmp.plot(0, 4, u32(0xFF)) == false
	assert bmp.plot(7, 3, u32(0xFF)) == true
	assert inked_pixels(bmp) == 1
}

// ---------------------------------------------------------------------
// Transforms
// ---------------------------------------------------------------------

fn test_trf_txt_and_trf_ch_are_the_identity_by_default() {
	bmp := new_bmp(&bitmap_font, 8, 4)
	p := Point{
		x: 3
		y: 5
	}
	x1, y1 := bmp.trf_txt(&p)
	assert x1 == 3
	assert y1 == 5
	x2, y2 := bmp.trf_ch(&p)
	assert x2 == 3
	assert y2 == 5
}

fn test_set_pos_translates_the_text_transform() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.set_pos(10, 20)
	// `set_pos` writes the translation into elements 6 and 7 only.
	assert bmp.tr_matrix[6] == 10.0
	assert bmp.tr_matrix[7] == 20.0
	x, y := bmp.trf_txt(&Point{
		x: 3
		y: 5
	})
	assert x == 13
	assert y == 25
}

fn test_set_rotation_writes_the_rotation_block() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.set_rotation(f32(0))
	assert bmp.tr_matrix[0] == 1.0
	assert bmp.tr_matrix[4] == 1.0
	assert bmp.tr_matrix[1] == 0.0
	assert bmp.tr_matrix[3] == 0.0
	// A quarter turn puts -sin on element 1 and sin on element 3. `cos` and
	// `sin` of pi/2 are not exactly 0 in f32, so compare with a tolerance.
	bmp.set_rotation(f32(3.14159265 / 2))
	assert math.abs(bmp.tr_matrix[0]) < 1e-6
	assert bmp.tr_matrix[1] == -1.0
	assert bmp.tr_matrix[3] == 1.0
	assert math.abs(bmp.tr_matrix[4]) < 1e-6
}

// ---------------------------------------------------------------------
// The filler buffer
// ---------------------------------------------------------------------

fn test_init_filler_grows_to_the_bitmap_height() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.init_filler()
	assert bmp.filler.len == 4
	// Each row starts as four zeroed ints, which is why the drawing code
	// calls `clear_filler` before recording anything.
	assert bmp.filler[0] == [0, 0, 0, 0]
	// Idempotent: the growth is computed against what is already there.
	bmp.init_filler()
	bmp.init_filler()
	assert bmp.filler.len == 4
}

// NOTE: `clear_filler` and `exec_filler` both index `filler` by row without
// checking its length, so either one panics on a bitmap that has not had
// `init_filler` called on it yet. Every test below calls `init_filler` first.

fn test_fline_records_a_horizontal_span() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.init_filler()
	bmp.clear_filler()
	bmp.fline(1, 0, 5, 0, u32(0xFF))
	assert bmp.filler[0] == [1, 5]
	// A span that runs off the bottom still stops at the bitmap height.
	bmp.fline(1, 10, 1, 40, u32(0xFF))
	assert bmp.filler.len == 4
}

fn test_fline_ignores_a_span_beyond_the_right_edge() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.init_filler()
	bmp.clear_filler()
	// Both endpoints are past the width, so the bounds check returns early.
	bmp.fline(100, 0, 200, 0, u32(0xFF))
	assert bmp.filler[0].len == 0
}

fn test_fline_keeps_a_span_that_starts_off_screen() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.init_filler()
	bmp.clear_filler()
	// Only one endpoint is off-screen, so the span is still recorded and the
	// clipping is left to `plot`.
	bmp.fline(-5, 0, 3, 0, u32(0xFF))
	assert bmp.filler[0] == [-5, 3]
}

fn test_exec_filler_fills_from_start_plus_one_to_end() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.init_filler()
	bmp.clear_filler()
	bmp.fline(1, 0, 5, 0, u32(0xFF))
	bmp.fline(2, 1, 6, 1, u32(0xFF))
	bmp.exec_filler()
	// The span [1,5] fills x = 2,3,4 and the span [2,6] fills 3,4,5.
	assert px(bmp, 0, 0) == 0
	assert px(bmp, 1, 0) == 0
	assert px(bmp, 2, 0) == 0xFF
	assert px(bmp, 4, 0) == 0xFF
	assert px(bmp, 5, 0) == 0
	assert px(bmp, 3, 1) == 0xFF
	assert px(bmp, 5, 1) == 0xFF
	assert px(bmp, 6, 1) == 0
	assert inked_pixels(bmp) == 6
}

fn test_exec_filler_sorts_the_span_before_filling() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.init_filler()
	bmp.clear_filler()
	bmp.filler[0] << [5, 1]
	bmp.exec_filler()
	// `exec_filler` sorts the row first, so a recorded pair in either order
	// produces the same fill.
	assert px(bmp, 2, 0) == 0xFF
	assert px(bmp, 3, 0) == 0xFF
	assert px(bmp, 4, 0) == 0xFF
	assert px(bmp, 1, 0) == 0
	assert px(bmp, 5, 0) == 0
}

fn test_exec_filler_skips_a_row_with_an_odd_number_of_edges() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.init_filler()
	bmp.clear_filler()
	bmp.filler[0] << [0, 3, 99]
	bmp.exec_filler()
	assert inked_pixels(bmp) == 0
}

fn test_exec_filler_skips_a_span_whose_start_is_past_its_end() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.init_filler()
	bmp.clear_filler()
	bmp.filler[0] << [5, 5]
	bmp.exec_filler()
	// startx is one past the recorded value and endx is the recorded value,
	// so the pair is skipped rather than filled backwards.
	assert inked_pixels(bmp) == 0
}

// ---------------------------------------------------------------------
// line, box and quadratic under each style
// ---------------------------------------------------------------------

fn test_line_outline_writes_the_colour_byte_verbatim() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.style = .outline
	bmp.line(1, 0, 4, 0, u32(0x7F))
	assert px(bmp, 1, 0) == 0x7F
	assert px(bmp, 4, 0) == 0x7F
	assert px(bmp, 0, 0) == 0
	assert px(bmp, 5, 0) == 0
	bmp.line(1, 1, 1, 3, u32(0x55))
	assert px(bmp, 1, 1) == 0x55
	assert px(bmp, 1, 2) == 0x55
	assert px(bmp, 1, 3) == 0x55
	assert px(bmp, 2, 2) == 0
}

fn test_line_outline_is_symmetric_in_its_endpoints() {
	mut fwd := new_bmp(&bitmap_font, 8, 4)
	fwd.style = .outline
	fwd.line(0, 0, 3, 3, u32(0x55))
	mut rev := new_bmp(&bitmap_font, 8, 4)
	rev.style = .outline
	rev.line(3, 3, 0, 0, u32(0x55))
	for y in 0 .. 4 {
		for x in 0 .. 8 {
			assert px(fwd, x, y) == px(rev, x, y)
		}
	}
	assert px(fwd, 0, 0) == 0x55
	assert px(fwd, 3, 3) == 0x55
}

fn test_line_filled_antialiases_the_same_segment() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	// `.filled` is the default style: the aliased edge is drawn, then the
	// span is recorded for the filler.
	bmp.line(1, 0, 4, 0, u32(0x7F))
	// The alias factor for a horizontal line is 0.75, so 0x7F * 0.75.
	assert px(bmp, 1, 0) == 0x5F
	assert px(bmp, 4, 0) == 0x5F
	// The span is recorded but not filled: `exec_filler` is a separate call.
	assert inked_pixels(bmp) == 4
}

fn test_line_raw_only_records_the_filler_span() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.style = .raw
	bmp.init_filler()
	bmp.clear_filler()
	bmp.line(0, 0, 3, 0, u32(0x44))
	// Nothing is plotted directly; the span only reaches the buffer if
	// `exec_filler` runs.
	assert inked_pixels(bmp) == 0
	bmp.exec_filler()
	assert inked_pixels(bmp) > 0
}

fn test_box_draws_four_edges() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.style = .outline
	bmp.box(1, 1, 4, 2, u32(0x33))
	for x in 1 .. 5 {
		assert px(bmp, x, 1) == 0x33
		assert px(bmp, x, 2) == 0x33
	}
	assert px(bmp, 1, 1) == 0x33
	assert px(bmp, 4, 1) == 0x33
	assert px(bmp, 0, 1) == 0
	assert px(bmp, 5, 1) == 0
}

fn test_quadratic_with_level_endpoints_uses_control_point() {
	mut bmp := new_bmp(&bitmap_font, 9, 5)
	bmp.style = .outline
	bmp.quadratic(0, 0, 8, 0, 4, 6, u32(0x66))
	assert px(bmp, 0, 0) == 0x66
	assert px(bmp, 4, 3) == 0x66
	assert px(bmp, 4, 0) == 0
	assert px(bmp, 8, 0) == 0x66
}

fn test_off_curve_contour_seams_match_explicit_curves() {
	a := Point{0, 0, true}
	b := Point{8, 0, true}
	c := Point{4, 6, false}
	mut expected := new_bmp(&bitmap_font, 9, 5)
	expected.style = .outline
	expected.line(0, 0, 8, 0, expected.color)
	expected.quadratic(8, 0, 0, 0, 4, 6, expected.color)
	for points in [[a, b, c], [c, a, b]] {
		mut bmp := new_bmp(&bitmap_font, 9, 5)
		bmp.style = .outline
		bmp.draw_contour(points)
		assert bmp.get_raw_bytes() == expected.get_raw_bytes()
	}
	mut implied := new_bmp(&bitmap_font, 9, 9)
	implied.style = .outline
	implied.draw_contour([Point{0, 0, false}, Point{4, 8, true}, Point{8, 0, false}])
	assert px(implied, 4, 0) != 0
	assert px(implied, 0, 0) == 0
}

fn test_filler_pairs_intersections_before_clipping() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.clear_filler()
	bmp.fline(-3, 0, -3, 4, bmp.color)
	bmp.fline(12, 0, 12, 4, bmp.color)
	bmp.exec_filler()
	assert inked_pixels(bmp) == 32
}

fn test_quadratic_with_equal_endpoints_draws_one_pixel() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.style = .outline
	bmp.quadratic(5, 1, 5, 1, 5, 1, u32(0x77))
	assert inked_pixels(bmp) == 1
	assert px(bmp, 5, 1) == 0x77
	bmp.clear()
	bmp.quadratic(5, 1, 5, 1, 4, 1, u32(0x66))
	assert inked_pixels(bmp) == 1
	assert px(bmp, 5, 1) == 0x66
}

// ---------------------------------------------------------------------
// common.v: colour helpers
// ---------------------------------------------------------------------

fn test_color_multiply_alpha_scales_the_alpha_byte() {
	// Only the low byte is read, and the result is a plain integer product.
	assert color_multiply_alpha(u32(0xFF0000FF), f32(0.5)) == 0x7F
	assert color_multiply_alpha(u32(0x00000080), f32(0.5)) == 0x40
	assert color_multiply_alpha(u32(0x00000000), f32(2.0)) == 0
}

fn test_color_multiply_scales_every_channel_and_clamps() {
	// 0xFF * 0.5 is 0x7F on each channel.
	assert color_multiply(u32(0xFF0000FF), f32(0.5)) == 0x7F00007F
	assert color_multiply(u32(0x00000000), f32(0.5)) == 0
	// A level above 1 saturates rather than overflowing.
	assert color_multiply(u32(0x80808080), f32(2.0)) == 0xFFFFFFFF
}

// ---------------------------------------------------------------------
// format_texture, get_raw_bytes and the file writers
// ---------------------------------------------------------------------

fn test_format_texture_expands_coverage_into_rgba() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.plot(1, 1, u32(0x80))
	bmp.plot(2, 1, u32(0x00))
	bmp.color = u32(0x11223344)
	bmp.bg_color = u32(0xAABBCCDD)
	bmp.format_texture()
	// A covered pixel takes the foreground colour and scales its alpha by
	// the coverage byte: 0x44 * 0x80 / 256 == 0x22.
	assert px(bmp, 1, 1) == 0x11
	assert unsafe { *(bmp.buf + (1 + 1 * 8) * 4 + 1) } == 0x22
	assert unsafe { *(bmp.buf + (1 + 1 * 8) * 4 + 2) } == 0x33
	assert unsafe { *(bmp.buf + (1 + 1 * 8) * 4 + 3) } == 0x22
	// An uncovered pixel takes the background colour unchanged.
	assert px(bmp, 2, 1) == 0xAA
	assert unsafe { *(bmp.buf + (2 + 1 * 8) * 4 + 3) } == 0xDD
}

fn test_get_raw_bytes_takes_one_byte_per_pixel() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.plot(3, 2, u32(0x9A))
	raw := bmp.get_raw_bytes()
	assert raw.len == bmp.buf_size / 4
	assert raw.len == 8 * 4
	assert raw[3 + 2 * 8] == 0x9A
	assert raw[0] == 0
}

fn test_save_as_ppm_writes_a_p3_header_and_every_pixel() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.clear()
	bmp.color = u32(0x01020304)
	bmp.bg_color = u32(0x0A0B0C0D)
	path := os.join_path(os.vtmp_dir(), 'x_ttf_render_test_ppm.ppm_${os.getpid()}')
	bmp.save_as_ppm(path)
	text := os.read_file(path) or { panic('could not read the ppm back: ${err}') }
	lines := text.split('\n')
	assert lines[0] == 'P3'
	assert lines[1] == '8 4'
	assert lines[2] == '255'
	// One triple of decimals per pixel, all on the fourth line.
	values := lines[3].trim_space().split(' ')
	assert values.len == 8 * 4 * 3
	// A cleared bitmap is all background, so every triple is the background
	// colour: 0x0A, 0x0B, 0x0C.
	assert values[0..6] == ['10', '11', '12', '10', '11', '12']
	assert lines.len == 4
	// `save_as_ppm` formats a private copy and restores the coverage buffer,
	// so the bitmap is untouched by the write.
	for i in 0 .. bmp.buf_size {
		assert unsafe { *(bmp.buf + i) } == 0, 'the bitmap must survive the write'
	}
	os.rm(path) or {}
}

fn test_save_raw_data_writes_the_same_bytes_as_get_raw_bytes() {
	mut bmp := new_bmp(&bitmap_font, 8, 4)
	bmp.plot(0, 0, u32(0x5A))
	bmp.plot(7, 3, u32(0x11))
	path := os.join_path(os.vtmp_dir(), 'x_ttf_render_test_raw.bin_${os.getpid()}')
	bmp.save_raw_data(path)
	saved := os.read_bytes(path) or { panic('could not read the raw back: ${err}') }
	assert saved == bmp.get_raw_bytes()
	assert saved.len == 32
	os.rm(path) or {}
}

// ---------------------------------------------------------------------
// Layout: get_bbox, get_chars_bbox, draw_text, draw_glyph
// ---------------------------------------------------------------------

// Layout updates the previous glyph index in each kerning table.
fn font_for_layout_tests() TTF_File {
	mut tf := font_for_glyph_tests()
	tf.kern = bitmap_font.kern.clone()
	return tf
}

fn test_get_bbox_of_an_empty_string_is_only_the_line_height() {
	tf := font_for_layout_tests()
	mut bmp := new_bmp(&tf, 200, 40)
	w, h := bmp.get_bbox('')
	assert w == 0
	// int(|2086 - (-579)| * 20/2048)
	assert h == 26
}

fn test_get_bbox_advances_by_the_glyph_width() {
	tf := font_for_layout_tests()
	mut bmp := new_bmp(&tf, 200, 40)
	one_w, one_h := bmp.get_bbox('A')
	assert one_w == 16
	assert one_h == 26
	// Two glyphs advance by exactly twice one.
	two_w, two_h := bmp.get_bbox('AA')
	assert two_w == 32
	assert two_h == 26
}

fn test_get_bbox_charges_a_space_for_a_missing_glyph() {
	tf := font_for_layout_tests()
	mut bmp := new_bmp(&tf, 200, 40)
	space_w, _ := bmp.get_bbox(' ')
	// U+00E9 and U+263A are both absent from this font, and an unmapped code
	// point costs the same advance as a space.
	accent_w, _ := bmp.get_bbox('\u00E9')
	assert accent_w == space_w
	umbrella_w, _ := bmp.get_bbox('\u263A')
	assert umbrella_w == space_w
}

fn test_get_chars_bbox_returns_width_and_height_per_character() {
	tf := font_for_layout_tests()
	mut bmp := new_bmp(&tf, 200, 40)
	// Two entries per character: the running width and the line height.
	assert bmp.get_chars_bbox('AB') == [16, 26, 32, 26]
	assert bmp.get_chars_bbox('').len == 0
}

fn test_draw_text_returns_the_same_box_as_get_bbox() {
	tf := font_for_layout_tests()
	mut bmp := new_bmp(&tf, 200, 40)
	bmp.init_filler()
	tw, th := bmp.draw_text('A')
	bw, bh := bmp.get_bbox('A')
	assert tw == bw
	assert th == bh
	assert inked_pixels(bmp) > 0
}

fn test_draw_text_of_an_empty_string_draws_nothing() {
	tf := font_for_layout_tests()
	mut bmp := new_bmp(&tf, 200, 40)
	bmp.init_filler()
	w, h := bmp.draw_text('')
	assert w == 0
	assert h == 26
	assert inked_pixels(bmp) == 0
}

fn test_draw_glyph_returns_the_glyph_box() {
	tf := font_for_glyph_tests()
	mut bmp := new_bmp(&tf, 200, 60)
	bmp.init_filler()
	// Glyph 36 is `A`, whose box the table reader reports as (69, 1634).
	x_min, x_max := bmp.draw_glyph(36)
	assert x_min == 69
	assert x_max == 1634
	assert inked_pixels(bmp) > 0
}

fn test_draw_glyph_returns_zero_for_an_invalid_glyph() {
	tf := font_for_glyph_tests()
	mut bmp := new_bmp(&tf, 200, 60)
	bmp.init_filler()
	// Glyph 200 is past the end of the table, so `read_glyph` hands back the
	// zero Glyph and nothing is plotted.
	x_min, x_max := bmp.draw_glyph(200)
	assert x_min == 0
	assert x_max == 0
	assert inked_pixels(bmp) == 0
}

// ---------------------------------------------------------------------
// text_block.v
// ---------------------------------------------------------------------

fn test_get_justify_space_cw_spreads_the_shortfall() {
	mut bmp := new_bmp(&bitmap_font, 200, 40)
	// (20 - 10) / 1 space / 5 px == 2.0
	assert bmp.get_justify_space_cw('a b', 10, 20, 5) == 2.0
	// No spaces in the text, so there is nothing to spread.
	assert bmp.get_justify_space_cw('ab', 10, 20, 5) == 0.0
	// A shortfall of zero spreads to zero.
	assert bmp.get_justify_space_cw('a b', 20, 20, 5) == 0.0
}

fn test_draw_text_block_restores_the_space_width() {
	tf := font_for_layout_tests()
	mut bmp := new_bmp(&tf, 200, 60)
	bmp.init_filler()
	bmp.space_cw = 3.0
	bmp.draw_text_block('A B', Text_block{
		x: 0
		y: 0
		w: 100
		h: 30
	})
	// `draw_text_block` saves `space_cw` on entry and restores it before returning.
	assert bmp.space_cw == 3.0
}

fn test_draw_text_block_left_is_drawn_from_the_left_edge() {
	tf := font_for_layout_tests()
	mut bmp := new_bmp(&tf, 200, 60)
	bmp.align = .left
	bmp.init_filler()
	bmp.draw_text_block('A', Text_block{
		x: 0
		y: 0
		w: 100
		h: 30
	})
	lo, hi := ink_extent(bmp)
	// The glyph `A` does not reach the left edge of its own em box, so the
	// inked run starts 6 px in and is 16 px wide overall.
	assert lo == 6
	assert hi == 15
}

fn test_draw_text_block_center_and_right_offset_the_same_ink() {
	tf := font_for_layout_tests()
	mut left := new_bmp(&tf, 200, 60)
	left.align = .left
	left.init_filler()
	left.draw_text_block('A', Text_block{
		x: 0
		y: 0
		w: 100
		h: 30
	})
	left_lo, _ := ink_extent(left)

	mut centre := new_bmp(&tf, 200, 60)
	centre.align = .center
	centre.init_filler()
	centre.draw_text_block('A', Text_block{
		x: 0
		y: 0
		w: 100
		h: 30
	})
	centre_lo, centre_hi := ink_extent(centre)
	// The advance is 16 px and the block is 100, so the leftover 84 splits in
	// half: int(84 * 0.5) == 42.
	assert centre_lo == 48
	assert centre_hi == 57

	mut right := new_bmp(&tf, 200, 60)
	right.align = .right
	right.init_filler()
	right.draw_text_block('A', Text_block{
		x: 0
		y: 0
		w: 100
		h: 30
	})
	right_lo, right_hi := ink_extent(right)
	assert right_lo == 90
	assert right_hi == 99

	// All three offsets draw the same pixels, shifted.
	assert inked_pixels(left) == inked_pixels(centre)
	assert inked_pixels(left) == inked_pixels(right)
	assert centre_lo - left_lo == 42
	assert right_lo - centre_lo == 42
}

fn test_draw_text_block_justify_aligns_from_the_left() {
	tf := font_for_layout_tests()
	mut bmp := new_bmp(&tf, 200, 60)
	// `.justify` is a text alignment value with no offset of its own, so it
	// lays out exactly like `.left`.
	bmp.align = .justify
	bmp.justify = true
	bmp.init_filler()
	bmp.draw_text_block('A', Text_block{
		x: 0
		y: 0
		w: 100
		h: 30
	})
	lo, hi := ink_extent(bmp)
	assert lo == 6
	assert hi == 15
}

fn test_draw_text_block_justify_spreads_spaces_to_fill_the_block() {
	tf := font_for_layout_tests()
	mut plain := new_bmp(&tf, 200, 60)
	plain.init_filler()
	plain.draw_text_block('A A A', Text_block{
		x: 0
		y: 0
		w: 100
		h: 30
	})
	plain_w, _ := plain.get_bbox('A A A')
	_, plain_hi := ink_extent(plain)

	mut justified := new_bmp(&tf, 200, 60)
	justified.justify = true
	justified.init_filler()
	justified.draw_text_block('A A A', Text_block{
		x: 0
		y: 0
		w: 100
		h: 30
	})
	justified_w, _ := justified.get_bbox('A A A')
	_, justified_hi := ink_extent(justified)
	assert justified_w == plain_w
	// Justifying pushes the last glyph out to the right edge of the block,
	// and draws the same glyphs, only further apart.
	assert justified_hi > plain_hi
	assert justified_hi == 99
	assert inked_pixels(justified) == inked_pixels(plain)
}

fn test_draw_text_block_wraps_only_when_cut_lines_is_set() {
	tf := font_for_layout_tests()
	line := 'AA AA AA AA AA AA AA AA AA AA AA AA AA AA'
	mut cutting := new_bmp(&tf, 200, 60)
	cutting.init_filler()
	cutting.draw_text_block(line, Text_block{
		x:         0
		y:         0
		w:         300
		h:         200
		cut_lines: true
	})
	// Two lines of roughly the font's 26 px line height.
	assert ink_rows(cutting) == 40

	mut overflowing := new_bmp(&tf, 200, 60)
	overflowing.init_filler()
	overflowing.draw_text_block(line, Text_block{
		x:         0
		y:         0
		w:         300
		h:         200
		cut_lines: false
	})
	assert ink_rows(overflowing) == 20
	assert inked_pixels(overflowing) * 2 == inked_pixels(cutting)
}

fn test_draw_text_block_splits_on_newlines() {
	tf := font_for_layout_tests()
	mut bmp := new_bmp(&tf, 200, 60)
	bmp.init_filler()
	// Both lines fit the block, so they are drawn one under the other rather
	// than wrapped.
	bmp.draw_text_block('A\nB', Text_block{
		x: 0
		y: 0
		w: 100
		h: 30
	})
	assert ink_rows(bmp) == 40
}

fn test_draw_text_block_of_an_empty_string_draws_nothing() {
	tf := font_for_layout_tests()
	mut bmp := new_bmp(&tf, 200, 60)
	bmp.init_filler()
	bmp.draw_text_block('', Text_block{
		x: 0
		y: 0
		w: 100
		h: 30
	})
	assert inked_pixels(bmp) == 0
}

fn test_draw_text_block_keeps_a_line_when_its_first_word_overflows() {
	tf := font_for_layout_tests()
	mut bmp := new_bmp(&tf, 200, 60)
	bmp.init_filler()
	// Each 32 px word occupies a line even in a 30 px block.
	bmp.draw_text_block('AA AA AA', Text_block{
		x:         0
		y:         0
		w:         30
		h:         30
		cut_lines: true
	})
	mut expected := new_bmp(&tf, 200, 60)
	expected.init_filler()
	expected.draw_text_block('AA\nAA\nAA', Text_block{ w: 100, h: 30 })
	assert inked_pixels(bmp) > 0
	assert bmp.get_raw_bytes() == expected.get_raw_bytes()
}

// Coverage for the parts of `x/ttf` that `ttf_test.v` never touches.
//
// `ttf_test.v` loads the embedded font and compares a full rendered bitmap
// against a golden array, which exercises `draw_text` end to end but asserts
// nothing about the parsed font itself. These tests cover the table readers:
// the offset table, `head`, `name`, `cmap`, `hhea`, `kern`, `OS/2`, the glyph
// cache, the horizontal metrics lookups and the width table.
//
// Everything here is deterministic: the font is the same embedded fixture the
// module already ships (`ttf_test_data.bin`), there is no clock, no file
// access and no rendering. The numbers were read off the running library, not
// derived from the TrueType specification, because several of them are
// properties of *this* font rather than of the format.

// ---------------------------------------------------------------------
// init: the tables the offset table is expected to carry
// ---------------------------------------------------------------------

fn test_init_reads_every_table_the_font_declares() {
	tf := bitmap_font
	// Measured: this fixture declares 12 tables and the offsets, not the
	// reader, decide which ones exist.
	for tag in ['OS/2', 'cmap', 'gasp', 'glyf', 'head', 'hhea', 'hmtx', 'kern', 'loca', 'maxp',
		'name', 'post'] {
		assert tag in tf.tables, 'tag `${tag}` should be in the offset table'
	}
}

fn test_init_sets_length_from_maxp() {
	// glyph_count temporarily moves the file cursor.
	mut tf := TTF_File{
		...bitmap_font
	}
	// `init` assigns `tf.length = tf.glyph_count()`; assert both, and that
	// they agree, rather than trusting the assignment.
	assert tf.glyph_count() == 112
	assert tf.length == tf.glyph_count()
}

fn test_init_fills_the_head_table() {
	tf := bitmap_font
	assert tf.magic_number == 0x5f0f3cf5
	assert tf.units_per_em == 2048
	assert tf.version == 1.0
	assert tf.font_revision == 1.0
	assert tf.x_min == -331.0
	assert tf.y_min == -579.0
	assert tf.x_max == 2403.0
	assert tf.y_max == 2086.0
	assert tf.mac_style == 0
	assert tf.lowest_rec_ppem == 6
	// `index_to_loc_format` picks between the short and the long `loca`
	// entry width, so it is worth pinning: this font uses the 16-bit form.
	assert tf.index_to_loc_format == 0
}

fn test_init_reads_the_name_table() {
	tf := bitmap_font
	assert tf.font_family == 'Qarmic sans'
	assert tf.font_sub_family == 'Normal'
	assert tf.full_name == 'Qarmic sans'
	assert tf.postscript_name == 'QikkiReg'
}

fn test_init_converts_mac_dates_to_unix() {
	tf := bitmap_font
	assert tf.created == 1206541801
	assert tf.modified == 1241022015
}

fn test_init_reads_the_hhea_table() {
	tf := bitmap_font
	assert tf.ascent == 2353
	assert tf.descent == -579
	assert tf.line_gap == 0
	assert tf.advance_width_max == 2402
	assert tf.num_of_long_hor_metrics == 112
	assert tf.x_max_extent == 2403
	assert tf.min_left_side_bearing == -331
	assert tf.min_right_side_bearing == -199
	assert tf.caret_slope_rise == 1
	assert tf.caret_slope_run == 0
	assert tf.caret_offset == 0
	assert tf.metric_data_format == 0
}

fn test_init_reads_the_panose_bytes() {
	tf := bitmap_font
	// `panose_array` is 12 bytes: a 16-bit family class followed by the
	// 10-byte PANOSE classification.
	assert tf.panose_array.len == 12
	assert tf.panose_array == [u8(0), 0, 2, 0, 5, 0, 0, 0, 0, 0, 0, 0]
}

fn test_init_finds_one_cmap() {
	tf := bitmap_font
	// The reader only keeps subtables whose platform is 3 with a specific id
	// of 0 or 1, so this font's other, if any, are dropped.
	assert tf.cmaps.len == 1
}

// ---------------------------------------------------------------------
// map_code: the cmap lookup
// ---------------------------------------------------------------------

// Character lookups update each cmap's cache. Glyph reads also populate glyph_cache.
fn font_for_glyph_tests() TTF_File {
	mut cmaps := bitmap_font.cmaps.clone()
	for mut cmap in cmaps {
		cmap.cache = cmap.cache.clone()
	}
	return TTF_File{
		...bitmap_font
		cmaps:       cmaps
		glyph_cache: map[int]Glyph{}
	}
}

fn test_map_code_maps_ascii() {
	mut tf := font_for_glyph_tests()
	assert tf.map_code(0) == 0
	assert tf.map_code(65) == 36
	assert tf.map_code(97) == 68
	assert tf.map_code(32) == 3
}

fn test_map_code_returns_zero_for_an_unmapped_code_point() {
	mut tf := font_for_glyph_tests()
	// U+20AC EURO SIGN is not in this font's cmap.
	assert tf.map_code(0x20AC) == 0
	// 0x7F is below 0x100 and simply absent from the byte range.
	assert tf.map_code(0x7F) == 0
}

fn test_map_code_is_stable_across_calls() {
	mut tf := font_for_glyph_tests()
	// `map_4` caches into `TrueTypeCmap.cache`; the second call must not
	// re-read the glyph index array and must return the same index.
	assert tf.map_code(65) == 36
	assert tf.map_code(65) == 36
	assert tf.map_code(98) == 69
	assert tf.map_code(65) == 36
}

// ---------------------------------------------------------------------
// Glyph reading
// ---------------------------------------------------------------------

fn test_read_glyph_reads_the_outline() {
	mut tf := font_for_glyph_tests()
	index := tf.map_code(65)
	g := tf.read_glyph(index)
	assert g.valid_glyph == true
	// A simple glyph keeps the number of contours it was read with.
	assert g.number_of_contours == 2
	assert g.contour_ends == [u16(21), 28]
	assert g.points.len == 29
	// The first point of `A` is an on-curve start point.
	assert g.points[0].on_curve == true
	assert g.points[1].on_curve == false
	assert g.x_min == 69
	assert g.x_max == 1634
	assert g.y_min == -4
	assert g.y_max == 1866
}

fn test_read_glyph_caches_the_result() {
	mut tf := font_for_glyph_tests()
	index := tf.map_code(65)
	first := tf.read_glyph(index)
	second := tf.read_glyph(index)
	// The second read comes from `glyph_cache`, so it must be identical
	// rather than merely similar.
	assert first.number_of_contours == second.number_of_contours
	assert first.contour_ends == second.contour_ends
	assert first.points.len == second.points.len
}

fn test_read_glyph_marks_an_empty_glyph_invalid() {
	mut tf := TTF_File{
		...bitmap_font
		glyph_cache: map[int]Glyph{}
	}
	// Glyph 3 is the space: `loca` gives equal offsets for it, so the reader
	// returns the zero Glyph.
	g := tf.read_glyph(3)
	assert g.valid_glyph == false
	assert g.points.len == 0
	assert g.contour_ends.len == 0
}

fn test_read_glyph_dim_matches_read_glyph_box() {
	mut tf := font_for_glyph_tests()
	index := tf.map_code(65)
	x_min, x_max, y_min, y_max := tf.read_glyph_dim(index)
	g := tf.read_glyph(index)
	assert x_min == g.x_min
	assert x_max == g.x_max
	assert y_min == g.y_min
	assert y_max == g.y_max
}

fn test_read_glyph_dim_is_zero_for_an_empty_glyph() {
	mut tf := bitmap_font
	// Glyph 3 has no outline, so its offset is 0 and the reader returns
	// zeros rather than reading the `glyf` table header.
	x_min, x_max, y_min, y_max := tf.read_glyph_dim(3)
	assert x_min == 0
	assert x_max == 0
	assert y_min == 0
	assert y_max == 0
}

fn test_read_glyph_dim_is_zero_outside_the_glyph_table() {
	mut tf := bitmap_font
	// Glyph 112 is one past the last glyph, so the offset lands beyond the
	// end of `glyf` and the guard returns zeros.
	x_min, x_max, y_min, y_max := tf.read_glyph_dim(112)
	assert x_min == 0
	assert x_max == 0
	assert y_min == 0
	assert y_max == 0
}

// ---------------------------------------------------------------------
// Horizontal metrics
// ---------------------------------------------------------------------

fn test_get_horizontal_metrics_reads_a_long_entry() {
	mut tf := bitmap_font
	// `num_of_long_hor_metrics` is 112, so every glyph below it has a full
	// advance width and left side bearing.
	aw, lsb := tf.get_horizontal_metrics(0)
	assert aw == 1024
	assert lsb == 100
	aw_space, lsb_space := tf.get_horizontal_metrics(u16(` `))
	assert aw_space == 1196
	assert lsb_space == 192
	aw_a, lsb_a := tf.get_horizontal_metrics(u16(`A`))
	assert aw_a == 1067
	assert lsb_a == 0
}

fn test_get_horizontal_metrics_falls_back_to_the_last_long_entry() {
	mut tf := bitmap_font
	// Glyph 200 is past the 112 long entries: the advance width comes from
	// the final long entry and the left side bearing from the short array.
	aw, lsb := tf.get_horizontal_metrics(200)
	assert aw == 1708
	assert lsb == 0
}

fn test_get_horizontal_metrics_does_not_move_the_file_position() {
	mut tf := font_for_glyph_tests()
	// The reader saves and restores `tf.pos`; a glyph read afterwards must
	// still succeed, which it would not if the position leaked.
	before := tf.pos
	tf.get_horizontal_metrics(u16(`A`))
	assert tf.pos == before
	g := tf.read_glyph(tf.map_code(65))
	assert g.valid_glyph == true
}

// ---------------------------------------------------------------------
// get_ttf_widths
// ---------------------------------------------------------------------

fn test_get_ttf_widths_covers_the_mapped_range() {
	mut tf := font_for_glyph_tests()
	widths, min_code, max_code := tf.get_ttf_widths()
	// The scan is over the first 300 code points, so the range is what this
	// font actually maps in that window.
	assert min_code == 32
	assert max_code == 190
	assert widths.len == max_code - min_code + 1
	last := tf.map_code(max_code)
	advance, _ := tf.get_horizontal_metrics(last)
	assert widths.last() == advance && advance > 0
}

fn test_get_ttf_widths_uses_the_space_advance_for_the_space() {
	mut tf := font_for_glyph_tests()
	widths, min_code, _ := tf.get_ttf_widths()
	assert widths[32 - min_code] == 893
}

fn test_get_ttf_widths_is_filled_for_every_letter() {
	mut tf := font_for_glyph_tests()
	widths, min_code, _ := tf.get_ttf_widths()
	assert widths[65 - min_code] == 1701
	assert widths[97 - min_code] == 1282
}

// ---------------------------------------------------------------------
// Kerning
// ---------------------------------------------------------------------

fn test_kern_table_is_loaded() {
	tf := bitmap_font
	// `init` runs `read_kern_table`, which appends one entry per format-0
	// subtable. The count is a property of the font, not of the reader.
	assert tf.kern.len == 1
}

fn test_next_kern_returns_zero_without_a_pair() {
	mut tf := bitmap_font
	tf.kern = bitmap_font.kern.clone()
	// This font's kern table has no pair for the glyphs of `A` and `V`, so
	// every lookup returns (0, 0) and the sum does too.
	x1, y1 := tf.next_kern(1)
	assert x1 == 0
	assert y1 == 0
	x2, y2 := tf.next_kern(36)
	assert x2 == 0
	assert y2 == 0
	x3, y3 := tf.next_kern(0)
	assert x3 == 0
	assert y3 == 0
}

fn test_reset_kern_keeps_next_kern_usable() {
	mut tf := bitmap_font
	tf.kern = bitmap_font.kern.clone()
	tf.next_kern(36)
	tf.reset_kern()
	x, y := tf.next_kern(36)
	assert x == 0
	assert y == 0
}

// ---------------------------------------------------------------------
// get_info_string
// ---------------------------------------------------------------------

fn test_get_info_string_reports_the_parsed_fields() {
	tf := bitmap_font
	info := tf.get_info_string()
	assert info.contains('font_family     : Qarmic sans')
	assert info.contains('font_sub_family : Normal')
	assert info.contains('full_name       : Qarmic sans')
	assert info.contains('postscript_name : QikkiReg')
	assert info.contains('magic_number    : 5f0f3cf5')
	assert info.contains('mac_style       : 0')
	// The box line prints the head table values as floats.
	assert info.contains('box             : [x_min:-331.0, y_min:-579.0, x_Max:2403.0, y_Max:2086.0]')
	// The header and trailer are fixed text.
	assert info.starts_with('----- Font Info -----')
	assert info.contains('-----------------------')
}

fn test_map_code_rejects_values_outside_supported_character_maps() {
	mut font := TTF_File{
		cmaps: [TrueTypeCmap{ format: 4, cache: []int{len: 65536, init: -1} }]
	}
	assert font.map_code(-1) == 0
	assert font.map_code(65536) == 0
	assert font.map_code(0x10ffff) == 0
}

fn test_filler_methods_initialize_missing_rows() {
	mut bitmap := BitMap{ width: 2, height: 2 }
	bitmap.exec_filler()
	assert bitmap.filler.len == 2
	bitmap.clear_filler()
	for row in bitmap.filler {
		assert row.len == 0
	}
	bitmap.height = 4
	bitmap.clear_filler()
	assert bitmap.filler.len == 4
	bitmap.exec_filler()
}

fn test_short_loca_offsets_above_64k() {
	// Short loca entries count two-byte units from the start of glyf.
	mut font := TTF_File{
		buf:    [u8(0x80), 0x00, 0x80, 0x01, 0x80, 0x01]
		tables: {
			'loca': Offset_Table{ length: 6 }
			'glyf': Offset_Table{ offset: 100 }
		}
	}
	assert font.get_glyph_offset(0) == 100 + 65536
	assert font.get_glyph_offset(1) == 0
}

fn test_compound_components_have_independent_transforms_and_point_anchors() {
	mut font := TTF_File{
		buf: [
			// Rotate (x, y) to (-y, x) and add signed byte offsets (-2, -3).
			u8(0),
			0xa2,
			0,
			1,
			254,
			253,
			0,
			0,
			0x40,
			0,
			0xc0,
			0,
			0,
			0,
			// Reset to the identity matrix with an explicit translation.
			0,
			0x22,
			0,
			1,
			1,
			2,
			// Align the scaled second point to the first point in the parent.
			0,
			8,
			0,
			1,
			0,
			1,
			0x20,
			0,
		]
	}
	font.glyph_cache[1] = Glyph{
		valid_glyph:  true
		points:       [Point{ x: 4, y: 6 }, Point{ x: 8, y: 10 }]
		contour_ends: [u16(1)]
	}
	mut glyph := Glyph{}
	font.read_compound_glyph(mut glyph)
	assert glyph.valid_glyph
	assert glyph.contour_ends == [u16(1), 3, 5]
	assert glyph.points.map(it.x) == [-8, -12, 5, 9, -10, -8]
	assert glyph.points.map(it.y) == [1, 5, 8, 12, -1, 1]
}

fn test_shared_cmap_retains_last_record_priority() {
	mut font := TTF_File{
		tables: {
			'cmap': Offset_Table{}
		}
		buf:    [u8(0), 0, 0, 3, 0, 0, 0, 3, 0, 0, 0, 28, 0, 3, 0, 0, 0, 0, 1, 34, 0, 3, 0, 1,
			0, 0, 0, 28]
	}
	for index in [u8(7), 8] {
		font.buf << [u8(0), 0, 1, 6, 0, 0]
		font.buf << []u8{len: 256}
		font.buf[font.buf.len - 256 + 65] = index
	}
	font.read_cmap_table()
	assert font.cmaps.len == 2
	assert font.map_code(65) == 7
}

fn test_unicode_cmap_fallback_and_glyph_array_delta() {
	mut font := TTF_File{
		tables: {
			'cmap': Offset_Table{}
		}
		buf:    [u8(0), 0, 0, 1, 0, 0, 0, 3, 0, 0, 0, 12, 0, 0, 1, 6, 0, 0]
	}
	font.buf << []u8{len: 256}
	font.buf[18 + 65] = 7
	font.read_cmap_table()
	assert font.map_code(65) == 7
	font.buf = [u8(0), 0, 0, 0, 0, 4, 0, 0]
	font.cmaps << TrueTypeCmap{
		format:   4
		segments: [Segment{ id_range_offset: 2, start_code: 65, end_code: 67, id_delta: 65535 }]
	}
	assert font.map_code(65) == 7
	assert font.map_code(66) == 3
	assert font.map_code(67) == 0
}

fn test_supplementary_character_does_not_alias_ascii() {
	tf := font_for_layout_tests()
	mut bmp := new_bmp(&tf, 200, 40)
	missing, _ := bmp.get_bbox(' ')
	width, _ := bmp.get_bbox(rune(0x10041).str())
	assert width == missing
}

fn test_format_one_unicode_name_with_surrogate_pair() {
	mut font := TTF_File{
		tables: {
			'name': Offset_Table{}
		}
		buf:    [u8(0), 1, 0, 1, 0, 20, 0, 3, 0, 1, 0, 0, 0, 1, 0, 6, 0, 0, 0, 0, 0x03, 0xa9, 0xd8,
			0x3d, 0xde, 0]
	}
	font.read_name_table()
	assert font.font_family == 'Ω😀'
	font.pos = 20
	assert font.get_unicode_string(6) == font.font_family
	assert font.pos == 26
}

fn test_kern_skips_unknown_subtable_from_its_start() {
	mut font := TTF_File{
		tables: {
			'kern': Offset_Table{}
		}
		buf:    [u8(0), 0, 0, 2, 0, 0, 0, 8, 2, 1, 0, 0, 0, 0, 0, 14, 0, 1, 0, 0, 0, 0, 0, 0, 0,
			0]
	}
	font.read_kern_table()
	assert font.kern.len == 1
	font.kern.clear()
	font.buf = [u8(0), 1, 0, 0, 0, 0, 0, 1]
	font.read_kern_table()
	assert font.kern.len == 0
}

fn test_offset_table_tolerates_incorrect_checksum() {
	mut font := TTF_File{ buf: []u8{len: 32} }
	font.buf[5] = 1
	copy(mut font.buf[12..16], 'test'.bytes())
	font.buf[23] = 28
	font.buf[27] = 4
	font.buf[31] = 1
	font.read_offset_tables()
	assert font.tables['test'].offset == 28
}

fn test_widths_without_mapped_characters() {
	mut tf := TTF_File{}
	widths, first, last := tf.get_ttf_widths()
	assert widths.len == 0 && first == 0 && last == 0
}

fn test_layout_and_render_use_mapped_metrics() {
	tf := font_for_layout_tests()
	mut bmp := new_bmp(&tf, 200, 40)
	bmp.init_filler()
	bmp.use_font_metrics = true
	bmp.scale = 0.01
	// Glyph indices 36 and 3 have advances 1701 and 893.
	width, _ := bmp.get_bbox('A A')
	drawn, _ := bmp.draw_text('A A')
	assert width == 42
	assert drawn == width
	assert bmp.get_chars_bbox('A A').last() > 0
	assert bmp.get_chars_bbox('A A')[2] == width
}

fn test_wrapping_preserves_oversized_word_and_remaining_words() {
	tf := font_for_layout_tests()
	mut expected := new_bmp(&tf, 100, 80)
	expected.init_filler()
	expected.draw_text_block('AAA\nB', Text_block{ w: 100, h: 80 })
	for input in ['AAA B', ' AAA B', 'AAA  B'] {
		mut bmp := new_bmp(&tf, 100, 80)
		bmp.init_filler()
		bmp.draw_text_block(input, Text_block{ w: 20, h: 80 })
		assert bmp.get_raw_bytes() == expected.get_raw_bytes(), input
	}
}

fn synthetic_put_u16(mut buf []u8, v u16) {
	buf << u8(v >> 8)
	buf << u8(v & 0xff)
}

fn synthetic_simple_glyph(x u8, y u8) []u8 {
	mut g := []u8{}
	synthetic_put_u16(mut g, u16(1))
	for _ in 0 .. 4 {
		synthetic_put_u16(mut g, 0)
	}
	synthetic_put_u16(mut g, 0)
	synthetic_put_u16(mut g, 0)
	g << u8(tfk_on_curve | tfk_x_is_byte | tfk_x_delta | tfk_y_is_byte | tfk_y_delta)
	g << x
	g << y
	g << 0
	return g
}

fn synthetic_compound_glyph(components [][]u16) []u8 {
	mut g := []u8{}
	synthetic_put_u16(mut g, u16(i16(-1)))
	for _ in 0 .. 4 {
		synthetic_put_u16(mut g, 0)
	}
	for i, comp in components {
		mut flags := u16(tfkc_args_are_xy_values)
		if i + 1 < components.len {
			flags |= u16(tfkc_more_components)
		}
		synthetic_put_u16(mut g, flags)
		synthetic_put_u16(mut g, comp[0])
		g << u8(comp[1])
		g << u8(comp[2])
	}
	return g
}

fn synthetic_glyph_font(glyphs [][]u8) TTF_File {
	mut loca := []u8{}
	mut glyf := []u8{}
	for g in glyphs {
		synthetic_put_u16(mut loca, u16(glyf.len >> 1))
		glyf << g
	}
	synthetic_put_u16(mut loca, u16(glyf.len >> 1))
	mut buf := []u8{}
	buf << loca
	buf << glyf
	return TTF_File{
		buf:          buf
		units_per_em: 2048
		tables:       {
			'loca': Offset_Table{
				offset: 0
				length: u32(loca.len)
			}
			'glyf': Offset_Table{
				offset: u32(loca.len)
				length: u32(glyf.len)
			}
		}
	}
}

fn test_compound_glyph_self_cycle_returns_invalid_without_caching() {
	mut font := synthetic_glyph_font([
		synthetic_compound_glyph([[u16(0), 0, 0]]),
	])
	g := font.read_glyph(0)
	assert !g.valid_glyph
	assert g.points.len == 0
	assert g.contour_ends.len == 0
	assert 0 !in font.glyph_cache
	mut bmp := new_bmp(&font, 8, 8)
	bmp.init_filler()
	x_min, x_max := bmp.draw_glyph(0)
	assert x_min == 0
	assert x_max == 0
}

fn test_compound_glyph_mutual_cycle_returns_invalid_without_caching() {
	mut font := synthetic_glyph_font([
		// Glyph 0 mixes a valid simple component (2) with cyclic component (1 -> 0).
		synthetic_compound_glyph([[u16(2), 1, 2], [u16(1), 0, 0]]),
		synthetic_compound_glyph([[u16(0), 0, 0]]),
		synthetic_simple_glyph(3, 4),
	])
	g0 := font.read_glyph(0)
	assert !g0.valid_glyph
	assert 0 !in font.glyph_cache
	assert 1 !in font.glyph_cache
	assert 2 in font.glyph_cache
	g1 := font.read_glyph(1)
	assert !g1.valid_glyph
	assert 0 !in font.glyph_cache
	assert 1 !in font.glyph_cache
}

fn test_compound_glyph_valid_nesting_and_dag_reuse() {
	mut font := synthetic_glyph_font([
		synthetic_simple_glyph(2, 3),
		synthetic_compound_glyph([[u16(0), 10, 20]]),
		synthetic_compound_glyph([[u16(1), 1, 2]]),
		synthetic_compound_glyph([[u16(2), 3, 4]]),
		// Diamond DAG: 4 -> 5, 6; both 5 and 6 -> 1 -> 0.
		synthetic_compound_glyph([[u16(5), 1, 0], [u16(6), 2, 0]]),
		synthetic_compound_glyph([[u16(1), 3, 0]]),
		synthetic_compound_glyph([[u16(1), 4, 0]]),
		// Repeated sibling reference to the same glyph.
		synthetic_compound_glyph([[u16(1), 5, 0], [u16(1), 7, 0]]),
	])
	nested := font.read_glyph(3)
	assert nested.valid_glyph
	assert nested.contour_ends == [u16(0)]
	assert nested.points.map(it.x) == [16]
	assert nested.points.map(it.y) == [29]
	assert 3 in font.glyph_cache

	diamond := font.read_glyph(4)
	assert diamond.valid_glyph
	assert diamond.contour_ends == [u16(0), 1]
	assert diamond.points.map(it.x) == [16, 18]
	assert diamond.points.map(it.y) == [23, 23]

	repeated := font.read_glyph(7)
	assert repeated.valid_glyph
	assert repeated.contour_ends == [u16(0), 1]
	assert repeated.points.map(it.x) == [17, 19]
	assert repeated.points.map(it.y) == [23, 23]
}

fn test_compound_glyph_depth_limit_aborts_without_poisoning_cache() {
	mut glyphs := [][]u8{}
	// Glyphs 0..64 are compound chains leading to simple glyph 65.
	for i in 0 .. max_compound_glyph_depth + 1 {
		glyphs << synthetic_compound_glyph([[u16(i + 1), 1, 0]])
	}
	glyphs << synthetic_simple_glyph(5, 7)
	mut font := synthetic_glyph_font(glyphs)
	// Depth 65 exceeds max_compound_glyph_depth (64).
	too_deep := font.read_glyph(0)
	assert !too_deep.valid_glyph
	assert 0 !in font.glyph_cache
	assert max_compound_glyph_depth !in font.glyph_cache
	// Reading from glyph 1 yields depth 64, which is valid when not nested deeper.
	at_limit := font.read_glyph(1)
	assert at_limit.valid_glyph
	assert at_limit.points.map(it.x) == [5 + max_compound_glyph_depth]
	assert at_limit.points.map(it.y) == [7]
}
