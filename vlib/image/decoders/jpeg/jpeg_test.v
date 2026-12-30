/**********************************************************************
*
* Tests for the JPEG image decoder
*
* Copyright (c) 2026 Dario Deledda. All rights reserved.
* Use of this source code is governed by an MIT license
* that can be found in the LICENSE file.
*
**********************************************************************/

module jpeg

import os

fn golden_path(name string, ext string) string {
	root := @DIR
	return '${root}/testdata/${name}.${ext}'
}

fn check_golden(name string) ! {
	check_golden_as(name, name)!
}

// check_golden_as decodes name.jpg and compares it against expected's golden
// files. It lets cases that must decode identically share one golden copy.
fn check_golden_as(name string, expected string) ! {
	jpg := os.read_bytes(golden_path(name, 'jpg')) or {
		return error('missing fixture ${name}.jpg')
	}
	defer {
		// The fixture read owns the compressed input.
		unsafe { jpg.free() }
	}
	want := os.read_bytes(golden_path(expected, 'rgba')) or {
		return error('missing golden ${expected}.rgba')
	}
	defer {
		// The reference pixels belong to this comparison.
		unsafe { want.free() }
	}
	txt := os.read_file(golden_path(expected, 'txt')) or {
		return error('missing meta ${expected}.txt')
	}
	parts := txt.trim_space().split(' ')
	w := parts[0].int()
	h := parts[1].int()
	got := decode(jpg) or {
		return error('decode failed for ${name}: ${err}')
	}
	defer {
		// The decoder returns a pixel buffer owned by this comparison.
		unsafe { got.rgba.free() }
	}
	if got.width != w || got.height != h {
		return error('${name}: size mismatch got ${got.width}x${got.height} want ${w}x${h}')
	}
	if got.rgba.len != want.len {
		return error('${name}: len mismatch got ${got.rgba.len} want ${want.len}')
	}
	if got.rgba == want {
		return
	}
	for i in 0 .. want.len {
		if got.rgba[i] != want[i] {
			return error('${name}: byte ${i} got ${got.rgba[i]} want ${want[i]}')
		}
	}
}

fn test_base() ! {
	check_golden('base')!
}

fn test_testorig() ! {
	check_golden('testorig')!
}

fn test_gray() ! {
	check_golden('gray')!
}

fn test_fox410() ! {
	check_golden('fox410')!
}

fn test_mjpeg() ! {
	check_golden('mjpeg')!
}

fn test_prog_gray() ! {
	check_golden('prog_gray')!
}

fn test_arith_seq() ! {
	check_golden('arith_seq')!
}

fn test_arith_prog() ! {
	// arith_prog decodes to exactly the same pixels as arith_seq.
	check_golden_as('arith_prog', 'arith_seq')!
}

fn test_cmyk() ! {
	check_golden('cmyk')!
}

fn test_ycck() ! {
	check_golden('ycck')!
}

fn test_monkey12() ! {
	check_golden('monkey12')!
}

fn test_422_12() ! {
	check_golden('test422_12')!
}

fn test_444_12() ! {
	check_golden('test444_12')!
}

fn test_orig12() ! {
	check_golden('testorig12')!
}

fn test_restart_12() ! {
	check_golden('testrestart_12')!
}

fn test_prog12() ! {
	check_golden('testprog12')!
}

fn test_restart_prog_12() ! {
	check_golden('testrestart_prog_12')!
}

fn test_arith12() ! {
	check_golden('testarith12')!
}

fn test_prog_arith_12() ! {
	check_golden('testprog_arith_12')!
}

fn test_prog_arith_full_12() ! {
	check_golden('testprog_arith_full_12')!
}

// ============================================================================
// M1: the parallel render bands must be byte-identical to the serial
// path. The small fixtures fall under the auto size gate, so force the
// worker count through the JPG_THREADS escape hatch and re-check the
// goldens (covers the grayscale / CMYK / YCCK parallel branches).
// ============================================================================

fn check_golden_forced_threads(name string, threads string) ! {
	_ = os.setenv('JPG_THREADS', threads, true)
	defer {
		_ = os.unsetenv('JPG_THREADS')
	}
	check_golden(name)!
}

fn test_threads_gray() ! {
	check_golden_forced_threads('gray', '4')!
}

fn test_threads_cmyk() ! {
	check_golden_forced_threads('cmyk', '3')!
}

fn test_threads_ycck() ! {
	check_golden_forced_threads('ycck', '3')!
}

fn test_threads_base_serial_vs_parallel() ! {
	check_golden_forced_threads('base', '1')!
	check_golden_forced_threads('base', '4')!
}

// ============================================================================
// M2: the fused h2v2 chroma path must yield the same samples as the
// materialized upsample_plane path. This replays the fused pair loop
// (shared upsample_2x2_left/right helpers) against upsample_plane's
// 2x2 output on a synthetic plane.
// ============================================================================

fn test_upsample_2x2_fused_matches_materialized() ! {
	mut plane := []i16{len: 12}
	for i in 0 .. 12 {
		plane[i] = i16((i * 37) % 251)
	}
	cw := 6
	ch := 2
	mut cs := []i16{len: cw}
	mut up := []i16{len: cw * 2 * ch * 2}
	upsample_plane(plane, cw, ch, mut up, cw * 2, ch * 2, 2, 2, mut cs)
	for y in 0 .. ch * 2 {
		cy := y >> 1
		mut adj := if y & 1 == 0 { cy - 1 } else { cy + 1 }
		if adj < 0 {
			adj = 0
		}
		if adj > ch - 1 {
			adj = ch - 1
		}
		mut prev := 0
		mut cur := 3 * int(plane[cy * cw]) + int(plane[adj * cw])
		for c in 0 .. cw {
			mut next := cur
			if c + 1 < cw {
				next = 3 * int(plane[cy * cw + c + 1]) + int(plane[adj * cw + c + 1])
			}
			left := upsample_2x2_left(cur, prev, c == 0)
			right := upsample_2x2_right(cur, next, c == cw - 1)
			if int(up[y * cw * 2 + 2 * c]) != left {
				return error('row ${y} col ${c}: fused left ${left} != mat ${int(up[y * cw * 2 + 2 * c])}')
			}
			if int(up[y * cw * 2 + 2 * c + 1]) != right {
				return error('row ${y} col ${c}: fused right ${right} != mat ${int(up[y * cw * 2 + 2 * c + 1])}')
			}
			prev = cur
			cur = next
		}
	}
}

// ============================================================================
// Malformed-input tests (J9): the decoder must return an error, not panic.
// ============================================================================

fn expect_fail(name string, data []u8) ! {
	got := decode(data) or { return }
	return error('${name}: expected decode to fail, but it succeeded (${got.width}x${got.height})')
}

fn test_malformed_no_sos() ! {
	expect_fail('no_sos', [u8(0xFF), u8(0xD8), u8(0xFF), u8(0xD9)])!
}

fn test_malformed_bad_precision() ! {
	// SOF0 with precision 10 (unsupported)
	expect_fail('bad_precision', [
		u8(0xFF),
		u8(0xD8),
		u8(0xFF),
		u8(0xC0),
		u8(0x00),
		u8(0x0D),
		u8(0x0A),
		u8(0x00),
		u8(0x10),
		u8(0x00),
		u8(0x10),
		u8(0x01),
		u8(0x01),
		u8(0x11),
		u8(0x00),
	])!
}

fn test_malformed_bad_channels() ! {
	// SOF0 with 5 components (unsupported)
	expect_fail('bad_channels', [
		u8(0xFF),
		u8(0xD8),
		u8(0xFF),
		u8(0xC0),
		u8(0x00),
		u8(0x17),
		u8(0x08),
		u8(0x00),
		u8(0x10),
		u8(0x00),
		u8(0x10),
		u8(0x05),
		u8(0x01),
		u8(0x11),
		u8(0x00),
		u8(0x02),
		u8(0x11),
		u8(0x01),
		u8(0x03),
		u8(0x11),
		u8(0x01),
		u8(0x04),
		u8(0x11),
		u8(0x01),
		u8(0x05),
		u8(0x11),
		u8(0x01),
	])!
}

fn test_malformed_bad_dqt_id() ! {
	// DQT declaring table id 4 (out of range)
	mut data := [u8(0xFF), u8(0xD8), u8(0xFF), u8(0xDB), u8(0x00), u8(0x43), u8(0x04)]
	for _ in 0 .. 64 {
		data << u8(0x01)
	}
	expect_fail('bad_dqt_id', data)!
}

fn test_malformed_bad_dac_index() ! {
	// DAC with an out-of-range index (>= 32)
	expect_fail('bad_dac_index', [
		u8(0xFF),
		u8(0xD8),
		u8(0xFF),
		u8(0xCC),
		u8(0x00),
		u8(0x04),
		u8(0x20),
		u8(0x11),
		u8(0x21),
		u8(0x11),
	])!
}

fn test_malformed_truncated_sof() ! {
	// SOF0 truncated mid-header
	expect_fail('truncated_sof', [
		u8(0xFF),
		u8(0xD8),
		u8(0xFF),
		u8(0xC0),
		u8(0x00),
		u8(0x0D),
		u8(0x08),
	])!
}

// find_marker returns the offset of the FF byte of a FF<marker> segment,
// or -1 when absent. Used to patch header fields of fixture files.
fn find_marker(data []u8, marker u8) int {
	mut i := 0
	for i + 1 < data.len {
		if data[i] == 0xFF && data[i + 1] == marker {
			return i
		}
		i++
	}
	return -1
}

fn test_malformed_bad_quant_idx() ! {
	// SOF0 component entry with Tq=4 (q_tables has 4 entries, 0..3)
	data := os.read_bytes(golden_path('gray', 'jpg')) or {
		return error('missing fixture gray.jpg')
	}
	sof := find_marker(data, 0xC0)
	if sof < 0 {
		return error('SOF0 not found in gray.jpg')
	}
	mut patched := data.clone()
	patched[sof + 12] = 4
	expect_fail('bad_quant_idx', patched)!
}

fn test_malformed_bad_huffman_table() ! {
	// SOS component entry with table byte 0x44 (DC=4, AC=4; only 0..3 exist)
	data := os.read_bytes(golden_path('gray', 'jpg')) or {
		return error('missing fixture gray.jpg')
	}
	sos := find_marker(data, 0xDA)
	if sos < 0 {
		return error('SOS not found in gray.jpg')
	}
	mut patched := data.clone()
	patched[sos + 6] = 0x44
	expect_fail('bad_huffman_table', patched)!
}

fn test_malformed_bad_spectral_end() ! {
	// Progressive refinement scan (Ah != 0) with Se=0xFF (max is 63)
	data := os.read_bytes(golden_path('prog_gray', 'jpg')) or {
		return error('missing fixture prog_gray.jpg')
	}
	mut patched := data.clone()
	mut i := 0
	mut found := false
	for i + 1 < data.len {
		if data[i] == 0xFF && data[i + 1] == 0xDA {
			ns := int(data[i + 4])
			se_off := i + 5 + 2 * ns + 1
			ah := (data[se_off + 1] >> 4) & 0x0F
			if ah != 0 {
				patched[se_off] = 0xFF
				found = true
				break
			}
		}
		i++
	}
	if !found {
		return error('no refinement SOS found in prog_gray.jpg')
	}
	expect_fail('bad_spectral_end', patched)!
}

fn test_malformed_zero_scan_components() ! {
	// SOS header with Ns=0 (T.81 requires 1..4 components)
	data := os.read_bytes(golden_path('gray', 'jpg')) or {
		return error('missing fixture gray.jpg')
	}
	sos := find_marker(data, 0xDA)
	if sos < 0 {
		return error('SOS not found in gray.jpg')
	}
	mut patched := data[..sos].clone()
	patched << [u8(0xFF), u8(0xDA), u8(0x00), u8(0x06), u8(0x00), u8(0x00), u8(0x3F), u8(0x00),
		u8(0xFF), u8(0xD9)]
	expect_fail('zero_scan_components', patched)!
}

fn check_rgb_plane(name string) ! {
	data := os.read_bytes(golden_path(name, 'jpg')) or {
		return error('missing fixture ${name}.jpg')
	}
	img := decode(data) or {
		return error('decode failed for ${name}: ${err}')
	}
	assert img.width == 8 && img.height == 8, '${name}: ${img.width}x${img.height}'
	// Planes carry literal R=200, G=100, B=50 and must not be YCbCr-converted.
	for i in 0 .. img.width * img.height {
		assert img.rgba[4 * i..4 * i + 4] == [u8(200), 100, 50, 255]
	}
}

fn test_rgb_adobe_transform_zero() ! {
	check_rgb_plane('rgb_adobe')!
}

fn test_rgb_component_ids() ! {
	check_rgb_plane('rgb_ids')!
}

fn test_rgb_ids_do_not_override_adobe_transform() ! {
	ids := os.read_bytes(golden_path('rgb_ids', 'jpg'))!
	mut adobe := os.read_bytes(golden_path('rgb_adobe', 'jpg'))!
	// Give both files the same explicit YCbCr transform.
	adobe[17] = 1
	mut combined := adobe[..18].clone()
	combined << ids[2..]
	assert decode(combined)!.rgba == decode(adobe)!.rgba
}

fn test_narrow_422_does_not_panic() ! {
	for name in ['narrow_422', 'narrow_422_w2'] {
		data := os.read_bytes(golden_path(name, 'jpg')) or {
			return error('missing fixture ${name}.jpg')
		}
		img := decode(data) or {
			return error('decode failed for ${name}: ${err}')
		}
		assert img.height == 8
		assert img.width == if name == 'narrow_422' { 1 } else { 2 }
		for i in 0 .. img.width * img.height {
			assert img.rgba[4 * i..4 * i + 4] == [u8(128), 128, 128, 255]
		}
	}
}

fn test_first_component_undersampled() ! {
	data := os.read_bytes(golden_path('chroma_full', 'jpg')) or {
		return error('missing fixture chroma_full.jpg')
	}
	img := decode(data) or {
		return error('decode failed for chroma_full: ${err}')
	}
	assert img.width == 16 && img.height == 8
	// Chroma is neutral, so output tracks the Y plane: top half 50,
	// bottom half 200. Reading the undersampled Y plane at full width
	// would shift rows and leak the bottom half into the top.
	assert img.rgba[0..4] == [u8(50), 50, 50, 255], '${img.rgba[0..4]}'
	assert img.rgba[6 * 16 * 4..6 * 16 * 4 + 4] == [u8(200), 200, 200, 255]
	// Right edge of row 3: reading the undersampled Y plane at full
	// width would spill into row 4 (value 200) here.
	assert img.rgba[(3 * 16 + 15) * 4..(3 * 16 + 15) * 4 + 4] == [u8(50), 50, 50, 255], '${img.rgba[(3 * 16 + 15) * 4..(3 * 16 + 15) * 4 + 4]}'
}

fn test_fractional_first_component_sampling() ! {
	data := os.read_bytes(golden_path('narrow_422', 'jpg'))!
	// This fixture ends with four neutral blocks (3 bytes) and EOI.
	// Double the blocks to make one 24x8 MCU with factors 2:3:3.
	mut wide := data[..data.len - 2].clone()
	wide << data[data.len - 5..]
	wide[79] = 24
	wide[82] = 0x21
	wide[85] = 0x31
	wide[88] = 0x31
	img := decode(wide)!
	assert img.width == 24 && img.height == 8
	for i in 0 .. img.width * img.height {
		assert img.rgba[4 * i..4 * i + 4] == [u8(128), 128, 128, 255]
	}
}
