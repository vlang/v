/**********************************************************************
*
* Tests for the BMP image decoder
*
* Copyright (c) 2026 Dario Deledda. All rights reserved.
* Use of this source code is governed by an MIT license
* that can be found in the LICENSE file.
*
**********************************************************************/

module bmp

import os

fn fixture_dir() string {
	return @DIR + '/testdata'
}

fn check_fixture(name string) !void {
	dir := fixture_dir()
	data := os.read_bytes(os.join_path(dir, name + '.bmp')) or { return error('missing bmp ${name}') }
	golden := os.read_bytes(os.join_path(dir, name + '.rgba')) or { return error('missing rgba ${name}') }
	txt := os.read_file(os.join_path(dir, name + '.txt')) or { return error('missing txt ${name}') }
	parts := txt.trim_space().split(' ')
	w := parts[0].int()
	h := parts[1].int()
	img := decode(data) or { return error('decode failed ${name}: ${err}') }
	if img.width != w || img.height != h {
		return error('${name}: size ${img.width}x${img.height} != ${w}x${h}')
	}
	if img.rgba.len != golden.len {
		return error('${name}: rgba len ${img.rgba.len} != ${golden.len}')
	}
	for i in 0 .. golden.len {
		if img.rgba[i] != golden[i] {
			return error('${name}: byte ${i} got ${img.rgba[i]} want ${golden[i]}')
		}
	}
}

fn test_bmp_goldens() {
	names := [
		'rgb24',
		'rgb24_topdown',
		'rgb32',
		'rgb16_555',
		'bitfields_565',
		'bitfields_32_rgba',
		'idx8',
		'idx4',
		'idx1',
		'core12_idx8',
		'rle8',
		'rle4',
	]
	for n in names {
		check_fixture(n) or {
			assert false, '${err}'
		}
	}
}

fn test_dimensions_do_not_overflow_decode_buffers() ! {
	for name in ['rgb24', 'rle8'] {
		mut data := os.read_bytes(os.join_path(fixture_dir(), name + '.bmp'))!
		for start in [18, 22] {
			for i in 0 .. 4 {
				data[start + i] = u8(u32(0x7fffffff) >> (i * 8))
			}
		}
		decode(data) or {
			assert err.msg().contains('supported buffer size'), err.msg()
			continue
		}
		assert false, 'oversized dimensions must return a decode error'
	}
}

fn test_bitfields_40_byte_header() ! {
	data := os.read_bytes(os.join_path(fixture_dir(), 'bitfields40_565.bmp'))!
	img := decode(data)!
	assert img.width == 4 && img.height == 2
	// Bottom-left pixel (row 1, x 0) is 0xF800: full red in 5-6-5.
	assert img.rgba[16..20] == [u8(255), 0, 0, 255], '${img.rgba[16..20]}'
}

fn test_v4_header_masks_ignored_without_bitfields() ! {
	data := os.read_bytes(os.join_path(fixture_dir(), 'v4_no_bitfields.bmp'))!
	img := decode(data)!
	assert img.width == 4 && img.height == 2
	// 0x7C00 is red only under the default 5-5-5 masks, not the
	// (reversed) masks stored in the V4 header.
	assert img.rgba[16..20] == [u8(255), 0, 0, 255], '${img.rgba[16..20]}'
}

fn test_rle_delta_over_127() ! {
	data := os.read_bytes(os.join_path(fixture_dir(), 'rle_delta_150.bmp'))!
	img := decode(data)!
	assert img.width == 200 && img.height == 1
	// Palette 2 (green) lands at x=151 after a delta of 150.
	assert img.rgba[151 * 4..151 * 4 + 4] == [u8(0), 255, 0, 255]
	// Pixels skipped by the delta get palette entry 0 (black).
	assert img.rgba[100 * 4..100 * 4 + 4] == [u8(0), 0, 0, 255]
}

fn test_rle_skipped_pixels_get_palette_zero() ! {
	data := os.read_bytes(os.join_path(fixture_dir(), 'rle_skip_row.bmp'))!
	img := decode(data)!
	assert img.width == 4 && img.height == 2
	// Bottom row x=2 was left out by an early end-of-line.
	assert img.rgba[16 + 2 * 4..16 + 2 * 4 + 4] == [u8(0), 0, 0, 255]
	// Bottom row x=0 was written by the first run (palette 1, red).
	assert img.rgba[16..20] == [u8(255), 0, 0, 255]
}

fn test_core_header_unsigned_dimensions() ! {
	data := os.read_bytes(os.join_path(fixture_dir(), 'core_wide.bmp'))!
	img := decode(data)!
	assert img.width == 40000 && img.height == 1, '${img.width}x${img.height}'
	assert img.rgba[0..4] == [u8(255), 255, 255, 255]
}
