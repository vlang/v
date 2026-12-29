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
import encoding.binary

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

fn test_unsigned_core_dimensions() ! {
	for width in [40000, 1] {
		height := 40000 / width
		stride := (width * 3 + 3) & ~3
		mut data := []u8{len: 26 + stride * height}
		data[0] = `B`
		data[1] = `M`
		binary.little_endian_put_u32(mut data[2..], u32(data.len))
		data[10] = 26 // Pixel offset
		data[14] = 12 // BITMAPCOREHEADER
		binary.little_endian_put_u16(mut data[18..], u16(width))
		binary.little_endian_put_u16(mut data[20..], u16(height))
		data[22] = 1
		data[24] = 24
		data[28] = 255 // Red at the bottom left
		img := decode(data)!
		assert img.width == width
		assert img.height == height
		assert img.rgba[(height - 1) * width * 4] == 255
	}
}

fn rle_bitmap(bits int, width int, height int, stream []u8) []u8 {
	mut data := []u8{len: 62}
	data[0] = `B`
	data[1] = `M`
	binary.little_endian_put_u32(mut data[2..], u32(data.len + stream.len))
	data[10] = 62
	data[14] = 40
	binary.little_endian_put_u32(mut data[18..], u32(width))
	binary.little_endian_put_u32(mut data[22..], u32(height))
	data[26] = 1
	data[28] = u8(bits)
	data[30] = if bits == 8 { u8(1) } else { u8(2) }
	binary.little_endian_put_u32(mut data[34..], u32(stream.len))
	data[46] = 2
	data[56] = 255 // Palette entry 0 is red.
	data[59] = 255 // Palette entry 1 is green.
	data << stream
	return data
}

fn test_rle_skipped_pixels_and_unsigned_deltas() ! {
	red := [u8(255), 0, 0, 255]
	green := [u8(0), 255, 0, 255]
	for bits in [4, 8] {
		pixel := if bits == 8 { u8(1) } else { u8(0x10) }
		// Move right and up by 200, then write the top right pixel.
		img := decode(rle_bitmap(bits, 201, 201, [u8(0), 2, 200, 200, 1, pixel, 0, 1]))!
		assert img.rgba[..4] == red
		assert img.rgba[800..804] == green
		// A short bottom row and an early end of bitmap leave red gaps.
		short := decode(rle_bitmap(bits, 2, 2, [u8(1), pixel, 0, 0, 1, pixel, 0, 1]))!
		assert short.rgba[..4] == green
		assert short.rgba[4..8] == red
		assert short.rgba[8..12] == green
		assert short.rgba[12..] == red
		decode(rle_bitmap(bits, 2, 2, [u8(0), 2, 3, 0, 0, 1])) or {
			assert err.msg().contains('delta moves outside image')
			continue
		}
		assert false, 'out-of-bounds delta was accepted'
	}
}

fn test_info_header_external_masks() ! {
	mut data := os.read_bytes(os.join_path(fixture_dir(), 'bitfields_565.bmp'))!
	// The masks stay in place but now follow the 40-byte header.
	data[14] = 40
	img := decode(data)!
	assert img.rgba == os.read_bytes(os.join_path(fixture_dir(), 'bitfields_565.rgba'))!
	data[10] = 62 // Only two masks fit before the pixels.
	decode(data) or {
		assert err.msg().contains('masks overlap pixel data')
		return
	}
	assert false, 'incomplete masks were accepted'
}

fn test_rgb_ignores_extended_header_masks() ! {
	for name in ['rgb24', 'rgb32'] {
		for size in [108, 124] {
			mut data := os.read_bytes(os.join_path(fixture_dir(), name + '.bmp'))!
			data.insert(54, []u8{len: size - 40})
			binary.little_endian_put_u32(mut data[2..], u32(data.len))
			data[10] = u8(14 + size)
			data[14] = u8(size)
			data[69] = 0xff // An unused alpha mask must not change BI_RGB pixels.
			img := decode(data)!
			assert img.rgba == os.read_bytes(os.join_path(fixture_dir(), name + '.rgba'))!
		}
	}
}
