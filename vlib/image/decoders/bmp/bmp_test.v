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
