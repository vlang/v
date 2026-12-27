// vtest build: !docker-ubuntu-musl
module ttf

import os
import strings

/**********************************************************************
*
* BMP render module utility functions
*
* Copyright (c) 2021 Dario Deledda. All rights reserved.
* Use of this source code is governed by an MIT license
* that can be found in the LICENSE file.
*
* Note:
* use `v -d create_data vlib/x/ttf/ttf_test.v` to generate binary data for this test file
*
* TODO:
* - manage text directions R to L
**********************************************************************/
const font_path = 'Qarmic_sans_Abridged.ttf'

const font_bytes = $embed_file('ttf_test_data.bin')

const test_data = '
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
bfbf bfbf bfbf bfbf bfbf bfbf bfbf 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 00bf bfbf
bfbf bfbf bfbf bfbf bfbf bf00 0000 0000
bfff ffff ffff ffff ffff ffff ffbf 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 00bf ffff
ffff ffff ffff ffff ffff bf00 0000 0000
bfbf ffff ffbf ffff bfff ffff bfbf 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 00bf bfff
ffff bfff ffbf ffff ffbf bf00 0000 0000
0000 0000 00bf ffff bf00 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 00bf
bf00 0000 0000 0000 0000 0000 0000 0000
0000 bfff ffbf 0000 0000 0000 0000 0000
0000 0000 00bf ffff bf00 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 00bf
ffbf 0000 0000 0000 0000 0000 0000 0000
0000 bfff ffbf 0000 0000 0000 0000 0000
0000 0000 00bf ffff bf00 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 00bf
ffbf 0000 0000 0000 0000 0000 0000 0000
0000 bfff ffbf 0000 0000 0000 0000 0000
0000 0000 00bf ffff bf00 0000 0000 0000
0000 0000 0000 0000 0000 0000 00bf bfbf
ffbf bfbf bf00 0000 0000 0000 0000 0000
0000 bfff ffbf 0000 0000 0000 0000 0000
0000 0000 00bf ffff bf00 0000 00bf bfbf
bfbf 0000 00bf bfbf bfbf bfbf 00bf ffff
ffff ffff ffbf 0000 0000 0000 0000 0000
0000 bfff ffbf 0000 0000 bfbf bfbf bf00
0000 0000 00bf ffff bf00 00bf bfff ffff
ffff bf00 bfff ffff ffff ffff bfbf bfff
bfff bfff bf00 0000 0000 0000 0000 0000
0000 bfff ffbf 0000 bfbf ffff ffff ffbf
0000 0000 00bf ffff bf00 bfff ffbf ffbf
ffbf ffbf bfff bfbf bfbf ffff bf00 bfff
bf00 0000 0000 0000 0000 0000 0000 0000
0000 bfff ffbf 00bf ffff bfff bfff bfff
0000 0000 00bf ffff bfbf ffbf bf00 0000
00bf ffbf ffbf 0000 0000 bfbf bf00 bfff
bf00 0000 0000 0000 0000 0000 0000 0000
0000 bfff ffbf bfff bfbf 0000 0000 bfff
0000 0000 00bf ffff bfbf ffbf bfbf bfbf
bfff ffbf ffbf 0000 0000 0000 0000 bfff
bf00 0000 0000 0000 0000 0000 0000 0000
0000 bfff ffbf bfff bfbf bfbf bfbf ffff
0000 0000 00bf ffff bfff ffff ffff ffff
ffff bf00 bfff bfbf bfbf bfbf 0000 bfff
bf00 0000 0000 0000 0000 0000 0000 0000
0000 bfff ffbf ffff ffff ffff ffff ffbf
0000 0000 00bf ffff bfff bfbf bfbf ffbf
bf5f 0000 00bf bfbf ffbf ffff bf00 bfff
bf00 0000 0000 0000 0000 0000 0000 0000
0000 bfff ffbf ffbf bfbf bfff bfbf 5f00
0000 0000 00bf ffff bfff bf00 0000 0000
0000 0000 0000 0000 0000 bfff bf00 bfff
bf00 0000 bf00 0000 0000 0000 0000 0000
0000 bfff ffbf ffbf 0000 0000 0000 0000
0000 0000 00bf ffff bfff bf00 0000 0000
00bf bfbf bf00 0000 0000 bfff ffbf bfff
bf00 00bf ffbf 0000 0000 0000 0000 0000
0000 bfff ffbf ffbf 0000 0000 0000 bfbf
0000 0000 00bf ffff bfbf ffbf 0000 0000
00bf ffbf ffbf 0000 0000 bfff bf00 7f5f
ffbf 00bf ffbf 0000 0000 0000 0000 0000
0000 bfff ffbf bfff bf00 0000 0000 bfff
0000 0000 00bf ffff bfbf ffff bfbf bfbf
bfff ffbf ffff bfbf bfbf bfff bf00 00bf
ffff ffff ffbf 0000 0000 0000 0000 0000
0000 bfff ffbf bfff ffbf bfbf bfbf ffff
0000 0000 00bf ffff bf00 bfff ffff ffff
bfbf 5f00 bfbf ffff ffff bfbf 0000 00bf
ffbf ffff bf00 0000 0000 0000 0000 0000
0000 bfff ffbf 00bf ffff ffff ffbf bf5f
0000 0000 0000 bfbf bf00 00bf ffbf bfff
bf00 0000 0000 5fbf bf5f 0000 0000 0000
0000 bf5f 0000 0000 0000 0000 0000 0000
0000 00bf bfbf 0000 bfff bfbf ffbf 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
0000 0000 0000 0000 0000 0000 0000 0000
'

fn save_raw_data_as_array(buf_bin []u8, file_name string) {
	mut buf := strings.new_builder(buf_bin.len * 5)
	for x in buf_bin {
		buf.write_string('0x${x:02x},')
	}
	os.write_file_array(file_name, buf) or { panic(err) }
}

fn test_main() {
	mut tf := TTF_File{}
	$if create_data ? {
		tf.buf = os.read_bytes(font_path) or { panic(err) }
		println('TrueTypeFont file [${font_path}] len: ${tf.buf.len}')
		save_raw_data_as_array(tf.buf, 'test_ttf_Font_arr.bin')
	} $else {
		mut mut_font_bytes := font_bytes
		tf.buf = unsafe { mut_font_bytes.data().vbytes(font_bytes.len) }
	}
	tf.init()
	// println("Unit per EM: ${tf.units_per_em}")

	w := 64
	h := 32
	bp := 4
	sz := w * h * bp

	font_size := 20
	device_dpi := 72
	scale := f32(font_size * device_dpi) / f32(72 * int(tf.units_per_em))

	mut bmp := BitMap{
		tf:       &tf
		buf:      unsafe { malloc(sz) }
		buf_size: sz
		scale:    scale
		width:    w
		height:   h
	}

	y_base := int((tf.y_max - tf.y_min) * bmp.scale)
	bmp.clear()
	bmp.set_pos(0, y_base)
	bmp.init_filler()
	bmp.draw_text('Test Text')

	mut test_buf := get_raw_data(test_data)
	$if create_data ? {
		bmp.save_as_ppm('test_ttf.ppm')
		bmp.save_raw_data('test_ttf.bin')
		test_buf = os.read_bytes('test_ttf.bin') or { panic(err) }
	}

	ram_buf := bmp.get_raw_bytes()
	assert ram_buf.len == test_buf.len
	for i in 0 .. ram_buf.len {
		if test_buf[i] != ram_buf[i] {
			assert false
		}
	}
}

fn get_raw_data(data string) []u8 {
	mut buf := []u8{}
	mut c := 0
	mut b := u32(0)
	for ch in data {
		if ch >= `0` && ch <= `9` {
			b = b << 4
			b += u32(ch - `0`)
			c++
		} else if ch >= `a` && ch <= `f` {
			b = b << 4
			b += u32(ch - `a` + 10)
			c++
		}

		if c == 2 {
			buf << u8(b)
			b = 0
			c = 0
		}
	}
	return buf
}
