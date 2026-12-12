module ttf

import os

@[manualfree]
fn test_chars_bbox_releases_intermediate_result_buffers() {
	mut data := os.read_bytes(@DIR + '/ttf_test_data.bin') or { panic(err) }
	mut tf := TTF_File{ buf: data }
	tf.init()
	assert tf.units_per_em == 2048
	mut bmp := BitMap{ tf: &tf, scale: f32(20) / 2048 }
	mut bounds := bmp.get_chars_bbox('AB')
	assert bounds.len == 4
	assert bounds[0] == 16
	assert bounds[1] == 26
	assert bounds[2] == 32
	assert bounds[3] == 26
	assert !bounds.flags.has(.noslices)
	mut empty := bmp.get_chars_bbox('')
	assert empty.len == 0
	assert !empty.flags.has(.noslices)
	assert tf.glyph_cache.len == 0
	start := uint(data.data)
	end := start + uint(data.len)
	family := uint(tf.font_family.str)
	subfamily := uint(tf.font_sub_family.str)
	full := uint(tf.full_name.str)
	ps := uint(tf.postscript_name.str)
	if (family >= start && family < end) || (subfamily >= start && subfamily < end)
		|| (full >= start && full < end) || ps < start || ps >= end || family == subfamily
		|| family == full || subfamily == full || tf.glyph_cache.len != 0 {
		panic('unexpected test font ownership')
	}
	unsafe {
		bounds.free()
		empty.free()
		bmp.tr_matrix.free()
		bmp.ch_matrix.free()
		bmp.filler.free()
		for i in 0 .. tf.cmaps.len {
			tf.cmaps[i].cache.free()
			tf.cmaps[i].segments.free()
			tf.cmaps[i].arr.free()
		}
		tf.cmaps.free()
		for i in 0 .. tf.kern.len {
			tf.kern[i].kmap.free()
		}
		tf.kern.free()
		tf.glyph_cache.free()
		tf.tables.free()
		tf.panose_array.free()
		tf.font_family.free()
		tf.font_sub_family.free()
		tf.full_name.free()
		data.free()
	}
}
