module ttf

import os

fn test_exclusive_font_owner_audit() {
	mut data := os.read_bytes(@DIR + '/ttf_test_data.bin') or { panic(err) }
	mut tf := TTF_File{ buf: data }
	tf.init()
	assert tf.length == 112
	assert tf.units_per_em == 2048
	assert tf.font_family == 'Qarmic sans'
	assert tf.font_sub_family == 'Normal'
	assert tf.full_name == 'Qarmic sans'
	assert tf.postscript_name == 'QikkiReg'
	assert tf.map_code(int(`A`)) == 36
	assert tf.map_code(int(`A`)) == 36
	assert tf.read_glyph(36).valid_glyph
	assert tf.read_glyph(36).valid_glyph
	assert tf.glyph_cache.len == 1
	assert tf.glyph_cache[36].g_type == g_type_simple
	// This is an exclusively owned instance of the fixed test font, not a
	// general-purpose destructor for TTF_File. The final names 1, 2 and 4
	// are Unicode allocations; name 6 borrows data. Guard those assumptions
	// before releasing anything, even if the binary fixture changes.
	start := uint(data.data)
	end := start + uint(data.len)
	family := uint(tf.font_family.str)
	subfamily := uint(tf.font_sub_family.str)
	full := uint(tf.full_name.str)
	ps := uint(tf.postscript_name.str)
	if (family >= start && family < end) || (subfamily >= start && subfamily < end)
		|| (full >= start && full < end) || ps < start || ps >= end || family == subfamily
		|| family == full || subfamily == full || tf.glyph_cache.len != 1
		|| tf.glyph_cache[36].g_type != g_type_simple {
		panic('unexpected test font ownership')
	}
	unsafe {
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
		for _, g in tf.glyph_cache {
			g.contour_ends.free()
			g.points.free()
			g.components.free()
		}
		tf.glyph_cache.free()
		tf.tables.free()
		tf.panose_array.free()
		tf.font_family.free()
		tf.font_sub_family.free()
		tf.full_name.free()
		data.free()
	}
}
