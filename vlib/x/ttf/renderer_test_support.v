module ttf

$if test {
	// release_fixed_renderer_font_for_test releases metadata of an exclusively owned
	// instance of ttf_test_data.bin after all its bitmaps and glyph borrows have ended.
	// The caller retains ownership of the font bytes. Not a general font destructor.
	@[manualfree; unsafe]
	pub fn (tf &TTF_File) release_fixed_renderer_font_for_test() {
		if tf.buf.len != 16124 || tf.length != 112 || tf.units_per_em != 2048
			|| tf.font_family != 'Qarmic sans' || tf.font_sub_family != 'Normal'
			|| tf.full_name != 'Qarmic sans' || tf.postscript_name != 'QikkiReg' {
			panic('unexpected renderer test font')
		}
		start := uint(tf.buf.data)
		end := start + uint(tf.buf.len)
		family := uint(tf.font_family.str)
		subfamily := uint(tf.font_sub_family.str)
		full := uint(tf.full_name.str)
		ps := uint(tf.postscript_name.str)
		if (family >= start && family < end) || (subfamily >= start && subfamily < end)
			|| (full >= start && full < end) || ps < start || ps >= end || family == subfamily
			|| family == full || subfamily == full {
			panic('unexpected renderer test font name ownership')
		}
		for _, g in tf.glyph_cache {
			if g.g_type != g_type_simple {
				panic('unexpected compound glyph in renderer test font')
			}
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
		}
	}
}
