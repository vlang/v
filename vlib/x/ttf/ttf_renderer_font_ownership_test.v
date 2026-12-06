import os
import x.ttf

@[manualfree]
fn test_external_renderer_can_release_exclusive_fixed_font() {
	data := os.read_bytes(@DIR + '/ttf_test_data.bin') or { panic(err) }
	defer {
		unsafe { data.free() }
	}
	mut tf := ttf.TTF_File{ buf: data }
	tf.init()
	defer {
		unsafe { tf.release_fixed_renderer_font_for_test() }
	}
	assert tf.units_per_em == 2048
	assert tf.font_family == 'Qarmic sans'
	assert tf.map_code(int(`A`)) == 36
	assert tf.read_glyph(36).valid_glyph
	assert tf.read_glyph(36).valid_glyph
	assert data.len == 16124
}
