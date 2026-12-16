// vtest build: !msvc
// vtest flaky: true
// vtest retry: 1
module gg

const embedded_test_mono_font = $embed_file('@VEXEROOT/examples/assets/fonts/RobotoMono-Regular.ttf')

fn new_test_text_context() &Context {
	return new_test_text_context_with_atlas(0, 0)
}

fn new_test_text_context_with_atlas(width int, height int) &Context {
	mut ft := &FT{
		scale: 1.0
	}
	font_id := ft.add_font_bytes('mono', embedded_test_mono_font.to_bytes()) or {
		panic('failed to load the embedded test font')
	}
	ft.font_normal = font_id
	ft.font_bold = font_id
	ft.font_mono = font_id
	ft.font_italic = font_id
	ft.current = font_id
	if width > 0 && height > 0 {
		ft.rt = &TextRenderTarget{}
		ft.rt.init_atlas(width, height)
	}
	mut ctx := &Context{
		ft:          ft
		font_inited: true
		scale:       1.0
	}
	ctx.set_text_cfg(TextCfg{
		size: 16
	})
	return ctx
}

fn test_text_atlas_packs_coverage_and_marks_upload() {
	mut rt := &TextRenderTarget{}
	rt.init_atlas(16, 16)
	coverage := [u8(1), 2, 3, 4]!
	entry := rt.pack(2, 2, coverage) or { panic('pack failed') }
	assert entry.x == 0
	assert entry.y == 0
	assert entry.width == 2
	assert entry.height == 2
	assert rt.atlas_data[0] == 1
	assert rt.atlas_data[1] == 2
	assert rt.atlas_data[16] == 3
	assert rt.atlas_data[17] == 4
	assert rt.pending_upload
}

fn test_text_width_uses_font_advance_for_monospaced_fonts() {
	ctx := new_test_text_context()
	i_advance := ctx.text_width_f('i')
	m_advance := ctx.text_width_f('m')
	assert int(i_advance / ctx.scale) == int(m_advance / ctx.scale)
	assert ctx.text_width('i') == int(i_advance / ctx.scale)
	assert ctx.text_width('m') == int(m_advance / ctx.scale)
	width, height := ctx.text_size('i')
	assert width == ctx.text_width('i')
	assert height > 0
}

fn test_text_width_counts_trailing_space_advance() {
	ctx := new_test_text_context()
	advance := ctx.text_width_f('a ')
	assert int(advance / ctx.scale) > ctx.text_width('a')
	assert ctx.text_width('a ') == int(advance / ctx.scale)
	width, _ := ctx.text_size('a ')
	assert width == int(advance / ctx.scale)
}

fn test_draw_text_rasterizes_glyphs_into_the_atlas() {
	ctx := new_test_text_context_with_atlas(128, 128)
	ctx.draw_text(0, 0, 'Hello', TextCfg{
		size: 16
	})
	assert ctx.ft.rt.glyphs.len > 0
	mut ink := u64(0)
	for b in ctx.ft.rt.atlas_data {
		ink += b
	}
	assert ink > 0
	assert ctx.text_atlas_pending_upload()
}

fn test_text_atlas_expands_on_overflow() {
	mut ctx := new_test_text_context_with_atlas(64, 64)
	before_width := ctx.ft.rt.atlas_w
	before_height := ctx.ft.rt.atlas_h
	coverage := []u8{len: 60 * 20}
	for _ in 0 .. 4 {
		ctx.ft.rt.pack(60, 20, coverage) or { panic('pack failed') }
	}
	assert ctx.ft.rt.atlas_w > before_width || ctx.ft.rt.atlas_h > before_height
}

fn test_text_atlas_reuses_glyphs_only_at_the_same_size() {
	ctx := new_test_text_context_with_atlas(128, 128)
	ctx.draw_text(0, 0, 'A', size: 16)
	assert ctx.ft.rt.glyphs.len == 1
	ctx.draw_text(0, 0, 'A', size: 16)
	assert ctx.ft.rt.glyphs.len == 1
	ctx.draw_text(0, 0, 'A', size: 24)
	assert ctx.ft.rt.glyphs.len == 2
}
