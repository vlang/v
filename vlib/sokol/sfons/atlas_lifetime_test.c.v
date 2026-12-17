// vtest build: macos && !darwin_sokol_glcore33?
module sfons

import sokol.gfx
import sokol.sgl

#include "@VEXEROOT/vlib/sokol/tests/testdata/atlas_metal.h"

fn C.atlas_test_device() voidptr
fn C.atlas_test_release_device(device voidptr)

fn test_queued_text_keeps_resized_atlases_until_commit() {
	device := C.atlas_test_device()
	if device == unsafe { nil } {
		return
	}
	defer { C.atlas_test_release_device(device) }
	mut desc := gfx.Desc{}
	desc.environment.metal.device = device
	desc.environment.defaults.color_format = .bgra8
	desc.environment.defaults.depth_format = .none
	desc.environment.defaults.sample_count = 1
	gfx.setup(&desc)
	defer { gfx.shutdown() }
	sgl.setup(&sgl.Desc{})
	defer { sgl.shutdown() }
	target := gfx.make_image(&gfx.ImageDesc{
		render_target: true
		width:         256
		height:        256
		pixel_format:  .bgra8
	})
	defer { gfx.destroy_image(target) }
	mut attachments := gfx.AttachmentsDesc{}
	attachments.colors[0].image = target
	pass := gfx.Pass{ attachments: gfx.make_attachments(&attachments) }
	defer { gfx.destroy_attachments(pass.attachments) }
	ctx := create(64, 64, 0)
	font := $embed_file('@VEXEROOT/examples/assets/fonts/RobotoMono-Regular.ttf')
	assert ctx.add_font_mem('mono', font.to_bytes(), false) != invalid
	ctx.set_size(16)
	mut old := []gfx.Image{}
	for i, label in ['A', 'B'] {
		assert ctx.draw_text(0, 20, label) > 0
		old << ctx.state.img
		assert ctx.expand_atlas(128 << i, 64) == 1
	}
	assert ctx.draw_text(0, 20, 'C') > 0
	flush(ctx)
	for image in old {
		assert gfx.query_image_state(image) == .valid
		assert gfx.query_image_info(image).upd_frame_index != 0
	}
	gfx.begin_pass(&pass)
	sgl.draw()
	gfx.end_pass()
	gfx.commit()
	flush(ctx)
	for image in old {
		assert gfx.query_image_state(image) == .invalid
	}
	last := ctx.state.img
	assert ctx.reset_atlas(64, 64) == 1
	current := ctx.state.img
	destroy(ctx)
	assert gfx.query_image_state(last) == .invalid
	assert gfx.query_image_state(current) == .invalid
}
