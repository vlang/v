// vtest build: macos && !darwin_sokol_glcore33?
module gg

import sokol.gfx
import gg.render

#include "@VEXEROOT/vlib/sokol/tests/testdata/atlas_metal.h"

fn C.atlas_test_device() voidptr
fn C.atlas_test_release_device(device voidptr)

fn test_old_glyph_images_live_through_the_frame() {
	device := C.atlas_test_device()
	if device == unsafe { nil } {
		return
	}
	defer { C.atlas_test_release_device(device) }
	mut desc := gfx.Desc{}
	desc.environment.metal.device = device
	gfx.setup(&desc)
	defer { gfx.shutdown() }
	ctx := &Context{ r: render.new_context(max_vertices: 64, max_commands: 16) }
	defer { ctx.r.destroy() }
	mut rt := &TextRenderTarget{ ctx: ctx }
	rt.init_atlas(16, 16)
	mut old := []gfx.Image{}
	for i in 0 .. 2 {
		rt.pack(2, 2, [u8(1), 2, 3, 4]) or { panic('pack failed') }
		old << rt.atlas_img
		rt.resize_atlas(32 << i, 16)
	}
	rt.flush()
	for img in old {
		assert gfx.query_image_state(img) == .valid
		assert gfx.query_image_info(img).upd_frame_index != 0
		assert ctx.r.is_image_registered(int(img.id))
	}
	gfx.commit()
	rt.release_retired()
	for img in old {
		assert gfx.query_image_state(img) == .invalid
		assert !ctx.r.is_image_registered(int(img.id))
	}
	assert gfx.query_image_state(rt.atlas_img) == .valid
	assert ctx.r.is_image_registered(int(rt.atlas_img.id))
}
