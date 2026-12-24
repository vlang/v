// vtest build: !musl? && !self_ubuntu_musl_ci? // needs X11/GL headers
module render

import math

fn approx(a f32, b f32) bool {
	return math.abs(a - b) < f32(1e-5)
}

fn test_pack_rgba_f_clamps_and_orders_channels() {
	assert pack_rgba_f(0, 0, 0, 0) == 0
	assert pack_rgba_f(1, 1, 1, 1) == 0xffffffff
	// Out-of-range components are clamped, not wrapped.
	assert pack_rgba_f(2, -1, 0.5, 0.5) == 0x7f7f00ff
	// Red is the low byte and alpha the high byte.
	assert pack_rgba_f(1, 0, 0, 0) == 0xff
	assert pack_rgba_f(0, 0, 0, 1) == 0xff000000
}

fn test_image_registry_round_trip() {
	ctx := new_context(Desc{ max_vertices: 16, max_commands: 8 })
	pixels := [u8(1), 2, 3, 4, 5, 6, 7, 8]
	assert !ctx.is_image_registered(3)
	ctx.register_image(3, pixels.data, 2, 1, 4, 1)
	assert ctx.is_image_registered(3)
	entry := ctx.st.image_data[3] or { panic('image 3 was not registered') }
	assert entry.width == 2 && entry.height == 1 && entry.channels == 4
	assert entry.pixels == pixels
	ctx.unregister_image(3)
	assert !ctx.is_image_registered(3)
	// Unknown ids are ignored.
	ctx.unregister_image(99)
	assert !ctx.is_image_registered(99)
}

fn test_register_image_defaults_to_four_channels() {
	ctx := new_context(Desc{ max_vertices: 16, max_commands: 8 })
	pixels := [u8(1), 2, 3, 4]
	ctx.register_image(5, pixels.data, 1, 1, 0, 0)
	entry := ctx.st.image_data[5] or { panic('image 5 was not registered') }
	assert entry.channels == 4
	assert entry.pixels == pixels
}

fn test_update_image_region_copies_a_sub_rectangle() {
	ctx := new_context(Desc{ max_vertices: 16, max_commands: 8 })
	base := []u8{len: 4 * 4 * 4}
	ctx.register_image(1, base.data, 4, 4, 4, 0)
	// The region's source rows are addressed with the image's width, so the
	// source has the same 4x4 layout as the destination.
	mut src := []u8{len: 4 * 4 * 4}
	for i in 0 .. src.len {
		src[i] = u8(i + 1)
	}
	ctx.update_image_region(1, src.data, 0, 0, 2, 2, 4)
	px := (ctx.st.image_data[1] or { panic('image 1 was not registered') }).pixels
	for row in 0 .. 2 {
		for col in 0 .. 2 {
			for ch in 0 .. 4 {
				assert px[(row * 4 + col) * 4 + ch] == src[(row * 4 + col) * 4 + ch]
			}
		}
	}
	// Everything outside the region keeps its old value.
	assert px[(0 * 4 + 2) * 4] == 0
	assert px[(2 * 4 + 0) * 4] == 0
	// A region further down copies the matching source rows.
	ctx.update_image_region(1, src.data, 0, 2, 2, 2, 4)
	for row in 2 .. 4 {
		for col in 0 .. 2 {
			assert px[(row * 4 + col) * 4] == src[(row * 4 + col) * 4]
		}
	}
	// Updates that cannot write anything are ignored.
	before := (ctx.st.image_data[1] or { panic('image 1 was not registered') }).pixels.clone()
	ctx.update_image_region(1, src.data, 1, 1, 0, 2, 4)
	ctx.update_image_region(1, src.data, 1, 1, 2, 2, 3)
	ctx.update_image_region(99, src.data, 1, 1, 2, 2, 4)
	ctx.update_image_region(1, unsafe { nil }, 1, 1, 2, 2, 4)
	after := (ctx.st.image_data[1] or { panic('image 1 was not registered') }).pixels
	assert after == before
}

fn test_matrix_api_loads_and_multiplies_the_stack_top() {
	ctx := new_context(Desc{ max_vertices: 16, max_commands: 8 })
	ctx.matrix_mode_texture()
	idx := ctx.st.cur_matrix_mode.value
	assert idx == matrixmode_texture.value
	ctx.load_identity()
	identity := mat4_identity()
	top := ctx.st.matrix_stack[idx][ctx.st.matrix_tos[idx]]
	assert top.v == identity.v
	values := [f32(1), 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16]
	ctx.load_matrix(values)
	loaded := ctx.st.matrix_stack[idx][0]
	for c in 0 .. 4 {
		for r in 0 .. 4 {
			assert loaded.v[c][r] == values[c * 4 + r]
		}
	}
	// Multiplying a loaded matrix by itself composes like mat4_mul.
	ctx.mult_matrix(values)
	composed := ctx.st.matrix_stack[idx][0]
	expected := mat4_mul(loaded, loaded)
	assert composed.v == expected.v
	// The transpose variants store and multiply by the transpose.
	ctx.load_transpose_matrix(values)
	transposed := ctx.st.matrix_stack[idx][0]
	for c in 0 .. 4 {
		for r in 0 .. 4 {
			assert transposed.v[c][r] == values[r * 4 + c]
		}
	}
	ctx.load_identity()
	ctx.mult_transpose_matrix(values)
	assert ctx.st.matrix_stack[idx][0].v == transposed.v
}

fn test_matrix_api_matches_the_matrix_math() {
	ctx := new_context(Desc{ max_vertices: 16, max_commands: 8 })
	ctx.matrix_mode_modelview()
	ctx.load_identity()
	ctx.scale(2, 3, 4)
	mut expected := mat4_identity()
	expected.scale(2, 3, 4)
	assert ctx.st.matrix_stack[0][0].v == expected.v

	ctx.load_identity()
	ctx.frustum(-1, 1, -1, 1, 1, 10)
	mut frustum_m := mat4_identity()
	frustum_m.frustum(-1, 1, -1, 1, 1, 10)
	assert ctx.st.matrix_stack[0][0].v == frustum_m.v

	ctx.load_identity()
	ctx.perspective(math.pi / 2, 1, 1, 10)
	mut perspective_m := mat4_identity()
	perspective_m.perspective(math.pi / 2, 1, 1, 10)
	assert ctx.st.matrix_stack[0][0].v == perspective_m.v

	ctx.load_identity()
	ctx.lookat(0, 0, 5, 0, 0, 0, 0, 1, 0)
	mut lookat_m := mat4_identity()
	lookat_m.lookat(0, 0, 5, 0, 0, 0, 0, 1, 0)
	assert ctx.st.matrix_stack[0][0].v == lookat_m.v
}

fn test_scissor_and_viewport_float_variants_truncate() {
	ctx := new_context(Desc{ max_vertices: 16, max_commands: 8 })
	ctx.rewind()
	ctx.scissor_rectf(1.9, 2.9, 3.9, 4.9, true)
	ctx.viewportf(5.9, 6.9, 7.9, 8.9, false)
	assert ctx.st.commands[0].kind == .scissor
	assert ctx.st.commands[0].x == 1 && ctx.st.commands[0].y == 2
	assert ctx.st.commands[0].w == 3 && ctx.st.commands[0].h == 4
	assert ctx.st.commands[0].origin_top_left
	assert ctx.st.commands[1].kind == .viewport
	assert ctx.st.commands[1].x == 5 && ctx.st.commands[1].y == 6
	assert ctx.st.commands[1].w == 7 && ctx.st.commands[1].h == 8
	assert !ctx.st.commands[1].origin_top_left
}

fn test_rad_and_deg_are_inverse() {
	ctx := new_context(Desc{ max_vertices: 16, max_commands: 8 })
	assert approx(ctx.rad(180), f32(math.pi))
	assert approx(ctx.deg(f32(math.pi)), 180)
	assert approx(ctx.deg(ctx.rad(37)), 37)
	assert ctx.rad(0) == 0
	assert ctx.deg(0) == 0
}
