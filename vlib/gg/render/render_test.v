// vtest build: !musl? && !self_ubuntu_musl_ci? // render imports Sokol, which needs X11/GL headers
module render

import sokol.gfx
import os

fn cpu_triangle_frame(vertices []Vertex, reversed bool) Frame {
	ctx := new_context(max_vertices: 16, max_commands: 4)
	defer {
		ctx.destroy()
	}
	ctx.defaults()
	ctx.matrix_mode_projection()
	ctx.ortho(0, 8, 8, 0, -1, 1)
	ctx.load_pipeline(Pipeline{ id: 17, blend_mode: .none })
	ctx.begin_triangles()
	for j in 0 .. vertices.len {
		i := if reversed { vertices.len - 1 - j } else { j }
		v := vertices[i]
		ctx.v2f_t2f_c1i(v.x, v.y, v.u, v.v, v.rgba)
	}
	ctx.end()
	return ctx.render_cpu(8, 8, 0xff010203)
}

fn test_cpu_solid_triangle_color_and_coverage_for_both_windings() {
	vertices := [Vertex{ x: 0, y: 0, rgba: 0xff00ff00 }, Vertex{ x: 4, y: 0, rgba: 0xff00ff00 },
		Vertex{ x: 0, y: 4, rgba: 0xff00ff00 }]
	for reversed in [false, true] {
		frame := cpu_triangle_frame(vertices, reversed)
		for y in 0 .. 8 {
			for x in 0 .. 8 {
				// Pixel centers on the diagonal remain included.
				expected := if x + y <= 3 { u32(0xff00ff00) } else { u32(0xff010203) }
				assert frame.pixels[y * 8 + x] == expected
			}
		}
	}
}

fn test_cpu_triangle_interpolates_rgba_for_both_windings() {
	vertices := [Vertex{ x: 0.5, y: 0.5, rgba: 0xff0000ff },
		Vertex{ x: 4.5, y: 0.5, rgba: 0x0000ff00 }, Vertex{ x: 0.5, y: 4.5, rgba: 0x00ff0000 }]
	for reversed in [false, true] {
		frame := cpu_triangle_frame(vertices, reversed)
		assert frame.pixels[0] == 0xff0000ff
		assert frame.pixels[4] == 0x0000ff00
		assert frame.pixels[4 * 8] == 0x00ff0000
		// These pixel centers have weights (1/2, 1/4, 1/4) and (1/4, 1/2, 1/4).
		assert frame.pixels[1 * 8 + 1] == 0x7f3f3f7f
		assert frame.pixels[1 * 8 + 2] == 0x3f3f7f3f
	}
}

fn test_cpu_degenerate_triangles_leave_pixels_unchanged() {
	for vertices in [
		[Vertex{ x: 1, y: 1, rgba: 0xffffffff }, Vertex{ x: 2, y: 2, rgba: 0xffffffff },
			Vertex{ x: 3, y: 3, rgba: 0xffffffff }],
		[Vertex{ x: 2, y: 2, rgba: 0xffffffff }, Vertex{ x: 2, y: 2, rgba: 0xffffffff },
			Vertex{ x: 2, y: 2, rgba: 0xffffffff }],
	] {
		for reversed in [false, true] {
			frame := cpu_triangle_frame(vertices, reversed)
			for pixel in frame.pixels {
				assert pixel == 0xff010203
			}
		}
	}
}

fn cpu_textured_quad_frame(width int, height int, vertices []Vertex, pixels []u8,
	image_width int, image_height int, reversed bool) Frame {
	ctx := new_context(max_vertices: 32, max_commands: 8)
	defer {
		ctx.destroy()
	}
	ctx.defaults()
	ctx.matrix_mode_projection()
	ctx.ortho(0, f32(width), f32(height), 0, -1, 1)
	ctx.load_pipeline(Pipeline{ id: 17, blend_mode: .alpha })
	ctx.register_image(71, pixels.data, image_width, image_height, 4, 0)
	ctx.texture(gfx.Image{ id: 71 }, gfx.Sampler{})
	ctx.begin_quads()
	for j in 0 .. vertices.len {
		i := if reversed { vertices.len - 1 - j } else { j }
		v := vertices[i]
		ctx.v2f_t2f_c1i(v.x, v.y, v.u, v.v, 0xffffffff)
	}
	ctx.end()
	return ctx.render_cpu(width, height, 0xff010203)
}

fn test_cpu_textured_quad_preserves_opaque_texel_color() {
	vertices := [Vertex{ x: 6, y: 10, u: 0, v: 0 }, Vertex{ x: 12, y: 10, u: 1, v: 0 },
		Vertex{ x: 12, y: 14, u: 1, v: 1 }, Vertex{ x: 6, y: 14, u: 0, v: 1 }]
	pixels := [u8(200), 30, 40, 255]
	for reversed in [false, true] {
		frame := cpu_textured_quad_frame(16, 20, vertices, pixels, 1, 1, reversed)
		assert frame.pixels[11 * 16 + 7] == 0xff281ec8
		assert frame.pixels[11 * 16 + 5] == 0xff010203
		assert frame.pixels[14 * 16 + 7] == 0xff010203
	}
}

fn test_cpu_textured_quad_interpolates_uv_for_both_windings() {
	vertices := [Vertex{ x: 0, y: 0, u: 0, v: 0 }, Vertex{ x: 8, y: 0, u: 1, v: 0 },
		Vertex{ x: 8, y: 8, u: 1, v: 1 }, Vertex{ x: 0, y: 8, u: 0, v: 1 }]
	pixels := [u8(255), 0, 0, 255, 0, 255, 0, 255, 0, 0, 255, 255, 255, 255, 0, 255]
	colors := [u32(0xff0000ff), 0xff00ff00, 0xffff0000, 0xff00ffff]
	for reversed in [false, true] {
		frame := cpu_textured_quad_frame(8, 8, vertices, pixels, 2, 2, reversed)
		for y in 0 .. 8 {
			for x in 0 .. 8 {
				assert frame.pixels[y * 8 + x] == colors[(y / 4) * 2 + x / 4]
			}
		}
	}
}

fn test_loaded_pipeline_persists_across_batches() {
	ctx := new_context(max_vertices: 32, max_commands: 8)
	mut pipeline := Pipeline{
		id:         42
		blend_mode: .multiply
	}
	for i in 0 .. num_primitive_types {
		pipeline.pips[i] = gfx.Pipeline{ id: u32(100 + i) }
	}
	ctx.load_pipeline(pipeline)
	for _ in 0 .. 2 {
		ctx.begin_triangles()
		ctx.v2f(0, 0)
		ctx.v2f(1, 0)
		ctx.v2f(0, 1)
		ctx.end()
	}
	assert ctx.st.commands_count == 1
	assert ctx.st.commands[0].pipeline.id == 103
	assert ctx.st.commands[0].num_vertices == 6
	assert ctx.st.commands[0].blend_mode == .multiply
	assert ctx.st.pip_stack[ctx.st.pip_tos].id == pipeline.id

	ctx.push_pipeline()
	ctx.load_default_pipeline()
	assert ctx.current_pipeline().id == ctx.st.def_pip.id
	ctx.pop_pipeline()
	assert ctx.current_pipeline().id == pipeline.id
}

fn test_vertex_size() {
	assert sizeof(Vertex) == 28
}

fn test_mat4_identity() {
	m := mat4_identity()
	for i in 0 .. 4 {
		for j in 0 .. 4 {
			if i == j {
				assert m.v[i][j] == 1.0
			} else {
				assert m.v[i][j] == 0.0
			}
		}
	}
}

fn test_mat4_from_short_array_is_identity() {
	m := mat4_from_array([]f32{len: 4})
	for i in 0 .. 4 {
		for j in 0 .. 4 {
			if i == j {
				assert m.v[i][j] == 1.0
			} else {
				assert m.v[i][j] == 0.0
			}
		}
	}
}

fn test_short_matrix_input_is_rejected() {
	mut ctx := new_context(Desc{ max_vertices: 64, max_commands: 16 })
	ctx.load_matrix([]f32{len: 4})
	assert ctx.st.error == .invalid_matrix
}

fn test_register_image_bad_size_is_rejected() {
	ctx := new_context(Desc{ max_vertices: 64, max_commands: 16 })
	ctx.register_image(99, unsafe { nil }, 65536, 65536, 4, 0)
	assert ctx.st.error == .invalid_image_size
	assert !ctx.is_image_registered(99)
}

fn test_cpu_backend_frame_size() {
	mut ctx := new_context(Desc{ max_vertices: 1024, max_commands: 64 })
	ctx.defaults()
	frame := ctx.render_cpu(64, 48, 0xffffffff)
	assert frame.width == 64
	assert frame.height == 48
	assert frame.pixels.len == 64 * 48
}

fn test_cpu_backend_renders_nonempty() {
	mut ctx := new_context(Desc{ max_vertices: 4096, max_commands: 256 })
	ctx.defaults()
	ctx.matrix_mode_projection()
	ctx.ortho(0, 120, 120, 0, -1, 1)
	ctx.begin_quads()
	ctx.c4b(255, 80, 80, 255)
	ctx.v2f(10, 10)
	ctx.c4b(80, 255, 80, 255)
	ctx.v2f(100, 10)
	ctx.c4b(80, 80, 255, 255)
	ctx.v2f(100, 100)
	ctx.c4b(255, 255, 80, 255)
	ctx.v2f(10, 100)
	ctx.end()
	frame := ctx.render_cpu(120, 120, 0x101018ff)
	mut nonzero := 0
	for p in frame.pixels {
		if p != 0x101018ff {
			nonzero++
		}
	}
	assert nonzero > 100
}

pub fn frame_diff_percent(a Frame, b Frame, tol u8) f64 {
	if a.width != b.width || a.height != b.height {
		return 100.0
	}
	mut diff := 0
	for i in 0 .. a.pixels.len {
		pa := a.pixels[i]
		pb := b.pixels[i]
		mut dr := int(pa & 0xff) - int(pb & 0xff)
		if dr < 0 { dr = -dr }
		mut dg := int((pa >> 8) & 0xff) - int((pb >> 8) & 0xff)
		if dg < 0 { dg = -dg }
		mut db := int((pa >> 16) & 0xff) - int((pb >> 16) & 0xff)
		if db < 0 { db = -db }
		if dr > tol || dg > tol || db > tol {
			diff++
		}
	}
	return f64(diff) * 100.0 / f64(a.pixels.len)
}

fn test_frame_diff_identical() {
	mut ctx := new_context(Desc{ max_vertices: 64, max_commands: 8 })
	f := ctx.render_cpu(8, 8, 0x12345678)
	assert frame_diff_percent(f, f, 0) == 0.0
}

fn test_cpu_complex_scene_deterministic() {
	mut ctx := new_context(Desc{ max_vertices: 4096, max_commands: 256 })
	ctx.defaults()
	ctx.matrix_mode_projection()
	ctx.ortho(0, 200, 200, 0, -1, 1)

	ctx.begin_quads()
	ctx.c4b(40, 40, 60, 255)
	ctx.v2f(0, 0)
	ctx.v2f(200, 0)
	ctx.v2f(200, 200)
	ctx.v2f(0, 200)
	ctx.end()

	ctx.begin_triangles()
	ctx.c4b(255, 60, 60, 200)
	ctx.v2f(20, 20)
	ctx.c4b(60, 255, 60, 200)
	ctx.v2f(80, 20)
	ctx.c4b(60, 60, 255, 200)
	ctx.v2f(50, 80)
	ctx.end()

	ctx.begin_lines()
	ctx.c4b(0, 120, 255, 255)
	ctx.v2f(100, 10)
	ctx.v2f(190, 90)
	ctx.end()

	ctx.point_size(4.0)
	ctx.begin_points()
	ctx.c4b(255, 220, 0, 255)
	ctx.v2f(150, 150)
	ctx.v2f(160, 160)
	ctx.v2f(170, 170)
	ctx.end()

	frame := ctx.render_cpu(200, 200, 0x000000ff)
	frame2 := ctx.render_cpu(200, 200, 0x000000ff)
	assert frame_diff_percent(frame, frame2, 0) == 0.0
	mut nonzero := 0
	for p in frame.pixels {
		if p != 0x000000ff {
			nonzero++
		}
	}
	assert nonzero > 500
}

fn test_rewind_discards_recorded_commands() {
	ctx := new_context(Desc{
		max_vertices: 1024
		max_commands: 64
	})
	ctx.defaults()
	ctx.begin_triangles()
	ctx.v2f(0, 0)
	ctx.v2f(10, 0)
	ctx.v2f(0, 10)
	ctx.end()
	assert ctx.num_vertices() == 3
	assert ctx.num_commands() == 1
	ctx.rewind()
	assert ctx.num_vertices() == 0
	assert ctx.num_commands() == 0
	assert ctx.error() == .no_error
	frame := ctx.render_cpu(16, 16, 0x000000ff)
	for p in frame.pixels {
		assert p == 0x000000ff
	}
}

fn rewind_test_quad(ctx &Context) {
	ctx.begin_quads()
	ctx.v2f(1, 1)
	ctx.v2f(5, 1)
	ctx.v2f(5, 5)
	ctx.v2f(1, 5)
	ctx.end()
}

fn rewind_test_context() &Context {
	ctx := new_context(Desc{
		max_vertices: 32
		max_commands: 8
	})
	ctx.matrix_mode_projection()
	ctx.ortho(0, 16, 16, 0, -1, 1)
	ctx.matrix_mode_modelview()
	ctx.translate(4, 0, 0)
	ctx.c4b(255, 0, 0, 255)
	return ctx
}

fn test_rewind_preserves_drawing_state_and_other_contexts() {
	ctx := rewind_test_context()
	other := rewind_test_context()
	rewind_test_quad(ctx)
	rewind_test_quad(other)
	clear := u32(0xffffffff)
	expected := ctx.render_cpu(16, 16, clear)
	assert expected.pixels[2 * 16 + 6] != clear
	assert expected.pixels[2 * 16 + 2] == clear
	frame_id := ctx.st.frame_id
	other_frame_id := other.st.frame_id
	ctx.rewind()
	assert ctx.st.frame_id == frame_id
	assert other.st.frame_id == other_frame_id
	assert other.num_vertices() == 6
	assert other.num_commands() == 1
	assert other.render_cpu(16, 16, clear).pixels == expected.pixels
	rewind_test_quad(ctx)
	assert ctx.num_vertices() == 6
	assert ctx.num_commands() == 1
	assert ctx.render_cpu(16, 16, clear).pixels == expected.pixels
}

fn test_rewind_recovers_from_an_unfinished_overflowing_primitive() {
	ctx := new_context(Desc{
		max_vertices: 6
		max_commands: 8
	})
	ctx.begin_triangles()
	for _ in 0 .. 7 {
		ctx.v2f(0, 0)
	}
	assert ctx.error() == .vertices_full
	ctx.rewind()
	assert ctx.error() == .no_error
	ctx.v2f(0, 0)
	ctx.end()
	assert ctx.num_vertices() == 0
	assert ctx.num_commands() == 0
	ctx.matrix_mode_projection()
	ctx.ortho(0, 16, 16, 0, -1, 1)
	ctx.c4b(255, 0, 0, 255)
	rewind_test_quad(ctx)
	assert ctx.num_vertices() == 6
	assert ctx.num_commands() == 1
	assert ctx.error() == .no_error
	assert ctx.render_cpu(16, 16, 0xffffffff).pixels[2 * 16 + 2] == 0xff0000ff
}

fn test_recording_counters_include_expanded_vertices_and_control_commands() {
	ctx := rewind_test_context()
	assert ctx.num_vertices() == 0
	assert ctx.num_commands() == 0
	rewind_test_quad(ctx)
	rewind_test_quad(ctx)
	assert ctx.num_vertices() == 12
	assert ctx.num_commands() == 1
	ctx.viewport(0, 0, 16, 16, true)
	ctx.scissor_rect(0, 0, 16, 16, true)
	assert ctx.num_vertices() == 12
	assert ctx.num_commands() == 3
	ctx.render_cpu(16, 16, 0)
	assert ctx.num_vertices() == 12
	assert ctx.num_commands() == 3
	ctx.rewind()
	assert ctx.num_vertices() == 0
	assert ctx.num_commands() == 0
}

fn test_commit_rebuilds_uniforms_without_resetting_drawing_state() {
	ctx := rewind_test_context()
	rewind_test_quad(ctx)
	expected := ctx.render_cpu(16, 16, 0xffffffff)
	assert expected.pixels[2 * 16 + 6] != 0xffffffff
	frame_id := ctx.st.frame_id
	commit_listener_fn(voidptr(ctx))
	assert ctx.st.frame_id == frame_id + 1
	assert ctx.num_vertices() == 0
	assert ctx.num_commands() == 0
	rewind_test_quad(ctx)
	assert ctx.render_cpu(16, 16, 0xffffffff).pixels == expected.pixels
}

// hlsl_vs_source returns the HLSL vertex shader source from shaders.v.
fn hlsl_vs_source() string {
	src := os.read_file(os.join_path(@DIR, 'shaders.v')) or { panic(err) }.replace('\r\n', '\n')
	return src.all_after('const hlsl_vs = r"').all_before('"\n\nconst hlsl_fs')
}

// test_hlsl_vertex_shader_multiplies_vector_by_matrix guards the D3D11 vertex
// shader against transposing the GLSL-style column-major matrices: HLSL's
// matrix constructor fills rows, so the matrix built from vs_params is the
// transpose of the GLSL matrix and the vector has to be the left mul operand.
fn test_hlsl_vertex_shader_multiplies_vector_by_matrix() {
	hlsl := hlsl_vs_source()
	assert hlsl.contains('mul(float4(inp.position, 1.0), mvp)')
	assert hlsl.contains('mul(float4(inp.texcoord0, 0.0, 1.0), tm)')
	assert !hlsl.contains('mul(mvp, float4(inp.position')
	assert !hlsl.contains('mul(tm, float4(inp.texcoord0')
}
