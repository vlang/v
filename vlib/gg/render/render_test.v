// vtest build: !musl? && !self_ubuntu_musl_ci? // render imports Sokol, which needs X11/GL headers
module render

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
