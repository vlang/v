module canvas

import crypto.sha256
import os

$if macos {
	import sokol.gfx
}

fn test_approx_size_follows_skia() {
	// skgpu::GetApproxSize(): at least 16, powers of two up to 1024, then
	// also the midpoint between two powers of two.
	assert approx_size(1) == 16
	assert approx_size(16) == 16
	assert approx_size(38) == 64
	assert approx_size(54) == 64
	assert approx_size(1024) == 1024
	assert approx_size(1025) == 1536
	assert approx_size(1600) == 2048
}

fn test_post_translate_moves_the_translation() {
	m := post_translate(Matrix.values([f32(2), 0.5, 3, 0.25, 2, 4, 0, 0, 1]!), -4, -6)
	assert m.m == [f32(2), 0.5, -1, 0.25, 2, -2, 0, 0, 1]!
}

struct ImageShaderCase {
	step     RenderStep
	clipped  bool
	vertex   string
	fragment string
}

// The SHA-256 prefixes of the shaders gg uses to draw a restored layer. They
// started from Graphite's saveLayer() traces and add the alpha-mask color,
// document image filtering, YUV and color-transform uniforms.
const image_shader_cases = [
	ImageShaderCase{.cover_bounds, false, '3424eb312ab70b1e', '885b2bbd4f0731db'},
	ImageShaderCase{.analytic_rrect, false, '6a78ca53475e0d37', 'b305ff8db8297ab6'},
	ImageShaderCase{.analytic_rrect, true, 'c3a36d69caaf4286', '8a420cf05f0f4293'},
	ImageShaderCase{.cover_bounds, true, '7fcbb11be7ed469f', '08cce0752dd03b4e'},
	ImageShaderCase{.per_edge_aa_quad, false, '1a27f6b6b7c85c28', '287ec87d6dd67d32'},
]

fn test_image_shaders_match_graphite() {
	for c in image_shader_cases {
		vert, frag := solid_shader_sources(c.step, c.clipped)
		v, f := image_shader_sources(vert, frag, c.clipped)
		assert sha256.sum(v.bytes()).hex()[..16] == c.vertex, '${c.step} ${c.clipped}'
		assert sha256.sum(f.bytes()).hex()[..16] == c.fragment, '${c.step} ${c.clipped}'
	}
}

fn layer_scene_hash(mut ctx GpuContext, rotated bool) !string {
	mut s := ctx.new_surface(width: 64, height: 48)!
	defer {
		s.free()
	}
	s.clear(Color4f{})
	if rotated {
		s.set_matrix(Matrix.values([f32(0.8660254), -0.5, 20, 0.5, 0.8660254, -6, 0, 0, 1]!))
		s.clip_rrect(RRect.rect_radii(Rect.ltrb(4, 4, 40, 30), [Point{6, 6}, Point{6, 6}, Point{6, 6},
			Point{6, 6}]!), .intersect, true)!
		s.save_layer(none)!
		s.draw_rect(Rect.ltrb(0, 0, 64, 48), Paint{
			color:      Color4f{f32(0.9), f32(0.1), f32(0.1), 1}
			anti_alias: true
		})!
	} else {
		s.save_layer(none)!
		s.draw_rrect(RRect.rect_radii(Rect.ltrb(4.5, 4.5, 40.5, 30.5), [Point{6, 6}, Point{6, 6},
			Point{6, 6}, Point{6, 6}]!), Paint{
			color:      Color4f{f32(0.2), f32(0.4), f32(0.8), 1}
			anti_alias: true
		})!
	}
	s.restore()
	mut px := []u8{len: 64 * 48 * 4}
	s.read_pixels(px.data, 64 * 4)!
	return sha256.sum(px).hex()[..16]
}

// Graphite's pixels for a layer drawn back unclipped (the bounds renderer
// with the image shader), and for a layer under a rotated rrect clip (drawn
// back in a 4x MSAA pass through the clip's stencil).
fn test_layers_match_graphite_pixels() {
	// These oracle hashes were captured from Graphite on Metal.
	$if !macos {
		return
	}
	mut ctx := new_gpu_context() or {
		eprintln('skipping: ${err}')
		return
	}
	defer {
		ctx.free()
	}
	assert layer_scene_hash(mut ctx, false)! == '13893267e421a9e1'
	assert layer_scene_hash(mut ctx, true)! == '96a69c16c9ee468c'
}

// A fractional rectangular clip trims the restored image to an edge-AA quad.
// Graphite's bytes come from the fractional-layer scene in Vox's oracle.
fn test_fractional_layer_restore_matches_graphite_pixels() {
	$if !macos {
		return
	}
	mut ctx := new_gpu_context()!
	defer {
		ctx.free()
	}
	mut s := ctx.new_surface(width: 64, height: 48)!
	defer {
		s.free()
	}
	s.clear(Color4f{})
	s.clip_rect(Rect.ltrb(2.5, 2.25, 60.5, 44.75), .intersect, true)!
	s.save_layer(none)!
	s.draw_rect(Rect.ltrb(0, 0, 64, 48), Paint{
		color:      Color4f{f32(0.9), f32(0.1), f32(0.1), 1}
		anti_alias: true
	})!
	s.restore()
	// This must exercise the quad renderer, rather than a fallback path.
	assert s.draws.any(it.step == .per_edge_aa_quad)
	mut pixels := []u8{len: 64 * 48 * 4}
	s.read_pixels(pixels.data, 64 * 4)!
	assert sha256.sum(pixels).hex() == '7779e12274bb7dfbf6f6b16453ed7187db993420c79b51a01a84871f27cb8407'
}

fn test_per_edge_quad_shaders_match_graphite() {
	for c in [
		ImageShaderCase{.per_edge_aa_quad, false, '21204b5c2895ba41', '6a40e8d3e6ceeaae'},
		ImageShaderCase{.per_edge_aa_quad, true, 'c7c35201c9f99121', 'ce5a507b35487892'},
	] {
		vert, frag := solid_shader_sources(c.step, c.clipped)
		assert sha256.sum(vert.bytes()).hex()[..16] == c.vertex
		assert sha256.sum(frag.bytes()).hex()[..16] == c.fragment
	}
}

fn test_failed_layer_allocation_preserves_the_callers_save_and_matrix() {
	$if macos {
		mut desc := gfx.Desc{}
		desc.environment.metal.device = C.v_canvas_metal_device()
		desc.environment.defaults.color_format = .bgra8
		desc.environment.defaults.depth_format = .none
		desc.environment.defaults.sample_count = 1
		// The parent uses the only attachment slot, forcing the layer to fail.
		desc.attachments_pool_size = 1
		gfx.setup(&desc)
		defer { gfx.shutdown() }
		mut ctx := new_gpu_context()!
		defer { ctx.free() }
		mut s := ctx.new_surface(width: 8, height: 8)!
		defer { s.free() }
		s.save()
		s.set_matrix(Matrix.translate(4, 0))
		mut rejected := false
		s.save_layer(none) or {
			assert err.msg().contains('could not create the render target')
			rejected = true
		}
		assert rejected
		assert s.save_count == 1
		s.restore()
		s.draw_rect(Rect.ltrb(0, 0, 1, 1), Paint.rgba8(255, 0, 0, 255))!
		mut pixels := []u8{len: 8 * 8 * 4}
		s.read_pixels(pixels.data, 8 * 4)!
		assert pixels[2] == 255
		assert pixels[4 * 4 + 2] == 0
	}
}

fn sha_prefix(data []u8) string {
	return sha256.sum(data).hex()[..16]
}

struct GradientShaderCase {
	step     RenderStep
	clipped  bool
	shading  Shading
	vertex   string
	fragment string
}

// The SHA-256 prefixes of the shaders Skia Graphite (Chromium 155) compiles
// for dithered gradients on rects, rrects, convex path fills and strokes,
// with opaque and translucent paints, captured with a Metal trace. Stencil-and-cover fills cover with the
// cover-bounds shaders. Radial gradients differ from that trace: their shaders also
// handle concentric two-point conical gradients and the document gradient hole.
const gradient_shader_cases = [
	GradientShaderCase{.cover_bounds, false, .linear_4, '635a618cbe4139a4', 'be5d04eb806189e9'},
	GradientShaderCase{.cover_bounds, false, .linear_8, '052f9387d8fa7319', '4c187b0fb3b94f66'},
	GradientShaderCase{.cover_bounds, false, .radial_4, 'f92818b61e47cc73', '94ab4964f32b00ab'},
	GradientShaderCase{.cover_bounds, false, .radial_8, 'fcd711aa3e0c877a', 'cd9d89c891ba15d5'},
	GradientShaderCase{.cover_bounds, true, .linear_4, 'a17c17b73dddab56', 'fc21b0910446f37c'},
	GradientShaderCase{.cover_bounds, true, .linear_8, '808597bd14b5de3d', '02e19a5218a324d8'},
	GradientShaderCase{.cover_bounds, true, .radial_4, '322cc4a154e06030', 'faa255f9b2cc0746'},
	GradientShaderCase{.cover_bounds, true, .radial_8, '1d3664a24fd4e01c', '238ab56b40a5d788'},
	GradientShaderCase{.analytic_rrect, false, .linear_4, '6836bf9edf56603f', 'df4dc06ae0367328'},
	GradientShaderCase{.analytic_rrect, false, .linear_8, '2274c91edfffc37d', '32d5358d46b24d16'},
	GradientShaderCase{.analytic_rrect, false, .radial_4, '9d8ddcb7ebf36d2b', 'f787ab4563752e36'},
	GradientShaderCase{.analytic_rrect, false, .radial_8, 'b2fd4f848a845e43', '435a6a75aea95eaf'},
	GradientShaderCase{.analytic_rrect, true, .linear_4, 'ff779aff08c25dd2', '0e5f542abc287d07'},
	GradientShaderCase{.analytic_rrect, true, .linear_8, 'd6622548aa5918d5', '9fb3ec9fc0521b4f'},
	GradientShaderCase{.analytic_rrect, true, .radial_4, '92a4f3643c660d08', 'cfd97409f11820e5'},
	GradientShaderCase{.analytic_rrect, true, .radial_8, 'fcbccac3879c87ed', 'fc3fd676b6ce7c36'},
	GradientShaderCase{.wedges_shaded, false, .linear_4, '6e94f048af97772d', '07633829c11506f2'},
	GradientShaderCase{.wedges_shaded, false, .linear_8, '59002f4895da517a', 'c969c3ceec7dc5f0'},
	GradientShaderCase{.wedges_shaded, false, .radial_4, 'ec440dfafb8cc63a', '47639099cafcb188'},
	GradientShaderCase{.wedges_shaded, false, .radial_8, '47188c79a752fca9', '6718a26f24cbb46c'},
	GradientShaderCase{.wedges_shaded, true, .linear_4, '9eb92903ada80483', 'b1cba2b4a86567dc'},
	GradientShaderCase{.wedges_shaded, true, .linear_8, '39374615eaf8bc67', 'caccd4067ea447b9'},
	GradientShaderCase{.wedges_shaded, true, .radial_4, '969ebcb200dec8ee', '0627eb0c9e18097a'},
	GradientShaderCase{.wedges_shaded, true, .radial_8, 'dbad50cac3b6cfb0', '72b88703ad6a387d'},
	GradientShaderCase{.tessellate_strokes, false, .linear_4, 'cde4b7564d8bea1a', 'fa66760ffd4b5c41'},
	GradientShaderCase{.tessellate_strokes, false, .linear_8, '80b97845f7d004d7', '97cf4dbd751b8411'},
	GradientShaderCase{.tessellate_strokes, false, .radial_4, 'd66442c5cb779ccc', '32d1bba86f05de06'},
	GradientShaderCase{.tessellate_strokes, false, .radial_8, '85e3f8462339579a', 'b7443b23204f50b7'},
	GradientShaderCase{.tessellate_strokes, true, .linear_4, 'd15a6633e979d9df', 'e276f9a5546f4af9'},
	GradientShaderCase{.tessellate_strokes, true, .linear_8, 'c23798e7cf17c4e9', 'c13c4fdf579b5fee'},
	GradientShaderCase{.tessellate_strokes, true, .radial_4, '7f4f1f98eaf2f887', '3c360a01d9afe430'},
	GradientShaderCase{.tessellate_strokes, true, .radial_8, '4b13bc98dc76b141', 'f5edff824294b41b'},
	GradientShaderCase{.cover_bounds, false, .linear_4_alpha, 'f3b2e3e0db9f20dc', '7c47590e4ae91fc1'},
	GradientShaderCase{.cover_bounds, false, .linear_8_alpha, 'b3ef0200b6ae274d', '8253c119f2cba826'},
	GradientShaderCase{.cover_bounds, false, .radial_4_alpha, '4a74f4278110edf8', '5fda7ee2fbd9dc7b'},
	GradientShaderCase{.analytic_rrect, false, .linear_4_alpha, '7cebdcd470dd90ef', '1f84ec4cd32d6eb0'},
	GradientShaderCase{.analytic_rrect, false, .linear_8_alpha, '6a2fc7f5b08e5f79', '03fde2e8267d4173'},
	GradientShaderCase{.analytic_rrect, false, .radial_4_alpha, 'a1a6f76fbbf4b6ee', '8ccc8bb98b7bb6fc'},
	GradientShaderCase{.analytic_rrect, true, .linear_4_alpha, '9db4020d8a250189', 'b20050519a587e8c'},
	GradientShaderCase{.analytic_rrect, true, .linear_8_alpha, '6c99bc685a02cbfd', '6abd2db2bfb7ee0c'},
	GradientShaderCase{.analytic_rrect, true, .radial_4_alpha, 'cb86e61bf065fbb6', '04c52bd82bc78e2c'},
	GradientShaderCase{.wedges_shaded, false, .linear_4_alpha, '609e2f67b4082a32', 'dadb4bacfa2b9964'},
	GradientShaderCase{.wedges_shaded, false, .linear_8_alpha, '5724497f41526540', '7511e4d812ee1686'},
	GradientShaderCase{.wedges_shaded, false, .radial_4_alpha, '143e8415895d87bb', '85be5a6da004ddfb'},
	GradientShaderCase{.wedges_shaded, true, .linear_4_alpha, '279aaa44b8dd04bd', '5f37c37721bed730'},
	GradientShaderCase{.wedges_shaded, true, .linear_8_alpha, '1013a8ea696ff2d6', '7441be65d7f0bac3'},
	GradientShaderCase{.wedges_shaded, true, .radial_4_alpha, '1cf3a16be2c29ab9', 'c458bf066cd387a2'},
	GradientShaderCase{.tessellate_strokes, false, .linear_4_alpha, 'a910870eb0b3bce5', 'cc37761069a95731'},
	GradientShaderCase{.tessellate_strokes, false, .linear_8_alpha, 'fefdac84fdd0075b', '12ebb6ce81164c20'},
	GradientShaderCase{.tessellate_strokes, false, .radial_4_alpha, '1de43533b53fb62c', 'c553650990fef1e6'},
	GradientShaderCase{.tessellate_strokes, true, .linear_4_alpha, '766201b36f27afac', '1fa2e896daafad8e'},
	GradientShaderCase{.tessellate_strokes, true, .linear_8_alpha, '76f810b8d7a2f36a', '1e3d03fda237ae0f'},
	GradientShaderCase{.tessellate_strokes, true, .radial_4_alpha, 'c7fe78c4c47dcc69', 'bd6a587def673422'},
]

fn test_gradient_shaders_match_graphite() {
	for c in gradient_shader_cases {
		vert, frag := solid_shader_sources(c.step, c.clipped)
		v := gradient_vertex_source(vert, c.step, c.shading, c.clipped)
		f := gradient_fragment_source(frag, c.shading, c.clipped)
		assert sha_prefix(v.bytes()) == c.vertex, '${c.step} ${c.clipped} ${c.shading} vertex'
		assert sha_prefix(f.bytes()) == c.fragment, '${c.step} ${c.clipped} ${c.shading} fragment'
	}
}

fn test_gradient_uniform_sizes_follow_the_struct_layout() {
	// The gradient, the analytic clip, then the step's transform.
	assert step_uniform_size(.cover_bounds, false, .linear_4) == 144
	assert step_uniform_size(.analytic_rrect, true, .radial_8) == 272
	assert step_uniform_size(.wedges_shaded, false, .linear_4) == 208
	assert step_uniform_size(.tessellate_strokes, true, .linear_4) == 224
	// A translucent paint's color follows `mode`.
	assert step_uniform_size(.cover_bounds, false, .linear_4_alpha) == 160
	assert step_uniform_size(.analytic_rrect, true, .radial_8_alpha) == 288
}

// Graphite's uniforms for the linear gradient above with a paint alpha of 0.5.
fn test_translucent_gradient_uniforms_match_graphite() {
	_, u := Paint{
		color:    Color4f{0, 0, 0, 0.5}
		dither:   true
		gradient: Gradient{
			kind:      .linear
			p0:        Point{4, 4}
			p1:        Point{60, 40}
			colors:    three_stops
			positions: [f32(0), 0.5, 1]
		}
	}.shading()!
	assert uniform_hex(.linear_4_alpha, u) == 'a0044f3c421505bc4215053ca0044f3cf10caabdbdde93bc00000000000000000000803f00000000000000000000803f000000000000803f000000000000803f00000000000000000000803f0000803f00000000000000000000803f0000803f000000000000003f0000803f0000803f0000000000000000000000000000803f0000000000000000000000000000003f8180803b000000000000000000000000'
	assert !u.opaque
}

fn test_dither_lut_matches_graphite_upload() {
	assert sha_prefix(dither_lut()) == 'ff021e7e555b39d7'
}

fn uniform_hex(shading Shading, u GradientUniforms) string {
	mut floats := []f32{}
	u.serialize(shading, mut floats)
	mut bytes := []u8{}
	for f in floats {
		bits := math_f32_bits(f)
		bytes << u8(bits)
		bytes << u8(bits >> 8)
		bytes << u8(bits >> 16)
		bytes << u8(bits >> 24)
	}
	return bytes.hex()
}

const three_stops = [Color4f{1, 0, 0, 1}, Color4f{0, 1, 0, 1}, Color4f{0, 0, 1, 1}]
const six_stops = [Color4f{1, 0, 0, 1}, Color4f{1, 1, 0, 1}, Color4f{0, 1, 0, 1}, Color4f{0, 1, 1, 1},
	Color4f{0, 0, 1, 1}, Color4f{1, 0, 1, 1}]

// The uniform data Graphite writes for the same gradients (Metal trace).
fn test_gradient_uniforms_match_graphite() {
	for premul in [false, true] {
		shading, u := gradient_uniforms(Gradient{
			kind:      .linear
			p0:        Point{4, 4}
			p1:        Point{60, 40}
			colors:    three_stops
			positions: [f32(0), 0.5, 1]
			premul:    premul
		})!
		assert shading == .linear_4
		assert u.opaque
		expected := if premul {
			'a0044f3c421505bc4215053ca0044f3cf10caabdbdde93bc00000000000000000000803f00000000000000000000803f000000000000803f000000000000803f00000000000000000000803f0000803f00000000000000000000803f0000803f000000000000003f0000803f0000803f000000000000000001000000000000008180803b000000000000000000000000'
		} else {
			'a0044f3c421505bc4215053ca0044f3cf10caabdbdde93bc00000000000000000000803f00000000000000000000803f000000000000803f000000000000803f00000000000000000000803f0000803f00000000000000000000803f0000803f000000000000003f0000803f0000803f0000000000000000000000000000803f8180803b000000000000000000000000'
		}
		assert uniform_hex(shading, u) == expected
	}
	shading, u := gradient_uniforms(Gradient{
		kind:      .radial
		p0:        Point{32, 24}
		radius:    30
		colors:    six_stops
		positions: [f32(0), 0.2, 0.4, 0.6, 0.8, 1]
	})!
	assert shading == .radial_8
	assert uniform_hex(shading, u) == '8988083d00000000000000008988083d898888bfcecc4cbf00000000000000000000803f00000000000000000000803f0000803f0000803f000000000000803f000000000000803f000000000000803f000000000000803f0000803f0000803f00000000000000000000803f0000803f0000803f000000000000803f0000803f0000803f000000000000803f0000803f0000803f000000000000803f0000803f00000000cdcc4c3ecdcccc3e9a99193fcdcc4c3f0000803f0000803f0000803f0000000000000000000000000000803f8180803b000000000000000000000000'
}

fn test_gradient_stops_follow_skia() {
	// Implicit end stops are added and evenly spaced positions dropped.
	mut colors, mut positions, opaque := gradient_stops(Gradient{
		colors:    [Color4f{1, 0, 0, 1}, Color4f{0, 0, 1, f32(0.5)}]
		positions: [f32(0.25), 0.75]
	})
	assert colors.len == 4
	assert positions == [f32(0), 0.25, 0.75, 1]
	assert !opaque
	colors, positions, _ = gradient_stops(Gradient{
		colors:    three_stops
		positions: [f32(0), 0.5, 1]
	})
	assert colors.len == 3
	assert positions.len == 0
	// Runs of equal positions keep their outer stops; positions are pinned.
	colors, positions, _ = gradient_stops(Gradient{
		colors:    [Color4f{1, 0, 0, 1}, Color4f{0, 1, 0, 1}, Color4f{0, 0, 1, 1}, Color4f{1, 1, 1, 1}]
		positions: [f32(0), 0.3, 0.3, 0.2]
	})
	assert positions == [f32(0), 0.3, 0.3, 1]
	assert colors[3] == Color4f{1, 1, 1, 1}
}

fn test_degenerate_gradients_are_unsupported() {
	gradient_uniforms(Gradient{
		kind:   .linear
		p0:     Point{4, 4}
		p1:     Point{4, 4}
		colors: three_stops
	}) or { return }
	assert false
}

struct GlslShaderCase {
	name     string
	step     RenderStep
	clipped  bool
	shading  Shading
	vertex   string
	fragment string
}

fn glsl_shader_cases() []GlslShaderCase {
	mut cases := []GlslShaderCase{}
	for step in [RenderStep.analytic_rrect, .cover_bounds, .stencil_wedges_winding,
		.stencil_wedges_even_odd, .cover_fill, .convex_wedges, .wedges_shaded, .tessellate_strokes,
		.cover_inverse_clip, .cover_clip, .cover_inverse_fill, .per_edge_aa_quad] {
		for clipped in [false, true] {
			for shading in [Shading.solid, .linear_4, .linear_8, .radial_4, .radial_8, .linear_4_alpha,
				.linear_8_alpha, .radial_4_alpha, .radial_8_alpha, .image] {
				if !writes_color(step) && (clipped || shading != .solid) { continue }
				// Layers are restored as rectangular geometry, never as paths.
				if shading == .image && step !in [.cover_bounds, .analytic_rrect, .per_edge_aa_quad] {
					continue
				}
				mut vs, mut fs := solid_shader_sources(step, clipped)
				if shading == .image {
					vs, fs = image_shader_sources(vs, fs, clipped)
				} else if shading.is_gradient() {
					vs = gradient_vertex_source(vs, step, shading, clipped)
					fs = gradient_fragment_source(fs, shading, clipped)
				}
				cases << GlslShaderCase{'${step}_${clipped}_${shading}', step, clipped, shading, vs, fs}
			}
		}
	}
	return cases
}

fn test_glsl_all_canvas_variants_preserve_packed_uniform_layouts() {
	for c in glsl_shader_cases() {
		vs := glsl_shader_source(c.vertex, true)!
		assert vs.starts_with('#version 430 core\n'), c.name
		assert vs.contains('gl_Position.z = 2.0 * gl_Position.z - gl_Position.w;'), c.name
		if has_uniforms(c.step) {
			assert glsl_paint_uniform_size(c.vertex)! == step_uniform_size(c.step, c.clipped, c.shading), c.name
			assert vs.contains('layout(std430, binding = 0)'), c.name
		} else {
			assert glsl_paint_uniform_size(c.vertex)! == 0, c.name
		}
		if writes_color(c.step) {
			fs := glsl_shader_source(c.fragment, false)!
			assert glsl_paint_uniform_size(c.fragment)! == step_uniform_size(c.step, c.clipped, c.shading), c.name
			assert fs.contains('layout(std430, binding = 8)'), c.name
			assert !fs.contains('gl_Position'), c.name
			if c.shading != .solid {
				assert fs.contains('uniform sampler2D canvas_texture;'), c.name
			}
		}
	}
}

// Run the independent GLSL frontend when installed. Linux canvas CI requires
// it explicitly, while ordinary canvas unit tests do not need a GPU SDK.
fn test_glsl_all_canvas_variants_compile_and_link() {
	validator := os.find_abs_path_of_executable('glslangValidator') or {
		assert os.getenv('V_CANVAS_REQUIRE_GLSLANG') != '1', 'glslangValidator is required by Linux canvas CI'
		return
	}
	dir := os.join_path(os.temp_dir(), 'v_canvas_glsl_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	for c in glsl_shader_cases() {
		vert := os.join_path(dir, '${c.name}.vert')
		frag := os.join_path(dir, '${c.name}.frag')
		os.write_file(vert, glsl_shader_source(c.vertex, true)!)!
		os.write_file(frag, if writes_color(c.step) {
			glsl_shader_source(c.fragment, false)!
		} else {
			glsl_depth_fragment_source
		})!
		result := os.exec([validator, '-l', '-q', '--reflect-all-block-variables', vert, frag])
		assert result.exit_code == 0, '${c.name}: ${result.output}'
		// Compare the independent frontend's actual std430 record strides
		// with the bytes uploaded by the canvas, not just our layout parser.
		mut reflected := 0
		for line in result.output.split_into_lines() {
			if !line.contains('topLevelArrayStride ') { continue }
			stride := line.all_after('topLevelArrayStride ').all_before(',').int()
			assert stride == step_uniform_size(c.step, c.clipped, c.shading), '${c.name}: ${line}'
			reflected++
		}
		assert (reflected > 0) == has_uniforms(c.step), c.name
	}
	vs, fs := glsl_load_msaa_sources()
	vert := os.join_path(dir, 'load_msaa.vert')
	frag := os.join_path(dir, 'load_msaa.frag')
	os.write_file(vert, vs)!
	os.write_file(frag, fs)!
	result := os.exec([validator, '-l', vert, frag])
	assert result.exit_code == 0, result.output
}

fn test_glsl_rejects_unsupported_storage_and_interface_changes() {
	vs, _ := solid_shader_sources(.analytic_rrect, false)
	for invalid in [vs.replace('float4 color_1;', 'half4 color_1;'),
		vs.replace('float4 color_1;', 'float3 color_1;'),
		vs.replace('float4 color_1;', 'float4 color_1 [[align(32)]];'),
		vs.replace('#include <metal_stdlib>', '#include <unsupported_shader_header>'),
		vs.replace('[[attribute(0)]]', '[[unsupported_attribute(0)]]'),
		vs.replace('[[user(locn0) center_no_perspective]]', '[[user(locn0) unsupported_interpolation]]'),
		vs.replace('thread float2&', 'thread float3&')] {
		if _ := glsl_shader_source(invalid, true) {
			assert false, 'unsupported shader source was accepted'
		} else {
			assert err.msg().contains('unsupported'), err.msg()
		}
	}
}

fn test_glsl_vector_relations_preserve_componentwise_comparisons() {
	assert glsl_vector_comparisons('all((a.xy <= b.zw)) && any(a != b)')! == 'all(lessThanEqual(a.xy, b.zw)) && any(notEqual(a, b))'
	assert glsl_vector_comparisons('select(vec2(x), y, (z >= vec2(-0.5)))')! == 'mix(vec2(x), y, greaterThanEqual(z, vec2(-0.5)))'
}
