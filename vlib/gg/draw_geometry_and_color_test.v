// vtest build: !musl? && !self_ubuntu_musl_ci? // gg needs host X11/GL headers
module gg

import math
import gg.render

const geometry_clear = u32(0xffffffff)
const geometry_scales = [f32(1), 2]!

fn geometry_context(scale f32) &Context {
	ctx := &Context{
		scale: scale
		r:     render.new_context(max_vertices: 1024, max_commands: 16)
	}
	ctx.r.defaults()
	ctx.r.matrix_mode_projection()
	ctx.r.ortho(0, 128, 128, 0, -1, 1)
	ctx.r.matrix_mode_modelview()
	return ctx
}

fn geometry_bounds(frame render.Frame) (int, int, int, int) {
	mut left, mut top := frame.width, frame.height
	mut right, mut bottom := -1, -1
	for y in 0 .. frame.height {
		for x in 0 .. frame.width {
			if frame.pixels[y * frame.width + x] != geometry_clear {
				left = math.min(left, x)
				top = math.min(top, y)
				right = math.max(right, x)
				bottom = math.max(bottom, y)
			}
		}
	}
	assert right >= left && bottom >= top, 'drawing must emit visible geometry'
	return left, top, right, bottom
}

fn test_configured_lines_record_their_nonzero_endpoints_and_scale() {
	for scale in geometry_scales {
		for points in [[f32(10), 20, 30, 20]!, [f32(30), 20, 10, 20]!, [f32(10), 20, 10, 40]!,
			[f32(10), 40, 10, 20]!, [f32(10), 20, 30, 40]!, [f32(30), 40, 10, 20]!]! {
			ctx := geometry_context(scale)
			ctx.draw_line_with_config(points[0], points[1], points[2], points[3],
				color:     red
				thickness: 2
			)
			frame := ctx.r.render_cpu(128, 128, geometry_clear)
			left, top, right, bottom := geometry_bounds(frame)
			dx, dy := points[2] - points[0], points[3] - points[1]
			length := math.sqrtf(dx * dx + dy * dy)
			// The lower edge is offset perpendicular to the directed segment.
			ox, oy := -dy / length * 2, dx / length * 2
			min_x := math.min(math.min(points[0], points[2]), math.min(points[0] + ox, points[2] + ox))
			max_x := math.max(math.max(points[0], points[2]), math.max(points[0] + ox, points[2] + ox))
			min_y := math.min(math.min(points[1], points[3]), math.min(points[1] + oy, points[3] + oy))
			max_y := math.max(math.max(points[1], points[3]), math.max(points[1] + oy, points[3] + oy))
			assert math.abs(f32(left) - min_x * scale) <= 1
			assert math.abs(f32(right + 1) - max_x * scale) <= 1
			assert math.abs(f32(top) - min_y * scale) <= 1
			assert math.abs(f32(bottom + 1) - max_y * scale) <= 1
			assert frame.pixels[0] == geometry_clear
			assert ctx.r.error() == .no_error
		}
	}
}

const dash_sample_x = [11, 17, 23, 29]!
const gap_sample_x = [14, 20, 26, 30]!

fn test_configured_dash_clipping_and_dot_spacing_scale() {
	for scale in geometry_scales {
		ctx := geometry_context(scale)
		ctx.draw_line_with_config(10, 20, 30, 20, color: red, thickness: 1, line_type: .dashed)
		frame := ctx.r.render_cpu(128, 128, geometry_clear)
		left, top, right, bottom := geometry_bounds(frame)
		assert left == int(10 * scale)
		assert top == int(20 * scale)
		assert right == int(30 * scale) - 1
		assert bottom == int(21 * scale) - 1
		for x in dash_sample_x {
			assert frame.pixels[int(20 * scale) * 128 + int(f32(x) * scale)] != geometry_clear
		}
		for x in gap_sample_x {
			assert frame.pixels[int(20 * scale) * 128 + int(f32(x) * scale)] == geometry_clear
		}
		dots := geometry_context(scale)
		dots.draw_line_with_config(10, 20, 20, 20, color: red, thickness: 1, line_type: .dotted)
		dotted := dots.r.render_cpu(128, 128, geometry_clear)
		for offset in 0 .. 10 {
			pixel := dotted.pixels[int(20 * scale) * 128 + int(f32(10 + offset) * scale)]
			assert (pixel != geometry_clear) == (offset % 3 == 0)
		}
	}
}

fn test_all_ellipse_variants_record_scaled_extents() {
	for scale in geometry_scales {
		for kind in 0 .. 6 {
			ctx := geometry_context(scale)
			match kind {
				0 { ctx.draw_ellipse_empty(30, 30, 10, 6, red) }
				1 { ctx.draw_ellipse_thick(30, 30, 10, 6, 2, red) }
				2 { ctx.draw_ellipse_filled(30, 30, 10, 6, red) }
				3 { ctx.draw_ellipse_empty_rotate(30, 30, 10, 6, f32(math.pi / 2), red) }
				4 { ctx.draw_ellipse_thick_rotate(30, 30, 10, 6, 2, f32(math.pi / 2), red) }
				else { ctx.draw_ellipse_filled_rotate(30, 30, 10, 6, f32(math.pi / 2), red) }
			}
			frame := ctx.r.render_cpu(128, 128, geometry_clear)
			left, top, right, bottom := geometry_bounds(frame)
			extra := if kind % 3 == 1 { f32(1) } else { f32(0) }
			rx := (if kind < 3 { f32(10) } else { f32(6) }) + extra
			ry := (if kind < 3 { f32(6) } else { f32(10) }) + extra
			assert math.abs(f32(left) - (30 - rx) * scale) <= 1
			assert math.abs(f32(right) - (30 + rx) * scale) <= 1
			assert math.abs(f32(top) - (30 - ry) * scale) <= 1
			assert math.abs(f32(bottom) - (30 + ry) * scale) <= 1
			assert ctx.r.error() == .no_error
		}
	}
}

const dash_directions = [false, true]!
const diagonal_sample_distances = [f32(3), 9, 15, 21, 27, 31]!

fn test_configured_diagonal_dashes_preserve_their_direction_and_gaps() {
	for scale in geometry_scales {
		for reversed in dash_directions {
			x := if reversed { f32(30) } else { f32(10) }
			y := x + 10
			direction := if reversed { f32(-1) } else { f32(1) }
			unit := direction / math.sqrtf(2)
			ctx := geometry_context(scale)
			ctx.draw_line_with_config(x, y, x + direction * 20, y + direction * 20,
				color:     red
				thickness: 2
				line_type: .dashed
			)
			frame := ctx.r.render_cpu(128, 128, geometry_clear)
			for distance in diagonal_sample_distances {
				// Sample the center of the two-pixel strip, away from quad edges.
				px := int(math.floorf((x + unit * distance - unit) * scale))
				py := int(math.floorf((y + unit * distance + unit) * scale))
				assert (frame.pixels[py * 128 + px] != geometry_clear) == (int(distance) % 12 == 3 && distance < 29)
			}
			assert frame.pixels[0] == geometry_clear
			assert ctx.r.error() == .no_error
		}
	}
}

fn filled_rect_samples() []DrawRectParams {
	return [
		DrawRectParams{ x: 47, y: 50, w: 1, h: 200, color: red },
		DrawRectParams{ x: 50, y: 50, w: 1, h: 200, color: red },
		DrawRectParams{ x: 55, y: 50, w: 100, h: 1, color: blue },
		DrawRectParams{ x: 55, y: 53, w: 100, h: 1, color: blue },
		DrawRectParams{ x: 47, y: 53, w: 1, h: 1, color: red },
	]
}

fn filled_rect_frame(scale f32, batched bool, rects []DrawRectParams, clip ?DrawRectParams) render.Frame {
	return filled_rect_frame_sized(scale, batched, rects, clip, Size{160, 260})
}

fn filled_rect_frame_sized(scale f32, batched bool, rects []DrawRectParams, clip ?DrawRectParams,
	logical_size Size) render.Frame {
	r := render.new_context(max_vertices: 32, max_commands: 8)
	defer {
		r.destroy()
	}
	width := int(logical_size.width * scale)
	height := int(logical_size.height * scale)
	r.matrix_mode_projection()
	r.ortho(0, f32(width), f32(height), 0, -1, 1)
	ctx := Context{
		r:     r
		scale: scale
	}
	if rect := clip {
		ctx.scissor_rect(int(rect.x), int(rect.y), int(rect.w), int(rect.h))
	}
	if batched {
		r.begin_quads()
	}
	for rect in rects {
		if batched {
			ctx.draw_rect_filled_no_context(rect.x, rect.y, rect.w, rect.h, rect.color)
		} else {
			ctx.draw_rect_filled(rect.x, rect.y, rect.w, rect.h, rect.color)
		}
	}
	if batched {
		r.end()
	}
	return r.render_cpu(width, height, 0)
}

fn filled_rect_coverage_matches(a render.Frame, b render.Frame) bool {
	if a.width != b.width || a.height != b.height {
		return false
	}
	for i, pixel in a.pixels {
		if (pixel == 0) != (b.pixels[i] == 0) {
			return false
		}
	}
	return true
}

const filled_rect_scales = [f32(0.75), 1, 1.25, 1.5, 1.75, 2, 2.5]!
const filled_rect_batch_modes = [false, true]!
const filled_rect_clip_modes = [false, true]!

fn test_one_pixel_filled_rectangles_have_position_independent_thickness() {
	samples := filled_rect_samples()
	for scale in filled_rect_scales {
		for batched in filled_rect_batch_modes {
			frame := filled_rect_frame(scale, batched, samples[..4], none)
			expected := int(math.round(scale))
			for x in [47, 50] {
				mut count := 0
				for px in int((x - 1) * scale) .. int((x + 2) * scale) {
					if frame.pixels[int(100 * scale) * frame.width + px] != 0 {
						count++
					}
				}
				assert count == expected, 'vertical rectangle: scale=${scale}, x=${x}, batched=${batched}, thickness=${count}'
			}
			for y in [50, 53] {
				mut count := 0
				for py in int((y - 1) * scale) .. int((y + 2) * scale) {
					if frame.pixels[py * frame.width + int(100 * scale)] != 0 {
						count++
					}
				}
				assert count == expected, 'horizontal rectangle: scale=${scale}, y=${y}, batched=${batched}, thickness=${count}'
			}
		}
	}
}

fn test_one_pixel_filled_rectangles_fit_matching_logical_scissors() {
	samples := filled_rect_samples()
	for scale in filled_rect_scales {
		for batched in filled_rect_batch_modes {
			for rect in samples {
				unclipped := filled_rect_frame(scale, batched, [rect], none)
				clipped := filled_rect_frame(scale, batched, [rect], rect)
				matches := filled_rect_coverage_matches(clipped, unclipped)
				assert matches, 'scissor changed rectangle coverage: scale=${scale}, rect=${rect}, batched=${batched}'
			}
		}
	}
}

fn test_one_pixel_filled_rectangles_preserve_coverage_when_extents_are_reversed() {
	samples := filled_rect_samples()
	for scale in filled_rect_scales {
		for batched in filled_rect_batch_modes {
			for rect in samples {
				reference := filled_rect_frame(scale, batched, [rect], none)
				// Reverse each axis separately, then both axes together.
				for axes in [1, 2, 3] {
					reversed := DrawRectParams{
						...rect
						x: if axes & 1 != 0 { rect.x + rect.w } else { rect.x }
						y: if axes & 2 != 0 { rect.y + rect.h } else { rect.y }
						w: if axes & 1 != 0 { -rect.w } else { rect.w }
						h: if axes & 2 != 0 { -rect.h } else { rect.h }
					}
					for clipped in filled_rect_clip_modes {
						frame := if clipped {
							filled_rect_frame(scale, batched, [reversed], rect)
						} else {
							filled_rect_frame(scale, batched, [reversed], none)
						}
						matches := filled_rect_coverage_matches(frame, reference)
						assert matches, 'reversing an extent changed coverage: scale=${scale}, rect=${reversed}, batched=${batched}, clipped=${clipped}'
					}
				}
			}
		}
	}
}

fn test_scissors_enclose_fractional_edges() {
	rect := DrawRectParams{ x: 40, y: 40, w: 40, h: 40, color: red }
	clip := DrawRectParams{ x: 47, y: 50, w: 2, h: 2 }
	for batched in filled_rect_batch_modes {
		frame := filled_rect_frame(1.5, batched, [rect], clip)
		for y in 0 .. frame.height {
			for x in 0 .. frame.width {
				covered := frame.pixels[y * frame.width + x] != 0
				assert covered == (x >= 70 && x < 74 && y >= 75 && y < 78)
			}
		}
	}
}

fn test_scissors_with_nonpositive_dimensions_remain_empty() {
	rect := DrawRectParams{ x: 40, y: 40, w: 40, h: 40, color: red }
	for scale in [f32(0.75), 1, 1.5, 2.5]! {
		for batched in filled_rect_batch_modes {
			for size in [0, -1] {
				for horizontal in [false, true] {
					clip := DrawRectParams{
						x: 47
						y: 53
						w: if horizontal { 20 } else { size }
						h: if horizontal { size } else { 20 }
					}
					frame := filled_rect_frame(scale, batched, [rect], clip)
					assert frame.pixels.all(it == 0)
				}
			}
		}
	}
}

fn test_one_pixel_filled_rectangles_keep_full_thickness_at_framebuffer_edges() {
	edges := [
		DrawRectParams{ x: 0, y: 10, w: 1, h: 20, color: red },
		DrawRectParams{ x: 99, y: 10, w: 1, h: 20, color: red },
		DrawRectParams{ x: 10, y: 0, w: 20, h: 1, color: blue },
		DrawRectParams{ x: 10, y: 99, w: 20, h: 1, color: blue },
		DrawRectParams{ x: 99, y: 99, w: 1, h: 1, color: red },
	]!
	mut rects := []DrawRectParams{len: edges.len}
	for scale in filled_rect_scales {
		thickness := int(math.round(scale))
		for batched in filled_rect_batch_modes {
			for axes in 0 .. 4 {
				for i, rect in edges {
					rects[i] = DrawRectParams{
						...rect
						x: if axes & 1 != 0 { rect.x + rect.w } else { rect.x }
						y: if axes & 2 != 0 { rect.y + rect.h } else { rect.y }
						w: if axes & 1 != 0 { -rect.w } else { rect.w }
						h: if axes & 2 != 0 { -rect.h } else { rect.h }
					}
				}
				for clipped in filled_rect_clip_modes {
					frame := if clipped {
						filled_rect_frame_sized(scale, batched, rects,
							DrawRectParams{ w: 100, h: 100 }, Size{100, 100})
					} else {
						filled_rect_frame_sized(scale, batched, rects, none, Size{100, 100})
					}
					case := 'scale=${scale}, batched=${batched}, axes=${axes}, clipped=${clipped}'
					for x in 0 .. frame.width {
						covered := frame.pixels[int(20 * scale) * frame.width + x] != 0
						assert covered == (x < thickness || x >= frame.width - thickness), 'vertical border: x=${x}, ${case}'
					}
					for y in 0 .. frame.height {
						covered := frame.pixels[y * frame.width + int(20 * scale)] != 0
						assert covered == (y < thickness || y >= frame.height - thickness), 'horizontal border: y=${y}, ${case}'
					}
					for y in frame.height - thickness .. frame.height {
						for x in frame.width - thickness .. frame.width {
							assert frame.pixels[y * frame.width + x] != 0, 'bottom-right corner: x=${x}, y=${y}, ${case}'
						}
					}
				}
			}
		}
	}
}

fn test_radius_to_segments_swapped_entries_are_monotonic() {
	// The r=7/r=8 entries were swapped (13, 10), which made the segment
	// count dip as the radius grew. The table must not dip there.
	assert radius_to_segments(7) == 10
	assert radius_to_segments(8) == 13
}

fn test_radius_to_segments_non_positive_radius_yields_no_segments() {
	// draw_circle_empty guards on `segments <= 0`, so a zero or negative
	// radius must map to zero (or fewer) segments, never a divisor.
	assert radius_to_segments(0) <= 0
	assert radius_to_segments(-2.5) <= 0
}

fn test_pixel_scissor_preserves_empty_clips_at_fractional_origins() {
	assert pixel_scissor_rect(1, 1, 0, 2, 1.5) == PixelScissorRect{}
	assert pixel_scissor_rect(1, 1, 2, 0, 1.5) == PixelScissorRect{}
	assert pixel_scissor_rect(1, 1, -1, 2, 1.5) == PixelScissorRect{}
	assert pixel_scissor_rect(1, 1, 2, -1, 1.5) == PixelScissorRect{}
	assert pixel_scissor_rect(1, 1, 0, 0, 1.5) == PixelScissorRect{}
}

fn test_pixel_scissor_rounds_positive_subpixel_clip_outward() {
	assert pixel_scissor_rect(1, 1, 0.1, 0.1, 1.5) == PixelScissorRect{
		x:      1
		y:      1
		width:  1
		height: 1
	}
}

fn test_pixel_scissor_uses_fractional_window_edges() {
	menu_top := 26.0
	clip := pixel_scissor_rect(0, menu_top, 958.0 / 1.5, 1078.0 / 1.5 - menu_top, 1.5)
	assert clip == PixelScissorRect{
		x:      0
		y:      39
		width:  958
		height: 1039
	}
}

fn test_pixel_scissor_rounds_fractional_edges_outward() {
	clip := pixel_scissor_rect(447.1, 718.1, 958.0 / 1.5 - 447.1, 1078.0 / 1.5 - 718.1,
		1.5)
	assert clip == PixelScissorRect{
		x:      670
		y:      1077
		width:  288
		height: 1
	}
}

fn test_hex_uses_the_lower_three_bytes_and_ignores_the_top_one() {
	c := hex(0x11223344)
	// only the low 24 bits are split into r,g,b; the top byte is discarded
	assert c.r == 0x22
	assert c.g == 0x33
	assert c.b == 0x44
	// and alpha is left at the struct default rather than taken from the top byte
	assert c.a == 255
	assert hex(0xff000000) == black
	assert hex(0x00ff0000) == red
}

fn test_frgb_and_frgba_truncate_toward_zero() {
	assert frgb(1.0, 1.0, 1.0) == white
	assert frgb(0.0, 0.0, 0.0) == Color{
		r: 0
		g: 0
		b: 0
		a: 255
	}
	// 0.5 * 255 is 127.5, and the u8 conversion truncates
	assert frgba(0.5, 0.5, 0.5, 1.0) == Color{
		r: 127
		g: 127
		b: 127
		a: 255
	}
	// frgb always forces alpha to fully opaque
	assert frgb(0.25, 0.5, 0.75).a == 255
}

fn test_frgba_clamps_out_of_range_inputs() {
	// inputs above 1.0 clamp to 255, inputs below 0.0 clamp to 0
	assert frgba(2.0, -1.0, 0.5, 1.5) == rgba(255, 0, 127, 255)
	assert frgba(-0.5, 2.5, 0.0, 1.0) == rgba(0, 255, 0, 255)
	assert frgb(1.5, -1.5, 0.5) == rgb(255, 0, 127)
	// NaN is treated as 0.0
	assert frgba(math.nan(), 0.5, 0.5, 1.0).r == 0
	// clamping works for f32 inputs too
	assert frgba(f32(2.0), f32(-1.0), f32(0.5), f32(1.0)) == rgba(255, 0, 127, 255)
}

fn test_the_generic_float_builders_accept_both_float_widths() {
	// 0.5 * 255 is exactly representable in both widths, so the f32 and f64
	// instantiations land on the same bytes
	narrow := frgb(f32(0.5), f32(0.5), f32(0.5))
	wide := frgb(0.5, 0.5, 0.5)
	assert narrow == wide
	assert narrow.r == 127
	// frgba keeps the alpha the caller asked for, so it differs from frgb there
	half := frgba(f64(0.5), f64(0.5), f64(0.5), f64(0.5))
	assert half.r == narrow.r
	assert half.a == 127
	assert narrow.a == 255
}

fn test_color_str_is_the_struct_shape() {
	assert red.str() == 'Color{255, 0, 0, 255}'
	assert Color{}.str() == 'Color{0, 0, 0, 255}'
	assert Color{
		r: 1
		g: 2
		b: 3
		a: 4
	}.str() == 'Color{1, 2, 3, 4}'
}

fn test_to_css_string_keeps_the_channel_order() {
	assert red.to_css_string() == 'rgba(255,0,0,255)'
	assert Color{
		r: 1
		g: 2
		b: 3
		a: 4
	}.to_css_string() == 'rgba(1,2,3,4)'
	// the alpha channel is written even when it is the default
	assert white.to_css_string() == 'rgba(255,255,255,255)'
}
