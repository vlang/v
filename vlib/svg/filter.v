module svg

import image
import math

// FilterKind identifies an SVG filter primitive.
pub enum FilterKind {
	gaussian_blur
	color_matrix
	component_transfer
	composite
	blend
	offset
	flood
	merge
	morphology
	turbulence
	displacement_map
	convolve_matrix
	drop_shadow
	lighting
	unsupported
}

// FilterPrimitive is one primitive inside a filter graph.
pub struct FilterPrimitive {
pub:
	kind   FilterKind = .unsupported
	result string
	attrs  map[string]string
}

// Filter is a parsed <filter> element.
pub struct Filter {
pub mut:
	id         string
	x          f64 = -0.1
	y          f64 = -0.1
	w          f64 = 1.2
	h          f64 = 1.2
	primitives []FilterPrimitive
}

// parse_filter builds a Filter from a <filter> element.
pub fn parse_filter(e &Element) !Filter {
	mut f := Filter{ id: e.id() }
	f.x = attr_f(e, 'x', -0.1)
	f.y = attr_f(e, 'y', -0.1)
	f.w = attr_f(e, 'width', 1.2)
	f.h = attr_f(e, 'height', 1.2)
	for child in e.children {
		mut attrs := map[string]string{}
		for a in child.attrs {
			attrs[a.name] = a.value
		}
		f.primitives << FilterPrimitive{
			kind:   primitive_kind(child.tag)
			result: child.get_attr('result')
			attrs:  attrs
		}
	}
	return f
}

fn primitive_kind(tag string) FilterKind {
	return match tag {
		'feGaussianBlur' { FilterKind.gaussian_blur }
		'feColorMatrix' { FilterKind.color_matrix }
		'feComponentTransfer' { FilterKind.component_transfer }
		'feComposite' { FilterKind.composite }
		'feBlend' { FilterKind.blend }
		'feOffset' { FilterKind.offset }
		'feFlood' { FilterKind.flood }
		'feMerge' { FilterKind.merge }
		'feMorphology' { FilterKind.morphology }
		'feTurbulence' { FilterKind.turbulence }
		'feDisplacementMap' { FilterKind.displacement_map }
		'feConvolveMatrix' { FilterKind.convolve_matrix }
		'feDropShadow' { FilterKind.drop_shadow }
		'feDiffuseLighting', 'feSpecularLighting' { FilterKind.lighting }
		else { FilterKind.unsupported }
	}
}

// supported_filters lists primitives the rasterizer can execute.
pub fn supported_filters() []FilterKind {
	return [
		FilterKind.gaussian_blur
		FilterKind.color_matrix
		FilterKind.offset
		FilterKind.flood
		FilterKind.blend
		FilterKind.composite
		FilterKind.drop_shadow
	]
}

// filter_is_supported reports whether every primitive can be rasterized.
pub fn filter_is_supported(f Filter) bool {
	supported := supported_filters()
	for p in f.primitives {
		mut ok := false
		for k in supported {
			if p.kind == k {
				ok = true
				break
			}
		}
		if !ok {
			return false
		}
	}
	return true
}

// filter_region computes the filter region from the shape bounds and the
// filter's x/y/width/height, which are fractions of the bounding box
// (objectBoundingBox, the default filterUnits).
fn filter_region(f Filter, bounds Rect) Rect {
	bw := if bounds.w > 0 { bounds.w } else { 1 }
	bh := if bounds.h > 0 { bounds.h } else { 1 }
	return Rect{
		x: bounds.x + f.x * bw
		y: bounds.y + f.y * bh
		w: f.w * bw
		h: f.h * bh
	}
}

fn resolve_input(name string, sources map[string][]u8, prev []u8) []u8 {
	if name == '' {
		return prev
	}
	if buf := sources[name] {
		return buf
	}
	return prev
}

fn copy_buffer(mut img image.RGBA, buf []u8) {
	for i in 0 .. img.pix.len {
		img.pix[i] = buf[i]
	}
}

fn image_from_pix(pix []u8, w int, h int, stride int) image.RGBA {
	return image.RGBA{
		pix:    pix.clone()
		stride: stride
		rect:   image.rect(0, 0, w, h)
	}
}

fn clamp_u8(v f64) u8 {
	return u8(math.round(clamp_limits(v, 0, 255)))
}

// apply_filter executes the supported primitives of a filter on an image.
// A pixel is inside the region when its area overlaps the region by a positive amount.
// The filter region clips every primitive's output; named results and the
// SourceGraphic/SourceAlpha inputs are kept so blend/composite/drop-shadow
// can combine two images.
pub fn apply_filter(mut img image.RGBA, f Filter, bounds Rect) {
	w := img.rect.max.x
	h := img.rect.max.y
	if w <= 0 || h <= 0 {
		return
	}
	region := filter_region(f, bounds)
	clear_outside_region(mut img, region)
	mut sources := map[string][]u8{}
	sources['SourceGraphic'] = img.pix.clone()
	mut alpha_mask := img.pix.clone()
	for i := 3; i < alpha_mask.len; i += 4 {
		alpha_mask[i - 3] = 0
		alpha_mask[i - 2] = 0
		alpha_mask[i - 1] = 0
	}
	sources['SourceAlpha'] = alpha_mask
	mut prev := img.pix.clone()
	for p in f.primitives {
		in_buf := resolve_input(p.attrs['in'], sources, prev)
		in2_buf := if p.attrs['in2'] != '' {
			resolve_input(p.attrs['in2'], sources, sources['SourceGraphic'])
		} else {
			sources['SourceGraphic']
		}
		match p.kind {
			.gaussian_blur {
				copy_buffer(mut img, in_buf)
				std := parse_number(p.attrs['stdDeviation']) or { 1 }
				blur_image(mut img, region, int(math.max(1, std)))
			}
			.color_matrix {
				copy_buffer(mut img, in_buf)
				color_matrix_image(mut img, region, p.attrs['type'], p.attrs['values'])
			}
			.offset {
				copy_buffer(mut img, in_buf)
				dx := int(parse_number(p.attrs['dx']) or { 0 })
				dy := int(parse_number(p.attrs['dy']) or { 0 })
				offset_image(mut img, region, dx, dy)
			}
			.flood {
				c := parse_color(p.attrs['flood-color']) or { rgb(0, 0, 0) }
				flood_opacity := clamp_limits(parse_number(p.attrs['flood-opacity']) or { 1 }, 0, 1)
				fill_region(mut img, region, c, flood_opacity)
			}
			.blend {
				blend_image(mut img, region, p.attrs['mode'], in_buf, in2_buf)
			}
			.composite {
				composite_image(mut img, region, p.attrs['operator'], p.attrs['k1'], p.attrs['k2'],
					p.attrs['k3'], p.attrs['k4'], in_buf, in2_buf)
			}
			.drop_shadow {
				dx := int(parse_number(p.attrs['dx']) or { 2 })
				dy := int(parse_number(p.attrs['dy']) or { 2 })
				std := parse_number(p.attrs['stdDeviation']) or { 1 }
				c := parse_color(p.attrs['flood-color']) or { rgb(0, 0, 0) }
				flood_opacity := clamp_limits(parse_number(p.attrs['flood-opacity']) or { 1 }, 0, 1)
				src := resolve_input(p.attrs['in'], sources, sources['SourceGraphic'])
				drop_shadow_image(mut img, region, src, dx, dy, int(math.max(1, std)), c, flood_opacity)
			}
			else {}
		}
		prev = img.pix.clone()
		if p.result != '' {
			sources[p.result] = img.pix.clone()
		}
	}
}

// Return inclusive pixel indices for the half-open filter region.
fn filter_region_bounds(r Rect, w int, h int) (int, int, int, int) {
	if r.w <= 0 || r.h <= 0 {
		return 0, 0, -1, -1
	}
	x0 := int(math.max(0, math.floor(f64(r.x))))
	y0 := int(math.max(0, math.floor(f64(r.y))))
	x1 := int(math.min(f64(w - 1), math.ceil(f64(r.x + r.w)) - 1))
	y1 := int(math.min(f64(h - 1), math.ceil(f64(r.y + r.h)) - 1))
	return x0, y0, x1, y1
}

fn clear_outside_region(mut img image.RGBA, r Rect) {
	w := img.rect.max.x
	h := img.rect.max.y
	x0, y0, x1, y1 := filter_region_bounds(r, w, h)
	for y in 0 .. h {
		for x in 0 .. w {
			if x < x0 || x > x1 || y < y0 || y > y1 {
				i := y * img.stride + x * 4
				img.pix[i] = 0
				img.pix[i + 1] = 0
				img.pix[i + 2] = 0
				img.pix[i + 3] = 0
			}
		}
	}
}

fn clear_region_pix(mut img image.RGBA, r Rect) {
	w := img.rect.max.x
	h := img.rect.max.y
	x0, y0, x1, y1 := filter_region_bounds(r, w, h)
	for y in y0 .. y1 + 1 {
		for x in x0 .. x1 + 1 {
			i := y * img.stride + x * 4
			img.pix[i] = 0
			img.pix[i + 1] = 0
			img.pix[i + 2] = 0
			img.pix[i + 3] = 0
		}
	}
}

// blur_image applies a separable box blur weighted by alpha, so transparent
// (black) pixels do not darken their neighbours. The horizontal pass runs
// over the whole image into a scratch buffer; only the filter region is
// written back.
fn blur_image(mut img image.RGBA, r Rect, radius int) {
	if radius <= 0 {
		return
	}
	w := img.rect.max.x
	h := img.rect.max.y
	x0, y0, x1, y1 := filter_region_bounds(r, w, h)
	if x1 < x0 || y1 < y0 {
		return
	}
	mut horiz := img.pix.clone()
	for y in 0 .. h {
		for x in 0 .. w {
			lo := math.max(0, x - radius)
			hi := math.min(w - 1, x + radius)
			mut sr := 0.0
			mut sg := 0.0
			mut sb := 0.0
			mut sa := 0.0
			for k in lo .. hi + 1 {
				idx := y * img.stride + k * 4
				a := f64(img.pix[idx + 3]) / 255.0
				sr += f64(img.pix[idx]) * a
				sg += f64(img.pix[idx + 1]) * a
				sb += f64(img.pix[idx + 2]) * a
				sa += a
			}
			idx := y * img.stride + x * 4
			if sa > 0 {
				horiz[idx] = clamp_u8(sr / sa)
				horiz[idx + 1] = clamp_u8(sg / sa)
				horiz[idx + 2] = clamp_u8(sb / sa)
				horiz[idx + 3] = clamp_u8(sa * 255.0 / f64(hi - lo + 1))
			} else {
				horiz[idx] = 0
				horiz[idx + 1] = 0
				horiz[idx + 2] = 0
				horiz[idx + 3] = 0
			}
		}
	}
	for y in y0 .. y1 + 1 {
		for x in x0 .. x1 + 1 {
			lo := math.max(0, y - radius)
			hi := math.min(h - 1, y + radius)
			mut sr := 0.0
			mut sg := 0.0
			mut sb := 0.0
			mut sa := 0.0
			for k in lo .. hi + 1 {
				idx := k * img.stride + x * 4
				a := f64(horiz[idx + 3]) / 255.0
				sr += f64(horiz[idx]) * a
				sg += f64(horiz[idx + 1]) * a
				sb += f64(horiz[idx + 2]) * a
				sa += a
			}
			idx := y * img.stride + x * 4
			if sa > 0 {
				img.pix[idx] = clamp_u8(sr / sa)
				img.pix[idx + 1] = clamp_u8(sg / sa)
				img.pix[idx + 2] = clamp_u8(sb / sa)
				img.pix[idx + 3] = clamp_u8(sa * 255.0 / f64(hi - lo + 1))
			} else {
				img.pix[idx] = 0
				img.pix[idx + 1] = 0
				img.pix[idx + 2] = 0
				img.pix[idx + 3] = 0
			}
		}
	}
}

fn parse_number_list(s string) []f64 {
	mut out := []f64{}
	for part in s.replace(',', ' ').fields() {
		if v := parse_number(part) {
			out << v
		}
	}
	return out
}

// apply_color_matrix applies one 5-coefficient row to normalized channels.
fn matrix_row(v []f64, r f64, g f64, b f64, a f64) f64 {
	return v[0] * r + v[1] * g + v[2] * b + v[3] * a + v[4]
}

fn color_matrix_image(mut img image.RGBA, r Rect, mode string, values string) {
	w := img.rect.max.x
	h := img.rect.max.y
	x0, y0, x1, y1 := filter_region_bounds(r, w, h)
	if x1 < x0 || y1 < y0 {
		return
	}
	nums := parse_number_list(values)
	mut m := []f64{len: 20, init: 0}
	match mode {
		'saturate' {
			amount := if nums.len > 0 { nums[0] } else { 1 }
			// Saturate is a matrix on the RGB channels only.
			m = [
				0.2126 + 0.7874 * amount,
				0.7152 - 0.7152 * amount,
				0.0722 - 0.0722 * amount,
				0,
				0,
				0.2126 - 0.2126 * amount,
				0.7152 + 0.2848 * amount,
				0.0722 - 0.0722 * amount,
				0,
				0,
				0.2126 - 0.2126 * amount,
				0.7152 - 0.7152 * amount,
				0.0722 + 0.9278 * amount,
				0,
				0,
				0,
				0,
				0,
				1,
				0,
			]
		}
		'hueRotate' {
			deg := if nums.len > 0 { nums[0] } else { 0 }
			rad := deg * math.pi / 180
			co := math.cos(rad)
			si := math.sin(rad)
			m = [
				0.213 + co * 0.787 - si * 0.213,
				0.715 - co * 0.715 - si * 0.715,
				0.072 - co * 0.072 + si * 0.928,
				0,
				0,
				0.213 - co * 0.213 + si * 0.143,
				0.715 + co * 0.285 + si * 0.140,
				0.072 - co * 0.072 - si * 0.283,
				0,
				0,
				0.213 - co * 0.213 - si * 0.787,
				0.715 - co * 0.715 + si * 0.715,
				0.072 + co * 0.928 + si * 0.072,
				0,
				0,
				0,
				0,
				0,
				1,
				0,
			]
		}
		'luminanceToAlpha' {
			m = [
				0,
				0,
				0,
				0,
				0,
				0,
				0,
				0,
				0,
				0,
				0,
				0,
				0,
				0,
				0,
				0.2126,
				0.7152,
				0.0722,
				0,
				0,
			]
		}
		'matrix', '' {
			if nums.len < 20 {
				return
			}
			for i in 0 .. 20 {
				m[i] = nums[i]
			}
		}
		else {
			return
		}
	}
	for y in y0 .. y1 + 1 {
		for x in x0 .. x1 + 1 {
			i := y * img.stride + x * 4
			rr := f64(img.pix[i]) / 255.0
			gg := f64(img.pix[i + 1]) / 255.0
			bb := f64(img.pix[i + 2]) / 255.0
			aa := f64(img.pix[i + 3]) / 255.0
			img.pix[i] = clamp_u8(matrix_row(m[0..5], rr, gg, bb, aa) * 255)
			img.pix[i + 1] = clamp_u8(matrix_row(m[5..10], rr, gg, bb, aa) * 255)
			img.pix[i + 2] = clamp_u8(matrix_row(m[10..15], rr, gg, bb, aa) * 255)
			img.pix[i + 3] = clamp_u8(matrix_row(m[15..20], rr, gg, bb, aa) * 255)
		}
	}
}

fn offset_image(mut img image.RGBA, r Rect, dx int, dy int) {
	w := img.rect.max.x
	h := img.rect.max.y
	x0, y0, x1, y1 := filter_region_bounds(r, w, h)
	if x1 < x0 || y1 < y0 {
		return
	}
	mut snapshot := img.pix.clone()
	for y in y0 .. y1 + 1 {
		for x in x0 .. x1 + 1 {
			sx := x - dx
			sy := y - dy
			dst := y * img.stride + x * 4
			if sx < 0 || sy < 0 || sx >= w || sy >= h {
				img.pix[dst] = 0
				img.pix[dst + 1] = 0
				img.pix[dst + 2] = 0
				img.pix[dst + 3] = 0
				continue
			}
			src := sy * img.stride + sx * 4
			for c in 0 .. 4 {
				img.pix[dst + c] = snapshot[src + c]
			}
		}
	}
}

fn fill_region(mut img image.RGBA, r Rect, c Color, opacity f64) {
	w := img.rect.max.x
	h := img.rect.max.y
	x0, y0, x1, y1 := filter_region_bounds(r, w, h)
	if x1 < x0 || y1 < y0 {
		return
	}
	a := u8(math.round(255 * clamp_limits(opacity, 0, 1)))
	for y in y0 .. y1 + 1 {
		for x in x0 .. x1 + 1 {
			i := y * img.stride + x * 4
			img.pix[i] = c.r
			img.pix[i + 1] = c.g
			img.pix[i + 2] = c.b
			img.pix[i + 3] = a
		}
	}
}

fn blend_channel(mode string, c1 f64, c2 f64) f64 {
	return match mode {
		'multiply' { c1 * c2 / 255.0 }
		'screen' { 255.0 - (255.0 - c1) * (255.0 - c2) / 255.0 }
		'darken' { math.min(c1, c2) }
		'lighten' { math.max(c1, c2) }
		'difference' { math.abs(c1 - c2) }
		'exclusion' { c1 + c2 - 2.0 * c1 * c2 / 255.0 }
		'overlay' {
			if c1 < 128 {
				2.0 * c1 * c2 / 255.0
			} else {
				255.0 - 2.0 * (255.0 - c1) * (255.0 - c2) / 255.0
			}
		}
		'hard-light' {
			if c2 < 128 {
				2.0 * c1 * c2 / 255.0
			} else {
				255.0 - 2.0 * (255.0 - c1) * (255.0 - c2) / 255.0
			}
		}
		'soft-light' {
			if c2 < 128 {
				255.0 * (1.0 - 2.0 * c2 / 255.0) * (c1 / 255.0) * (c1 / 255.0) + 2.0 * c2 * c1 / 255.0
			} else {
				255.0 * math.sqrt(c1 / 255.0) * (2.0 * c2 / 255.0 - 1.0) + (255.0 - c1) * (1.0 - 2.0 * c2 / 255.0)
			}
		}
		else { c2 }
	}
}

// blend_image blends in (backdrop) with in2 (source) per channel, using the
// W3C blend-then-composite formula so transparent pixels do not darken.
fn blend_image(mut img image.RGBA, r Rect, mode string, in_buf []u8, in2_buf []u8) {
	w := img.rect.max.x
	h := img.rect.max.y
	x0, y0, x1, y1 := filter_region_bounds(r, w, h)
	if x1 < x0 || y1 < y0 {
		return
	}
	for y in y0 .. y1 + 1 {
		for x in x0 .. x1 + 1 {
			i := y * img.stride + x * 4
			a1 := f64(in_buf[i + 3]) / 255.0
			a2 := f64(in2_buf[i + 3]) / 255.0
			out_a := a1 + a2 * (1 - a1)
			if out_a <= 0 {
				img.pix[i] = 0
				img.pix[i + 1] = 0
				img.pix[i + 2] = 0
				img.pix[i + 3] = 0
				continue
			}
			for c in 0 .. 3 {
				c1 := f64(in_buf[i + c])
				c2 := f64(in2_buf[i + c])
				blended := if mode == 'normal' { c2 } else { blend_channel(mode, c1, c2) }
				v := ((1 - a2) * a1 * c1 + a2 * a1 * blended + (1 - a1) * a2 * c2) / out_a
				img.pix[i + c] = clamp_u8(v)
			}
			img.pix[i + 3] = clamp_u8(out_a * 255)
		}
	}
}

// composite_image applies a feComposite operator to in and in2.
fn composite_image(mut img image.RGBA, r Rect, operator string, k1s string, k2s string,
	k3s string, k4s string, in_buf []u8, in2_buf []u8) {
	w := img.rect.max.x
	h := img.rect.max.y
	x0, y0, x1, y1 := filter_region_bounds(r, w, h)
	if x1 < x0 || y1 < y0 {
		return
	}
	k1 := parse_number(k1s) or { 0 }
	k2 := parse_number(k2s) or { 0 }
	k3 := parse_number(k3s) or { 0 }
	k4 := parse_number(k4s) or { 0 }
	for y in y0 .. y1 + 1 {
		for x in x0 .. x1 + 1 {
			i := y * img.stride + x * 4
			a1 := f64(in_buf[i + 3]) / 255.0
			a2 := f64(in2_buf[i + 3]) / 255.0
			mut out_a := 0.0
			mut out := [3]f64{}
			match operator {
				'over' {
					out_a = a1 + a2 * (1 - a1)
					if out_a > 0 {
						for c in 0 .. 3 {
							out[c] = (f64(in_buf[i + c]) * a1 + f64(in2_buf[i + c]) * a2 * (1 - a1)) / out_a
						}
					}
				}
				'in' {
					out_a = a1 * a2
					for c in 0 .. 3 {
						out[c] = f64(in_buf[i + c])
					}
				}
				'out' {
					out_a = a1 * (1 - a2)
					for c in 0 .. 3 {
						out[c] = f64(in_buf[i + c])
					}
				}
				'atop' {
					out_a = a2
					if out_a > 0 {
						for c in 0 .. 3 {
							out[c] = (f64(in_buf[i + c]) * a1 + f64(in2_buf[i + c]) * a2 * (1 - a1)) / out_a
						}
					}
				}
				'xor' {
					out_a = a1 * (1 - a2) + a2 * (1 - a1)
					if out_a > 0 {
						for c in 0 .. 3 {
							out[c] = (f64(in_buf[i + c]) * a1 * (1 - a2) + f64(in2_buf[i + c]) * a2 *
								(1 - a1)) / out_a
						}
					}
				}
				'arithmetic' {
					out_a = clamp_limits(k1 * a1 * a2 + k2 * a1 + k3 * a2 + k4, 0, 1)
					for c in 0 .. 3 {
						c1 := f64(in_buf[i + c]) / 255.0
						c2 := f64(in2_buf[i + c]) / 255.0
						out[c] = clamp_limits(k1 * c1 * c2 + k2 * c1 + k3 * c2 + k4, 0, 1) * 255
					}
				}
				else {
					// Unknown operator: pass the first input through.
					out_a = a1
					for c in 0 .. 3 {
						out[c] = f64(in_buf[i + c])
					}
				}
			}
			if out_a <= 0 {
				img.pix[i] = 0
				img.pix[i + 1] = 0
				img.pix[i + 2] = 0
				img.pix[i + 3] = 0
			} else {
				img.pix[i] = clamp_u8(out[0])
				img.pix[i + 1] = clamp_u8(out[1])
				img.pix[i + 2] = clamp_u8(out[2])
				img.pix[i + 3] = clamp_u8(out_a * 255)
			}
		}
	}
}

// drop_shadow_image draws a blurred, offset copy of the source alpha in the
// flood color behind the source itself.
fn drop_shadow_image(mut img image.RGBA, r Rect, src []u8, dx int, dy int, radius int,
	flood Color, opacity f64) {
	w := img.rect.max.x
	h := img.rect.max.y
	x0, y0, x1, y1 := filter_region_bounds(r, w, h)
	if x1 < x0 || y1 < y0 {
		return
	}
	mut shadow := image.new_rgba(image.rect(0, 0, w, h))
	for y in y0 .. y1 + 1 {
		for x in x0 .. x1 + 1 {
			i := y * img.stride + x * 4
			shadow.pix[i] = flood.r
			shadow.pix[i + 1] = flood.g
			shadow.pix[i + 2] = flood.b
			shadow.pix[i + 3] = u8(math.round(f64(src[i + 3]) * opacity))
		}
	}
	offset_image(mut shadow, r, dx, dy)
	blur_image(mut shadow, r, radius)
	clear_region_pix(mut img, r)
	composite_image_onto(mut img, shadow)
	composite_image_onto(mut img, image_from_pix(src, w, h, img.stride))
}
