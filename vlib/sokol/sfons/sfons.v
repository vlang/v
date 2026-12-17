module sfons

import math
import sokol.f as _
import sokol.gfx
import sokol.sgl
import text.layout
import text.shape

// Align is the alignment flags accepted by Context.set_alignment. It mirrors
// the fontstash alignment enum so existing call sites keep working.
@[flag]
pub enum Align {
	// Horizontal align
	left // Default
	center
	right
	// Vertical align
	top
	middle
	bottom
	baseline // Default
}

// invalid is returned by add_font_mem and get_font_by_name when no font
// answers the request. It matches fontstash.invalid, which the old API used.
pub const invalid = -1

const max_atlas_size = 8192

// AtlasGlyph is one glyph's place in the atlas plus the ink box offset needed
// to put its bitmap back on the pen.
struct AtlasGlyph {
mut:
	x      int
	y      int
	width  int
	height int
	left   int
	top    int
}

// PlacedGlyph is one cached glyph and the pen position it is drawn at.
struct PlacedGlyph {
	entry AtlasGlyph
	pen_x f64
	pen_y f64
}

// State is one entry of the push_state/pop_state stack.
struct State {
	font    int
	size    f32
	color   u32
	spacing f32
	blur    f32
	align   Align
}

// ContextState is the mutable storage behind a Context handle. Keeping it
// behind a pointer lets the fontstash-style methods take an immutable Context
// reference and still update the state, exactly like the old C context did.
struct ContextState {
mut:
	shape_ctx &shape.Context = unsafe { nil }
	fonts     []&shape.Font
	font_sets []&shape.FontSet
	fonts_map map[string]int
	font      int = invalid
	size      f32 = 16.0
	color     u32 = 0xFFFFFFFF
	spacing   f32
	blur      f32
	align     Align = .left | .baseline
	stack     []State
	// atlas is an RGBA8 coverage atlas: white rgb and glyph coverage in alpha.
	atlas_w       int
	atlas_h       int
	atlas         []u8
	img           gfx.Image
	retired       []gfx.Image
	retired_frame u32
	smp           gfx.Sampler
	pip           sgl.Pipeline
	// shelf packing state: pen_x is the next free column in the current row,
	// pen_y the row's top, and row_h the tallest glyph in it.
	pen_x  int
	pen_y  int
	row_h  int
	dirty  bool
	glyphs map[string]AtlasGlyph
}

// Context is a sfons text context: a font atlas, its sokol-gfx/sokol-gl
// objects, the loaded fonts and the current drawing state. It is a handle;
// copying it shares the same state, like the old fontstash pointer.
pub struct Context {
	state &ContextState = unsafe { nil }
}

// create makes a new Context with an atlas of width x height. Both dimensions
// must be powers of two up to 8192. flags is accepted for compatibility; the atlas origin
// is always top-left, as it was in the C renderer.
pub fn create(width int, height int, flags int) &Context {
	assert is_power_of_two(width) && width <= max_atlas_size
	assert is_power_of_two(height) && height <= max_atlas_size
	_ = flags
	mut state := &ContextState{
		shape_ctx: shape.new_context()
		fonts_map: map[string]int{}
	}
	state.init_atlas(width, height)
	return &Context{
		state: state
	}
}

// destroy releases the sokol-gfx image and sampler and the sokol-gl pipeline
// owned by the context. The Context handle itself is garbage collected. Call it
// before gfx.shutdown and sgl.shutdown, like the C renderer required.
pub fn destroy(ctx &Context) {
	mut st := ctx.state
	st.release_retired()
	if st.img.id != 0 {
		gfx.destroy_image(st.img)
	}
	if st.smp.id != 0 {
		gfx.destroy_sampler(st.smp)
	}
	if st.pip.id != 0 {
		sgl.destroy_pipeline(st.pip)
	}
}

// rgba packs 0..255 color components into the uint32 fontstash color format:
// red in the low byte, then green, blue and alpha.
pub fn rgba(r u8, g u8, b u8, a u8) u32 {
	return u32(r) | (u32(g) << 8) | (u32(b) << 16) | (u32(a) << 24)
}

// flush uploads the atlas to the GPU if glyphs were rasterized since the last
// upload. Call it once per frame before sgl.draw, like the C renderer.
pub fn flush(ctx &Context) {
	mut st := ctx.state
	st.release_committed()
	st.upload_atlas()
}

fn (mut st ContextState) release_retired() {
	for img in st.retired {
		gfx.destroy_image(img)
	}
	st.retired.clear()
}

fn (mut st ContextState) release_committed() {
	if st.retired.len > 0 && st.retired_frame != gfx.query_frame_stats().frame_index {
		st.release_retired()
	}
}

// Submitted sgl quads still reference the old image and its original UVs.
// Upload its pixels before replacing the buffer and retain it through commit.
fn (mut st ContextState) retire_atlas() {
	if st.img.id == 0 {
		return
	}
	st.release_committed()
	st.upload_atlas()
	st.retired_frame = gfx.query_frame_stats().frame_index
	st.retired << st.img
}

fn (mut st ContextState) upload_atlas() {
	if !st.dirty || st.atlas.len == 0 || st.img.id == 0 {
		return
	}
	mut img_data := gfx.ImageData{}
	img_data.subimage[0][0] = gfx.Range{
		ptr:  unsafe { &st.atlas[0] }
		size: uint(st.atlas.len)
	}
	gfx.update_image(st.img, &img_data)
	st.dirty = false
}

// add_font_mem parses font data held in memory and returns its font id, or
// invalid on failure. free_data is accepted for fontstash compatibility; the
// data stays owned by the caller because the loaded font keeps a reference
// to it.
pub fn (ctx &Context) add_font_mem(name string, data []u8, free_data bool) int {
	_ = free_data
	mut st := ctx.state
	if st.shape_ctx == unsafe { nil } {
		st.shape_ctx = shape.new_context()
	}
	font := shape.load_font_bytes(data) or { return invalid }
	id := st.fonts.len
	st.fonts << font
	st.font_sets << shape.new_font_set_of(font)
	st.fonts_map[name] = id
	if st.font < 0 {
		// fontstash's default font id was 0, which is the first added font.
		st.font = id
	}
	return id
}

// get_font_by_name returns the id of the font added under name, or invalid.
pub fn (ctx &Context) get_font_by_name(name string) int {
	return ctx.state.fonts_map[name] or { invalid }
}

// push_state saves the current drawing state.
pub fn (ctx &Context) push_state() {
	mut st := ctx.state
	st.stack << State{
		font:    st.font
		size:    st.size
		color:   st.color
		spacing: st.spacing
		blur:    st.blur
		align:   st.align
	}
}

// pop_state restores the state saved by the matching push_state.
pub fn (ctx &Context) pop_state() {
	mut st := ctx.state
	if st.stack.len == 0 {
		return
	}
	s := st.stack.pop()
	st.font = s.font
	st.size = s.size
	st.color = s.color
	st.spacing = s.spacing
	st.blur = s.blur
	st.align = s.align
}

// clear_state resets the drawing state to its defaults.
pub fn (ctx &Context) clear_state() {
	mut st := ctx.state
	st.font = invalid
	st.size = 16.0
	st.color = 0xFFFFFFFF
	st.spacing = 0
	st.blur = 0
	st.align = .left | .baseline
}

// set_font selects the font id returned by add_font_mem.
pub fn (ctx &Context) set_font(font_id int) {
	mut st := ctx.state
	if font_id >= 0 && font_id < st.fonts.len {
		st.font = font_id
	}
}

// set_size sets the em square in pixels.
pub fn (ctx &Context) set_size(size f32) {
	mut st := ctx.state
	st.size = size
}

// set_color sets the text color, packed with sfons.rgba.
pub fn (ctx &Context) set_color(color u32) {
	mut st := ctx.state
	st.color = color
}

// set_spacing sets the extra advance added after every glyph, in pixels.
pub fn (ctx &Context) set_spacing(spacing f32) {
	mut st := ctx.state
	st.spacing = spacing
}

// set_blur sets the softness of glyph edges, in pixels. Zero disables it.
pub fn (ctx &Context) set_blur(blur f32) {
	mut st := ctx.state
	st.blur = blur
}

// set_align sets the alignment flags from their integer value. Prefer
// set_alignment.
pub fn (ctx &Context) set_align(align int) {
	mut st := ctx.state
	st.align = unsafe { Align(align) }
}

// set_alignment sets the horizontal and vertical alignment flags.
pub fn (ctx &Context) set_alignment(align Align) {
	mut st := ctx.state
	st.align = align
}

// vert_metrics writes the ascender, descender (negative) and line height of the
// current font at the current size. Any pointer may be nil.
pub fn (ctx &Context) vert_metrics(ascender &f32, descender &f32, lineh &f32) {
	st := ctx.state
	mut asc := f32(0)
	mut desc := f32(0)
	mut lh := f32(0)
	if st.font >= 0 && st.font < st.fonts.len && st.size > 0 {
		f := st.fonts[st.font]
		em := f64(st.size)
		asc = f32(f.ascent(em))
		desc = f32(-f.descent(em))
		lh = f32(f.line_height(em))
	}
	unsafe {
		if ascender != nil {
			*ascender = asc
		}
		if descender != nil {
			*descender = desc
		}
		if lineh != nil {
			*lineh = lh
		}
	}
}

// aligned_origin computes the left edge and baseline in top-left coordinates.
fn aligned_origin(align Align, x f32, y f32, width f64, ascent f64, descent f64) (f64, f64) {
	mut bx := f64(x)
	if align.is_set(.center) {
		bx -= width / 2
	} else if align.is_set(.right) {
		bx -= width
	}
	mut by := f64(y)
	if align.is_set(.top) {
		by += ascent
	} else if align.is_set(.middle) {
		by += (ascent - descent) / 2
	} else if align.is_set(.bottom) {
		by -= descent
	}
	return bx, by
}

// draw_text draws text at x,y with the current state and returns the pen x
// after the last glyph. y is the baseline unless a vertical alignment flag
// says otherwise.
pub fn (ctx &Context) draw_text(x f32, y f32, text string) f32 {
	mut st := ctx.state
	if st.font < 0 || st.font >= st.fonts.len || st.size <= 0 {
		return x
	}
	font := st.fonts[st.font]
	em := f64(st.size)
	options := layout.LayoutOptions{
		letter_spacing: f64(st.spacing)
	}
	line := layout.layout_paragraph_str_with(st.shape_ctx, text, .auto, st.font_sets[st.font],
		em, &options)
	ascent := if line.ascent > 0 { line.ascent } else { font.ascent(em) }
	descent := if line.descent > 0 { line.descent } else { font.descent(em) }
	bx, by := aligned_origin(st.align, x, y, line.width, ascent, descent)
	mut placed := []PlacedGlyph{cap: line.glyphs.len}
	for g in line.glyphs {
		gf := g.font or { continue }
		pen_x := bx + g.x
		pen_y := by + g.y
		sub_x := i32(math.floor((pen_x - math.floor(pen_x)) * 4))
		sub_y := i32(math.floor((pen_y - math.floor(pen_y)) * 4))
		glyph := shape.new_cache_key(u64(st.font), g.gid, em, sub_x, sub_y)
		key := '${glyph.str()}:${int(st.blur)}'
		mut entry := AtlasGlyph{}
		if key in st.glyphs {
			entry = st.glyphs[key]
		} else {
			bm := gf.rasterize(g.gid, em, sub_x, sub_y)
			if !bm.is_empty() {
				coverage := blur_coverage(bm.coverage, bm.width, bm.height, int(st.blur))
				if packed := st.pack(bm.width, bm.height, coverage) {
					entry = packed
					entry.left = bm.left
					entry.top = bm.top
				}
			}
			st.glyphs[key] = entry
		}
		if entry.width > 0 && entry.height > 0 {
			placed << PlacedGlyph{
				entry: entry
				pen_x: pen_x
				pen_y: pen_y
			}
		}
	}
	if placed.len > 0 {
		atlas_w := f32(st.atlas_w)
		atlas_h := f32(st.atlas_h)
		sgl.enable_texture()
		sgl.texture(st.img, st.smp)
		sgl.push_pipeline()
		sgl.load_pipeline(st.pip)
		sgl.begin_triangles()
		for p in placed {
			e := p.entry
			x0 := f32(math.floor(p.pen_x)) - f32(e.left)
			y0 := f32(math.floor(p.pen_y)) - f32(e.top)
			x1 := x0 + f32(e.width)
			y1 := y0 + f32(e.height)
			u0 := (f32(e.x) + 0.5) / atlas_w
			v0 := (f32(e.y) + 0.5) / atlas_h
			u1 := (f32(e.x + e.width) - 0.5) / atlas_w
			v1 := (f32(e.y + e.height) - 0.5) / atlas_h
			emit_quad(x0, y0, x1, y1, u0, v0, u1, v1, st.color)
		}
		sgl.end()
		sgl.pop_pipeline()
		sgl.disable_texture()
	}
	return f32(bx + line.width)
}

// text_bounds measures text with the current state and writes four floats into
// bounds: top-left x/y and bottom-right x/y. It returns the advance width. Any
// bounds pointer may be nil.
pub fn (ctx &Context) text_bounds(x f32, y f32, text string, bounds &f32) f32 {
	st := ctx.state
	if st.font < 0 || st.font >= st.fonts.len || st.size <= 0 {
		return 0
	}
	em := f64(st.size)
	options := layout.LayoutOptions{
		letter_spacing: f64(st.spacing)
	}
	m := layout.measure_paragraph_str_with(st.shape_ctx, text, .auto, st.font_sets[st.font],
		em, &options)
	font := st.fonts[st.font]
	ascent := if m.ascent > 0 { m.ascent } else { font.ascent(em) }
	descent := if m.descent > 0 { m.descent } else { font.descent(em) }
	bx, by := aligned_origin(st.align, x, y, m.max_content_width, ascent, descent)
	unsafe {
		if bounds != nil {
			bounds[0] = f32(bx)
			bounds[1] = f32(by - ascent)
			bounds[2] = f32(bx + m.max_content_width)
			bounds[3] = f32(by + descent)
		}
	}
	return f32(m.max_content_width)
}

// line_bounds writes the top and bottom y of a line drawn at y.
pub fn (ctx &Context) line_bounds(y f32, miny &f32, maxy &f32) {
	mut asc := f32(0)
	mut desc := f32(0)
	mut lh := f32(0)
	ctx.vert_metrics(&asc, &desc, &lh)
	_, baseline := aligned_origin(ctx.state.align, 0, y, 0, asc, -desc)
	top := f32(baseline) - asc
	unsafe {
		if miny != nil {
			*miny = top
		}
		if maxy != nil {
			*maxy = top + lh
		}
	}
}

// get_atlas_size returns the current atlas dimensions.
pub fn (ctx &Context) get_atlas_size() (int, int) {
	return ctx.state.atlas_w, ctx.state.atlas_h
}

// expand_atlas grows the atlas to at least width x height, keeping packed
// glyphs where they are. It returns 1 on success or 0 for invalid dimensions.
pub fn (ctx &Context) expand_atlas(width int, height int) int {
	mut st := ctx.state
	if width <= 0 || height <= 0 || width > max_atlas_size || height > max_atlas_size {
		return 0
	}
	if width <= st.atlas_w && height <= st.atlas_h {
		return 1
	}
	w := if width > st.atlas_w { width } else { st.atlas_w }
	h := if height > st.atlas_h { height } else { st.atlas_h }
	st.resize_atlas(w, h)
	return 1
}

// reset_atlas discards every packed glyph and resizes the atlas. It returns
// 1 on success or 0 for invalid dimensions.
pub fn (ctx &Context) reset_atlas(width int, height int) int {
	if width <= 0 || height <= 0 || width > max_atlas_size || height > max_atlas_size {
		return 0
	}
	mut st := ctx.state
	st.init_atlas(width, height)
	return 1
}

// init_atlas allocates the CPU atlas and its GPU objects.
fn (mut st ContextState) init_atlas(width int, height int) {
	st.retire_atlas()
	st.atlas_w = width
	st.atlas_h = height
	st.atlas = []u8{len: width * height * 4}
	st.pen_x = 0
	st.pen_y = 0
	st.row_h = 0
	st.dirty = false
	st.glyphs.clear()
	st.create_texture()
}

// create_texture (re)creates the R8->RGBA coverage atlas image, its sampler
// and the blending pipeline used to draw text through sokol-gl.
fn (mut st ContextState) create_texture() {
	mut img_desc := gfx.ImageDesc{
		type:         ._2d
		width:        st.atlas_w
		height:       st.atlas_h
		num_mipmaps:  1
		pixel_format: .rgba8
		usage:        .dynamic
	}
	st.img = gfx.make_image(&img_desc)
	if st.smp.id == 0 {
		mut smp_desc := gfx.SamplerDesc{
			min_filter: .linear
			mag_filter: .linear
			wrap_u:     .clamp_to_edge
			wrap_v:     .clamp_to_edge
		}
		st.smp = gfx.make_sampler(&smp_desc)
	}
	if st.pip.id == 0 {
		mut pip_desc := gfx.PipelineDesc{}
		pip_desc.colors[0].blend.enabled = true
		pip_desc.colors[0].blend.src_factor_rgb = .src_alpha
		pip_desc.colors[0].blend.dst_factor_rgb = .one_minus_src_alpha
		st.pip = sgl.make_pipeline(&pip_desc)
	}
}

// resize_atlas grows the atlas while keeping every packed glyph at its
// coordinates, so the glyph cache stays valid across the resize.
fn (mut st ContextState) resize_atlas(width int, height int) {
	st.retire_atlas()
	mut data := []u8{len: width * height * 4}
	rows := if st.atlas_h < height { st.atlas_h } else { height }
	cols := if st.atlas_w < width { st.atlas_w } else { width }
	for row in 0 .. rows {
		for col in 0 .. cols * 4 {
			data[row * width * 4 + col] = st.atlas[row * st.atlas_w * 4 + col]
		}
	}
	st.atlas = data
	st.atlas_w = width
	st.atlas_h = height
	st.dirty = true
	st.create_texture()
}

// grow_atlas doubles the width first and the height second, up to the maximum.
fn (mut st ContextState) grow_atlas() bool {
	mut width := st.atlas_w
	mut height := st.atlas_h
	if width < max_atlas_size {
		width = if width * 2 > max_atlas_size { max_atlas_size } else { width * 2 }
	} else if height < max_atlas_size {
		height = if height * 2 > max_atlas_size { max_atlas_size } else { height * 2 }
	} else {
		return false
	}
	if width == st.atlas_w && height == st.atlas_h {
		return false
	}
	st.resize_atlas(width, height)
	return true
}

// pack copies one coverage bitmap into the atlas and answers where it landed.
// It grows the atlas when the current shelf is full, and gives up only at the
// maximum size.
fn (mut st ContextState) pack(w int, h int, coverage []u8) ?AtlasGlyph {
	if w <= 0 || h <= 0 || coverage.len < w * h {
		return none
	}
	for {
		if st.pen_x + w + 1 > st.atlas_w {
			st.pen_y += st.row_h + 1
			st.pen_x = 0
			st.row_h = 0
		}
		if st.pen_x + w <= st.atlas_w && st.pen_y + h <= st.atlas_h {
			break
		}
		if !st.grow_atlas() {
			return none
		}
	}
	x := st.pen_x
	y := st.pen_y
	for row in 0 .. h {
		for col in 0 .. w {
			idx := ((y + row) * st.atlas_w + x + col) * 4
			st.atlas[idx] = 255
			st.atlas[idx + 1] = 255
			st.atlas[idx + 2] = 255
			st.atlas[idx + 3] = coverage[row * w + col]
		}
	}
	st.pen_x += w + 1
	if h > st.row_h {
		st.row_h = h
	}
	st.dirty = true
	return AtlasGlyph{
		x:      x
		y:      y
		width:  w
		height: h
	}
}

// emit_quad appends two triangles with one texture coordinate each.
fn emit_quad(x0 f32, y0 f32, x1 f32, y1 f32, u0 f32, v0 f32, u1 f32, v1 f32, color u32) {
	sgl.v2f_t2f_c1i(x0, y0, u0, v0, color)
	sgl.v2f_t2f_c1i(x1, y0, u1, v0, color)
	sgl.v2f_t2f_c1i(x1, y1, u1, v1, color)
	sgl.v2f_t2f_c1i(x0, y0, u0, v0, color)
	sgl.v2f_t2f_c1i(x1, y1, u1, v1, color)
	sgl.v2f_t2f_c1i(x0, y1, u0, v1, color)
}

// blur_coverage softens coverage with a separable box blur. It returns the
// input unchanged when there is nothing to blur.
fn blur_coverage(coverage []u8, w int, h int, blur int) []u8 {
	radius := blur / 2
	if radius <= 0 || w <= 0 || h <= 0 || coverage.len < w * h {
		return coverage
	}
	span := radius * 2 + 1
	mut tmp := []u8{len: w * h}
	mut out := []u8{len: w * h}
	// horizontal pass
	for y in 0 .. h {
		for x in 0 .. w {
			mut sum := 0
			for k in -radius .. radius + 1 {
				xx := x + k
				if xx >= 0 && xx < w {
					sum += coverage[y * w + xx]
				}
			}
			tmp[y * w + x] = u8(sum / span)
		}
	}
	// vertical pass
	for y in 0 .. h {
		for x in 0 .. w {
			mut sum := 0
			for k in -radius .. radius + 1 {
				yy := y + k
				if yy >= 0 && yy < h {
					sum += tmp[yy * w + x]
				}
			}
			out[y * w + x] = u8(sum / span)
		}
	}
	return out
}

// is_set reports whether the flag is part of the alignment.
fn (a Align) is_set(flag Align) bool {
	return int(a) & int(flag) != 0
}

fn is_power_of_two(x int) bool {
	return x in [2, 4, 8, 16, 32, 64, 128, 256, 512, 1024, 2048, 4096, 8192, 16384, 32768]
}
