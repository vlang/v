// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license that can be found in the LICENSE file.
module gg

import math
import sokol.gfx
import os
import os.font
import text.layout
import text.raster
import text.shape

// FT owns the fonts and the text atlas the gg text path draws with.
// The fonts are loaded once from files or embedded bytes through vlib/text,
// and shaped and rasterized by it on every draw.
pub struct FT {
pub mut:
	font_normal int
	font_bold   int
	font_mono   int
	font_italic int
	fonts       []&shape.Font
	font_sets   []&shape.FontSet
	fonts_map   map[string]int
	ctx         &shape.Context    = unsafe { nil }
	scale       f32               = 1.0
	rt          &TextRenderTarget = unsafe { nil }
	// current is the font id selected by the last set_text_cfg call, and
	// size is the em square in device pixels.
	current        int
	size           f32 = 16.0
	color          u32
	align          HorizontalAlign = .left
	vertical_align VerticalAlign   = .top
	max_width      int
	ascender       f32
	descender      f32
	line_height    f32
}

// TextRenderTarget holds the R8 glyph atlas and the shelf packer that fills it.
// The CPU buffer is authoritative, the render registry gets dirty regions for
// the software rasterizer, and the GPU upload is deferred to FT.flush so every
// glyph rasterized in one frame shares a single atlas update.
struct TextRenderTarget {
mut:
	ctx        &Context = unsafe { nil }
	atlas_img  gfx.Image
	retired    []gfx.Image
	atlas_smp  gfx.Sampler
	atlas_w    int
	atlas_h    int
	atlas_data []u8
	// shelf packing state: pen_x is the next free column in the current row,
	// pen_y the row's top, and row_h the tallest glyph in it.
	pen_x          int
	pen_y          int
	row_h          int
	pending_upload bool
	glyphs         map[string]AtlasGlyph
}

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

// PlacedGlyph is one cached glyph and the pen position it is drawn at. The pen
// is kept until every glyph of the call is packed, because packing can grow the
// atlas and the texture coordinates depend on its final size.
struct PlacedGlyph {
	entry AtlasGlyph
	pen_x f64
	pen_y f64
}

pub enum HorizontalAlign {
	left
	center
	right
}

pub enum VerticalAlign {
	top
	middle
	bottom
	baseline
}

const initial_text_atlas_size = int($d('gg_text_buff_size', 2048))
const max_text_atlas_size = 8192

// init_atlas (re)creates the atlas buffer and, when a render context is
// attached, its R8 GPU image and sampler.
fn (mut rt TextRenderTarget) init_atlas(width int, height int) {
	if width <= 0 || height <= 0 {
		return
	}
	rt.retire_atlas()
	rt.atlas_w = width
	rt.atlas_h = height
	rt.atlas_data = []u8{len: width * height}
	rt.pen_x = 0
	rt.pen_y = 0
	rt.row_h = 0
	rt.pending_upload = false
	rt.glyphs.clear()
	if rt.ctx == unsafe { nil } || rt.ctx.r == unsafe { nil } {
		return
	}
	rt.create_image()
}

// create_image makes the R8 atlas image and sampler and registers a CPU copy
// for the software rasterizer.
fn (mut rt TextRenderTarget) create_image() {
	mut img_desc := gfx.ImageDesc{
		type:         ._2d
		width:        rt.atlas_w
		height:       rt.atlas_h
		num_mipmaps:  1
		pixel_format: .r8
		usage:        .dynamic
	}
	rt.atlas_img = gfx.make_image(&img_desc)
	if rt.atlas_smp.id == 0 {
		mut smp_desc := gfx.SamplerDesc{
			min_filter: .linear
			mag_filter: .linear
			wrap_u:     .clamp_to_edge
			wrap_v:     .clamp_to_edge
		}
		rt.atlas_smp = gfx.make_sampler(&smp_desc)
	}
	rt.ctx.r.register_image(int(rt.atlas_img.id), unsafe { nil }, rt.atlas_w, rt.atlas_h, 1, 0)
}

// Preserve both the GPU image and its CPU copy for batches queued before growth.
fn (mut rt TextRenderTarget) retire_atlas() {
	if rt.atlas_img.id > 0 {
		rt.flush()
		rt.retired << rt.atlas_img
	}
}

fn (mut rt TextRenderTarget) release_retired() {
	for img in rt.retired {
		rt.ctx.r.unregister_image(int(img.id))
		gfx.destroy_image(img)
	}
	rt.retired.clear()
}

// resize_atlas grows the atlas while keeping every packed glyph at its
// coordinates, so the glyph cache stays valid across the resize.
fn (mut rt TextRenderTarget) resize_atlas(width int, height int) {
	rt.retire_atlas()
	old_w := rt.atlas_w
	old_h := rt.atlas_h
	mut data := []u8{len: width * height}
	for row in 0 .. old_h {
		unsafe {
			C.memcpy(&data[row * width], &rt.atlas_data[row * old_w], old_w)
		}
	}
	rt.atlas_data = data
	rt.atlas_w = width
	rt.atlas_h = height
	rt.pending_upload = true
	if rt.ctx == unsafe { nil } || rt.ctx.r == unsafe { nil } {
		return
	}
	rt.create_image()
	rt.ctx.r.update_image_region(int(rt.atlas_img.id), voidptr(&rt.atlas_data[0]), 0, 0,
		width, height, 1)
}

// grow_atlas doubles the width first and the height second, up to the maximum.
fn (mut rt TextRenderTarget) grow_atlas() bool {
	mut width := rt.atlas_w
	mut height := rt.atlas_h
	if width < max_text_atlas_size {
		width = if width * 2 > max_text_atlas_size { max_text_atlas_size } else { width * 2 }
	} else if height < max_text_atlas_size {
		height = if height * 2 > max_text_atlas_size { max_text_atlas_size } else { height * 2 }
	} else {
		return false
	}
	if width == rt.atlas_w && height == rt.atlas_h {
		return false
	}
	rt.resize_atlas(width, height)
	return true
}

// pack copies one coverage bitmap into the atlas and answers where it landed.
// It grows the atlas when the current shelf is full, and gives up only at the
// maximum size.
fn (mut rt TextRenderTarget) pack(w int, h int, coverage []u8) ?AtlasGlyph {
	if w <= 0 || h <= 0 || coverage.len < w * h {
		return none
	}
	if rt.atlas_w <= 0 || rt.atlas_h <= 0 {
		rt.init_atlas(initial_text_atlas_size, initial_text_atlas_size)
	}
	for {
		if rt.pen_x + w + 1 > rt.atlas_w {
			rt.pen_y += rt.row_h + 1
			rt.pen_x = 0
			rt.row_h = 0
		}
		if rt.pen_x + w <= rt.atlas_w && rt.pen_y + h <= rt.atlas_h {
			break
		}
		if !rt.grow_atlas() {
			return none
		}
	}
	x := rt.pen_x
	y := rt.pen_y
	for row in 0 .. h {
		unsafe {
			C.memcpy(&rt.atlas_data[(y + row) * rt.atlas_w + x], &coverage[row * w], w)
		}
	}
	rt.pen_x += w + 1
	if h > rt.row_h {
		rt.row_h = h
	}
	rt.pending_upload = true
	if rt.ctx != unsafe { nil } && rt.ctx.r != unsafe { nil } && rt.atlas_img.id > 0 {
		// Only the dirty region is copied into the CPU texture registry; the
		// GPU upload is deferred to flush.
		rt.ctx.r.update_image_region(int(rt.atlas_img.id), voidptr(&rt.atlas_data[y *
			rt.atlas_w + x]), x, y, w, h, 1)
	}
	return AtlasGlyph{
		x:      x
		y:      y
		width:  w
		height: h
	}
}

// pack_bitmap packs a rasterized glyph, keeping its ink box offsets.
fn (mut rt TextRenderTarget) pack_bitmap(bm raster.GlyphBitmap) ?AtlasGlyph {
	mut entry := rt.pack(bm.width, bm.height, bm.coverage) or { return none }
	entry.left = bm.left
	entry.top = bm.top
	return entry
}

// flush uploads the atlas once per frame, after every glyph draw has queued
// its coverage and before the pass opens.
fn (mut rt TextRenderTarget) flush() {
	if !rt.pending_upload || rt.atlas_img.id == 0 || rt.atlas_data.len == 0 {
		return
	}
	mut img_data := gfx.ImageData{}
	img_data.subimage[0][0] = gfx.Range{
		ptr:  unsafe { &rt.atlas_data[0] }
		size: uint(rt.atlas_data.len)
	}
	gfx.update_image(rt.atlas_img, &img_data)
	rt.pending_upload = false
}

// text_render_draw emits a triangle batch with the font pipeline and restores
// whatever pipeline was selected before.
fn text_render_draw(rt &TextRenderTarget, verts []f32, tcoords []f32, colors []u32) {
	if rt.ctx == unsafe { nil } || rt.ctx.r == unsafe { nil } {
		return
	}
	if rt.ctx.pipeline == unsafe { nil } {
		return
	}
	ctx := rt.ctx
	ctx.r.enable_texture()
	ctx.r.texture(rt.atlas_img, rt.atlas_smp)
	previous_pipeline := ctx.r.current_pipeline()
	defer {
		ctx.r.load_pipeline(previous_pipeline)
	}
	ctx.r.load_pipeline(ctx.pipeline.font)
	ctx.r.begin_triangles()
	for i in 0 .. verts.len / 2 {
		if i < colors.len {
			ctx.r.c1i(colors[i])
		}
		ctx.r.t2f(tcoords[i * 2], tcoords[i * 2 + 1])
		ctx.r.v2f(verts[i * 2], verts[i * 2 + 1])
	}
	ctx.r.end()
	ctx.r.disable_texture()
}

// ensure_ctx returns the shaping context, creating it on first use.
fn (mut ft FT) ensure_ctx() &shape.Context {
	if ft.ctx == unsafe { nil } {
		ft.ctx = shape.new_context()
	}
	return ft.ctx
}

// add_font registers a loaded font under key and answers its id. Ids start at
// one so that zero stays the "no font" value.
fn (mut ft FT) add_font(key string, f &shape.Font) int {
	if ft.fonts.len == 0 {
		// Id 0 is the "no font" slot, so the tables start with one nil entry.
		ft.fonts = unsafe { []&shape.Font{len: 1} }
		ft.font_sets = unsafe { []&shape.FontSet{len: 1} }
	}
	id := ft.fonts.len
	ft.fonts << f
	ft.font_sets << shape.new_font_set_of(f)
	ft.fonts_map[key] = id
	return id
}

// add_font_bytes loads a font from memory under key, or returns the id it was
// already loaded with.
fn (mut ft FT) add_font_bytes(key string, bytes []u8) ?int {
	if key in ft.fonts_map {
		return ft.fonts_map[key]
	}
	ft.ensure_ctx()
	f := shape.load_font_bytes(bytes) or { return none }
	return ft.add_font(key, f)
}

// add_font_file loads a font and returns its ID, or none if loading fails.
// Repeated calls with the same path reuse the font and its fallback set.
pub fn (mut ft FT) add_font_file(path string) ?int {
	if path in ft.fonts_map {
		return ft.fonts_map[path]
	}
	ft.ensure_ctx()
	f := shape.load_font_file(path) or { return none }
	return ft.add_font(path, f)
}

fn new_ft(ctx &Context, c FTConfig) ?&FT {
	mut ft := &FT{
		scale: c.scale
	}
	if c.font_path == '' {
		if c.bytes_normal.len > 0 {
			normal_id := ft.add_font_bytes('@normal', c.bytes_normal) or { return none }
			bold_id := if c.bytes_bold.len > 0 {
				ft.add_font_bytes('@bold', c.bytes_bold) or { normal_id }
			} else {
				debug_font_println('setting bold variant to normal')
				normal_id
			}
			mono_id := if c.bytes_mono.len > 0 {
				ft.add_font_bytes('@mono', c.bytes_mono) or { normal_id }
			} else {
				debug_font_println('setting mono variant to normal')
				normal_id
			}
			italic_id := if c.bytes_italic.len > 0 {
				ft.add_font_bytes('@italic', c.bytes_italic) or { normal_id }
			} else {
				debug_font_println('setting italic variant to normal')
				normal_id
			}
			ft.font_normal = normal_id
			ft.font_bold = bold_id
			ft.font_mono = mono_id
			ft.font_italic = italic_id
			ft.current = normal_id
			ft.rt = &TextRenderTarget{ ctx: ctx }
			ft.rt.init_atlas(initial_text_atlas_size, initial_text_atlas_size)
			return ft
		}
		// Load default font
	}

	if c.font_path == '' || !os.exists(c.font_path) {
		$if !android {
			println('failed to load font "${c.font_path}"')
			return none
		}
	}

	normal_path := c.font_path
	mut bytes := []u8{}
	$if android {
		// First try any filesystem paths
		bytes = os.read_bytes(c.font_path) or { []u8{} }
		if bytes.len == 0 {
			// ... then try the APK asset path
			bytes = os.read_apk_asset(c.font_path) or {
				println('failed to load font "${c.font_path}"')
				return none
			}
		}
	} $else {
		bytes = os.read_bytes(c.font_path) or {
			println('failed to load font "${c.font_path}"')
			return none
		}
	}
	normal_id := ft.add_font_bytes(normal_path, bytes) or {
		println('failed to load font "${c.font_path}"')
		return none
	}
	mut bold_path := if c.custom_bold_font_path != '' {
		c.custom_bold_font_path
	} else {
		font.get_path_variant(c.font_path, .bold)
	}
	bold_id := ft.add_font_file(bold_path) or {
		debug_font_println('failed to load font "${bold_path}"')
		bold_path = c.font_path
		normal_id
	}
	mut mono_path := font.get_path_variant(c.font_path, .mono)
	mono_id := ft.add_font_file(mono_path) or {
		debug_font_println('failed to load font "${mono_path}"')
		mono_path = c.font_path
		normal_id
	}
	mut italic_path := font.get_path_variant(c.font_path, .italic)
	italic_id := ft.add_font_file(italic_path) or {
		debug_font_println('failed to load font "${italic_path}"')
		italic_path = c.font_path
		normal_id
	}
	debug_font_println('Font used for font_normal : ${normal_path}')
	debug_font_println('Font used for font_bold   : ${bold_path}')
	debug_font_println('Font used for font_mono   : ${mono_path}')
	debug_font_println('Font used for font_italic : ${italic_path}')
	ft.font_normal = normal_id
	ft.font_bold = bold_id
	ft.font_mono = mono_id
	ft.font_italic = italic_id
	ft.current = normal_id
	ft.rt = &TextRenderTarget{ ctx: ctx }
	ft.rt.init_atlas(initial_text_atlas_size, initial_text_atlas_size)
	return ft
}

// text_atlas_pending_upload reports whether glyphs were rasterized that are
// not on the GPU yet. Context.end uploads them before drawing the current
// frame, so callers do not need to request an extra frame for new glyphs.
pub fn (ctx &Context) text_atlas_pending_upload() bool {
	if !ctx.font_inited || ctx.ft == unsafe { nil } || ctx.ft.rt == unsafe { nil } {
		return false
	}
	return ctx.ft.rt.pending_upload
}

// apply_cfg stores the text configuration the next draw or measurement uses.
fn (mut ft FT) apply_cfg(cfg TextCfg) {
	mut id := ft.font_normal
	if cfg.family != '' {
		if cfg.family in ft.fonts_map {
			id = ft.fonts_map[cfg.family]
		} else {
			id = ft.add_font_file(cfg.family) or {
				debug_font_println('failed to load font "${cfg.family}"')
				return
			}
		}
	} else if cfg.bold {
		id = ft.font_bold
	} else if cfg.mono {
		id = ft.font_mono
	} else if cfg.italic {
		id = ft.font_italic
	}
	if id <= 0 || id >= ft.fonts.len {
		return
	}
	ft.current = id
	scale := if ft.scale == 0 { f32(1) } else { ft.scale }
	mut size := if cfg.mono {
		if cfg.size > 2 { cfg.size - 2 } else { cfg.size }
	} else {
		cfg.size
	}
	// f32(size) expects a positive size. Clamp instead of skipping the
	// call, so a non-positive size cannot silently leave the previous font
	// size active while the rest of the partial TextCfg is still applied.
	if size < 1 {
		size = 1
	}
	ft.size = scale * f32(size)
	ft.align = cfg.align
	ft.vertical_align = cfg.vertical_align
	ft.max_width = cfg.max_width
	ft.color = u32(cfg.color.r) | (u32(cfg.color.g) << 8) | (u32(cfg.color.b) << 16) | (u32(cfg.color.a) << 24)
	f := ft.fonts[id]
	em := f64(ft.size)
	ft.ascender = f32(f.ascent(em))
	ft.descender = f32(f.descent(em))
	ft.line_height = f32(f.line_height(em))
}

// set_text_cfg sets the current text configuration without changing the render pipeline.
pub fn (ctx &Context) set_text_cfg(cfg TextCfg) {
	if !ctx.font_inited || ctx.ft == unsafe { nil } {
		return
	}
	ctx.ft.apply_cfg(cfg)
}

// measure reports the metrics of s with the current font and size.
fn (ft &FT) measure(s string) layout.TextMetrics {
	if ft.current <= 0 || ft.current >= ft.fonts.len || ft.font_sets[ft.current] == unsafe {
		nil
	} || ft.ctx == unsafe { nil } {
		return layout.TextMetrics{}
	}
	fs := ft.font_sets[ft.current]
	return layout.measure_paragraph_str_with(ft.ctx, s, .auto, fs, f64(ft.size), &layout.LayoutOptions{})
}

fn layout_align(a HorizontalAlign) layout.Align {
	return match a {
		.left { .left }
		.center { .center }
		.right { .right }
	}
}

// draw_run shapes, wraps, rasterizes and draws text with the current state.
fn (mut ft FT) draw_run(x f32, y f32, text_ string) {
	if ft.current <= 0 || ft.current >= ft.fonts.len || ft.rt == unsafe { nil } {
		return
	}
	fs := ft.font_sets[ft.current]
	if fs == unsafe { nil } || ft.ctx == unsafe { nil } {
		return
	}
	scale := if ft.scale == 0 { f32(1) } else { ft.scale }
	em := f64(ft.size)
	mut options := layout.LayoutOptions{}
	if ft.max_width > 0 {
		options.align = layout_align(ft.align)
		options.align_width = f64(ft.max_width) * f64(scale)
	}
	mut lines := []layout.Line{}
	if ft.max_width > 0 {
		for wrapped in layout.wrap_paragraph_str_with(ft.ctx, text_, .auto, fs, em, options.align_width,
			&options) {
			lines << wrapped.line
		}
	} else {
		lines << layout.layout_paragraph_str_with(ft.ctx, text_, .auto, fs, em, &options)
	}
	if lines.len == 0 {
		return
	}
	mut block_h := f64(0)
	for line in lines {
		ascent := if line.ascent > 0 { line.ascent } else { f64(ft.ascender) }
		descent := if line.descent > 0 { line.descent } else { f64(ft.descender) }
		block_h += if line.line_height > 0 { line.line_height } else { ascent + descent }
	}
	mut top := f64(y)
	match ft.vertical_align {
		.top {}
		.middle {
			top = f64(y) - block_h / 2
		}
		.bottom {
			top = f64(y) - block_h
		}
		.baseline {}
	}
	mut placed := []PlacedGlyph{cap: 64}
	mut cursor_y := top
	for line in lines {
		mut line_x := f64(x)
		if ft.max_width <= 0 {
			line_x = match ft.align {
				.left { f64(x) }
				.center { f64(x) - line.width / 2 }
				.right { f64(x) - line.width }
			}
		}
		ascent := if line.ascent > 0 { line.ascent } else { f64(ft.ascender) }
		descent := if line.descent > 0 { line.descent } else { f64(ft.descender) }
		baseline := if ft.vertical_align == .baseline { cursor_y } else { cursor_y + ascent }
		for g in line.glyphs {
			gf := g.font or { continue }
			pen_x := line_x + g.x
			pen_y := baseline + g.y
			sub_x := i32(math.floor((pen_x - math.floor(pen_x)) * 4))
			sub_y := i32(math.floor((pen_y - math.floor(pen_y)) * 4))
			// The key names the font that provides the glyph, not the font selected
			// for the run: a fallback glyph's index is only meaningful within the
			// font it came from, so two fonts can share an index for different ink.
			key := shape.new_cache_key(u64(voidptr(gf)), g.gid, em, sub_x, sub_y).str()
			mut entry := AtlasGlyph{}
			if key in ft.rt.glyphs {
				entry = ft.rt.glyphs[key]
			} else {
				bm := gf.rasterize(g.gid, em, sub_x, sub_y)
				if !bm.is_empty() {
					if packed := ft.rt.pack_bitmap(bm) {
						entry = packed
					}
				}
				ft.rt.glyphs[key] = entry
			}
			if entry.width <= 0 || entry.height <= 0 {
				continue
			}
			placed << PlacedGlyph{
				entry: entry
				pen_x: pen_x
				pen_y: pen_y
			}
		}
		cursor_y += if line.line_height > 0 { line.line_height } else { ascent + descent }
	}
	if placed.len == 0 {
		return
	}
	// Packing is done, so the atlas size is final and every quad can share it.
	atlas_w := f32(ft.rt.atlas_w)
	atlas_h := f32(ft.rt.atlas_h)
	mut verts := []f32{cap: placed.len * 12}
	mut coords := []f32{cap: placed.len * 12}
	mut colors := []u32{cap: placed.len * 6}
	color := ft.color
	for p in placed {
		entry := p.entry
		x0 := f32(math.floor(p.pen_x)) - f32(entry.left)
		y0 := f32(math.floor(p.pen_y)) - f32(entry.top)
		x1 := x0 + f32(entry.width)
		y1 := y0 + f32(entry.height)
		u0 := (f32(entry.x) + 0.5) / atlas_w
		v0 := (f32(entry.y) + 0.5) / atlas_h
		u1 := (f32(entry.x + entry.width) - 0.5) / atlas_w
		v1 := (f32(entry.y + entry.height) - 0.5) / atlas_h
		verts << x0
		verts << y0
		verts << x1
		verts << y0
		verts << x1
		verts << y1
		coords << u0
		coords << v0
		coords << u1
		coords << v0
		coords << u1
		coords << v1
		colors << color
		colors << color
		colors << color
		verts << x0
		verts << y0
		verts << x1
		verts << y1
		verts << x0
		verts << y1
		coords << u0
		coords << v0
		coords << u1
		coords << v1
		coords << u0
		coords << v1
		colors << color
		colors << color
		colors << color
	}
	text_render_draw(ft.rt, verts, coords, colors)
}

@[params]
pub struct DrawTextParams {
pub:
	x    int
	y    int
	text string

	color          Color           = black
	size           int             = 16
	align          HorizontalAlign = .left
	vertical_align VerticalAlign   = .top
	max_width      int
	family         string
	bold           bool
	mono           bool
	italic         bool
}

pub fn (ctx &Context) draw_text2(p DrawTextParams) {
	ctx.draw_text(p.x, p.y, p.text, TextCfg{
		color:          p.color
		size:           p.size
		align:          p.align
		vertical_align: p.vertical_align
		max_width:      p.max_width
		family:         p.family
		bold:           p.bold
		mono:           p.mono
		italic:         p.italic
	}) // TODO: perf once it's the only function to draw text
}

// draw_text draws the string in `text_` starting at top-left position `x`,`y`.
// Text settings can be provided with `cfg`. Drawing preserves the selected render pipeline.
pub fn (ctx &Context) draw_text(x int, y int, text_ string, cfg TextCfg) {
	$if macos {
		if ctx.native_rendering {
			if cfg.align == align_right {
				width := darwin_text_width_with_cfg(text_, cfg)
				// println('draw text ctx.height = ${ctx.height}')
				darwin_draw_string(x - width, ctx.height - y, text_, cfg)
			} else {
				darwin_draw_string(x, ctx.height - y, text_, cfg)
			}
			return
		}
	}
	if !ctx.font_inited || ctx.ft == unsafe { nil } {
		eprintln('gg: draw_text(): font not initialized')
		return
	}
	ctx.set_text_cfg(cfg)
	scale := if ctx.ft.scale == 0 { f32(1) } else { ctx.ft.scale }
	ctx.ft.draw_run(f32(x) * scale, f32(y) * scale, text_)
}

// draw_text draws the string in `text_` starting at top-left position `x`,`y` using
// default text settings.
pub fn (ctx &Context) draw_text_def(x int, y int, text string) {
	ctx.draw_text(x, y, text)
}

// flush uploads pending glyphs before drawing the font atlas.
pub fn (ft &FT) flush() {
	if ft.rt == unsafe { nil } {
		return
	}
	ft.rt.flush()
}

@[inline]
fn (ctx &Context) text_metrics(s string) (f32, [4]f32) {
	mut bounds := [4]f32{}
	if ctx.ft == unsafe { nil } {
		return 0, bounds
	}
	m := ctx.ft.measure(s)
	advance := f32(m.max_content_width)
	bounds = [f32(0), -f32(m.ascent), advance, f32(m.descent)]!
	return advance, bounds
}

// text_width returns the width of the `string` `s` in pixels.
pub fn (ctx &Context) text_width(s string) int {
	$if macos {
		if ctx.native_rendering {
			return darwin_text_width(s)
		}
	}
	if !ctx.font_inited {
		return 0
	}
	advance, _ := ctx.text_metrics(s)
	return int(advance / ctx.scale)
}

// text_metrics_with_cfg measures `s` using cfg without leaving the shared
// font state changed. set_text_cfg mutates font/size/align/colour, which
// would otherwise affect subsequent draw_text calls, so measure on a copy
// of FT instead.
fn (ctx &Context) text_metrics_with_cfg(s string, cfg TextCfg) (f32, [4]f32) {
	mut ft := *ctx.ft
	ft.apply_cfg(cfg)
	m := ft.measure(s)
	advance := f32(m.max_content_width)
	bounds := [f32(0), -f32(m.ascent), advance, f32(m.descent)]!
	return advance, bounds
}

// text_width_cfg returns the width of `s` using the supplied TextCfg.
pub fn (ctx &Context) text_width_cfg(s string, cfg TextCfg) int {
	if !ctx.font_inited {
		return 0
	}
	$if macos {
		if ctx.native_rendering {
			return darwin_text_width_with_cfg(s, cfg)
		}
	}
	advance, _ := ctx.text_metrics_with_cfg(s, cfg)
	return int(advance / ctx.scale)
}

// text_height returns the height of the `string` `s` in pixels.
pub fn (ctx &Context) text_height(s string) int {
	if !ctx.font_inited {
		return 0
	}
	_, bounds := ctx.text_metrics(s)
	return int((bounds[3] - bounds[1]) / ctx.scale)
}

// text_size returns the width and height of the `string` `s` in pixels.
pub fn (ctx &Context) text_size(s string) (int, int) {
	if !ctx.font_inited {
		return 0, 0
	}
	advance, bounds := ctx.text_metrics(s)
	return int(advance / ctx.scale), int((bounds[3] - bounds[1]) / ctx.scale)
}

// text_width_f returns the width of the `string` `s` in pixels as f32.
pub fn (ctx &Context) text_width_f(s string) f32 {
	$if macos {
		if ctx.native_rendering {
			return darwin_text_width(s)
		}
	}
	if !ctx.font_inited {
		return 0
	}
	advance, _ := ctx.text_metrics(s)
	return advance / ctx.scale
}
