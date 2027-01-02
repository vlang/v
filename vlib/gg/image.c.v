// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license that can be found in the LICENSE file.
module gg

import os
import stbi
import sokol.gfx

// Image holds the fields and data needed to
// represent a bitmap/pixel based image in memory.
@[heap; markused]
pub struct Image {
pub mut:
	id             int
	width          int
	height         int
	nr_channels    int
	nr_mipmaps     int
	ok             bool
	data           voidptr
	ext            string
	simg_ok        bool
	simg           gfx.Image
	ssmp           gfx.Sampler
	path           string
	texture_filter TextureFilter = .linear
}

@[params]
pub struct ImageConfig {
pub:
	texture_filter ?TextureFilter
	max_mipmaps    int = 1 // a value below 1 means as many as possible
}

// destroy GPU resources associated with the image
fn (image &Image) destroy() {
	if image.ok {
		if image.simg.id > 0 {
			gfx.destroy_image(image.simg)
		}
		if image.ssmp.id > 0 {
			gfx.destroy_sampler(image.ssmp)
		}
	}
}

// create_image_with_filter creates an `Image` from `file` with the requested texture filter.
@[deprecated: 'use Context.create_image instead']
pub fn (mut ctx Context) create_image_with_filter(file string, texture_filter TextureFilter) !Image {
	return ctx.create_image(file, texture_filter: texture_filter)!
}

// create_image creates an `Image` from `file`. It can be called before run or from frame_fn.
pub fn (mut ctx Context) create_image(file string, cfg ImageConfig) !Image {
	if !os.exists(file) {
		$if android {
			image_data := os.read_apk_asset(file)!
			mut image := ctx.create_image_from_byte_array(image_data, cfg)!

			image.path = file

			return image
		} $else {
			return error('image file "${file}" not found')
		}
	}
	$if macos {
		if ctx.native_rendering {
			mut img := darwin_create_image(file)
			img.texture_filter = cfg.texture_filter or { ctx.config.texture_filter }

			img.id = ctx.image_cache.len
			unsafe {
				ctx.image_cache << img
			}
			return img
		}
	}

	mut img := load_image(file)!
	img.id = ctx.image_cache.len
	img.texture_filter = cfg.texture_filter or { ctx.config.texture_filter }
	if gfx.is_valid() {
		img.init_sokol_image()
	}
	// Cache the fully initialized image: Image is a value type, so appending
	// before init_sokol_image stores a copy whose simg is still empty. Draws
	// look up the cached copy, so an image created after startup would never
	// be drawn, and init_fn would create a second GPU image for the same file.
	unsafe {
		ctx.image_cache << img
	}
	return img
}

// mipmap_buffer_size returns the byte size of all generated mip levels,
// rejecting sums that could overflow or exceed what malloc(int) can allocate.
fn mipmap_buffer_size(width int, height int, max_mipmaps int) !int {
	mut size := u64(0)
	mipmaps := if max_mipmaps < gfx.sg_max_mipmaps && max_mipmaps > 0 {
		max_mipmaps
	} else {
		gfx.sg_max_mipmaps
	}
	for i in 1 .. mipmaps {
		w := width >> i
		h := height >> i
		if w < 1 || h < 1 {
			break
		}
		// 4 = img.nr_channels (RGBA); u64 prevents wrapping on 32-bit int.
		level_size := u64(w) * u64(h) * 4
		if level_size > u64(max_i32) - size {
			return error('mipmap buffer size overflow')
		}
		size += level_size
	}
	return int(size)
}

// adapted from https://github.com/floooh/sokol/issues/102#issuecomment-2926566603
// sokol_mipmap generates box-filtered mipmap levels 1..N for the base image
// already stored in `simg_desc.data.subimage[0][0]`, and sets
// `simg_desc.num_mipmaps` to the total level count (base level + generated).
// It returns the base pointer of the freshly allocated mip buffer, or nil
// when the image is too small for extra levels. The caller must `free()` the
// returned pointer after `gfx.make_image()` returns: sokol uploads (copies)
// the pixel data synchronously during `gfx.make_image()` on every backend,
// so the buffer is no longer needed afterwards.
fn sokol_mipmap(mut simg_desc gfx.ImageDesc, max_mipmaps int) voidptr {
	size := mipmap_buffer_size(simg_desc.width, simg_desc.height, max_mipmaps) or {
		simg_desc.num_mipmaps = 1
		return unsafe { nil }
	}
	mut levels := 0
	width := simg_desc.width
	height := simg_desc.height
	mipmaps := if max_mipmaps < gfx.sg_max_mipmaps && max_mipmaps > 0 {
		max_mipmaps
	} else {
		gfx.sg_max_mipmaps
	}
	for i in 1 .. mipmaps {
		w := width >> i
		h := height >> i
		if w < 1 || h < 1 {
			break
		}
		levels++
	}
	total := levels + 1 // base level + generated levels
	simg_desc.num_mipmaps = total
	if size == 0 {
		return unsafe { nil }
	}
	// use unsafe to access the data because we have to anyway
	mut target := unsafe { malloc(size) }
	base := target
	mut src_width := width
	mut src_height := height
	for level in 1 .. total {
		src := unsafe { &u8(simg_desc.data.subimage[0][level - 1].ptr) }
		target_width := src_width / 2
		target_height := src_height / 2
		for x in 0 .. target_width {
			for y in 0 .. target_height {
				// channels RGBA
				chans := 4
				for ch in 0 .. 4 {
					// avererage colors in a 2x2 square over the source image where (x*2|y*2) is the lower left corner
					mut color := 0
					sx := x * 2
					sy := y * 2
					color += unsafe { src[(sx + src_width * sy) * chans + ch] }
					color += unsafe { src[(sx + src_width * (sy + 1)) * chans + ch] }
					color += unsafe { src[((sx + 1) + src_width * (sy + 1)) * chans + ch] }
					color += unsafe { src[((sx + 1) + src_width * sy) * chans + ch] }
					color /= 4
					unsafe {
						target[(x + y * target_width) * chans + ch] = u8(color)
					}
				}
			}
		}
		src_width = target_width
		src_height = target_height
		level_bytes := int(u64(target_width) * u64(target_height) * 4)
		simg_desc.data.subimage[0][level].ptr = target
		simg_desc.data.subimage[0][level].size = uint(level_bytes)
		unsafe {
			target += level_bytes
		}
	}
	return base
}

// init_sokol_image initializes this `Image` for use with the
// sokol graphical backend system.
pub fn (mut img Image) init_sokol_image() &Image {
	// println('\n init sokol image ${img.path} ok=${img.simg_ok}')
	if img.data == unsafe { nil } {
		eprintln('gg: init_sokol_image() called with no pixel data for "${img.path}"')
		return img
	}
	if img.nr_channels != 4 {
		eprintln('gg: init_sokol_image() expects 4-channel RGBA data, got ${img.nr_channels} channels for "${img.path}"')
		return img
	}
	mut img_desc := gfx.ImageDesc{
		width:         img.width
		height:        img.height
		// wrap_u: .clamp_to_edge // XTODO SAMPLER
		// wrap_v: .clamp_to_edge
		label:         &char(img.path.str)
		d3d11_texture: 0
	}
	// `label` is only read synchronously inside `gfx.make_image()` (copied
	// into backend resources at creation time) and never retained, so
	// borrowing the pointer into `img.path` (which outlives this call) is
	// safe. A strdup here would leak instead, since nothing could free it.

	// NOTE the following code, sometimes, result in hard-to-detect visual errors/bugs:
	// img_size := uint(img.nr_channels * img.width * img.height)
	// As an example see https://github.com/vlang/vab/issues/239
	// The image will come out blank for some reason and no SOKOL_ASSERT
	// nor any CI check will/can currently catch this.
	// Since all of gg currently runs with more or less *defaults* from sokol_gfx/sokol_gl
	// we should currently just use the sum of each of the RGB and A channels (= 4) here instead.
	// Optimized PNG images that have no alpha channel is often optimized to only have
	// 3 (or less) channels which stbi will correctly detect and set as `img.nr_channels`
	// but the current sokol_gl context setup expects 4. It *should* be the same with
	// all other stbi supported formats.
	img_size := uint(4 * img.width * img.height)
	img_desc.data.subimage[0][0] = gfx.Range{
		ptr:  img.data
		size: img_size
	}
	mipmap_data := sokol_mipmap(mut img_desc, img.nr_mipmaps)
	img.nr_mipmaps = img_desc.num_mipmaps
	img.simg = gfx.make_image(&img_desc)
	if mipmap_data != unsafe { nil } {
		unsafe { free(mipmap_data) }
	}
	gfx_filter := img.texture_filter.gfx_filter()

	mut smp_desc := gfx.SamplerDesc{
		min_filter:    gfx_filter
		mag_filter:    gfx_filter
		mipmap_filter: .linear
		wrap_u:        .clamp_to_edge
		wrap_v:        .clamp_to_edge
	}

	img.ssmp = gfx.make_sampler(&smp_desc)

	img.simg_ok = true
	img.ok = true
	return img
}

// draw_image draws the provided image onto the screen.
pub fn (ctx &Context) draw_image(x f32, y f32, width f32, height f32, img_ &Image) {
	ctx.draw_image_with_config(
		img:       img_
		img_rect:  Rect{x, y, width, height}
		part_rect: Rect{0, 0, img_.width, img_.height}
	)
}

// new_streaming_image returns a cached `image_idx` of a special image, that
// can be updated *each frame* by calling:  gg.update_pixel_data(image_idx, buf)
// ... where buf is a pointer to the actual pixel data for the image.
// Note: you still need to call app.gg.draw_image after that, to actually draw it.
// Note: Sokol needs to be setup, *before* calling this function. In practice,
// this often means, that you have to call it once in the `init_fn` callback of
// gg.new_context, or gg.start, and then store the result in your app instance.
pub fn (mut ctx Context) new_streaming_image(w int, h int, channels int, sicfg StreamingImageConfig) int {
	mut img := Image{}
	img.width = w
	img.height = h
	img.nr_channels = channels // 4 bytes per pixel for .rgba8, see pixel_format
	mut img_desc := gfx.ImageDesc{
		width:        img.width
		height:       img.height
		pixel_format: sicfg.pixel_format
		num_slices:   1
		num_mipmaps:  1
		usage:        .stream
		label:        &char(img.path.str)
	}
	// Sokol requires that streamed images have NO .ptr/.size initially:
	img_desc.data.subimage[0][0] = gfx.Range{
		ptr:  0
		size: uint(0)
	}
	img.simg = gfx.make_image(&img_desc)

	mut smp_desc := gfx.SamplerDesc{
		wrap_u:     sicfg.wrap_u // SAMPLER
		wrap_v:     sicfg.wrap_v
		min_filter: sicfg.min_filter
		mag_filter: sicfg.mag_filter
	}

	img.ssmp = gfx.make_sampler(&smp_desc)
	img.simg_ok = true
	img.ok = true
	img_idx := ctx.cache_image(img)
	return img_idx
}

// update_pixel_data is a helper for working with image streams (i.e. images,
// that are updated dynamically by the CPU on each frame)
pub fn (mut ctx Context) update_pixel_data(cached_image_idx int, buf &u8) {
	mut image := ctx.get_cached_image_by_idx(cached_image_idx)
	image.update_pixel_data(buf)
	// refresh the CPU rasterizer's copy too; on the GPU path the registry is empty
	if ctx.r != unsafe { nil } && buf != unsafe { nil } {
		ctx.r.update_image_region(int(image.simg.id), voidptr(buf), 0, 0, image.width,
			image.height, image.nr_channels)
	}
}

// update_pixel_data updates the sokol specific pixel data associated
// with this `Image`.
pub fn (mut img Image) update_pixel_data(buf &u8) {
	if buf == unsafe { nil } {
		return
	}
	if img.width <= 0 || img.height <= 0 || img.nr_channels <= 0 {
		return
	}
	mut data := gfx.ImageData{}
	data.subimage[0][0].ptr = buf
	data.subimage[0][0].size = uint(img.width * img.height * img.nr_channels)
	gfx.update_image(img.simg, &data)
}

// create_image_with_size creates an `Image` from `file` in the given
// `width` x `height` dimension.
//
// TODO: copypasta
@[deprecated]
pub fn (mut ctx Context) create_image_with_size(file string, width int, height int) Image {
	if !gfx.is_valid() {
		// Sokol is not initialized yet, add stbi object to a queue/cache
		// ctx.image_queue << file
		mut img := load_image(file) or { return Image{} }
		img.texture_filter = ctx.config.texture_filter
		img.width = width
		img.height = height
		img.ok = false
		img.id = ctx.image_cache.len
		ctx.image_cache << img
		return img
	}
	return ctx.create_image(file) or { Image{} }
}

fn load_image(file string) !Image {
	if !os.exists(file) {
		return error('image file "${file}" not found')
	}
	stb_img := stbi.load(file)!
	return Image{
		width:       stb_img.width
		height:      stb_img.height
		nr_channels: stb_img.nr_channels
		ok:          stb_img.ok
		data:        stb_img.data
		ext:         stb_img.ext
		path:        file
	}
}

// create_image_from_memory creates an `Image` from the
// memory buffer `buf` of size `bufsize`.
//
// See also: create_image_from_byte_array
pub fn (mut ctx Context) create_image_from_memory(buf &u8, bufsize int, cfg ImageConfig) !Image {
	stb_img := stbi.load_from_memory(buf, bufsize)!
	mut img := Image{
		width:          stb_img.width
		height:         stb_img.height
		nr_channels:    stb_img.nr_channels
		ok:             stb_img.ok
		data:           stb_img.data
		ext:            stb_img.ext
		id:             ctx.image_cache.len
		texture_filter: cfg.texture_filter or { ctx.config.texture_filter }
	}
	if gfx.is_valid() {
		img.init_sokol_image()
	}
	ctx.image_cache << img
	return img
}

// create_image_from_memory_with_filter creates an `Image` from `buf` with the requested texture filter.
@[deprecated: 'use Context.create_image_from_memory instead']
pub fn (mut ctx Context) create_image_from_memory_with_filter(buf &u8, bufsize int, texture_filter TextureFilter) !Image {
	return ctx.create_image_from_memory(buf, bufsize, texture_filter: texture_filter)
}

// create_image_from_byte_array creates an `Image` from the
// byte array `b`.
//
// See also: create_image_from_memory
pub fn (mut ctx Context) create_image_from_byte_array(b []u8, cfg ImageConfig) !Image {
	return ctx.create_image_from_memory(b.data, b.len, cfg)
}

// create_image_from_byte_array_with_filter creates an `Image` from `b` with the requested texture filter.
@[deprecated: 'use Context.create_image_from_byte_array instead']
pub fn (mut ctx Context) create_image_from_byte_array_with_filter(b []u8, texture_filter TextureFilter) !Image {
	return ctx.create_image_from_memory(b.data, b.len, texture_filter: texture_filter)
}

pub struct StreamingImageConfig {
pub:
	pixel_format gfx.PixelFormat = .rgba8
	wrap_u       gfx.Wrap        = .clamp_to_edge
	wrap_v       gfx.Wrap        = .clamp_to_edge
	min_filter   gfx.Filter      = .linear
	mag_filter   gfx.Filter      = .linear
	num_mipmaps  int             = 1
	num_slices   int             = 1
}

fn (filter TextureFilter) gfx_filter() gfx.Filter {
	return match filter {
		.linear { .linear }
		.nearest { .nearest }
	}
}

fn (ctx &Context) image_from_draw_config(config DrawImageConfig) ?&Image {
	if !isnil(config.img) {
		return config.img
	}
	if config.img_id < 0 || config.img_id >= ctx.image_cache.len {
		return none
	}
	return &ctx.image_cache[config.img_id]
}

// draw_image_with_config takes in a config that details how the
// provided image should be drawn onto the screen
pub fn (ctx &Context) draw_image_with_config(config DrawImageConfig) {
	$if macos {
		if ctx.native_rendering {
			unsafe {
				img := ctx.image_from_draw_config(config) or {
					$if !noggverbose ? {
						eprintln('gg: failed to get image to draw natively')
					}
					return
				}
				if img.id < 0 || img.id >= ctx.image_cache.len {
					eprintln('gg: draw_image() bad img id ${img.id} (img cache len = ${ctx.image_cache.len})')
					return
				}
				if img.width == 0 {
					println('gg: draw_image() width=0')
					return
				}
				if !os.exists(img.path) {
					println('not exist path')
					return
				}
				x := config.img_rect.x
				y := config.img_rect.y
				width := if config.img_rect.width == 0 {
					// Calculate the width by dividing it by the height ratio.
					// e.g. the original image is 100x100, we're drawing 0x20. Find the ratio (5)
					// by dividing the	height	100 by 20, and then divide the width by 5.
					f32(img.width / (img.height / config.img_rect.height))
				} else {
					config.img_rect.width
				}
				height := if config.img_rect.height == 0 {
					// Same as above.
					f32(img.height / (img.width / config.img_rect.width))
				} else {
					config.img_rect.height
				}
				darwin_draw_image(x, ctx.height - (y + config.img_rect.height), width, height,
					img)
				return
			}
		}
	}

	id := if !isnil(config.img) { config.img.id } else { config.img_id }
	if id < 0 || id >= ctx.image_cache.len {
		eprintln('gg: draw_image() bad img id ${id} (img cache len = ${ctx.image_cache.len})')
		return
	}

	img := &ctx.image_cache[id]
	if !img.simg_ok {
		return
	}

	mut img_rect := config.img_rect
	if img_rect.width == 0 && img_rect.height == 0 {
		img_rect = Rect{img_rect.x, img_rect.y, img.width, img.height}
	}

	mut part_rect := config.part_rect
	if part_rect.width == 0 && part_rect.height == 0 {
		part_rect = Rect{part_rect.x, part_rect.y, img.width, img.height}
	}

	u0 := part_rect.x / img.width
	v0 := part_rect.y / img.height
	u1 := (part_rect.x + part_rect.width) / img.width
	v1 := (part_rect.y + part_rect.height) / img.height
	x0 := img_rect.x * ctx.scale
	y0 := img_rect.y * ctx.scale
	x1 := (img_rect.x + img_rect.width) * ctx.scale
	mut y1 := (img_rect.y + img_rect.height) * ctx.scale
	if img_rect.height == 0 {
		scale := f32(img.width) / f32(img_rect.width)
		y1 = f32(img_rect.y + int(f32(img.height) / scale)) * ctx.scale
	}

	flip_x := config.flip_x
	flip_y := config.flip_y

	mut u0f := if !flip_x { u0 } else { u1 }
	mut u1f := if !flip_x { u1 } else { u0 }
	mut v0f := if !flip_y { v0 } else { v1 }
	mut v1f := if !flip_y { v1 } else { v0 }

	// FIXME: is this okay?
	match config.effect {
		.alpha { ctx.r.load_pipeline(ctx.pipeline.alpha) }
		.add { ctx.r.load_pipeline(ctx.pipeline.add) }
		.multiply { ctx.r.load_pipeline(ctx.pipeline.multiply) }
		.screen { ctx.r.load_pipeline(ctx.pipeline.screen) }
	}

	ctx.r.enable_texture()
	ctx.r.texture(img.simg, img.ssmp)
	// keep the CPU rasterizer's texture registry in sync (no-op on GPU path).
	// Images are immutable here (stb data is 4 channels), so registering once is
	// enough; streaming images refresh their copy in `update_pixel_data`.
	if ctx.r != unsafe { nil } && img.data != unsafe { nil } {
		img_id := int(img.simg.id)
		if !ctx.r.is_image_registered(img_id) {
			filter_flag := if img.texture_filter == .linear { 1 } else { 0 }
			ctx.r.register_image(img_id, img.data, img.width, img.height, 4, filter_flag)
		}
	}

	if config.rotation != 0 {
		width := img_rect.width * ctx.scale
		height := (if img_rect.height > 0 { img_rect.height } else { img.height }) * ctx.scale

		ctx.r.push_matrix()
		ctx.r.translate(x0 + (width / 2), y0 + (height / 2), 0)
		ctx.r.rotate(ctx.r.rad(-config.rotation), 0, 0, 1)
		ctx.r.translate(-x0 - (width / 2), -y0 - (height / 2), 0)
	}

	ctx.r.begin_quads()
	ctx.r.c4b(config.color.r, config.color.g, config.color.b, config.color.a)
	ctx.r.v3f_t2f(x0, y0, config.z, u0f, v0f)
	ctx.r.v3f_t2f(x1, y0, config.z, u1f, v0f)
	ctx.r.v3f_t2f(x1, y1, config.z, u1f, v1f)
	ctx.r.v3f_t2f(x0, y1, config.z, u0f, v1f)
	ctx.r.end()

	if config.rotation != 0 {
		ctx.r.pop_matrix()
	}

	ctx.r.disable_texture()
}
