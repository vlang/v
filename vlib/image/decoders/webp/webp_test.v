/**********************************************************************
*
* Tests for the WEBP image decoder
*
* Copyright (c) 2026 Dario Deledda. All rights reserved.
* Use of this source code is governed by an MIT license
* that can be found in the LICENSE file.
*
**********************************************************************/

module webp

import image.decoders.common
import os

fn golden_path(name string, ext string) string {
	root := @DIR
	return '${root}/testdata/${name}.${ext}'
}

fn read_golden(name string, ext string) ![]u8 {
	return os.read_bytes(golden_path(name, ext)) or {
		return error('missing ${name}.${ext}')
	}
}

fn read_meta(name string) (int, int) {
	txt := os.read_file(golden_path(name, 'txt')) or { return 0, 0 }
	parts := txt.trim_space().split(' ')
	return parts[0].int(), parts[1].int()
}

fn cmp_rgba(got []u8, want []u8, label string) ! {
	if mismatch := rgba_mismatch(got, want) {
		return error('${label}: ${mismatch}')
	}
}

fn rgba_mismatch(got []u8, want []u8) ?string {
	if got.len != want.len {
		return 'len mismatch got ${got.len} want ${want.len}'
	}
	if got == want {
		return none
	}
	for i in 0 .. want.len {
		if got[i] != want[i] {
			return 'byte ${i} got ${got[i]} want ${want[i]}'
		}
	}
	return none
}

fn check_golden(name string) ! {
	data := read_golden(name, 'webp')!
	defer {
		// The fixture bytes belong to this comparison.
		unsafe { data.free() }
	}
	check_golden_data(name, data)!
}

fn check_golden_data(name string, data []u8) ! {
	want := read_golden(name, 'rgba')!
	defer {
		// The reference pixels belong to this comparison.
		unsafe { want.free() }
	}
	w, h := read_meta(name)
	got := decode(data) or {
		return error('decode failed for ${name}: ${err}')
	}
	defer {
		// The decoder returns a pixel buffer owned by this comparison.
		unsafe { got.rgba.free() }
	}
	if got.width != w || got.height != h {
		return error('${name}: size mismatch got ${got.width}x${got.height} want ${w}x${h}')
	}
	cmp_rgba(got.rgba, want, name)!
}

// ============================================================================
// Lossless (VP8L) fixtures
// ============================================================================

const solid_input = read_golden('lossless_solid_8', 'webp') or { panic(err) }
const solid_vp8l_chunk = vp8l_chunk_of(solid_input) or { panic('no VP8L chunk in lossless_solid_8') }

fn test_lossless_rgb() ! {
	check_golden('lossless_rgb_8')!
}

fn test_lossless_rgba() ! {
	check_golden('lossless_rgba_8')!
}

fn test_lossless_solid() ! {
	check_golden_data('lossless_solid_8', solid_input)!
}

fn test_lossless_noise() ! {
	check_golden('lossless_noise_8')!
}

fn test_lossless_palette() ! {
	check_golden('lossless_palette_8')!
}

fn test_lossless_transparent() ! {
	check_golden('lossless_transparent_8')!
}

fn test_lossless_odd_dims() ! {
	check_golden('lossless_odd_dims_8')!
}

fn test_lossless_odd_rgba() ! {
	check_golden('lossless_odd_rgba_8')!
}

fn test_lossless_wide() ! {
	check_golden('lossless_wide_8')!
}

fn test_lossless_tall() ! {
	check_golden('lossless_tall_8')!
}

fn test_lossless_large() ! {
	check_golden('lossless_large_8')!
}

// ============================================================================
// Lossy (VP8) fixtures
// ============================================================================

fn test_lossy_rgb() ! {
	check_golden('lossy_rgb_8')!
}

fn test_lossy_alpha() ! {
	check_golden('lossy_alpha_8')!
}

fn test_lossy_alpha_16() ! {
	check_golden('lossy_alpha_16')!
}

fn test_lossy_alpha_odd() ! {
	check_golden('lossy_alpha_odd_8')!
}

fn test_lossy_wide() ! {
	check_golden('lossy_wide_8')!
}

fn test_lossy_tall() ! {
	check_golden('lossy_tall_8')!
}

fn test_lossy_real() ! {
	check_golden('test')!
}

// ============================================================================
// Geometry (crop + scale) goldens.
// Meta: out_w out_h scale_w scale_h crop cx cy cw ch.
// ============================================================================

fn read_geom_meta(name string) (int, int, Options) {
	txt := os.read_file(golden_path(name, 'txt')) or { return 0, 0, Options{} }
	p := txt.trim_space().split(' ')
	if p.len < 9 {
		return 0, 0, Options{}
	}
	opts := Options{
		scale_w: p[2].int()
		scale_h: p[3].int()
		crop:    p[4].int() != 0
		crop_x:  p[5].int()
		crop_y:  p[6].int()
		crop_w:  p[7].int()
		crop_h:  p[8].int()
	}
	return p[0].int(), p[1].int(), opts
}

const geom_rgb_input = read_golden('lossless_rgb_8', 'webp') or { panic(err) }
const geom_odd_input = read_golden('lossless_odd_dims_8', 'webp') or { panic(err) }

fn check_geom_golden(name string, data []u8) ! {
	want := read_golden(name, 'rgba')!
	w, h, opts := read_geom_meta(name)
	got := decode_with(data, opts) or {
		return error('decode_with failed for ${name}: ${err}')
	}
	if got.width != w || got.height != h {
		return error('${name}: size mismatch got ${got.width}x${got.height} want ${w}x${h}')
	}
	cmp_rgba(got.rgba, want, name)!
}

fn test_geom_rgb_shrink() ! {
	check_geom_golden('geom_rgb_shrink', geom_rgb_input)!
}

fn test_geom_rgb_expand() ! {
	check_geom_golden('geom_rgb_expand', geom_rgb_input)!
}

fn test_geom_rgb_aspect() ! {
	check_geom_golden('geom_rgb_aspect', geom_rgb_input)!
}

fn test_geom_rgb_crop() ! {
	check_geom_golden('geom_rgb_crop', geom_rgb_input)!
}

fn test_geom_rgb_crop_scale() ! {
	check_geom_golden('geom_rgb_crop_scale', geom_rgb_input)!
}

fn test_geom_rgb_identity() ! {
	check_geom_golden('geom_rgb_identity', geom_rgb_input)!
}

fn test_geom_rgb_tiny() ! {
	check_geom_golden('geom_rgb_tiny', geom_rgb_input)!
}

fn test_geom_rgb_w2() ! {
	check_geom_golden('geom_rgb_w2', geom_rgb_input)!
}

fn test_geom_odd_shrink() ! {
	check_geom_golden('geom_odd_shrink', geom_odd_input)!
}

fn test_geom_odd_expand() ! {
	check_geom_golden('geom_odd_expand', geom_odd_input)!
}

fn test_geom_alpha_scale() ! {
	data := read_golden('lossy_alpha_8', 'webp')!
	defer {
		// The fixture bytes belong to this comparison.
		unsafe { data.free() }
	}
	check_geom_golden('geom_alpha_scale', data)!
}

fn expect_geom_fail(data []u8, opts Options, label string) ! {
	got := decode_with(data, opts) or { return }
	return error('${label}: expected error, got ${got.width}x${got.height}')
}

fn test_geom_crop_out_of_bounds() ! {
	data := geom_rgb_input
	expect_geom_fail(data, Options{ crop: true, crop_w: 99, crop_h: 99 }, 'crop oob')!
}

fn test_geom_crop_negative() ! {
	data := geom_rgb_input
	expect_geom_fail(data, Options{ crop: true, crop_x: -1, crop_w: 4, crop_h: 4 }, 'crop negative')!
}

fn test_geom_crop_zero_size() ! {
	data := geom_rgb_input
	expect_geom_fail(data, Options{ crop: true, crop_w: 0, crop_h: 4 }, 'crop zero')!
}

fn test_geom_scale_zero_is_noop() ! {
	data := geom_rgb_input
	plain := decode(data)!
	scaled := decode_with(data, Options{ scale_w: 0, scale_h: 0 })!
	if scaled.width != plain.width || scaled.height != plain.height {
		return error('scale zero: size mismatch ${scaled.width}x${scaled.height} vs ${plain.width}x${plain.height}')
	}
	cmp_rgba(scaled.rgba, plain.rgba, 'scale zero noop')!
}

fn test_geom_scale_negative() ! {
	data := geom_rgb_input
	expect_geom_fail(data, Options{ scale_w: -4, scale_h: 8 }, 'scale negative')!
}

// ============================================================================
// Animation (W12)
// ============================================================================

struct AnimMeta {
mut:
	nframes int
	loop    int
	w       int
	h       int
	bg_r    int
	bg_g    int
	bg_b    int
	bg_a    int
	durs    []int
}

fn read_anim_meta(name string) !AnimMeta {
	txt := os.read_file(golden_path(name, 'txt')) or {
		return error('missing ${name}.txt')
	}
	parts := txt.trim_space().split(' ')
	if parts.len < 8 {
		return error('bad anim meta for ${name}')
	}
	return AnimMeta{
		nframes: parts[0].int()
		loop:    parts[1].int()
		w:       parts[2].int()
		h:       parts[3].int()
		bg_r:    parts[4].int()
		bg_g:    parts[5].int()
		bg_b:    parts[6].int()
		bg_a:    parts[7].int()
		durs:    []int{len: parts.len - 8, init: parts[index + 8].int()}
	}
}

fn free_anim(mut a WebPAnimation) {
	for i in 0 .. a.frames.len {
		unsafe { a.frames[i].rgba.free() }
	}
	unsafe { a.frames.free() }
}

fn check_anim_golden(name string) ! {
	data := read_golden(name, 'webp')!
	defer {
		// Keep the fixture bytes through the animation and poster decodes.
		unsafe { data.free() }
	}
	meta := read_anim_meta(name)!
	mut anim := decode_animation(data) or {
		return error('decode_animation failed for ${name}: ${err}')
	}
	if anim.frame_count() != meta.nframes {
		free_anim(mut anim)
		return error('${name}: frames got ${anim.frame_count()} want ${meta.nframes}')
	}
	if anim.loop_count != meta.loop {
		free_anim(mut anim)
		return error('${name}: loop got ${anim.loop_count} want ${meta.loop}')
	}
	if anim.width != meta.w || anim.height != meta.h {
		free_anim(mut anim)
		return error('${name}: size mismatch')
	}
	if anim.bg_r != meta.bg_r || anim.bg_g != meta.bg_g
		|| anim.bg_b != meta.bg_b || anim.bg_a != meta.bg_a {
		free_anim(mut anim)
		return error('${name}: background mismatch')
	}
	for i in 0 .. anim.frames.len {
		f := anim.frames[i]
		if f.duration_ms != meta.durs[i] {
			free_anim(mut anim)
			return error('${name} frame ${i}: duration got ${f.duration_ms} want ${meta.durs[i]}')
		}
		want := read_golden('${name}_f${i}', 'rgba')!
		if mismatch := rgba_mismatch(f.rgba, want) {
			free_anim(mut anim)
			return error('${name} frame ${i}: ${mismatch}')
		}
	}
	free_anim(mut anim)
	// Poster (frame 0) via the plain decode path.
	poster := decode(data) or {
		return error('poster decode failed for ${name}: ${err}')
	}
	want0 := read_golden(name, 'rgba')!
	if mismatch := rgba_mismatch(poster.rgba, want0) {
		unsafe { poster.rgba.free() }
		return error('${name} poster: ${mismatch}')
	}
	unsafe { poster.rgba.free() }
}

fn test_anim_2frame() ! {
	check_anim_golden('animated_2frame')!
}

fn test_anim_3frame_loop2() ! {
	check_anim_golden('animated_3frame_loop2')!
}

fn test_anim_dispose_bg() ! {
	check_anim_golden('animated_dispose_bg')!
}

fn test_anim_offset_keep() ! {
	check_anim_golden('animated_offset_keep')!
}

fn test_anim_offset_dispose() ! {
	check_anim_golden('animated_offset_dispose')!
}

fn test_anim_blend() ! {
	check_anim_golden('animated_blend')!
}

fn test_anim_no_blend() ! {
	check_anim_golden('animated_no_blend')!
}

fn test_anim_mixed_codecs() ! {
	check_anim_golden('animated_mixed_codecs')!
}

fn test_anim_lossy_alpha_offset() ! {
	check_anim_golden('animated_lossy_alpha_offset')!
}

// fnv1a64_from extends a running 64-bit FNV-1a hash over a byte slice.
fn fnv1a64_from(h0 u64, b []u8) u64 {
	mut h := h0
	for v in b {
		h ^= u64(v)
		h *= u64(0x100000001b3)
	}
	return h
}

// fnv1a64 computes the 64-bit FNV-1a hash of a byte slice.
fn fnv1a64(b []u8) u64 {
	return fnv1a64_from(0xcbf29ce484222325, b)
}

// test_real_4webp checks a resized (64x48) real-world 100-frame animated
// WEBP. Frame contents are pinned with FNV-1a checksums from the
// reference implementation.
fn test_real_4webp() ! {
	data := read_golden('4', 'webp')!
	defer {
		// This test owns the compressed fixture bytes.
		unsafe { data.free() }
	}
	mut anim := decode_animation(data) or {
		return error('decode_animation failed for 4.webp: ${err}')
	}
	if anim.frame_count() != 100 {
		free_anim(mut anim)
		return error('4.webp: frames got ${anim.frame_count()} want 100')
	}
	if anim.loop_count != 0 {
		free_anim(mut anim)
		return error('4.webp: loop got ${anim.loop_count} want 0')
	}
	if anim.total_duration_ms() != 10000 {
		free_anim(mut anim)
		return error('4.webp: total duration got ${anim.total_duration_ms()} want 10000')
	}
	if anim.width != 64 || anim.height != 48 {
		free_anim(mut anim)
		return error('4.webp: canvas got ${anim.width}x${anim.height} want 64x48')
	}
	mut all := u64(0xcbf29ce484222325)
	for i in 0 .. anim.frames.len {
		f := anim.frames[i]
		if f.width != 64 || f.height != 48 {
			free_anim(mut anim)
			return error('4.webp frame ${i}: size mismatch')
		}
		all = fnv1a64_from(all, f.rgba)
		expected := match i {
			0 { u64(12416567360893434606) }
			33 { u64(5734615764875973948) }
			99 { u64(8193788520280428117) }
			else { continue }
		}
		h := fnv1a64(f.rgba)
		if h != expected {
			free_anim(mut anim)
			return error('4.webp frame ${i} fnv got ${h}')
		}
	}
	if all != u64(5598144098817850334) {
		free_anim(mut anim)
		return error('4.webp all-frame fnv got ${all}')
	}
	free_anim(mut anim)
}

// test_webp_player_4webp steps the viewer-facing player through every
// frame of 4.webp and checks each step matches decode_animation.
fn test_webp_player_4webp() ! {
	data := read_golden('4', 'webp')!
	defer {
		// This test owns the compressed fixture bytes.
		unsafe { data.free() }
	}
	mut anim := decode_animation(data)!
	mut player := new_webp_player(data)!
	if player.frame_count() != 100 || player.canvas_width() != 64
		|| player.canvas_height() != 48 || player.loop_count() != 0 {
		return error('4.webp player: header mismatch')
	}
	if player.delay_ms(0) != 100 {
		return error('4.webp player: delay_ms(0) got ${player.delay_ms(0)} want 100')
	}
	player.reset()
	for i in 0 .. 100 {
		rgba := player.step() or {
			return error('4.webp player: step ${i} failed: ${err}')
		}
		if rgba.len != anim.frames[i].rgba.len {
			return error('4.webp player: step ${i} size mismatch')
		}
		if rgba != anim.frames[i].rgba {
			return error('4.webp player: step ${i} content mismatch')
		}
	}
	// Stepping past the last frame errors until reset.
	mut stepped_past := false
	_ = player.step() or {
		stepped_past = true
		[]u8{}
	}
	if !stepped_past {
		return error('4.webp player: expected error when stepping past the last frame')
	}
	player.reset()
	first := player.step() or {
		return error('4.webp player: step after reset failed')
	}
	if first != anim.frames[0].rgba {
		return error('4.webp player: loop did not rewind to frame 0')
	}
	player.free()
	free_anim(mut anim)
}

fn test_anim_single() ! {
	check_anim_golden('animated_single')!
}

fn test_anim_frame_index_at() ! {
	mut anim := decode_animation(read_golden('animated_2frame', 'webp')!)!
	mut ok := anim.frame_index_at(0) == 0 && anim.frame_index_at(99) == 0
		&& anim.frame_index_at(100) == 1 && anim.frame_index_at(299) == 1
		&& anim.frame_index_at(300) == 0
	free_anim(mut anim)
	if !ok {
		return error('frame_index_at (loop 0) mismatch')
	}
	mut anim2 := decode_animation(read_golden('animated_3frame_loop2', 'webp')!)!
	ok = anim2.total_duration_ms() == 180 && anim2.frame_index_at(359) == 2
		&& anim2.frame_index_at(360) == 2 && anim2.is_animated()
	free_anim(mut anim2)
	if !ok {
		return error('frame_index_at (loop 2) mismatch')
	}
}

fn test_anim_static_rejected() ! {
	_ = decode_animation(geom_rgb_input) or {
		return
	}
	return error('expected not-animated error')
}

// --- malformed animation framing ---------------------------------------------

fn chunk_bytes(fourcc string, payload []u8) []u8 {
	mut c := []u8{cap: fourcc.len + 4 + payload.len}
	for b in fourcc {
		c << b
	}
	c << le32(payload.len)
	c << payload
	return c
}

fn vp8x_bytes(flags int, w int, h int) []u8 {
	wm := w - 1
	hm := h - 1
	return [u8(flags), 0, 0, 0, u8(wm & 0xff), u8((wm >> 8) & 0xff), u8((wm >> 16) & 0xff),
		u8(hm & 0xff), u8((hm >> 8) & 0xff), u8((hm >> 16) & 0xff)]
}

fn anim_payload(bg int, loop int) []u8 {
	mut p := le32(bg)
	p << u8(loop & 0xff)
	p << u8((loop >> 8) & 0xff)
	return p
}

fn anmf_payload(x int, y int, w int, h int, dur int, flags int, inner []u8) []u8 {
	xh := x / 2
	yh := y / 2
	wm := w - 1
	hm := h - 1
	// `p << a << b` would append `a << b`, a shift, so each field is one array.
	mut p := []u8{}
	p << [u8(xh & 0xff), u8((xh >> 8) & 0xff), u8((xh >> 16) & 0xff)]
	p << [u8(yh & 0xff), u8((yh >> 8) & 0xff), u8((yh >> 16) & 0xff)]
	p << [u8(wm & 0xff), u8((wm >> 8) & 0xff), u8((wm >> 16) & 0xff)]
	p << [u8(hm & 0xff), u8((hm >> 8) & 0xff), u8((hm >> 16) & 0xff)]
	p << [u8(dur & 0xff), u8((dur >> 8) & 0xff), u8((dur >> 16) & 0xff)]
	p << u8(flags)
	p << inner
	return p
}

fn read_le32(b []u8) int {
	return int(b[0]) | (int(b[1]) << 8) | (int(b[2]) << 16) | (int(b[3]) << 24)
}

// vp8l_chunk_of extracts the VP8L chunk (header + payload) from a golden.
fn vp8l_chunk_of(data []u8) ?[]u8 {
	mut pos := 12
	for pos + 8 <= data.len {
		size := read_le32(data[pos + 4..pos + 8])
		if data[pos..pos + 4] == 'VP8L'.bytes() {
			return data[pos..pos + 8 + size]
		}
		pos += 8 + size + (size % 2)
	}
	return none
}

const animated_canvas_8x8_chunk = chunk_bytes('VP8X', vp8x_bytes(0x02, 8, 8))

// riff_wrap copies this white-background, infinite-loop header into each test's buffer.
const standard_anim_chunk = chunk_bytes('ANIM', anim_payload(0xFFFFFFFF, 0))

const anmf_without_image = chunk_bytes('ANMF', anmf_payload(0, 0, 8, 8, 100, 0, []u8{}))

const solid_frame_chunk = chunk_bytes('ANMF', anmf_payload(0, 0, 8, 8, 100, 0, solid_vp8l_chunk))

fn test_malformed_anim_anmf_without_anim() ! {
	data := riff_wrap('WEBP', [
		animated_canvas_8x8_chunk,
		anmf_without_image,
	])
	expect_fail(data, 'anmf without anim')!
}

fn test_malformed_anim_duplicate_anim() ! {
	data := riff_wrap('WEBP', [
		animated_canvas_8x8_chunk,
		standard_anim_chunk,
		standard_anim_chunk,
		solid_frame_chunk,
	])
	expect_fail(data, 'duplicate anim')!
}

fn test_malformed_anim_short_anim() ! {
	data := riff_wrap('WEBP', [
		animated_canvas_8x8_chunk,
		chunk_bytes('ANIM', [u8(0), 0, 0, 0, 0]),
	])
	expect_fail(data, 'short anim')!
}

fn test_malformed_anim_short_anmf() ! {
	data := riff_wrap('WEBP', [
		animated_canvas_8x8_chunk,
		standard_anim_chunk,
		chunk_bytes('ANMF', [u8(0), 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]),
	])
	expect_fail(data, 'short anmf')!
}

fn test_malformed_anim_anmf_no_image() ! {
	data := riff_wrap('WEBP', [
		animated_canvas_8x8_chunk,
		standard_anim_chunk,
		anmf_without_image,
	])
	expect_fail(data, 'anmf no image')!
}

fn test_malformed_anim_frame_outside_canvas() ! {
	data := riff_wrap('WEBP', [
		animated_canvas_8x8_chunk,
		standard_anim_chunk,
		chunk_bytes('ANMF', anmf_payload(4, 4, 8, 8, 100, 0, []u8{})),
	])
	expect_fail(data, 'frame outside canvas')!
}

fn test_malformed_anim_image_outside_anmf() ! {
	data := riff_wrap('WEBP', [
		animated_canvas_8x8_chunk,
		standard_anim_chunk,
		solid_vp8l_chunk,
	])
	expect_fail(data, 'image outside anmf')!
}

fn test_malformed_anim_flag_no_frames() ! {
	data := riff_wrap('WEBP', [
		animated_canvas_8x8_chunk,
		standard_anim_chunk,
	])
	expect_fail(data, 'anim flag no frames')!
}

fn test_malformed_anim_no_vp8x() ! {
	data := riff_wrap('WEBP', [
		standard_anim_chunk,
		anmf_without_image,
	])
	expect_fail(data, 'anim without vp8x')!
}

fn test_malformed_anim_flag_not_set() ! {
	data := riff_wrap('WEBP', [
		chunk_bytes('VP8X', vp8x_bytes(0x00, 8, 8)),
		standard_anim_chunk,
		anmf_without_image,
	])
	expect_fail(data, 'anmf without anim flag')!
}

fn test_malformed_anim_size_mismatch() ! {
	data := riff_wrap('WEBP', [
		animated_canvas_8x8_chunk,
		standard_anim_chunk,
		chunk_bytes('ANMF', anmf_payload(0, 0, 4, 4, 100, 0, solid_vp8l_chunk)),
	])
	expect_fail(data, 'anmf size mismatch')!
}

fn test_malformed_anim_alph_with_vp8l() ! {
	mut inner := chunk_bytes('ALPH', [u8(0), 0, 0, 0])
	inner << solid_vp8l_chunk
	data := riff_wrap('WEBP', [
		animated_canvas_8x8_chunk,
		standard_anim_chunk,
		chunk_bytes('ANMF', anmf_payload(0, 0, 8, 8, 100, 0, inner)),
	])
	expect_fail(data, 'alph with vp8l')!
}

// ============================================================================
// Malformed-input tests: the decoder must return an error, not panic.
// ============================================================================

fn le32(v int) []u8 {
	return [u8(v & 0xff), u8((v >> 8) & 0xff), u8((v >> 16) & 0xff), u8((v >> 24) & 0xff)]
}

fn riff_wrap(fourcc string, chunks [][]u8) []u8 {
	mut size := fourcc.len
	for c in chunks {
		size += c.len + c.len % 2
	}
	mut out := []u8{cap: 8 + size}
	out << 'RIFF'.bytes()
	out << le32(size)
	for b in fourcc {
		out << b
	}
	for c in chunks {
		out << c
		if c.len % 2 == 1 {
			out << u8(0)
		}
	}
	return out
}

fn expect_fail(data []u8, label string) ! {
	got := decode(data) or { return }
	return error('${label}: expected error, got ${got.width}x${got.height}')
}

fn test_malformed_bad_riff_magic() ! {
	mut d := []u8{cap: 12}
	d << 'NSIF'.bytes()
	d << le32(4)
	d << 'WEBP'.bytes()
	expect_fail(d, 'bad riff')!
}

fn test_malformed_bad_webp_fourcc() ! {
	expect_fail(riff_wrap('XXXX', []), 'bad fourcc')!
}

fn test_malformed_too_short() ! {
	expect_fail([u8(0x52), u8(49), u8(70), u8(70)], 'too short')!
}

fn test_malformed_negative_chunk_size() ! {
	// Chunk sizes are u32 on the wire; a high-bit value must never become a
	// negative int before the bounds check and slice.
	mut d := []u8{}
	d << 'RIFF'.bytes()
	d << le32(12)
	d << 'WEBP'.bytes()
	d << 'VP8 '.bytes()
	d << [u8(0xf8), 0xff, 0xff, 0xff]
	mut failed := false
	decode(d) or {
		assert err.msg().contains('exceeds maximum supported size'), err.msg()
		failed = true
	}
	assert failed, 'negative chunk size should be rejected'

	// A negative RIFF size must be rejected too, not silently treated as a
	// tiny container.
	mut r := []u8{}
	r << 'RIFF'.bytes()
	r << [u8(0xf8), 0xff, 0xff, 0xff]
	r << 'WEBP'.bytes()
	failed = false
	decode(r) or {
		assert err.msg().contains('exceeds maximum supported size'), err.msg()
		failed = true
	}
	assert failed, 'negative RIFF size should be rejected'
}

fn test_malformed_riff_size_exceeds() ! {
	mut d := []u8{cap: 12}
	d << 'RIFF'.bytes()
	d << le32(1000)
	d << 'WEBP'.bytes()
	expect_fail(d, 'riff size exceeds')!
}

fn test_malformed_no_image_chunk() ! {
	// VP8X only, no image chunk.
	vp8x := chunk_bytes('VP8X', [u8(0), 0, 0, 0, 9, 0, 0, 9, 0, 0])
	expect_fail(riff_wrap('WEBP', [vp8x]), 'no image chunk')!
}

fn test_malformed_vp8l_bad_signature() ! {
	vp8l := chunk_bytes('VP8L', [u8(0x00), 0, 0, 0])
	expect_fail(riff_wrap('WEBP', [vp8l]), 'vp8l bad sig')!
}

fn test_malformed_vp8l_bad_version() ! {
	// signature 0x2f, width=1(14b), height=1(14b), alpha=0, version=1
	mut bits := 0
	bits |= (0) << 0 // width-1 = 0
	bits |= (0) << 14 // height-1 = 0
	bits |= (0) << 28 // alpha
	bits |= (1) << 29 // version = 1
	vp8l := chunk_bytes('VP8L', [u8(0x2f), u8(bits & 0xff), u8((bits >> 8) & 0xff),
		u8((bits >> 16) & 0xff), u8((bits >> 24) & 0xff)])
	expect_fail(riff_wrap('WEBP', [vp8l]), 'vp8l bad version')!
}

fn test_malformed_vp8_non_keyframe() ! {
	// frame header with keyframe bit set (bit0=1 => not keyframe)
	vp8 := chunk_bytes('VP8 ', [u8(0x01), 0, 0, 0])
	expect_fail(riff_wrap('WEBP', [vp8]), 'vp8 non-keyframe')!
}

fn test_malformed_vp8_bad_codeword() ! {
	// keyframe (bit0=0), show=1, but wrong code word
	body := [u8(0x10), 0, 0, 0, 0, 0, 0, 0, 0, 0]
	vp8 := chunk_bytes('VP8 ', body)
	expect_fail(riff_wrap('WEBP', [vp8]), 'vp8 bad codeword')!
}

const truncated_vp8l_chunk = chunk_bytes('VP8L', [u8(0x2f), 0, 0, 0])

fn test_ignores_vp8x_and_alph_reserved_fields() ! {
	data := read_golden('lossy_alpha_8', 'webp')!
	assert data[12..16].bytestr() == 'VP8X'
	assert data[30..34].bytestr() == 'ALPH'
	original := decode(data)!
	for offset, mask in {
		20: u8(0xc1)
		21: u8(0xff)
		22: u8(0xff)
		23: u8(0xff)
		38: u8(0xc0)
	} {
		mut modified := data.clone()
		modified[offset] |= mask
		img := decode(modified)!
		assert img.width == original.width && img.height == original.height
		assert img.rgba == original.rgba
	}
}

fn test_malformed_alph_without_vp8x() ! {
	vp8 := chunk_bytes('VP8 ', [u8(0x10), 0, 0, 0])
	alph := chunk_bytes('ALPH', [u8(0)])
	expect_fail(riff_wrap('WEBP', [vp8, alph]), 'alph without vp8x')!
}

fn test_malformed_animation_rejected() ! {
	anmf := chunk_bytes('ANMF', [u8(0), 0, 0, 0])
	vp8l := truncated_vp8l_chunk
	expect_fail(riff_wrap('WEBP', [anmf, vp8l]), 'animation rejected')!
}

fn test_output_options_reject_unrepresentable_buffers() ! {
	data := os.read_bytes(golden_path('test', 'webp'))!
	for opts in [Options{ scale_w: max_int, scale_h: 1 }, Options{ scale_h: max_int },
		Options{ crop: true, crop_x: 1, crop_w: max_int, crop_h: 1 }] {
		decode_with(data, opts) or { continue }
		assert false, 'unrepresentable output options must return an error'
	}
}

fn test_arena_keeps_owned_headers_across_growth() {
	mut arena := Arena{}
	for i in 0 .. 1025 {
		values := [i]
		arena.track(values)
		assert arena.blocks[i].data == values.data
		assert arena.blocks[i].element_size == sizeof(int)
	}
	arena.free_all()
	arena.free_all()
	assert arena.n == 0
	assert arena.blocks.len == 0
}

// --- metadata ----------------------------------------------------------------

fn test_metadata_of_a_file_with_exif() ! {
	meta := decode_metadata(read_golden('test', 'webp')!)!
	assert meta.exif.len == 8992
	// EXIF data starts with a TIFF header, little-endian here.
	assert meta.exif[..4] == [u8(`I`), `I`, `*`, 0]
	assert meta.icc_profile.len == 0
	assert meta.xmp.len == 0
}

fn test_metadata_of_a_file_without_metadata() ! {
	meta := decode_metadata(solid_input)!
	assert meta.icc_profile.len == 0
	assert meta.exif.len == 0
	assert meta.xmp.len == 0
}

fn test_metadata_returns_each_chunk_as_raw_bytes() ! {
	// An odd length, so that the file pads the chunk, and bytes that are not UTF-8.
	icc := [u8(0), 0xff, 0xfe, 1, 2]
	exif := [u8(`M`), `M`, 0, `*`, 0x80, 0]
	xmp := '<x:xmpmeta xmlns:x="adobe:ns:meta/"/>'.bytes()
	data := riff_wrap('WEBP', [
		chunk_bytes('VP8X', vp8x_bytes(0x2c, 8, 8)),
		chunk_bytes('ICCP', icc),
		solid_vp8l_chunk,
		chunk_bytes('EXIF', exif),
		chunk_bytes('XMP ', xmp),
	])
	meta := decode_metadata(data)!
	assert meta.icc_profile == icc
	assert meta.exif == exif
	assert meta.xmp == xmp
	img := decode(data)!
	assert img.width == 8 && img.height == 8
}

fn test_metadata_keeps_the_first_chunk_of_each_kind() ! {
	data := riff_wrap('WEBP', [
		chunk_bytes('VP8X', vp8x_bytes(0x0c, 8, 8)),
		solid_vp8l_chunk,
		chunk_bytes('EXIF', []u8{}),
		chunk_bytes('EXIF', [u8(1)]),
		chunk_bytes('XMP ', [u8(2)]),
		chunk_bytes('XMP ', [u8(3)]),
	])
	meta := decode_metadata(data)!
	// An empty first chunk is still the first one.
	assert meta.exif.len == 0
	assert meta.xmp == [u8(2)]
}

const exif_canvas_8x8_chunk = chunk_bytes('VP8X', vp8x_bytes(0x08, 8, 8))

fn test_metadata_is_a_copy_of_the_input() ! {
	mut data := riff_wrap('WEBP', [
		exif_canvas_8x8_chunk,
		solid_vp8l_chunk,
		chunk_bytes('EXIF', [u8(1), 2, 3, 4]),
	])
	meta := decode_metadata(data)!
	for i in 0 .. data.len {
		data[i] = 0
	}
	assert meta.exif == [u8(1), 2, 3, 4]
}

fn test_metadata_does_not_decode_the_pixels() ! {
	// A VP8L chunk with a signature and no image data: `decode` rejects the file.
	data := riff_wrap('WEBP', [
		exif_canvas_8x8_chunk,
		chunk_bytes('VP8L', [u8(0x2f), 0, 0, 0, 0]),
		chunk_bytes('EXIF', [u8(7)]),
	])
	expect_fail(data, 'vp8l without image data')!
	meta := decode_metadata(data)!
	assert meta.exif == [u8(7)]
}

fn test_metadata_of_an_animation() ! {
	data := riff_wrap('WEBP', [
		chunk_bytes('VP8X', vp8x_bytes(0x0a, 8, 8)),
		standard_anim_chunk,
		solid_frame_chunk,
		chunk_bytes('EXIF', [u8(5), 6]),
	])
	meta := decode_metadata(data)!
	assert meta.exif == [u8(5), 6]
	mut anim := decode_animation(data)!
	assert anim.frame_count() == 1
	free_anim(mut anim)
}

fn test_metadata_of_a_truncated_file_is_an_error() ! {
	data := read_golden('test', 'webp')!
	decode_metadata(data[..data.len / 2]) or { return }
	return error('expected an error for a truncated file')
}

fn test_lossy_alpha_flag_without_alpha_chunk() ! {
	data := read_golden('lossy_rgb_8', 'webp')!
	original := decode(data)!
	header := chunk_bytes('VP8X', vp8x_bytes(0x10, original.width, original.height))
	extended := riff_wrap('WEBP', [header, data[12..]])
	img := decode(extended)!
	assert img.rgba == original.rgba
	assert img.rgba[3] == 255
}

// --- regression tests for issues #38704-#38707 -------------------------------

// A prefix code with a single symbol must take no bits, whatever code
// length is stored for that symbol (#38704).
fn test_huffman_single_symbol_any_length() ! {
	mut arena := Arena{}
	for length, sym in {
		2: 2
		8: 8
	} {
		mut code_lengths := []int{len: 16}
		code_lengths[sym] = length
		tree := new_huffman_tree(mut arena, code_lengths)!
		assert tree.single == sym, 'single symbol ${sym} with length ${length}: got ${tree.single}'
		mut br := common.new_bitreader_lsb([u8(0xff), 0xff])
		got := huff_decode(&tree, mut br)!
		assert got == sym, 'huff_decode single length ${length}: got ${got} want ${sym}'
		// No bits may be consumed for a single-symbol code.
		assert int(br.read_bits(1)!) == 1, 'single-symbol decode consumed bits (length ${length})'
	}
	arena.free_all()
}

// setup_token_partitions must error, not panic, when the partition size
// table is truncated (#38706).
fn test_setup_token_partitions_truncated_table() ! {
	mut d := WebpDecoder{}
	d.setup_token_partitions([u8(1), 2], 3) or { return }
	return error('expected error for truncated partition table')
}

fn test_setup_token_partitions_valid_table() ! {
	mut d := WebpDecoder{}
	// Three partition sizes of 1 byte each, then four data bytes.
	after := [u8(1), 0, 0, 1, 0, 0, 1, 0, 0, 10, 20, 30, 40]
	parts := d.setup_token_partitions(after, 3)!
	assert parts.len == 4
	assert parts[0].data == [u8(10)]
	assert parts[1].data == [u8(20)]
	assert parts[2].data == [u8(30)]
	assert parts[3].data == [u8(40)]
}

// decode_vp8_residuals must report whether any coefficient was read, so
// the loop filter can skip inner edges of coefficient-free 16x16
// macroblocks (#38705).
fn make_bands_ptr() [][][][]int {
	mut bands := [][][][]int{len: 4}
	for t in 0 .. 4 {
		mut type_bands := [][][]int{len: 17}
		for b in 0 .. 17 {
			mut band := [][]int{len: 4}
			for c in 0 .. 4 {
				// 11 probas: get_large_value reads p[9 + bit1].
				band[c] = []int{len: 11, init: 255}
			}
			type_bands[b] = band
		}
		bands[t] = type_bands
	}
	return bands
}

fn test_decode_vp8_residuals_reports_coefficients() ! {
	mut d := WebpDecoder{}
	d.arena.init_scratch(4096)
	dq := QuantMat{
		y1:       [1, 1]
		y2:       [1, 1]
		uv:       [1, 1]
		uv_quant: 0
	}
	block := MbBlock{
		segment: 0
		skip:    0
		is_i4x4: 0
		imodes:  []int{}
		uvmode:  0
	}
	mut nz := NzState{
		mb_x:        0
		above_nz:    [0]
		above_nz_dc: [0]
		left_nz:     0
		left_nz_dc:  0
	}
	// Zero bytes make every first-proba bit 0: each get_coeffs call stops
	// at its first position, so no coefficient is read.
	_, has_nz := d.decode_vp8_residuals(mut new_boolean_decoder([u8(0), 0, 0, 0, 0, 0, 0, 0], 0, -1),
		&block, &dq, make_bands_ptr(), mut nz)!
	assert !has_nz, 'all-zero residuals must report no coefficients'
	// 0xff bytes make the first-proba bits 1, so each block decodes at
	// least one coefficient token.
	_, has_nz2 := d.decode_vp8_residuals(mut new_boolean_decoder([u8(0xff), 0xff, 0xff, 0xff, 0xff,
		0xff, 0xff, 0xff], 0, -1),
		&block, &dq, make_bands_ptr(), mut nz)!
	assert has_nz2, 'residuals with coefficient tokens must report coefficients'
}

// A VP8X canvas size that differs from the lossy frame must be rejected
// (#38707), with or without an ALPH chunk.
fn test_vp8x_canvas_size_mismatch_lossy() ! {
	data := read_golden('lossy_rgb_8', 'webp')!
	original := decode(data)!
	header := chunk_bytes('VP8X', vp8x_bytes(0x00, original.width + 4, original.height))
	extended := riff_wrap('WEBP', [header, data[12..]])
	expect_fail(extended, 'vp8x canvas wider than lossy frame')!
}

fn test_vp8x_canvas_size_mismatch_lossy_alpha() ! {
	data := read_golden('lossy_alpha_8', 'webp')!
	assert data[12..16].bytestr() == 'VP8X'
	mut modified := data.clone()
	// VP8X payload starts at byte 20; width-1 is payload bytes 4..6.
	modified[24] += 4
	expect_fail(modified, 'vp8x canvas wider than lossy frame with alpha')!
}

// The lossless frame must match the VP8X canvas in both dimensions too (#38707).
fn test_vp8x_canvas_size_mismatch_lossless() ! {
	original := decode(solid_input)!
	matching := chunk_bytes('VP8X', vp8x_bytes(0x00, 8, 8))
	img := decode(riff_wrap('WEBP', [matching, solid_vp8l_chunk]))!
	assert img.width == 8 && img.height == 8
	assert img.rgba == original.rgba
	for size in [[12, 8], [4, 8], [8, 12], [8, 4]] {
		header := chunk_bytes('VP8X', vp8x_bytes(0x00, size[0], size[1]))
		decode(riff_wrap('WEBP', [header, solid_vp8l_chunk])) or {
			assert err.msg().contains('does not match VP8L frame'), 'canvas ${size}: ${err}'
			continue
		}
		assert false, 'canvas ${size} must not match an 8x8 lossless frame'
	}
}

// check_unfiltered_inner_edges decodes a 32x16 frame without the skip flag whose second
// 16x16 macroblock has no coefficients. Its inner edges, such as the one at row 8 of
// column 20, must not be filtered (#38705). The expected values come from libwebp.
fn check_unfiltered_inner_edges(data []u8) ! {
	img := decode(data)!
	assert img.width == 32 && img.height == 16
	red := []u8{len: 16, init: img.rgba[(index * 32 + 20) * 4]}
	assert red == [u8(139), 139, 139, 139, 139, 139, 139, 139, 122, 122, 122, 122, 122, 122, 122,
		122]
}

fn test_lossy_inner_edges_without_coefficients_normal_filter() ! {
	check_unfiltered_inner_edges([u8(0x52), 0x49, 0x46, 0x46, 0x24, 0x00, 0x00, 0x00, 0x57, 0x45,
		0x42, 0x50, 0x56, 0x50, 0x38, 0x20, 0x17, 0x00, 0x00, 0x00, 0x30, 0x01, 0x00, 0x9d, 0x01,
		0x2a, 0x20, 0x00, 0x10, 0x00, 0x0f, 0xc0, 0xfe, 0x00, 0x00, 0x0f, 0x9d, 0x00, 0x00, 0xc7,
		0x58, 0x00, 0x00, 0x00])!
}

fn test_lossy_inner_edges_without_coefficients_simple_filter() ! {
	check_unfiltered_inner_edges([u8(0x52), 0x49, 0x46, 0x46, 0x24, 0x00, 0x00, 0x00, 0x57, 0x45,
		0x42, 0x50, 0x56, 0x50, 0x38, 0x20, 0x17, 0x00, 0x00, 0x00, 0x32, 0x01, 0x00, 0x9d, 0x01,
		0x2a, 0x20, 0x00, 0x10, 0x00, 0x1f, 0xc0, 0xfe, 0x00, 0x00, 0x0f, 0x9d, 0x00, 0x00, 0xc7,
		0x58, 0x00, 0x00, 0x00])!
}
