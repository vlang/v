// PNG encoding with SaveOptions: indexed palettes, deflate levels, Adam7,
// scanline filtering, and PNG-3 metadata chunk ordering.
module png

import compress.deflate
import image
import image.color
import image.internal
import io

// FilterStrategy selects the PNG scanline filter used when encoding.
pub enum FilterStrategy {
	none
	sub
	up
	average
	paeth
	adaptive
}

// SaveOptions configures PNG encoding. Chunk order is chosen automatically:
// cICP, mDCV, cLLI before PLTE; tRNS and eXIf before IDAT; iDOT after IDAT.
@[params]
pub struct SaveOptions {
	// palette enables indexed color (PLTE) and quantizes each pixel to the
	// nearest palette entry. 1..=256 entries select 1, 2, 4 or 8-bit indices.
	palette           []color.NRGBA
	compression_level int            = 6
	filter            FilterStrategy = .adaptive
	interlace         bool
	cicp              ?CICP
	mdcv              ?MDCV
	clli              ?CLLI
	exif              []u8
	idot              []u8
}

const adam7_x_orig = [0, 4, 0, 2, 0, 1, 0]
const adam7_y_orig = [0, 0, 4, 0, 2, 0, 1]
const adam7_x_step = [8, 8, 4, 4, 2, 2, 1]
const adam7_y_step = [8, 8, 8, 4, 4, 2, 2]

// encode_to_bytes_with_options encodes img as a PNG using opts.
pub fn encode_to_bytes_with_options(img image.Image, opts SaveOptions) ![]u8 {
	options := validate_save_options(opts)!
	bounds := img.bounds()
	w := bounds.dx()
	h := bounds.dy()
	if w <= 0 || h <= 0 || w > max_i32 || h > max_i32
		|| u64(w) * u64(h) > max_dimensions || u64(w) * u64(h) * 4 > u64(max_int) {
		return error('image: invalid or oversized image dimensions')
	}

	mut pixels := []u8{len: w * h * 4}
	for y in 0 .. h {
		for x in 0 .. w {
			c := color.to_nrgba(img.at(bounds.min.x + x, bounds.min.y + y))
			i := (y * w + x) * 4
			pixels[i] = c.r
			pixels[i + 1] = c.g
			pixels[i + 2] = c.b
			pixels[i + 3] = c.a
		}
	}

	mut depth := u8(8)
	mut color_type := u8(6)
	mut indices := []u8{}
	if options.palette.len > 0 {
		depth = palette_depth(options.palette.len)
		color_type = 3
		indices = quantize(pixels, options.palette)
	}

	raw := filter_image(pixels, indices, w, h, depth, color_type == 3, options.filter,
		options.interlace)!
	compressed := deflate.compress(raw, format: .zlib, level: options.compression_level)!
	if compressed.len > max_idat_size {
		return error('png: compressed IDAT too large')
	}

	mut out := []u8{}
	out << signature.bytes()
	header := Header{
		width:         w
		height:        h
		bit_depth:     depth
		color_type:    color_type
		compression:   0
		filter_method: 0
		interlace:     if options.interlace { 1 } else { 0 }
	}
	out << make_chunk('IHDR', header.to_bytes())

	// PNG-3 color space chunks must precede PLTE and IDAT.
	if c := options.cicp {
		out << make_chunk('cICP', c.to_bytes())
	}
	if m := options.mdcv {
		out << make_chunk('mDCV', m.to_bytes())
	}
	if c := options.clli {
		out << make_chunk('cLLI', c.to_bytes())
	}
	if color_type == 3 {
		mut plte := []u8{len: options.palette.len * 3}
		mut trns := []u8{len: options.palette.len}
		mut has_alpha := false
		for i, c in options.palette {
			plte[i * 3] = c.r
			plte[i * 3 + 1] = c.g
			plte[i * 3 + 2] = c.b
			trns[i] = c.a
			if c.a != 255 {
				has_alpha = true
			}
		}
		out << make_chunk('PLTE', plte)
		if has_alpha {
			out << make_chunk('tRNS', trns)
		}
	}
	// eXIf must precede IDAT.
	if options.exif.len > 0 {
		out << make_chunk('eXIf', options.exif)
	}

	out << make_chunk('IDAT', compressed)
	// Apple's iDOT is an ancillary chunk emitted after IDAT.
	if options.idot.len > 0 {
		out << make_chunk('iDOT', options.idot)
	}
	out << make_chunk('IEND', []u8{})
	return out
}

// save_with_options writes img to writer as a PNG configured by opts.
pub fn save_with_options(mut writer io.Writer, img image.Image, opts SaveOptions) ! {
	internal.write_encoded(mut writer, encode_to_bytes_with_options(img, opts)!)!
}

fn validate_save_options(opts SaveOptions) !SaveOptions {
	if opts.compression_level < 0 || opts.compression_level > 9 {
		return error('png: compression level must be between 0 and 9')
	}
	if int(opts.filter) < 0 || int(opts.filter) > int(FilterStrategy.adaptive) {
		return error('png: invalid filter strategy')
	}
	if opts.palette.len > 256 {
		return error('png: palette must have at most 256 entries')
	}
	if c := opts.cicp {
		if c.matrix_coefficients != 0 || c.video_full_range_flag > 1 {
			return error('png: invalid cICP chunk')
		}
	}
	if m := opts.mdcv {
		if opts.cicp == none {
			return error('png: mDCV requires cICP')
		}
		chroma := [m.r_x, m.r_y, m.g_x, m.g_y, m.b_x, m.b_y, m.w_x, m.w_y]
		for v in chroma {
			if v > 50000 {
				return error('png: invalid mDCV chromaticity')
			}
		}
		if m.max_luminance > max_i32 || m.min_luminance > max_i32 {
			return error('png: invalid mDCV luminance')
		}
	}
	if c := opts.clli {
		if c.max_content_light_level > max_i32 || c.max_frame_average_light_level > max_i32 {
			return error('png: invalid cLLI chunk')
		}
	}
	if opts.exif.len > 0 && !valid_exif(opts.exif) {
		return error('png: invalid eXIf chunk')
	}
	return opts
}

fn palette_depth(entries int) u8 {
	if entries <= 2 {
		return 1
	}
	if entries <= 4 {
		return 2
	}
	if entries <= 16 {
		return 4
	}
	return 8
}

fn quantize(pixels []u8, palette []color.NRGBA) []u8 {
	mut out := []u8{len: pixels.len / 4}
	for i in 0 .. out.len {
		mut best := 0
		mut best_dist := u32(max_u32)
		for j, c in palette {
			dr := int(pixels[i * 4]) - int(c.r)
			dg := int(pixels[i * 4 + 1]) - int(c.g)
			db := int(pixels[i * 4 + 2]) - int(c.b)
			da := int(pixels[i * 4 + 3]) - int(c.a)
			dist := u32(dr * dr + dg * dg + db * db + da * da)
			if dist < best_dist {
				best_dist = dist
				best = j
				if dist == 0 {
					break
				}
			}
		}
		out[i] = u8(best)
	}
	return out
}

fn filter_image(pixels []u8, indices []u8, w int, h int, depth u8, paletted bool,
	filter FilterStrategy, interlace bool) ![]u8 {
	mut passes := 1
	if interlace {
		passes = 7
	}
	// Compute the exact filtered length first so every write is bounds-checked.
	mut total := 0
	for p in 0 .. passes {
		pw, ph := pass_size(w, h, p, interlace)
		if pw == 0 || ph == 0 {
			continue
		}
		row_bytes := if paletted { (pw * int(depth) + 7) / 8 } else { pw * 4 }
		if total > max_int - ph * (row_bytes + 1) {
			return error('image: invalid or oversized image dimensions')
		}
		total += ph * (row_bytes + 1)
	}
	mut raw := []u8{len: total}
	mut offset := 0
	mut prev := []u8{}
	for p in 0 .. passes {
		pw, ph := pass_size(w, h, p, interlace)
		if pw == 0 || ph == 0 {
			continue
		}
		row_bytes := if paletted { (pw * int(depth) + 7) / 8 } else { pw * 4 }
		bpp := if paletted { 1 } else { 4 }
		x_orig := if interlace { adam7_x_orig[p] } else { 0 }
		y_orig := if interlace { adam7_y_orig[p] } else { 0 }
		x_step := if interlace { adam7_x_step[p] } else { 1 }
		y_step := if interlace { adam7_y_step[p] } else { 1 }
		mut cur := []u8{len: row_bytes}
		prev = []u8{len: row_bytes}
		for py in 0 .. ph {
			sy := py * y_step + y_orig
			if paletted {
				for i in 0 .. row_bytes {
					cur[i] = 0
				}
				for px in 0 .. pw {
					sx := px * x_step + x_orig
					idx := indices[sy * w + sx]
					shift := uint(8 - int(depth) - (px % (8 / int(depth))) * int(depth))
					cur[px / (8 / int(depth))] |= idx << shift
				}
			} else {
				for px in 0 .. pw {
					sx := px * x_step + x_orig
					src := (sy * w + sx) * 4
					dst := px * 4
					cur[dst] = pixels[src]
					cur[dst + 1] = pixels[src + 1]
					cur[dst + 2] = pixels[src + 2]
					cur[dst + 3] = pixels[src + 3]
				}
			}
			mut chosen := filter
			if chosen == .adaptive {
				chosen = choose_filter(cur, prev, bpp)
			}
			write_filtered_row(mut raw[offset..offset + row_bytes + 1], cur, prev, bpp, chosen)
			offset += row_bytes + 1
			copy(mut prev, cur)
		}
	}
	return raw
}

fn pass_size(w int, h int, p int, interlace bool) (int, int) {
	if !interlace {
		return w, h
	}
	xs := adam7_x_step[p]
	ys := adam7_y_step[p]
	xo := adam7_x_orig[p]
	yo := adam7_y_orig[p]
	mut pw := (w - xo + xs - 1) / xs
	mut ph := (h - yo + ys - 1) / ys
	if pw < 0 {
		pw = 0
	}
	if ph < 0 {
		ph = 0
	}
	return pw, ph
}

fn filter_magnitude(v u8) u32 {
	iv := int(i8(v))
	if iv < 0 {
		return u32(-iv)
	}
	return u32(iv)
}

fn paeth(left u8, up u8, up_left u8) u8 {
	a := int(left)
	b := int(up)
	c := int(up_left)
	p := a + b - c
	pa := abs_int(p - a)
	pb := abs_int(p - b)
	pc := abs_int(p - c)
	if pa <= pb && pa <= pc {
		return left
	}
	if pb <= pc {
		return up
	}
	return up_left
}

fn abs_int(v int) int {
	if v < 0 {
		return -v
	}
	return v
}

fn predict(left u8, up u8, up_left u8, strategy FilterStrategy) u8 {
	return match strategy {
		.none { 0 }
		.sub { left }
		.up { up }
		.average { u8((int(left) + int(up)) >> 1) }
		.paeth { paeth(left, up, up_left) }
		.adaptive { 0 }
	}
}

fn choose_filter(cur []u8, prev []u8, bpp int) FilterStrategy {
	mut best := FilterStrategy.none
	mut best_cost := u32(max_u32)
	for f in [FilterStrategy.none, .sub, .up, .average, .paeth] {
		mut cost := u32(0)
		for i, v in cur {
			left := if i >= bpp { cur[i - bpp] } else { u8(0) }
			up := prev[i]
			up_left := if i >= bpp { prev[i - bpp] } else { u8(0) }
			cost += filter_magnitude(v - predict(left, up, up_left, f))
		}
		if cost < best_cost {
			best_cost = cost
			best = f
		}
	}
	return best
}

fn write_filtered_row(mut dest []u8, cur []u8, prev []u8, bpp int, strategy FilterStrategy) {
	dest[0] = u8(int(strategy))
	for i, v in cur {
		left := if i >= bpp { cur[i - bpp] } else { u8(0) }
		up := prev[i]
		up_left := if i >= bpp { prev[i - bpp] } else { u8(0) }
		dest[i + 1] = v - predict(left, up, up_left, strategy)
	}
}
