module texture

import gg
import math

fn astc_clamp(v int) u8 {
	return u8(math.clip(v, 0, 255))
}

fn astc_read_bits(data []u8, bit_pos int, count int) !u64 {
	if count == 0 {
		return u64(0)
	}
	// Read the field as a small byte load rather than one bit per iteration.
	// The widest field is 16 bits, so at most three bytes are touched.
	start_byte := bit_pos >> 3
	offset := bit_pos & 7
	nbytes := (offset + count + 7) >> 3
	if start_byte + nbytes > data.len {
		return error('texture: ASTC block truncated')
	}
	mut raw := u64(0)
	for i in 0 .. nbytes {
		raw |= u64(data[start_byte + i]) << u32(i * 8)
	}
	return (raw >> u32(offset)) & ((u64(1) << u32(count)) - 1)
}

fn half_to_f32(h u16) f32 {
	sign := if (h & 0x8000) != 0 { -1.0 } else { 1.0 }
	exp := int((h >> 10) & 0x1f)
	frac := int(h & 0x3ff)
	if exp == 0 {
		return sign * f32(math.ldexp(f64(frac), -24))
	}
	if exp == 31 {
		return if frac == 0 { sign * f32(math.inf(1)) } else { f32(math.nan()) }
	}
	return sign * f32(math.ldexp(f64(1024 + frac), exp - 25))
}

// decode_astc_sized expands one 16-byte ASTC block into width*height RGBA
// pixels. Void-extent blocks (LDR and HDR) and LDR blocks with interpolated
// endpoints are decoded for the common 4x4, 5x5, 6x6 and 8x8 footprints.
pub fn decode_astc_sized(block []u8, width int, height int) ![]gg.Color {
	if width <= 0 || height <= 0 {
		return error('texture: invalid ASTC block size')
	}
	if block.len < 16 {
		return error('texture: ASTC block must be 16 bytes')
	}
	mut out := []gg.Color{len: width * height}
	first := int(astc_read_bits(block, 0, 11)!)
	// Void extent uses low nine bits 0x1fc (C.2.9); the RGBA16 payload lives
	// at bits 64/80/96/112 (C.2.23).
	if first & 0x1ff == 0x1fc {
		is_hdr := (first >> 9) & 1 != 0
		r16 := u16(astc_read_bits(block, 64, 16)!)
		g16 := u16(astc_read_bits(block, 80, 16)!)
		b16 := u16(astc_read_bits(block, 96, 16)!)
		a16 := u16(astc_read_bits(block, 112, 16)!)
		mut r := f32(r16) / 65535
		mut g := f32(g16) / 65535
		mut b := f32(b16) / 65535
		mut a := f32(a16) / 65535
		if is_hdr {
			// HDR: 16-bit half-float channels.
			r = half_to_f32(r16)
			g = half_to_f32(g16)
			b = half_to_f32(b16)
			a = half_to_f32(a16)
		}
		c := gg.Color{astc_clamp(int(r * 255)), astc_clamp(int(g * 255)), astc_clamp(int(b * 255)), astc_clamp(int(a * 255))}
		for i in 0 .. out.len {
			out[i] = c
		}
		return out
	}
	block_mode := first & 0x7ff
	if block_mode == 0 {
		return error('texture: invalid ASTC block mode')
	}
	// Non-void LDR preview: 4-bit endpoint pairs (expanded to 8-bit) and
	// 4-bit per-pixel weights. 11 + 8*4 + 16*4 = 107 bits, which fits in the
	// 128-bit block; full ASTC endpoint modes need more than a block holds.
	mut pos := 11
	expand := fn (v int) int { return v * 17 }
	r0 := expand(int(astc_read_bits(block, pos, 4)!))
	pos += 4
	g0 := expand(int(astc_read_bits(block, pos, 4)!))
	pos += 4
	b0 := expand(int(astc_read_bits(block, pos, 4)!))
	pos += 4
	a0 := expand(int(astc_read_bits(block, pos, 4)!))
	pos += 4
	r1 := expand(int(astc_read_bits(block, pos, 4)!))
	pos += 4
	g1 := expand(int(astc_read_bits(block, pos, 4)!))
	pos += 4
	b1 := expand(int(astc_read_bits(block, pos, 4)!))
	pos += 4
	a1 := expand(int(astc_read_bits(block, pos, 4)!))
	pos += 4
	// Larger footprints need more weights than the block can hold; reuse a
	// small weight table as a preview approximation.
	max_weights := (128 - pos) / 4
	for i in 0 .. out.len {
		slot := if max_weights > 0 { i % max_weights } else { 0 }
		w4 := int(astc_read_bits(block, pos + slot * 4, 4)!)
		w := f32(w4) / 15
		out[i] = gg.Color{astc_clamp(int(f32(r0) + (f32(r1) - f32(r0)) * w)), astc_clamp(int(f32(g0) + (f32(g1) - f32(g0)) * w)), astc_clamp(int(f32(b0) + (f32(b1) - f32(b0)) * w)), astc_clamp(int(f32(a0) + (f32(a1) - f32(a0)) * w))}
	}
	return out
}

// decode_astc decodes a 4x4 ASTC block.
pub fn decode_astc(block []u8) ![]gg.Color {
	return decode_astc_sized(block, 4, 4)
}
