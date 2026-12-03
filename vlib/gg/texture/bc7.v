module texture

import gg

// BitReader reads LSB-first bits from a byte block, as required by BC7.
struct BitReader {
mut:
	data []u8
	pos  int
}

fn (mut r BitReader) read(count int) !u64 {
	if count == 0 {
		return 0
	}
	// Assemble the whole field from the (at most two) bytes it spans instead
	// of extracting one bit at a time. BC7 fields are <= 6 bits, so this is
	// always a single short load plus a shift and mask.
	start_byte := r.pos >> 3
	offset := r.pos & 7
	nbytes := (offset + count + 7) >> 3
	if start_byte + nbytes > r.data.len {
		return error('texture: BC7 block truncated')
	}
	mut raw := u64(0)
	for i in 0 .. nbytes {
		raw |= u64(r.data[start_byte + i]) << u32(i * 8)
	}
	r.pos += count
	return (raw >> u32(offset)) & ((u64(1) << u32(count)) - 1)
}

// decode_bc7 expands one 16-byte BC7 block into 16 RGBA pixels.
// Only mode 6 (combined color+alpha, single subset) is decoded; other modes
// use partition/endpoint layouts this preview does not implement, so they are
// explicitly rejected instead of mis-decoded.
pub fn decode_bc7(block []u8) ![]gg.Color {
	mut out := []gg.Color{len: 16}
	if block.len < 16 {
		return error('texture: BC7 block must be 16 bytes')
	}
	// The mode is zero bits followed by a one, LSB-first.
	mut mode := 0
	for mode < 8 && (block[0] & u8(1 << u8(mode))) == 0 {
		mode++
	}
	if mode > 7 {
		return error('texture: invalid BC7 mode')
	}
	if mode != 6 {
		return error('texture: unsupported BC7 mode ${mode}')
	}
	return decode_bc7_mode6(block)
}

// decode_bc7_mode6 decodes a mode-6 block: 7 mode bits, RGBAP 7.7.7.7.1
// endpoints with a unique P-bit per endpoint, and 16 4-bit indices where the
// fix-up index 0 stores only 3 bits (its MSB is implicitly zero).
fn decode_bc7_mode6(block []u8) ![]gg.Color {
	mut br := BitReader{ data: block, pos: 7 }
	r0 := int(br.read(7)!)
	r1 := int(br.read(7)!)
	g0 := int(br.read(7)!)
	g1 := int(br.read(7)!)
	b0 := int(br.read(7)!)
	b1 := int(br.read(7)!)
	a0 := int(br.read(7)!)
	a1 := int(br.read(7)!)
	p0 := int(br.read(1)!)
	p1 := int(br.read(1)!)
	e0 := [u8((r0 << 1) | p0), u8((g0 << 1) | p0), u8((b0 << 1) | p0), u8((a0 << 1) | p0)]
	e1 := [u8((r1 << 1) | p1), u8((g1 << 1) | p1), u8((b1 << 1) | p1), u8((a1 << 1) | p1)]
	weights := [u16(0), 4, 9, 13, 17, 21, 26, 30, 34, 38, 43, 47, 51, 55, 60, 64]
	mut out := []gg.Color{len: 16}
	for px in 0 .. 16 {
		bits := if px == 0 { 3 } else { 4 }
		idx := int(br.read(bits)!)
		w := weights[idx]
		inv := u16(64) - w
		out[px] = gg.Color{
			r: u8((inv * u16(e0[0]) + w * u16(e1[0]) + 32) >> 6)
			g: u8((inv * u16(e0[1]) + w * u16(e1[1]) + 32) >> 6)
			b: u8((inv * u16(e0[2]) + w * u16(e1[2]) + 32) >> 6)
			a: u8((inv * u16(e0[3]) + w * u16(e1[3]) + 32) >> 6)
		}
	}
	return out
}
