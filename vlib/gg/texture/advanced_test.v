module texture

import gg

fn test_etc1_modifiers() {
	// Individual mode, red base, no modifiers set.
	plain := [u8(0xF0), 0, 0, 0x20, 0, 0, 0, 0]
	a := decode_etc1(plain)
	// Same base but modifier bits set in the second plane.
	modified := [u8(0xF0), 0, 0, 0x20, 0xFF, 0xFF, 0xFF, 0xFF]
	b := decode_etc1(modified)
	assert a.len == 16 && b.len == 16
	assert a[0].r > 200
	// At least one pixel must differ once intensity modifiers are applied.
	mut different := false
	for i in 0 .. 16 {
		if a[i] != b[i] {
			different = true
		}
	}
	assert different
}

fn test_bc7_mode6_zero_block() {
	// Mode 6 is 6 zero bits followed by a one: byte0 = 0x40. All endpoints
	// and indices zero decodes to 16 transparent black texels.
	mut block := []u8{len: 16, init: 0}
	block[0] = 0x40
	colors := decode_bc7(block) or { panic('bc7 mode 6 failed: ${err}') }
	assert colors.len == 16
	for c in colors {
		assert c.r == 0 && c.g == 0 && c.b == 0 && c.a == 0
	}
}

fn test_bc7_mode6_white_block() {
	// All 7-bit endpoints 127 with both P-bits set decode to 255, so an
	// all-zero index block must yield 16 opaque white texels. This covers
	// nonzero endpoint interpolation (a truncated shift gives (3,3,3,3)).
	block := [u8(0xC0), 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0x03, 0x00, 0x00, 0x00, 0x00,
		0x00, 0x00, 0x00]
	colors := decode_bc7(block) or { panic('bc7 mode 6 white failed: ${err}') }
	assert colors.len == 16
	for c in colors {
		assert c.r == 255 && c.g == 255 && c.b == 255 && c.a == 255
	}
}

fn test_bc7_unsupported_modes_rejected() {
	// Modes other than 6 use partition/endpoint layouts this decoder does
	// not implement; they must be rejected instead of mis-decoded.
	for mode in [0, 1, 2, 3, 4, 5, 7] {
		mut block := []u8{len: 16, init: 0}
		block[0] = u8(1 << u8(mode))
		// mode 0 is 0x01, mode 1 is 0x02, ..., mode 7 is 0x80.
		if _ := decode_bc7(block) {
			assert false, 'BC7 mode ${mode} should be rejected'
		} else {
			assert err.msg().contains('unsupported')
		}
	}
	// An all-zero first byte encodes no valid mode.
	if _ := decode_bc7([]u8{len: 16, init: 0}) {
		assert false, 'zero BC7 mode should be invalid'
	}
}

fn test_astc_nonvoid() {
	mut block := []u8{len: 16, init: 0}
	block[0] = 0x01
	colors := decode_astc(block) or { panic('non-void ASTC should decode') }
	assert colors.len == 16
	mut sized := []u8{len: 16, init: 0}
	sized[0] = 0x01
	big := decode_astc_sized(sized, 8, 8) or { panic('sized ASTC should decode') }
	assert big.len == 64
}

fn test_unaligned_bit_fields() {
	// The bulk byte readers must agree with bit-by-bit extraction for fields
	// that straddle byte boundaries.
	// 0b10110011, 0b01011010, 0b11110000 followed by zero padding.
	data := [u8(179), 90, 240, 0, 0, 0, 0, 0]
	positions := [0, 1, 3, 5, 7, 9, 11, 15]
	widths := [1, 2, 4, 3, 8, 6, 16, 9]
	mut br := BitReader{ data: data, pos: 0 }
	for k in 0 .. positions.len {
		at_pos := positions[k]
		width := widths[k]
		mut want := u64(0)
		for i in 0 .. width {
			bit_at := at_pos + i
			bit := (data[bit_at / 8] >> u8(bit_at % 8)) & 1
			want |= u64(bit) << u32(i)
		}
		got_astc := astc_read_bits(data, at_pos, width) or { panic('astc read failed') }
		assert got_astc == want
		br.pos = at_pos
		got_bc7 := br.read(width) or { panic('bc7 read failed') }
		assert got_bc7 == want
	}
}

fn test_astc_short_block_rejected() {
	decode_astc_sized([u8(0), 1, 2], 4, 4) or {
		assert err.msg().contains('16 bytes')
		return
	}
	assert false, 'short ASTC block should be rejected'
}

fn test_astc_void_extent() {
	// Void extent per C.2.9: low nine bits 0x1fc with LDR bit clear, payload
	// at bits 64/80/96/112 per C.2.23.
	mut block := []u8{len: 16, init: 0}
	block[0] = 0xFC
	block[1] = 0xFD
	block[2] = 0xFF
	block[3] = 0xFF
	block[4] = 0xFF
	block[5] = 0xFF
	block[6] = 0xFF
	block[7] = 0xFF
	// R,G,B = 0x8000 each (mid gray), A = 0xFFFF (opaque).
	block[8] = 0x00
	block[9] = 0x80
	block[10] = 0x00
	block[11] = 0x80
	block[12] = 0x00
	block[13] = 0x80
	block[14] = 0xFF
	block[15] = 0xFF
	colors := decode_astc(block) or { panic('astc failed') }
	assert colors.len == 16
	assert colors[0] == colors[15]
	assert colors[0].r > 120 && colors[0].r < 136
	assert colors[0].g > 120 && colors[0].g < 136
	assert colors[0].b > 120 && colors[0].b < 136
	assert colors[0].a == 255
}

fn test_astc_void_extent_opaque_black() {
	// Valid opaque-black void-extent block from the ASTC format.
	block := [u8(0xFC), 0xFD, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0x00, 0x00, 0x00, 0x00, 0x00,
		0x00, 0xFF, 0xFF]
	colors := decode_astc(block) or { panic('astc failed: ${err}') }
	assert colors.len == 16
	for c in colors {
		assert c.r == 0 && c.g == 0 && c.b == 0 && c.a == 255
	}
}
