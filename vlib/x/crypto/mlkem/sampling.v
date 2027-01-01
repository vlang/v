module mlkem

// sample_ntt_into implements FIPS 203 Algorithm 7 (SampleNTT) using a stack-allocated
// zero-allocation SHAKE-128 sponge, writing 256 coefficients into `out`.
@[direct_array_access]
fn sample_ntt_into(rho []u8, col u8, row u8, mut out [256]i16) {
	mut k := KeccakSponge{
		rate: 168
	}
	k.absorb(rho)
	k.absorb_byte(col)
	k.absorb_byte(row)
	k.finalize(0x1f)

	mut buf := [168]u8{}
	mut j := 0
	for j < n {
		k.squeeze_block_168(mut buf)
		// 168 is an exact multiple of 3 (56 triples per SHAKE-128 block).
		for i := 0; i < 168 && j < n; i += 3 {
			b0 := u16(buf[i])
			b1 := u16(buf[i + 1])
			b2 := u16(buf[i + 2])
			d1 := b0 | ((b1 & 0x0f) << 8)
			d2 := (b1 >> 4) | (b2 << 4)
			if d1 < u16(q) {
				out[j] = i16(d1)
				j++
			}
			if d2 < u16(q) && j < n {
				out[j] = i16(d2)
				j++
			}
		}
	}
}

// sample_ntt implements FIPS 203 Algorithm 7 (SampleNTT) using SHAKE-128.
// Note: `rho || j || i` uses public matrix seed `rho` and public indices.
@[direct_array_access]
fn sample_ntt(rho []u8, col u8, row u8) Poly {
	mut out := Poly{}
	sample_ntt_into(rho, col, row, mut out)
	return out
}

// prf_into computes SHAKE-256(seed || b, 64 * eta) directly into a 192-byte stack buffer
// with zero heap allocations.
@[direct_array_access]
fn prf_into(eta int, seed []u8, b u8, mut out [192]u8) {
	mut k := KeccakSponge{
		rate: 136
	}
	k.absorb(seed)
	k.absorb_byte(b)
	k.finalize(0x1f)
	if eta == 2 {
		// 128 bytes fits in the first 136-byte SHAKE-256 block.
		k.store_bytes(mut out[..128], 128)
	} else {
		// eta == 3 requires 192 bytes: 136 from block 0 + 56 from block 1.
		mut blk := [136]u8{}
		k.squeeze_block_136(mut blk)
		for i in 0 .. 136 {
			out[i] = blk[i]
		}
		k.store_bytes(mut out[136..192], 56)
		for i in 0 .. 136 {
			blk[i] = 0
		}
	}
	k.zeroize()
}

// prf computes SHAKE-256(s || b, 64 * eta) per FIPS 203 Section 4.1.
fn prf(eta int, seed []u8, b u8) []u8 {
	mut stack_out := [192]u8{}
	prf_into(eta, seed, b, mut stack_out)
	out_len := 64 * eta
	res := stack_out[..out_len].clone()
	for i in 0 .. out_len {
		stack_out[i] = 0
	}
	return res
}

// sample_poly_cbd_into implements FIPS 203 Algorithm 8 (SamplePolyCBD_eta) for eta in {2, 3},
// writing directly into `out`.
@[direct_array_access]
fn sample_poly_cbd_into(eta int, bytes []u8, mut out [256]i16) {
	if eta == 2 {
		for i in 0 .. 32 {
			idx := 4 * i
			t := u32(bytes[idx]) | (u32(bytes[idx + 1]) << 8) | (u32(bytes[idx + 2]) << 16) | (u32(bytes[idx + 3]) << 24)
			mut d := t & u32(0x55555555)
			d += (t >> 1) & u32(0x55555555)
			for j in 0 .. 8 {
				a := i16((d >> u32(4 * j)) & 0x3)
				b := i16((d >> u32(4 * j + 2)) & 0x3)
				out[8 * i + j] = a - b
			}
		}
		return
	}
	// eta == 3
	for i in 0 .. 64 {
		idx := 3 * i
		t := u32(bytes[idx]) | (u32(bytes[idx + 1]) << 8) | (u32(bytes[idx + 2]) << 16)
		mut d := t & u32(0x00249249)
		d += (t >> 1) & u32(0x00249249)
		d += (t >> 2) & u32(0x00249249)
		for j in 0 .. 4 {
			a := i16((d >> u32(6 * j)) & 0x7)
			b := i16((d >> u32(6 * j + 3)) & 0x7)
			out[4 * i + j] = a - b
		}
	}
}

// sample_poly_cbd implements FIPS 203 Algorithm 8 (SamplePolyCBD_eta) for eta in {2, 3}.
fn sample_poly_cbd(eta int, bytes []u8) Poly {
	mut out := Poly{}
	sample_poly_cbd_into(eta, bytes, mut out)
	return out
}
