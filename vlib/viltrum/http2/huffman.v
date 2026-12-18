module http2

// The Huffman code of HPACK (RFC 7541 Appendix B), which QPACK shares. Peers
// Huffman-code most names and values; our HPACK encoder writes them raw, which the
// format allows, and QPACK's codes them when that is shorter (huff_size, huff_encode).
//
// Decoding walks the code tree four bits at a time: huff_dec holds, for each of the
// tree's 256 inner nodes and each nibble, the node the nibble leads to and the symbol
// it completed, if any (codes are at least 5 bits, so a nibble completes at most one).
// It is built from huff_code once, when the module loads.

// huff_code and huff_len are the code of symbol s (0 to 255, and 256 for EOS): its
// huff_len[s] low bits, the most significant first. Copied from Appendix B.
const huff_code = [
	u32(0x1ff8),
	0x7fffd8,
	0xfffffe2,
	0xfffffe3,
	0xfffffe4,
	0xfffffe5,
	0xfffffe6,
	0xfffffe7,
	0xfffffe8,
	0xffffea,
	0x3ffffffc,
	0xfffffe9,
	0xfffffea,
	0x3ffffffd,
	0xfffffeb,
	0xfffffec,
	0xfffffed,
	0xfffffee,
	0xfffffef,
	0xffffff0,
	0xffffff1,
	0xffffff2,
	0x3ffffffe,
	0xffffff3,
	0xffffff4,
	0xffffff5,
	0xffffff6,
	0xffffff7,
	0xffffff8,
	0xffffff9,
	0xffffffa,
	0xffffffb,
	0x14,
	0x3f8,
	0x3f9,
	0xffa,
	0x1ff9,
	0x15,
	0xf8,
	0x7fa,
	0x3fa,
	0x3fb,
	0xf9,
	0x7fb,
	0xfa,
	0x16,
	0x17,
	0x18,
	0x0,
	0x1,
	0x2,
	0x19,
	0x1a,
	0x1b,
	0x1c,
	0x1d,
	0x1e,
	0x1f,
	0x5c,
	0xfb,
	0x7ffc,
	0x20,
	0xffb,
	0x3fc,
	0x1ffa,
	0x21,
	0x5d,
	0x5e,
	0x5f,
	0x60,
	0x61,
	0x62,
	0x63,
	0x64,
	0x65,
	0x66,
	0x67,
	0x68,
	0x69,
	0x6a,
	0x6b,
	0x6c,
	0x6d,
	0x6e,
	0x6f,
	0x70,
	0x71,
	0x72,
	0xfc,
	0x73,
	0xfd,
	0x1ffb,
	0x7fff0,
	0x1ffc,
	0x3ffc,
	0x22,
	0x7ffd,
	0x3,
	0x23,
	0x4,
	0x24,
	0x5,
	0x25,
	0x26,
	0x27,
	0x6,
	0x74,
	0x75,
	0x28,
	0x29,
	0x2a,
	0x7,
	0x2b,
	0x76,
	0x2c,
	0x8,
	0x9,
	0x2d,
	0x77,
	0x78,
	0x79,
	0x7a,
	0x7b,
	0x7ffe,
	0x7fc,
	0x3ffd,
	0x1ffd,
	0xffffffc,
	0xfffe6,
	0x3fffd2,
	0xfffe7,
	0xfffe8,
	0x3fffd3,
	0x3fffd4,
	0x3fffd5,
	0x7fffd9,
	0x3fffd6,
	0x7fffda,
	0x7fffdb,
	0x7fffdc,
	0x7fffdd,
	0x7fffde,
	0xffffeb,
	0x7fffdf,
	0xffffec,
	0xffffed,
	0x3fffd7,
	0x7fffe0,
	0xffffee,
	0x7fffe1,
	0x7fffe2,
	0x7fffe3,
	0x7fffe4,
	0x1fffdc,
	0x3fffd8,
	0x7fffe5,
	0x3fffd9,
	0x7fffe6,
	0x7fffe7,
	0xffffef,
	0x3fffda,
	0x1fffdd,
	0xfffe9,
	0x3fffdb,
	0x3fffdc,
	0x7fffe8,
	0x7fffe9,
	0x1fffde,
	0x7fffea,
	0x3fffdd,
	0x3fffde,
	0xfffff0,
	0x1fffdf,
	0x3fffdf,
	0x7fffeb,
	0x7fffec,
	0x1fffe0,
	0x1fffe1,
	0x3fffe0,
	0x1fffe2,
	0x7fffed,
	0x3fffe1,
	0x7fffee,
	0x7fffef,
	0xfffea,
	0x3fffe2,
	0x3fffe3,
	0x3fffe4,
	0x7ffff0,
	0x3fffe5,
	0x3fffe6,
	0x7ffff1,
	0x3ffffe0,
	0x3ffffe1,
	0xfffeb,
	0x7fff1,
	0x3fffe7,
	0x7ffff2,
	0x3fffe8,
	0x1ffffec,
	0x3ffffe2,
	0x3ffffe3,
	0x3ffffe4,
	0x7ffffde,
	0x7ffffdf,
	0x3ffffe5,
	0xfffff1,
	0x1ffffed,
	0x7fff2,
	0x1fffe3,
	0x3ffffe6,
	0x7ffffe0,
	0x7ffffe1,
	0x3ffffe7,
	0x7ffffe2,
	0xfffff2,
	0x1fffe4,
	0x1fffe5,
	0x3ffffe8,
	0x3ffffe9,
	0xffffffd,
	0x7ffffe3,
	0x7ffffe4,
	0x7ffffe5,
	0xfffec,
	0xfffff3,
	0xfffed,
	0x1fffe6,
	0x3fffe9,
	0x1fffe7,
	0x1fffe8,
	0x7ffff3,
	0x3fffea,
	0x3fffeb,
	0x1ffffee,
	0x1ffffef,
	0xfffff4,
	0xfffff5,
	0x3ffffea,
	0x7ffff4,
	0x3ffffeb,
	0x7ffffe6,
	0x3ffffec,
	0x3ffffed,
	0x7ffffe7,
	0x7ffffe8,
	0x7ffffe9,
	0x7ffffea,
	0x7ffffeb,
	0xffffffe,
	0x7ffffec,
	0x7ffffed,
	0x7ffffee,
	0x7ffffef,
	0x7fffff0,
	0x3ffffee,
	0x3fffffff,
]!

const huff_len = [
	u8(13),
	23,
	28,
	28,
	28,
	28,
	28,
	28,
	28,
	24,
	30,
	28,
	28,
	30,
	28,
	28,
	28,
	28,
	28,
	28,
	28,
	28,
	30,
	28,
	28,
	28,
	28,
	28,
	28,
	28,
	28,
	28,
	6,
	10,
	10,
	12,
	13,
	6,
	8,
	11,
	10,
	10,
	8,
	11,
	8,
	6,
	6,
	6,
	5,
	5,
	5,
	6,
	6,
	6,
	6,
	6,
	6,
	6,
	7,
	8,
	15,
	6,
	12,
	10,
	13,
	6,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	7,
	8,
	7,
	8,
	13,
	19,
	13,
	14,
	6,
	15,
	5,
	6,
	5,
	6,
	5,
	6,
	6,
	6,
	5,
	7,
	7,
	6,
	6,
	6,
	5,
	6,
	7,
	6,
	5,
	5,
	6,
	7,
	7,
	7,
	7,
	7,
	15,
	11,
	14,
	13,
	28,
	20,
	22,
	20,
	20,
	22,
	22,
	22,
	23,
	22,
	23,
	23,
	23,
	23,
	23,
	24,
	23,
	24,
	24,
	22,
	23,
	24,
	23,
	23,
	23,
	23,
	21,
	22,
	23,
	22,
	23,
	23,
	24,
	22,
	21,
	20,
	22,
	22,
	23,
	23,
	21,
	23,
	22,
	22,
	24,
	21,
	22,
	23,
	23,
	21,
	21,
	22,
	21,
	23,
	22,
	23,
	23,
	20,
	22,
	22,
	22,
	23,
	22,
	22,
	23,
	26,
	26,
	20,
	19,
	22,
	23,
	22,
	25,
	26,
	26,
	26,
	27,
	27,
	26,
	24,
	25,
	19,
	21,
	26,
	27,
	27,
	26,
	27,
	24,
	21,
	21,
	26,
	26,
	28,
	27,
	27,
	27,
	20,
	24,
	20,
	21,
	22,
	21,
	21,
	23,
	22,
	22,
	25,
	25,
	24,
	24,
	26,
	23,
	26,
	27,
	26,
	26,
	27,
	27,
	27,
	27,
	27,
	28,
	27,
	27,
	27,
	27,
	27,
	26,
	30,
]!

const huff_eos = 256

// HuffStep is the decoder's move from one node of the code tree on one nibble.
struct HuffStep {
	next  u8 // the node after the nibble (0 is the root)
	sym   u8 // the symbol completed, when flags has huff_sym
	flags u8
}

const huff_sym = u8(1) // the nibble completed a symbol
const huff_accept = u8(2) // input may end here: the bits since the last symbol are at most 7 ones, a prefix of EOS
const huff_fail = u8(4) // the nibble completed EOS, which a string must not contain

const huff_dec = build_huff_dec()

// build_huff_dec makes huff_dec from huff_code and huff_len.
fn build_huff_dec() []HuffStep {
	// kids[2k] and kids[2k+1] are inner node k's children for bits 0 and 1: another
	// inner node (> 0), or the leaf of symbol s as -1 - s. The root (0) is never a
	// child, so 0 marks a child not made yet.
	mut kids := []int{len: 2 * 256}
	mut nodes := 1
	for s in 0 .. huff_eos + 1 {
		code := huff_code[s]
		mut cur := 0
		for i := int(huff_len[s]) - 1; i >= 0; i-- {
			slot := 2 * cur + int((code >> u32(i)) & 1)
			if i == 0 {
				kids[slot] = -1 - s
			} else {
				if kids[slot] == 0 {
					kids[slot] = nodes
					nodes++
				}
				cur = kids[slot]
			}
		}
	}
	// ones[k] is the depth of node k when every bit from the root to it is a 1, else 0;
	// padding is such a run of at most 7 bits
	mut ones := []int{len: 256}
	mut cur := 0
	for depth := 1; true; depth++ {
		kid := kids[2 * cur + 1]
		if kid < 0 {
			break
		}
		ones[kid] = depth
		cur = kid
	}
	mut steps := []HuffStep{len: 256 * 16}
	for state in 0 .. 256 {
		for nib in 0 .. 16 {
			mut node := state
			mut sym := 0
			mut flags := u8(0)
			for i := 3; i >= 0; i-- {
				kid := kids[2 * node + ((nib >> i) & 1)]
				if kid >= 0 {
					node = kid
					continue
				}
				if -1 - kid == huff_eos {
					flags |= huff_fail
					break
				}
				sym = -1 - kid
				flags |= huff_sym
				node = 0
			}
			if flags & huff_fail == 0 && (node == 0 || (ones[node] > 0 && ones[node] <= 7)) {
				flags |= huff_accept
			}
			steps[state * 16 + nib] = HuffStep{
				next:  u8(node)
				sym:   u8(sym)
				flags: flags
			}
		}
	}
	return steps
}

// huff_size is the length in bytes of s Huffman coded, lowercased when fold is set.
@[direct_array_access]
fn huff_size(s string, fold bool) int {
	mut bits := 0
	for k in 0 .. s.len {
		bits += int(huff_len[fold_byte(s[k], fold)])
	}
	return (bits + 7) / 8
}

// huff_encode appends s Huffman coded, lowercased when fold is set: huff_size(s, fold)
// bytes, the last padded with the high bits of EOS (ones).
@[direct_array_access]
fn huff_encode(mut out []u8, s string, fold bool) {
	// bits above nbits are spent; the shift drops them off the top
	mut acc := u64(0)
	mut nbits := 0
	for k in 0 .. s.len {
		c := fold_byte(s[k], fold)
		n := int(huff_len[c])
		acc = (acc << u64(n)) | u64(huff_code[c])
		nbits += n
		for nbits >= 8 {
			nbits -= 8
			out << u8(acc >> u64(nbits))
		}
	}
	if nbits > 0 {
		out << u8(acc << u64(8 - nbits)) | u8(0xff >> nbits)
	}
}

fn fold_byte(c u8, fold bool) u8 {
	return if fold && c >= `A` && c <= `Z` { c + 32 } else { c }
}

// huff_decode appends the decoding of src[start..end] to out. False when it is not a
// valid encoding: EOS inside, or padding other than a run of at most 7 one bits.
@[direct_array_access]
fn huff_decode(src []u8, start int, end int, mut out []u8) bool {
	// a code is at least 5 bits, so an input byte yields at most two symbols: room for
	// them once, then plain stores instead of a push per symbol
	out.ensure_cap(out.len + 2 * (end - start))
	mut q := unsafe { &u8(out.data) + out.len }
	mut node := 0
	mut ok := true
	for p in start .. end {
		b := int(src[p])
		hi := huff_dec[node * 16 + (b >> 4)]
		if hi.flags & huff_fail != 0 {
			ok = false
			break
		}
		if hi.flags & huff_sym != 0 {
			unsafe {
				*q = hi.sym
				q++
			}
		}
		lo := huff_dec[int(hi.next) * 16 + (b & 15)]
		if lo.flags & huff_fail != 0 {
			ok = false
			break
		}
		if lo.flags & huff_sym != 0 {
			unsafe {
				*q = lo.sym
				q++
			}
		}
		node = int(lo.next)
		ok = lo.flags & huff_accept != 0
	}
	unsafe {
		out.len = int(q - &u8(out.data))
	}
	return ok
}
