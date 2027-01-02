module jsonenc

import math
import math.bits

#include "@VMODROOT/jsondoc/mul128.h"

fn C.viltrum_mul128(a u64, b u64, lo &u64) u64
fn C.viltrum_jshl64(x u64, n int) u64
fn C.viltrum_jshr64(x u64, n int) u64

// Grisu2 (Florian Loitsch, "Printing Floating-Point Numbers Quickly and Accurately with
// Integers", 2010), laid out as rapidjson's dtoa: the digits of a double that read back
// as the same double, without printf's big-number arithmetic. Nearly always the shortest
// such text; never a wrong one.

struct DiyFp {
	f u64
	e int
}

// mul is the high half of a * b's significands, rounded.
@[inline]
fn (a DiyFp) mul(b DiyFp) DiyFp {
	mut lo := u64(0)
	mut h := C.viltrum_mul128(a.f, b.f, &lo)
	if lo & (u64(1) << 63) != 0 {
		h++
	}
	return DiyFp{h, a.e + b.e + 64}
}

// grisu2 writes the digits of f (finite, above 0) into buf (room for 20) and returns how many and the
// power of ten they are scaled by: f reads back from digits * 10^k.
@[direct_array_access]
fn grisu2(f f64, buf &u8) (int, int) {
	b := math.f64_bits(f)
	be := int((b >> 52) & 0x7ff)
	sig := b & 0x000fffffffffffff
	mut vf := sig
	mut ve := -1074
	if be != 0 {
		vf = sig + (u64(1) << 52)
		ve = be - 1075
	}
	// the boundaries halfway to the neighbouring doubles, on the upper one's exponent
	mut pf := (vf << 1) + 1
	mut pe := ve - 1
	for pf & (u64(1) << 53) == 0 {
		pf <<= 1
		pe--
	}
	pf <<= 10
	pe -= 10
	mut mf := (vf << 1) - 1
	mut me := ve - 1
	if vf == u64(1) << 52 {
		mf = (vf << 2) - 1 // a power of two: the double below is half as far
		me = ve - 2
	}
	mf = C.viltrum_jshl64(mf, me - pe)
	// the cached power of ten that brings the upper boundary's exponent into [-60, -32]
	dk := f64(-61 - pe) * 0.30102999566398114 + 347
	mut ki := int(dk)
	if dk - f64(ki) > 0 {
		ki++
	}
	idx := (ki >> 3) + 1
	mut k := -(-348 + idx * 8)
	c := DiyFp{cached_f[idx], int(cached_e[idx])}
	lz := bits.leading_zeros_64(vf)
	w := DiyFp{C.viltrum_jshl64(vf, lz), ve - lz}.mul(c)
	mut wp := DiyFp{pf, pe}.mul(c)
	mut wm := DiyFp{mf, pe}.mul(c)
	wm = DiyFp{wm.f + 1, wm.e}
	wp = DiyFp{wp.f - 1, wp.e}
	// digit generation
	delta0 := wp.f - wm.f
	mut delta := delta0
	sh := -wp.e
	one := C.viltrum_jshl64(1, sh)
	wp_w := wp.f - w.f
	mut p1 := u32(C.viltrum_jshr64(wp.f, sh))
	mut p2 := wp.f & (one - 1)
	mut kappa := count_digits32(p1)
	mut n := 0
	for kappa > 0 {
		div := u32(pow10_u64[kappa - 1])
		d := p1 / div
		p1 %= div
		if d != 0 || n != 0 {
			unsafe {
				buf[n] = u8(`0` + d)
			}
			n++
		}
		kappa--
		tmp := C.viltrum_jshl64(u64(p1), sh) + p2
		if tmp <= delta {
			k += kappa
			grisu_round(buf, n, delta, tmp, C.viltrum_jshl64(pow10_u64[kappa], sh), wp_w)
			return n, k
		}
	}
	for {
		p2 *= 10
		delta *= 10
		d := u8(C.viltrum_jshr64(p2, sh))
		if d != 0 || n != 0 {
			unsafe {
				buf[n] = `0` + d
			}
			n++
		}
		p2 &= one - 1
		kappa--
		if p2 < delta {
			k += kappa
			unit := if -kappa < pow10_u64.len { wp_w * pow10_u64[-kappa] } else { u64(0) }
			grisu_round(buf, n, delta, p2, one, unit)
			return n, k
		}
	}
	return n, k
}

// grisu_round moves the last digit down while that brings the text closer to the double
// and keeps it inside the boundaries.
@[direct_array_access; inline]
fn grisu_round(buf &u8, n int, delta u64, rest0 u64, ten_kappa u64, wp_w u64) {
	mut rest := rest0
	for rest < wp_w && delta - rest >= ten_kappa
		&& (rest + ten_kappa < wp_w || wp_w - rest > rest + ten_kappa - wp_w) {
		unsafe {
			buf[n - 1]--
		}
		rest += ten_kappa
	}
}

@[inline]
fn count_digits32(n u32) int {
	mut d := 1
	mut x := n
	for x >= 10 {
		x /= 10
		d++
	}
	return d
}

// write_grisu writes f (finite, not 0) as JSON through write_digits.
fn write_grisu(mut out []u8, at &u8, f f64) &u8 {
	mut dig := [20]u8{}
	n, k := grisu2(math.abs(f), &dig[0])
	p := room(mut out, at, digits_max)
	return unsafe { p + write_digits(p, &dig[0], n, k, f < 0) }
}

// write_decimal writes m * 10^e (m below 10^19), negative when neg, as JSON through
// write_digits: the digits a parsed float was read with.
@[direct_array_access]
fn write_decimal(mut out []u8, at &u8, m u64, e int, neg bool) &u8 {
	if m == 0 {
		return push(mut out, at, if neg { '-0.0' } else { '0.0' })
	}
	mut dig := [20]u8{}
	n := C.viltrum_digits64(m)
	mut i := n
	mut v := m
	for v >= 100 {
		r := int(v % 100) * 2
		v /= 100
		i -= 2
		dig[i] = digit_pairs[r]
		dig[i + 1] = digit_pairs[r + 1]
	}
	if v >= 10 {
		r := int(v) * 2
		dig[0] = digit_pairs[r]
		dig[1] = digit_pairs[r + 1]
	} else {
		dig[0] = u8(`0` + v)
	}
	p := room(mut out, at, digits_max)
	return unsafe { p + write_digits(p, &dig[0], n, e, neg) }
}

// digits_max is the most write_digits writes: a sign, 21 digits and zeros, ".0".
const digits_max = 32

// write_digits writes at to the n digits at dig times 10^k, negative when neg (n + k
// within -340 .. 330), and returns the length: plain decimals while the point falls within
// 21 digits of them, else d.ddde±x; always with a fraction or an exponent.
@[direct_array_access]
fn write_digits(to0 &u8, dig &u8, n int, k int, neg bool) int {
	mut to := unsafe { to0 }
	unsafe {
		mut i := 0
		if neg {
			to[0] = `-`
			i = 1
		}
		kk := n + k // where the point goes, counted from the first digit
		if k >= 0 && kk <= 21 {
			// a whole number: digits, zeros, .0
			vmemcpy(to + i, dig, n)
			i += n
			for _ in n .. kk {
				to[i] = `0`
				i++
			}
			to[i] = `.`
			to[i + 1] = `0`
			i += 2
		} else if kk > 0 && kk <= 21 {
			vmemcpy(to + i, dig, kk)
			i += kk
			to[i] = `.`
			i++
			vmemcpy(to + i, dig + kk, n - kk)
			i += n - kk
		} else if kk > -6 && kk <= 0 {
			to[i] = `0`
			to[i + 1] = `.`
			i += 2
			for _ in kk .. 0 {
				to[i] = `0`
				i++
			}
			vmemcpy(to + i, dig, n)
			i += n
		} else {
			to[i] = dig[0]
			i++
			if n > 1 {
				to[i] = `.`
				i++
				vmemcpy(to + i, dig + 1, n - 1)
				i += n - 1
			}
			to[i] = `e`
			i++
			mut x := kk - 1
			if x < 0 {
				to[i] = `-`
				i++
				x = -x
			}
			if x >= 100 {
				to[i] = u8(`0` + x / 100)
				i++
				x %= 100
				to[i] = u8(`0` + x / 10)
				i++
			} else if x >= 10 {
				to[i] = u8(`0` + x / 10)
				i++
			}
			to[i] = u8(`0` + x % 10)
			i++
		}
		return i
	}
}

// cached_f/e[i]: 10^(-348 + 8i) as a 64-bit significand, rounded, and its power of two
// (the table of rapidjson and Loitsch; tools: scratch gentab.py)
const cached_f = [
	u64(0xfa8fd5a0081c0288),
	0xbaaee17fa23ebf76,
	0x8b16fb203055ac76,
	0xcf42894a5dce35ea,
	0x9a6bb0aa55653b2d,
	0xe61acf033d1a45df,
	0xab70fe17c79ac6ca,
	0xff77b1fcbebcdc4f,
	0xbe5691ef416bd60c,
	0x8dd01fad907ffc3c,
	0xd3515c2831559a83,
	0x9d71ac8fada6c9b5,
	0xea9c227723ee8bcb,
	0xaecc49914078536d,
	0x823c12795db6ce57,
	0xc21094364dfb5637,
	0x9096ea6f3848984f,
	0xd77485cb25823ac7,
	0xa086cfcd97bf97f4,
	0xef340a98172aace5,
	0xb23867fb2a35b28e,
	0x84c8d4dfd2c63f3b,
	0xc5dd44271ad3cdba,
	0x936b9fcebb25c996,
	0xdbac6c247d62a584,
	0xa3ab66580d5fdaf6,
	0xf3e2f893dec3f126,
	0xb5b5ada8aaff80b8,
	0x87625f056c7c4a8b,
	0xc9bcff6034c13053,
	0x964e858c91ba2655,
	0xdff9772470297ebd,
	0xa6dfbd9fb8e5b88f,
	0xf8a95fcf88747d94,
	0xb94470938fa89bcf,
	0x8a08f0f8bf0f156b,
	0xcdb02555653131b6,
	0x993fe2c6d07b7fac,
	0xe45c10c42a2b3b06,
	0xaa242499697392d3,
	0xfd87b5f28300ca0e,
	0xbce5086492111aeb,
	0x8cbccc096f5088cc,
	0xd1b71758e219652c,
	0x9c40000000000000,
	0xe8d4a51000000000,
	0xad78ebc5ac620000,
	0x813f3978f8940984,
	0xc097ce7bc90715b3,
	0x8f7e32ce7bea5c70,
	0xd5d238a4abe98068,
	0x9f4f2726179a2245,
	0xed63a231d4c4fb27,
	0xb0de65388cc8ada8,
	0x83c7088e1aab65db,
	0xc45d1df942711d9a,
	0x924d692ca61be758,
	0xda01ee641a708dea,
	0xa26da3999aef774a,
	0xf209787bb47d6b85,
	0xb454e4a179dd1877,
	0x865b86925b9bc5c2,
	0xc83553c5c8965d3d,
	0x952ab45cfa97a0b3,
	0xde469fbd99a05fe3,
	0xa59bc234db398c25,
	0xf6c69a72a3989f5c,
	0xb7dcbf5354e9bece,
	0x88fcf317f22241e2,
	0xcc20ce9bd35c78a5,
	0x98165af37b2153df,
	0xe2a0b5dc971f303a,
	0xa8d9d1535ce3b396,
	0xfb9b7cd9a4a7443c,
	0xbb764c4ca7a44410,
	0x8bab8eefb6409c1a,
	0xd01fef10a657842c,
	0x9b10a4e5e9913129,
	0xe7109bfba19c0c9d,
	0xac2820d9623bf429,
	0x80444b5e7aa7cf85,
	0xbf21e44003acdd2d,
	0x8e679c2f5e44ff8f,
	0xd433179d9c8cb841,
	0x9e19db92b4e31ba9,
	0xeb96bf6ebadf77d9,
	0xaf87023b9bf0ee6b,
]!
const cached_e = [
	i16(-1220),
	-1193,
	-1166,
	-1140,
	-1113,
	-1087,
	-1060,
	-1034,
	-1007,
	-980,
	-954,
	-927,
	-901,
	-874,
	-847,
	-821,
	-794,
	-768,
	-741,
	-715,
	-688,
	-661,
	-635,
	-608,
	-582,
	-555,
	-529,
	-502,
	-475,
	-449,
	-422,
	-396,
	-369,
	-343,
	-316,
	-289,
	-263,
	-236,
	-210,
	-183,
	-157,
	-130,
	-103,
	-77,
	-50,
	-24,
	3,
	30,
	56,
	83,
	109,
	136,
	162,
	189,
	216,
	242,
	269,
	295,
	322,
	348,
	375,
	402,
	428,
	455,
	481,
	508,
	534,
	561,
	588,
	614,
	641,
	667,
	694,
	720,
	747,
	774,
	800,
	827,
	853,
	880,
	907,
	933,
	960,
	986,
	1013,
	1039,
	1066,
]!
