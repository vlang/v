module jsondoc

import math
import math.bits

#include "@VMODROOT/jsondoc/mul128.h"

fn C.viltrum_mul128(a u64, b u64, lo &u64) u64
fn C.viltrum_jshl64(x u64, n int) u64
fn C.viltrum_jshr64(x u64, n int) u64

// eisel_lemire returns m * 10^e10 (m != 0, exact, at most 19 digits) rounded to the
// nearest double, as strtod would: Lemire's algorithm as Go's strconv has it, one
// 64x128-bit product against a table entry. false when the product cannot tell (a
// halfway case, a subnormal or an overflow) or e10 is past the table: strtod reads those.
// shortcut: the table covers 10^-64..10^64, where JSON bodies' numbers are; past it a
// number goes to strtod. Widen it (scratch gentab.py) if such numbers ever matter.
@[direct_array_access]
fn eisel_lemire(man u64, e10 int, neg bool) (f64, bool) {
	if e10 < el_qmin || e10 > el_qmax {
		return 0, false
	}
	clz := bits.leading_zeros_64(man)
	m := C.viltrum_jshl64(man, clz)
	mut exp2 := u64(i64((217706 * i64(e10)) >> 16) + 64 + 1023) - u64(clz)
	mut lo := u64(0)
	mut hi := C.viltrum_mul128(m, el_pow10_hi[e10 - el_qmin], &lo)
	if hi & 0x1ff == 0x1ff && lo + m < m {
		mut ylo := u64(0)
		yhi := C.viltrum_mul128(m, el_pow10_lo[e10 - el_qmin], &ylo)
		mut mhi := hi
		mlo := lo + yhi
		if mlo < lo {
			mhi++
		}
		if mhi & 0x1ff == 0x1ff && mlo + 1 == 0 && ylo + m < m {
			return 0, false
		}
		hi = mhi
		lo = mlo
	}
	msb := hi >> 63
	mut mant := C.viltrum_jshr64(hi, int(msb + 9))
	exp2 -= 1 ^ msb
	if lo == 0 && hi & 0x1ff == 0 && mant & 3 == 1 {
		return 0, false // halfway between two doubles
	}
	mant += mant & 1
	mant >>= 1
	if mant >> 53 > 0 {
		mant >>= 1
		exp2++
	}
	if exp2 - 1 >= 0x7ff - 1 {
		return 0, false // subnormal, infinite or zero exponent
	}
	mut b := (exp2 << 52) | (mant & 0x000fffffffffffff)
	if neg {
		b |= u64(1) << 63
	}
	return math.f64_from_bits(b), true
}

// el_pow10_hi/lo[q - el_qmin]: 10^q as a 128-bit mantissa, rounded down (tools: scratch gentab.py)
const el_qmin = -64
const el_qmax = 64
const el_pow10_hi = [
	u64(0xa87fea27a539e9a5),
	0xd29fe4b18e88640e,
	0x83a3eeeef9153e89,
	0xa48ceaaab75a8e2b,
	0xcdb02555653131b6,
	0x808e17555f3ebf11,
	0xa0b19d2ab70e6ed6,
	0xc8de047564d20a8b,
	0xfb158592be068d2e,
	0x9ced737bb6c4183d,
	0xc428d05aa4751e4c,
	0xf53304714d9265df,
	0x993fe2c6d07b7fab,
	0xbf8fdb78849a5f96,
	0xef73d256a5c0f77c,
	0x95a8637627989aad,
	0xbb127c53b17ec159,
	0xe9d71b689dde71af,
	0x9226712162ab070d,
	0xb6b00d69bb55c8d1,
	0xe45c10c42a2b3b05,
	0x8eb98a7a9a5b04e3,
	0xb267ed1940f1c61c,
	0xdf01e85f912e37a3,
	0x8b61313bbabce2c6,
	0xae397d8aa96c1b77,
	0xd9c7dced53c72255,
	0x881cea14545c7575,
	0xaa242499697392d2,
	0xd4ad2dbfc3d07787,
	0x84ec3c97da624ab4,
	0xa6274bbdd0fadd61,
	0xcfb11ead453994ba,
	0x81ceb32c4b43fcf4,
	0xa2425ff75e14fc31,
	0xcad2f7f5359a3b3e,
	0xfd87b5f28300ca0d,
	0x9e74d1b791e07e48,
	0xc612062576589dda,
	0xf79687aed3eec551,
	0x9abe14cd44753b52,
	0xc16d9a0095928a27,
	0xf1c90080baf72cb1,
	0x971da05074da7bee,
	0xbce5086492111aea,
	0xec1e4a7db69561a5,
	0x9392ee8e921d5d07,
	0xb877aa3236a4b449,
	0xe69594bec44de15b,
	0x901d7cf73ab0acd9,
	0xb424dc35095cd80f,
	0xe12e13424bb40e13,
	0x8cbccc096f5088cb,
	0xafebff0bcb24aafe,
	0xdbe6fecebdedd5be,
	0x89705f4136b4a597,
	0xabcc77118461cefc,
	0xd6bf94d5e57a42bc,
	0x8637bd05af6c69b5,
	0xa7c5ac471b478423,
	0xd1b71758e219652b,
	0x83126e978d4fdf3b,
	0xa3d70a3d70a3d70a,
	0xcccccccccccccccc,
	0x8000000000000000,
	0xa000000000000000,
	0xc800000000000000,
	0xfa00000000000000,
	0x9c40000000000000,
	0xc350000000000000,
	0xf424000000000000,
	0x9896800000000000,
	0xbebc200000000000,
	0xee6b280000000000,
	0x9502f90000000000,
	0xba43b74000000000,
	0xe8d4a51000000000,
	0x9184e72a00000000,
	0xb5e620f480000000,
	0xe35fa931a0000000,
	0x8e1bc9bf04000000,
	0xb1a2bc2ec5000000,
	0xde0b6b3a76400000,
	0x8ac7230489e80000,
	0xad78ebc5ac620000,
	0xd8d726b7177a8000,
	0x878678326eac9000,
	0xa968163f0a57b400,
	0xd3c21bcecceda100,
	0x84595161401484a0,
	0xa56fa5b99019a5c8,
	0xcecb8f27f4200f3a,
	0x813f3978f8940984,
	0xa18f07d736b90be5,
	0xc9f2c9cd04674ede,
	0xfc6f7c4045812296,
	0x9dc5ada82b70b59d,
	0xc5371912364ce305,
	0xf684df56c3e01bc6,
	0x9a130b963a6c115c,
	0xc097ce7bc90715b3,
	0xf0bdc21abb48db20,
	0x96769950b50d88f4,
	0xbc143fa4e250eb31,
	0xeb194f8e1ae525fd,
	0x92efd1b8d0cf37be,
	0xb7abc627050305ad,
	0xe596b7b0c643c719,
	0x8f7e32ce7bea5c6f,
	0xb35dbf821ae4f38b,
	0xe0352f62a19e306e,
	0x8c213d9da502de45,
	0xaf298d050e4395d6,
	0xdaf3f04651d47b4c,
	0x88d8762bf324cd0f,
	0xab0e93b6efee0053,
	0xd5d238a4abe98068,
	0x85a36366eb71f041,
	0xa70c3c40a64e6c51,
	0xd0cf4b50cfe20765,
	0x82818f1281ed449f,
	0xa321f2d7226895c7,
	0xcbea6f8ceb02bb39,
	0xfee50b7025c36a08,
	0x9f4f2726179a2245,
	0xc722f0ef9d80aad6,
	0xf8ebad2b84e0d58b,
	0x9b934c3b330c8577,
	0xc2781f49ffcfa6d5,
]!
const el_pow10_lo = [
	u64(0x3f2398d747b36224),
	0x8eec7f0d19a03aad,
	0x1953cf68300424ac,
	0x5fa8c3423c052dd7,
	0x3792f412cb06794d,
	0xe2bbd88bbee40bd0,
	0x5b6aceaeae9d0ec4,
	0xf245825a5a445275,
	0xeed6e2f0f0d56712,
	0x55464dd69685606b,
	0xaa97e14c3c26b886,
	0xd53dd99f4b3066a8,
	0xe546a8038efe4029,
	0xde98520472bdd033,
	0x963e66858f6d4440,
	0xdde7001379a44aa8,
	0x5560c018580d5d52,
	0xaab8f01e6e10b4a6,
	0xcab3961304ca70e8,
	0x3d607b97c5fd0d22,
	0x8cb89a7db77c506a,
	0x77f3608e92adb242,
	0x55f038b237591ed3,
	0x6b6c46dec52f6688,
	0x2323ac4b3b3da015,
	0xabec975e0a0d081a,
	0x96e7bd358c904a21,
	0x7e50d64177da2e54,
	0xdde50bd1d5d0b9e9,
	0x955e4ec64b44e864,
	0xbd5af13bef0b113e,
	0xecb1ad8aeacdd58e,
	0x67de18eda5814af2,
	0x80eacf948770ced7,
	0xa1258379a94d028d,
	0x096ee45813a04330,
	0x8bca9d6e188853fc,
	0x775ea264cf55347d,
	0x95364afe032a819d,
	0x3a83ddbd83f52204,
	0xc4926a9672793542,
	0x75b7053c0f178293,
	0x5324c68b12dd6338,
	0xd3f6fc16ebca5e03,
	0x88f4bb1ca6bcf584,
	0x2b31e9e3d06c32e5,
	0x3aff322e62439fcf,
	0x09befeb9fad487c2,
	0x4c2ebe687989a9b3,
	0x0f9d37014bf60a10,
	0x538484c19ef38c94,
	0x2865a5f206b06fb9,
	0xf93f87b7442e45d3,
	0xf78f69a51539d748,
	0xb573440e5a884d1b,
	0x31680a88f8953030,
	0xfdc20d2b36ba7c3d,
	0x3d32907604691b4c,
	0xa63f9a49c2c1b10f,
	0x0fcf80dc33721d53,
	0xd3c36113404ea4a8,
	0x645a1cac083126e9,
	0x3d70a3d70a3d70a3,
	0xcccccccccccccccc,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x0000000000000000,
	0x4000000000000000,
	0x5000000000000000,
	0xa400000000000000,
	0x4d00000000000000,
	0xf020000000000000,
	0x6c28000000000000,
	0xc732000000000000,
	0x3c7f400000000000,
	0x4b9f100000000000,
	0x1e86d40000000000,
	0x1314448000000000,
	0x17d955a000000000,
	0x5dcfab0800000000,
	0x5aa1cae500000000,
	0xf14a3d9e40000000,
	0x6d9ccd05d0000000,
	0xe4820023a2000000,
	0xdda2802c8a800000,
	0xd50b2037ad200000,
	0x4526f422cc340000,
	0x9670b12b7f410000,
	0x3c0cdd765f114000,
	0xa5880a69fb6ac800,
	0x8eea0d047a457a00,
	0x72a4904598d6d880,
	0x47a6da2b7f864750,
	0x999090b65f67d924,
	0xfff4b4e3f741cf6d,
	0xbff8f10e7a8921a4,
	0xaff72d52192b6a0d,
	0x9bf4f8a69f764490,
	0x02f236d04753d5b4,
	0x01d762422c946590,
	0x424d3ad2b7b97ef5,
	0xd2e0898765a7deb2,
	0x63cc55f49f88eb2f,
	0x3cbf6b71c76b25fb,
]!
