/* Fixed-width values use low limb first, independent of host byte order.
 * All arithmetic uses unsigned words. The caller owns the scratch values. */
enum {
	VBI_ADD, VBI_SUB, VBI_MUL, VBI_DIV, VBI_MOD, VBI_AND, VBI_OR, VBI_XOR,
	VBI_SHL, VBI_SHR, VBI_USHR
};

static inline u64 vbi_mask(int bits) {
	return ~(u64)0 >> ((64 - (bits & 63)) & 63);
}

static inline u64 vbi_sign(int bits) {
	return (u64)1 << ((bits - 1) & 63);
}

static inline i64 vbi_signed(u64 x, int bits) {
	u64 sign = vbi_sign(bits);
	return (i64)(((x & vbi_mask(bits)) ^ sign) - sign);
}

static inline int vbi_cmp(const u64 *a, const u64 *b, int bits, int sign) {
	int i = (bits - 1) / 64;
	if (sign && ((a[i] ^ b[i]) & vbi_sign(bits))) {
		return (a[i] & vbi_sign(bits)) ? -1 : 1;
	}
	for (; i >= 0; --i) {
		if (a[i] != b[i]) return a[i] < b[i] ? -1 : 1;
	}
	return 0;
}

/* Compare a signed operand with an unsigned one without narrowing either. */
static inline int vbi_mixed_cmp(const u64 *s, int sb, const u64 *u, int ub) {
	int si = (sb - 1) / 64, ui = (ub - 1) / 64;
	if (s[si] & vbi_sign(sb)) return -1;
	for (int i = si > ui ? si : ui; i >= 0; --i) {
		u64 x = i <= si ? s[i] : 0, y = i <= ui ? u[i] : 0;
		if (x != y) return x < y ? -1 : 1;
	}
	return 0;
}

static inline int vbi_nonzero(const u64 *a, int n) {
	for (int i = 0; i < n; ++i) if (a[i]) return 1;
	return 0;
}

/* Clamp a wide count before narrowing. A negative scalar also saturates. */
static inline u64 vbi_count(const u64 *a, int n) {
	return vbi_nonzero(a + 1, n - 1) ? ~(u64)0 : a[0];
}

/* dst and src do not overlap. Return whether the conversion loses information. */
static inline int vbi_convert(u64 *dst, int bits, int sign,
		const u64 *src, int from, int from_sign) {
	int n = (bits + 63) / 64, m = (from + 63) / 64;
	u64 ext = from_sign && (src[m-1] & vbi_sign(from)) ? ~(u64)0 : 0;
	for (int i = 0; i < n; ++i) dst[i] = i < m ? src[i] : ext;
	if (n >= m) dst[m-1] |= ext & ~vbi_mask(from);
	dst[n-1] &= vbi_mask(bits);
	if ((sign && (dst[n-1] & vbi_sign(bits)) ? ~(u64)0 : 0) != ext) return 1;
	if (bits >= from) return 0;
	for (int i = n - 1; i < m; ++i) {
		u64 keep = i == n - 1 ? vbi_mask(bits) : 0;
		u64 valid = i == m - 1 ? vbi_mask(from) : ~(u64)0;
		if ((src[i] ^ ext) & valid & ~keep) return 1;
	}
	return 0;
}

static inline void vbi_neg(u64 *a, int bits) {
	u64 carry = 1;
	for (int i = 0; i < (bits + 63) / 64; ++i) {
		a[i] = ~a[i] + carry;
		carry = carry && !a[i];
	}
	a[(bits-1)/64] &= vbi_mask(bits);
}

static inline int vbi_addsub(u64 *out, const u64 *a, const u64 *b,
		int bits, int sign, int sub) {
	int n = (bits + 63) / 64;
	u64 carry = sub, mask = vbi_mask(bits), high = vbi_sign(bits);
	u64 sa = a[n-1] & high, sb = b[n-1] & high;
	for (int i = 0; i < n; ++i) {
		u64 x = a[i], y = sub ? ~b[i] : b[i];
		u64 t = x + y, r = t + carry;
		carry = (t < x) | (r < t);
		out[i] = r;
	}
	u64 top = out[n-1];
	out[n-1] &= mask;
	if (sign) return ((sa != sb) == sub) && (top & high) != sa;
	return sub ? !carry : carry || (top & ~mask);
}

/* Base 2^32 digits make each product plus accumulator and carry fit in u64.
 * Access by shifts to keep the limb order portable and avoid aliasing. */
static inline u32 vbi_digit(const u64 *a, int i) {
	return (u32)(a[i/2] >> ((i & 1) * 32));
}

static inline void vbi_put(u64 *a, int i, u32 v) {
	int shift = (i & 1) * 32;
	a[i/2] = (a[i/2] & ~((u64)0xffffffff << shift)) | ((u64)v << shift);
}

static inline int vbi_mul(u64 *out, u64 *a, u64 *b, int bits, int sign) {
	int n = (bits + 63) / 64, m = (bits + 31) / 32;
	int sa = sign && (a[n-1] & vbi_sign(bits)), sb = sign && (b[n-1] & vbi_sign(bits));
	if (sa) vbi_neg(a, bits);
	if (sb) vbi_neg(b, bits);
	int overflow = 0;
	for (int i = 0; i < m; ++i) {
		u64 x = vbi_digit(a, i), carry = 0;
		if (!x) continue;
		for (int j = 0; j < m; ++j) {
			if (i + j >= m) {
				if (vbi_digit(b, j)) overflow = 1;
				continue;
			}
			u64 t = x * vbi_digit(b, j) + vbi_digit(out, i+j) + carry;
			vbi_put(out, i+j, (u32)t);
			carry = t >> 32;
		}
		if (carry) overflow = 1;
	}
	if (out[n-1] & ~vbi_mask(bits)) overflow = 1;
	out[n-1] &= vbi_mask(bits);
	if (sign && (out[n-1] & vbi_sign(bits))) {
		if (sa == sb || out[n-1] != vbi_sign(bits) || vbi_nonzero(out, n-1)) overflow = 1;
	}
	if (sa != sb) vbi_neg(out, bits);
	return overflow;
}

/* Exponentiation by squaring. Keep the exponent at its own precision.
 * vbi_mul takes private copies since it negates signed operands in place. */
static inline int vbi_pow(u64 *out, const u64 *base, int bits, int sign,
		const u64 *exp, int eb, int es, u64 *scratch, int check) {
	int n = (bits + 63) / 64;
	int high = (eb - 1) / 64;
	while (high >= 0 && !exp[high]) --high;
	if (high < 0) {
		out[0] = 1;
		for (int i = 1; i < n; ++i) out[i] = 0;
		return sign && bits == 1;
	}
	if (es && (exp[(eb-1)/64] & vbi_sign(eb))) {
		for (int i = 0; i < n; ++i) out[i] = 0;
		/* Match integer powers of 0, 1 and -1 for a negative exponent. */
		int minus_one = sign && base[n-1] == vbi_mask(bits);
		for (int i = 0; minus_one && i < n-1; ++i) minus_one = base[i] == ~(u64)0;
		if (!vbi_nonzero(base, n) || (minus_one && (exp[0] & 1))) {
			out[0] = 1;
			vbi_neg(out, bits);
		} else if (minus_one || (base[0] == 1 && !vbi_nonzero(base+1, n-1))) {
			out[0] = 1;
		}
		return 0;
	}
	int bit = high * 64;
	for (u64 word = exp[high]; word > 1; word >>= 1) ++bit;
	for (int i = 0; i < n; ++i) out[i] = base[i];
	while (--bit >= 0) {
		/* Square once, then multiply by the base for a set bit. */
		int multiply = (int)((exp[bit/64] >> (bit & 63)) & 1);
		for (int j = 0; j <= multiply; ++j) {
			const u64 *factor = j ? base : out;
			if (n == 1 && !check) {
				out[0] = (out[0] * factor[0]) & vbi_mask(bits);
				continue;
			}
			for (int i = 0; i < n; ++i) {
				scratch[i] = out[i];
				scratch[n+i] = factor[i];
				out[i] = 0;
			}
			if (vbi_mul(out, scratch, scratch+n, bits, sign) && check) return 1;
		}
	}
	return 0;
}

/* Restoring division on magnitudes. The partial dividend never exceeds the input. */
static inline int vbi_divmod(u64 *q, u64 *r, u64 *a, u64 *b, int bits, int sign) {
	int n = (bits + 63) / 64;
	int sa = sign && (a[n-1] & vbi_sign(bits)), sb = sign && (b[n-1] & vbi_sign(bits));
	if (sa) vbi_neg(a, bits);
	if (sb) vbi_neg(b, bits);
	for (int i = bits - 1; i >= 0; --i) {
		u64 bit = (a[i/64] >> (i & 63)) & 1;
		for (int j = 0; j < n; ++j) {
			u64 high = r[j] >> 63;
			r[j] = (r[j] << 1) | bit;
			bit = high;
		}
		if (vbi_cmp(r, b, bits, 0) >= 0) {
			vbi_addsub(r, r, b, bits, 0, 1);
			q[i/64] |= (u64)1 << (i & 63);
		}
	}
	int overflow = sa && sb && (q[n-1] & vbi_sign(bits));
	if (sa != sb) vbi_neg(q, bits);
	if (sa) vbi_neg(r, bits);
	return overflow;
}

static inline void vbi_shift(u64 *out, u64 *a, u64 count, int bits, int left, int arithmetic) {
	int n = (bits + 63) / 64;
	u64 fill = arithmetic && (a[n-1] & vbi_sign(bits)) ? ~(u64)0 : 0;
	a[n-1] |= fill & ~vbi_mask(bits);
	int words = count >= (u64)bits ? n : (int)(count / 64);
	int rem = (int)(count & 63);
	for (int i = 0; i < n; ++i) {
		if (left) {
			int k = i - words;
			out[i] = k >= 0 ? a[k] << rem : 0;
			if (rem && k > 0) out[i] |= a[k-1] >> (64-rem);
		} else {
			int k = i + words;
			out[i] = k < n ? a[k] >> rem : fill;
			if (rem && k < n) out[i] |= (k+1 < n ? a[k+1] : fill) << (64-rem);
		}
	}
	out[n-1] &= vbi_mask(bits);
}

/* No C signed arithmetic or shifts by the carrier width. */
static inline u64 vbi_word(u64 a, u64 b, int bits, int sign, int op) {
	u64 mask = vbi_mask(bits);
	a &= mask;
	if (op >= VBI_SHL) {
		if (b >= (u64)bits) return op == VBI_SHR && sign && (a & vbi_sign(bits)) ? mask : 0;
		if (op == VBI_SHL) return (a << b) & mask;
		if (op == VBI_SHR && sign && (a & vbi_sign(bits))) return mask ^ ((mask ^ a) >> b);
		return (a >> b) & mask;
	}
	b &= mask;
	switch (op) {
	case VBI_ADD: return (a + b) & mask;
	case VBI_SUB: return (a - b) & mask;
	case VBI_MUL: return (a * b) & mask;
	case VBI_AND: return a & b;
	case VBI_OR: return a | b;
	case VBI_XOR: return a ^ b;
	case VBI_DIV: return sign ? (u64)(vbi_signed(a, bits) / vbi_signed(b, bits)) & mask : a / b;
	default: return sign ? (u64)(vbi_signed(a, bits) % vbi_signed(b, bits)) & mask : a % b;
	}
}

/* Format into caller-owned storage by repeatedly dividing a temporary magnitude. */
static inline int vbi_format(u8 *out, u64 *a, int bits, int sign, int base) {
	int n = (bits + 63) / 64, pos = 0;
	int negative = sign && (a[n-1] & vbi_sign(bits));
	if (negative) vbi_neg(a, bits);
	int m = n * 2;
	do {
		u64 rem = 0;
		for (int j = m - 1; j >= 0; --j) {
			u64 t = (rem << 32) | vbi_digit(a, j);
			vbi_put(a, j, (u32)(t / base));
			rem = t % base;
		}
		out[pos++] = (u8)"0123456789abcdefghijklmnopqrstuvwxyz"[rem];
		while (m && !vbi_digit(a, m-1)) --m;
	} while (m);
	if (negative) out[pos++] = '-';
	for (int j = 0; j < pos / 2; ++j) {
		u8 tmp = out[j];
		out[j] = out[pos-1-j];
		out[pos-1-j] = tmp;
	}
	out[pos] = 0;
	return pos;
}

/* Arguments are copies, so magnitude and shift helpers may update them in place. */
static inline int vbi_calc(u64 *out, u64 *rem, u64 *a, u64 *b, u64 count,
		int bits, int sign, int op) {
	int n = (bits + 63) / 64;
	switch (op) {
	case VBI_ADD: case VBI_SUB:
		return vbi_addsub(out, a, b, bits, sign, op == VBI_SUB);
	case VBI_MUL:
		return vbi_mul(out, a, b, bits, sign);
	case VBI_MOD:
		return vbi_divmod(rem, out, a, b, bits, sign);
	case VBI_DIV:
		return vbi_divmod(out, rem, a, b, bits, sign);
	case VBI_SHL: case VBI_SHR: case VBI_USHR:
		vbi_shift(out, a, count, bits, op == VBI_SHL, sign && op == VBI_SHR);
		return count >= (u64)bits;
	default:
		for (int i = 0; i < n; ++i) {
			out[i] = op == VBI_AND ? a[i] & b[i] : op == VBI_OR ? a[i] | b[i] : a[i] ^ b[i];
		}
		return 0;
	}
}

/* Least significant bit first, even on a big-endian target. Each access
 * touches only the bytes that intersect this element. */
static inline void vbi_load_bits(u64 *out, const u8 *bytes, u64 offset, int width) {
	for (int pos = 0; pos < width;) {
		int shift = (int)(offset & 7);
		int take = 8 - shift;
		if (take > width - pos) take = width - pos;
		if (take > 64 - (pos & 63)) take = 64 - (pos & 63);
		u64 mask = (1u << take) - 1;
		out[pos/64] |= (((u64)bytes[offset/8] >> shift) & mask) << (pos & 63);
		pos += take;
		offset += take;
	}
}

static inline void vbi_store_bits(u8 *bytes, u64 offset, int width, const u64 *value) {
	for (int pos = 0; pos < width;) {
		int shift = (int)(offset & 7);
		int take = 8 - shift;
		if (take > width - pos) take = width - pos;
		if (take > 64 - (pos & 63)) take = 64 - (pos & 63);
		unsigned mask = ((1u << take) - 1) << shift;
		u8 v = (u8)(value[pos/64] >> (pos & 63));
		bytes[offset/8] = (u8)((bytes[offset/8] & ~mask) | ((v << shift) & mask));
		pos += take;
		offset += take;
	}
}

/* Every other element of a u24 array may be unaligned. Byte assembly lets
 * optimizing compilers select an unaligned halfword load where supported. */
static inline u32 vbi_load24(const u8 *p) {
	u16 lo = (u16)(p[0] | ((u16)p[1] << 8));
	return (u32)lo | ((u32)p[2] << 16);
}

static inline void vbi_store24(u8 *p, u32 x) {
	p[0] = (u8)x;
	p[1] = (u8)(x >> 8);
	p[2] = (u8)(x >> 16);
}
