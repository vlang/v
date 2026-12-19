/* Only temporaries use whole words. Array storage is exactly ceil(n*w/8). */
typedef struct { u64 d[VFP_WORDS]; } VfpValue;

static inline VfpValue vfp_int(i64 x, int bits) {
	VfpValue result = {{0}};
	u64 raw = (u64)x;
	vbi_convert(result.d, bits, 0, &raw, 64, 1);
	return result;
}

static inline VfpValue vfp_uint(u64 x, int bits) {
	VfpValue result = {{0}};
	vbi_convert(result.d, bits, 0, &x, 64, 0);
	return result;
}

static inline u64 vfp_count(VfpValue x, int bits) {
	return vbi_count(x.d, (bits + 63) / 64);
}

static inline VfpValue vfp_read(const u8 *p, u64 offset, int width) {
	VfpValue result = {{0}};
	vbi_load_bits(result.d, p, offset, width);
	return result;
}

static inline void vfp_write(u8 *p, u64 offset, int width, VfpValue x) {
	vbi_store_bits(p, offset, width, x.d);
}

static inline VfpValue vfp_op(VfpValue a, VfpValue b, int bits, int sign, int op) {
	VfpValue result = {{0}}, rem = {{0}};
	int n = (bits + 63) / 64;
	if ((op == VBI_DIV || op == VBI_MOD) && !vbi_nonzero(b.d, n)) {
		fputs("division by zero\n", stderr);
		exit(1);
	}
	vbi_calc(result.d, rem.d, a.d, b.d, vbi_count(b.d, n), bits, sign, op);
	return result;
}

static inline int vfp_compare(VfpValue a, VfpValue b, int bits, int sign) {
	return vbi_cmp(a.d, b.d, bits, sign);
}

static inline void vfp_print(VfpValue value, int bits, int sign, int newline) {
	u8 text[64 * VFP_WORDS + 2];
	vbi_format(text, value.d, bits, sign, 10);
	fputs((const char *)text, stdout);
	if (newline) fputc('\n', stdout);
}

static inline void vfp_print_array(const u8 *data, int length, int bits, int sign, int newline) {
	fputc('[', stdout);
	for (int i = 0; i < length; ++i) {
		if (i) fputs(", ", stdout);
		vfp_print(vfp_read(data, (u64)i * bits, bits), bits, sign, 0);
	}
	fputc(']', stdout);
	if (newline) fputc('\n', stdout);
}
