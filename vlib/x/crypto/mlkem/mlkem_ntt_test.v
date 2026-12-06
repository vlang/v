module mlkem

fn test_zeta_table() {
	// Zeta table sanity: zetas[0] = 17^0 = 1, zetas[64] = 17^1 = 17.
	assert zetas[0] == 1
	assert zetas[64] == 17
	assert zetas.len == 128
}

fn test_ntt_roundtrip() {
	mut f := Poly{}
	for i in 0 .. n {
		f[i] = i % q
	}
	orig := f
	ntt(mut f)
	inv_ntt(mut f)
	for i in 0 .. n {
		if f[i] != orig[i] {
			println('mismatch at ${i}: ${f[i]} vs ${orig[i]}')
			assert false
		}
	}
}

fn test_ntt_equiv() {
	mut f := Poly{}
	for i in 0 .. n {
		f[i] = (i * 37 + 11) % q
	}
	orig := f
	ntt(mut f)
	inv_ntt(mut f)
	for i in 0 .. n {
		assert f[i] == orig[i]
	}
}

fn test_basemul_matches_schoolbook() {
	// The NTT-domain product (FIPS 203 Algorithms 11/12) must equal naive
	// multiplication mod x^256+1: small coefficients keep the schoolbook
	// reference clear of 32-bit overflow.
	mut f := Poly{}
	mut g := Poly{}
	for i in 0 .. n {
		f[i] = i % 17
		g[i] = (i * 3 + 1) % 13
	}
	mut fh := f
	mut gh := g
	ntt(mut fh)
	ntt(mut gh)
	mut acc := Poly{}
	basemul_add(mut acc, fh, gh)
	inv_ntt(mut acc)
	want := poly_mul(f, g)
	for i in 0 .. n {
		assert acc[i] == want[i]
	}
}
