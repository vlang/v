module mlkem

// kpke_keygen implements FIPS 203 Algorithm 13 (K-PKE.KeyGen) with zero-alloc
// stack-allocated polynomial arrays and in-place NTTs.
@[direct_array_access]
fn kpke_keygen(d []u8, p Params) ([]u8, []u8) {
	mut k_dom := [u8(p.k)]
	mut g_out := [64]u8{}
	sha3_512_pair(d[..32], k_dom[..], mut g_out)
	rho := unsafe { g_out[..32] }
	sigma := unsafe { g_out[32..64] }

	mut n_ctr := u8(0)
	mut a_hat := [4][4][256]i16{}
	for i in 0 .. p.k {
		for j in 0 .. p.k {
			sample_ntt_into(rho, u8(j), u8(i), mut a_hat[i][j])
		}
	}

	mut prf_buf := [192]u8{}
	mut s_hat := [4][256]i16{}
	for i in 0 .. p.k {
		prf_into(p.eta1, sigma, n_ctr, mut prf_buf)
		sample_poly_cbd_into(p.eta1, prf_buf[..], mut s_hat[i])
		ntt_inplace(mut s_hat[i])
		n_ctr++
	}

	mut e_hat := [4][256]i16{}
	for i in 0 .. p.k {
		prf_into(p.eta1, sigma, n_ctr, mut prf_buf)
		sample_poly_cbd_into(p.eta1, prf_buf[..], mut e_hat[i])
		ntt_inplace(mut e_hat[i])
		n_ctr++
	}
	unsafe {
		wipe_bytes(&prf_buf[0], 192)
	}

	mut ek_pke := []u8{len: 384 * p.k + 32}
	mut dk_pke := []u8{len: 384 * p.k}
	mut acc := [256]i16{}
	for i in 0 .. p.k {
		for idx in 0 .. n {
			acc[idx] = 0
		}
		for j in 0 .. p.k {
			poly_basemul_mont_acc(mut acc, &a_hat[i][j], &s_hat[j])
		}
		poly_tomont_inplace(mut acc)
		poly_add_inplace(mut acc, &e_hat[i])
		byte_encode_12_into(mut ek_pke, 384 * i, &acc)
		byte_encode_12_into(mut dk_pke, 384 * i, &s_hat[i])
	}
	for i in 0 .. 32 {
		ek_pke[384 * p.k + i] = rho[i]
	}

	zeroize_fixed64(mut g_out)
	for i in 0 .. p.k {
		zeroize_i16(mut s_hat[i][..])
		zeroize_i16(mut e_hat[i][..])
	}
	zeroize_i16(mut acc[..])

	return ek_pke, dk_pke
}

// kpke_encrypt_checked implements FIPS 203 Algorithm 14 (K-PKE.Encrypt) with optional
// encapsulation key modulus check (`check_ek`).
@[direct_array_access]
fn kpke_encrypt_checked(ek_pke []u8, m []u8, r []u8, p Params, check_ek bool) ![]u8 {
	mut t_hat := [4][256]i16{}
	if check_ek {
		for i in 0 .. p.k {
			byte_decode_12_checked_into(ek_pke[384 * i..384 * (i + 1)], mut t_hat[i])!
		}
	} else {
		for i in 0 .. p.k {
			byte_decode_12_unchecked_into(ek_pke[384 * i..384 * (i + 1)], mut t_hat[i])
		}
	}
	rho := ek_pke[384 * p.k..384 * p.k + 32]

	mut a_hat := [4][4][256]i16{}
	for i in 0 .. p.k {
		for j in 0 .. p.k {
			sample_ntt_into(rho, u8(j), u8(i), mut a_hat[i][j])
		}
	}

	mut n_ctr := u8(0)
	mut prf_buf := [192]u8{}
	mut y_hat := [4][256]i16{}
	for i in 0 .. p.k {
		prf_into(p.eta1, r, n_ctr, mut prf_buf)
		sample_poly_cbd_into(p.eta1, prf_buf[..], mut y_hat[i])
		ntt_inplace(mut y_hat[i])
		n_ctr++
	}

	mut e1 := [4][256]i16{}
	for i in 0 .. p.k {
		prf_into(p.eta2, r, n_ctr, mut prf_buf)
		sample_poly_cbd_into(p.eta2, prf_buf[..], mut e1[i])
		n_ctr++
	}

	mut e2 := [256]i16{}
	prf_into(p.eta2, r, n_ctr, mut prf_buf)
	sample_poly_cbd_into(p.eta2, prf_buf[..], mut e2)
	unsafe {
		wipe_bytes(&prf_buf[0], 192)
	}

	u_stride := 32 * p.du
	mut c := []u8{len: u_stride * p.k + 32 * p.dv}
	mut acc := [256]i16{}
	for i in 0 .. p.k {
		for idx in 0 .. n {
			acc[idx] = 0
		}
		for j in 0 .. p.k {
			// A^T * y: entry (j, i)
			poly_basemul_mont_acc(mut acc, &a_hat[j][i], &y_hat[j])
		}
		inv_ntt_inplace(mut acc)
		poly_add_inplace(mut acc, &e1[i])
		poly_compress_encode_into(p.du, mut c, i * u_stride, &acc)
		zeroize_i16(mut e1[i][..])
	}

	mut mu := [256]i16{}
	poly_decode_decompress_into(1, m, mut mu)
	for idx in 0 .. n {
		acc[idx] = 0
	}
	for i in 0 .. p.k {
		poly_basemul_mont_acc(mut acc, &t_hat[i], &y_hat[i])
		zeroize_i16(mut y_hat[i][..])
	}
	inv_ntt_inplace(mut acc)
	poly_add_inplace(mut acc, &e2)
	poly_add_inplace(mut acc, &mu)
	poly_compress_encode_into(p.dv, mut c, u_stride * p.k, &acc)

	zeroize_i16(mut acc[..])
	zeroize_i16(mut e2[..])
	zeroize_i16(mut mu[..])

	return c
}

// kpke_decrypt implements FIPS 203 Algorithm 15 (K-PKE.Decrypt) with zero-alloc
// stack-allocated polynomial arrays.
@[direct_array_access]
fn kpke_decrypt(dk_pke []u8, c []u8, p Params) []u8 {
	u_stride := 32 * p.du
	u_total := u_stride * p.k

	mut acc := [256]i16{}
	mut u_poly := [256]i16{}
	mut s_poly := [256]i16{}
	for i in 0 .. p.k {
		poly_decode_decompress_into(p.du, c[i * u_stride..(i + 1) * u_stride], mut u_poly)
		ntt_inplace(mut u_poly)
		byte_decode_12_into(dk_pke[384 * i..384 * (i + 1)], mut s_poly)
		poly_basemul_mont_acc(mut acc, &s_poly, &u_poly)
	}
	inv_ntt_inplace(mut acc)

	mut v := [256]i16{}
	poly_decode_decompress_into(p.dv, c[u_total..], mut v)
	mut w := [256]i16{}
	poly_sub_into(&v, &acc, mut w)

	mut m := []u8{len: 32}
	poly_compress_encode_into(1, mut m, 0, &w)

	zeroize_i16(mut acc[..])
	zeroize_i16(mut u_poly[..])
	zeroize_i16(mut s_poly[..])
	zeroize_i16(mut v[..])
	zeroize_i16(mut w[..])
	return m
}
