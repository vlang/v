module mlkem

import crypto.sha256
import crypto.sha3
import encoding.hex

struct KatVector {
	kind      Kind
	d_hex     string
	z_hex     string
	m_hex     string
	ek_len    int
	dk_len    int
	ct_len    int
	ek_sha256 string
	dk_sha256 string
	ct_sha256 string
	ss_hex    string
}

const fips203_kat_vectors = [
	KatVector{
		kind:      .ml_kem_512
		d_hex:     '101112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f'
		z_hex:     '303132333435363738393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f'
		m_hex:     'b0b1b2b3b4b5b6b7b8b9babbbcbdbebfc0c1c2c3c4c5c6c7c8c9cacbcccdcecf'
		ek_len:    ek_size_512
		dk_len:    dk_size_512
		ct_len:    ct_size_512
		ek_sha256: 'd1b3c1d567ef3c235372c273cf01357770d017e6838a4732102d89aaf16263c4'
		dk_sha256: '259b6d50e5af705431505a31dbd2ab520b9303190facf1726b9bf460de04274e'
		ct_sha256: 'ffe9b8d149bc1dfe88a51701ca22d955142464173696a34867f1091b3dbd568e'
		ss_hex:    'ad15dbb10d903fb1faa828387cb04e9f244fbcecc53620b4eb539ce745f9ddc4'
	},
	KatVector{
		kind:      .ml_kem_768
		d_hex:     '202122232425262728292a2b2c2d2e2f303132333435363738393a3b3c3d3e3f'
		z_hex:     '404142434445464748494a4b4c4d4e4f505152535455565758595a5b5c5d5e5f'
		m_hex:     'c0c1c2c3c4c5c6c7c8c9cacbcccdcecfd0d1d2d3d4d5d6d7d8d9dadbdcdddedf'
		ek_len:    ek_size_768
		dk_len:    dk_size_768
		ct_len:    ct_size_768
		ek_sha256: '2b84ca051e50f7bc2608a028204c278df7bd8e395e6266985df5f22e3a64bd1a'
		dk_sha256: '24d7ab1fb064216b5d786cba35205e8d1718f5333fd959f40fb479ae7870ae1f'
		ct_sha256: '14d85a3014fd926d3fa5236336e5081c7364a6d70261e02bca3e987747387a5b'
		ss_hex:    '76c42f8055da3ce1455a9f6720d4e481c3c6b27f5588d5e6d50c3b69570b2dc8'
	},
	KatVector{
		kind:      .ml_kem_1024
		d_hex:     '303132333435363738393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f'
		z_hex:     '505152535455565758595a5b5c5d5e5f606162636465666768696a6b6c6d6e6f'
		m_hex:     'd0d1d2d3d4d5d6d7d8d9dadbdcdddedfe0e1e2e3e4e5e6e7e8e9eaebecedeeef'
		ek_len:    ek_size_1024
		dk_len:    dk_size_1024
		ct_len:    ct_size_1024
		ek_sha256: 'ad6e4bd1ced5b7e1d6ab06309f4c065812ad045eff4570efa1334ef373d276d8'
		dk_sha256: '2a3c79a59325114828086638d9d63f414b8326011b342b2601b9b2455f108471'
		ct_sha256: 'bde553c3767cdf5949c29aa68f0ad9c214c9156d24ded486e2e693d72bd9e37f'
		ss_hex:    'e99e3104259ef2de3ac4c509330ab79568b36f5eb20bcb5e636998c552e60380'
	},
]

fn test_ntt_and_polynomial_multiplication() {
	mut a := Poly{}
	a[0] = 1
	a[1] = 1

	mut b := Poly{}
	b[0] = 2
	b[1] = 3
	b[255] = 5

	a_hat := ntt(a)
	b_hat := ntt(b)
	prod_hat := poly_basemul_mont(a_hat, b_hat)
	prod := poly_reduce(inv_ntt(prod_hat))

	assert prod[0] == q - 3
	assert prod[1] == 5
	assert prod[2] == 3
	assert prod[255] == 5
	for i in 3 .. 255 {
		assert prod[i] == 0
	}

	// Verify poly_tomont(prod_hat) matches direct ntt(prod)
	norm_hat := poly_reduce(poly_tomont(prod_hat))
	direct_hat := poly_reduce(ntt(prod))
	for i in 0 .. n {
		assert norm_hat[i] == direct_hat[i]
	}
}

fn test_encoding_and_compress_roundtrip() {
	mut poly := Poly{}
	for i in 0 .. n {
		poly[i] = i16((i * 131 + 17) % q)
	}
	encoded12 := byte_encode_12(poly)
	assert encoded12.len == 384
	decoded12 := byte_decode_12_checked(encoded12) or { panic(err) }
	for i in 0 .. n {
		assert decoded12[i] == poly[i]
	}

	for d in [1, 4, 5, 10, 11] {
		enc := poly_compress_encode(d, poly)
		assert enc.len == 32 * d
		dec := poly_decode_decompress(d, enc)
		for i in 0 .. n {
			assert dec[i] >= 0 && dec[i] < q
		}
	}
}

fn test_fips203_kat_vectors() {
	for tv in fips203_kat_vectors {
		d := hex.decode(tv.d_hex) or { panic(err) }
		z := hex.decode(tv.z_hex) or { panic(err) }
		m := hex.decode(tv.m_hex) or { panic(err) }

		ek, mut dk := keygen_derand(tv.kind, d, z) or { panic(err) }
		ek_bytes := ek.bytes()
		dk_bytes := dk.bytes()
		assert ek_bytes.len == tv.ek_len
		assert dk_bytes.len == tv.dk_len
		assert sha256.sum(ek_bytes).hex() == tv.ek_sha256
		assert sha256.sum(dk_bytes).hex() == tv.dk_sha256

		ek_reloaded := encapsulation_key_from_bytes(tv.kind, ek_bytes) or { panic(err) }
		assert ek.equal(&ek_reloaded)
		dk_reloaded := decapsulation_key_from_bytes(tv.kind, dk_bytes) or { panic(err) }

		ct, ss := encaps_derand(&ek_reloaded, m) or { panic(err) }
		assert ct.len == tv.ct_len
		assert ss.len == shared_secret_size
		assert sha256.sum(ct).hex() == tv.ct_sha256
		assert ss.hex() == tv.ss_hex

		ss_decaps := decaps(&dk_reloaded, ct) or { panic(err) }
		assert ss_decaps == ss

		dk.zeroize()
		for b in dk.bytes() {
			assert b == 0
		}
	}
}

fn test_randomized_keygen_encaps_decaps_and_implicit_rejection() {
	for kind in [Kind.ml_kem_512, .ml_kem_768, .ml_kem_1024] {
		ek, mut dk := keygen(kind) or { panic(err) }
		assert ek.kind() == kind
		assert dk.kind() == kind
		assert ek.bytes().len == kind.encapsulation_key_size()
		assert dk.bytes().len == kind.decapsulation_key_size()

		ct, ss := encaps(&ek) or { panic(err) }
		assert ct.len == kind.ciphertext_size()
		assert ss.len == shared_secret_size

		ss_decaps := decaps(&dk, ct) or { panic(err) }
		assert ss_decaps == ss

		// Tamper with ciphertext -> must NOT error, must return J(z || tampered_ct).
		mut bad_ct := ct.clone()
		bad_ct[0] ^= 0x01
		ss_rejected := decaps(&dk, bad_ct) or { panic(err) }
		assert ss_rejected.len == shared_secret_size
		assert ss_rejected != ss

		dk_raw := dk.bytes()
		z := dk_raw[dk_raw.len - 32..]
		mut j_in := []u8{cap: 32 + bad_ct.len}
		j_in << z
		j_in << bad_ct
		expected_rej := sha3.shake256(j_in, shared_secret_size)
		assert ss_rejected == expected_rej

		dk.zeroize()
	}
}

fn test_malformed_keys_and_ciphertexts_rejected() {
	ek, dk := keygen(.ml_kem_768) or { panic(err) }

	// Out-of-range 12-bit coefficient (0x0fff = 4095 >= 3329) in encapsulation key
	mut bad_ek := ek.bytes()
	bad_ek[0] = 0xff
	bad_ek[1] = 0x0f
	if _ := encapsulation_key_from_bytes(.ml_kem_768, bad_ek) {
		assert false, 'expected malformed ek with coeff >= 3329 to be rejected'
	}

	// Wrong lengths
	if _ := encapsulation_key_from_bytes(.ml_kem_768, bad_ek[..100]) {
		assert false, 'expected short ek to be rejected'
	}
	mut bad_dk := dk.bytes()
	bad_dk[bad_dk.len - 40] ^= 0xff // corrupt H(ek)
	if _ := decapsulation_key_from_bytes(.ml_kem_768, bad_dk) {
		assert false, 'expected dk with corrupted H(ek) to be rejected'
	}
	if _ := decaps(&dk, []u8{len: 10}) {
		assert false, 'expected short ciphertext to be rejected'
	}
}

fn test_tamper_last_ciphertext_byte_implicit_rejection() {
	// Ported coverage idea from metif12/RamzAra mlkem_harsh_test.v
	// (tamper first AND last ciphertext bytes); vpqc previously flipped
	// only byte 0. The last ciphertext byte carries the highest bits of
	// the final compressed coefficient, so exercise it explicitly.
	for kind in [Kind.ml_kem_512, .ml_kem_768, .ml_kem_1024] {
		ek, mut dk := keygen(kind) or { panic(err) }
		ct, ss := encaps(&ek) or { panic(err) }
		mut bad_ct := ct.clone()
		bad_ct[bad_ct.len - 1] ^= 0x80
		ss_rejected := decaps(&dk, bad_ct) or { panic(err) }
		assert ss_rejected.len == shared_secret_size
		assert ss_rejected != ss, 'last-byte tamper must change the secret for ${kind}'

		dk_raw := dk.bytes()
		z := dk_raw[dk_raw.len - 32..]
		mut j_in := []u8{cap: 32 + bad_ct.len}
		j_in << z
		j_in << bad_ct
		assert ss_rejected == sha3.shake256(j_in, shared_secret_size)
		dk.zeroize()
	}
}

fn test_zeroized_decapsulation_key_rejected() {
	ek, mut dk := keygen(.ml_kem_768) or { panic(err) }
	ct, _ := encaps(&ek) or { panic(err) }
	dk.zeroize()
	if _ := dk.encapsulation_key() {
		assert false, 'expected zeroized decapsulation key to reject encapsulation_key()'
	}
	if _ := decaps(&dk, ct) {
		assert false, 'expected zeroized decapsulation key to reject decaps()'
	}
}
