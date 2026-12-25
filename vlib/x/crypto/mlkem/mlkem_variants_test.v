module mlkem

import crypto.sha3

fn test_all_variants_roundtrip() {
	for kind in [Kind.ml_kem_512, .ml_kem_768, .ml_kem_1024] {
		ek, mut dk := keygen(kind) or { panic(err) }
		assert ek.kind() == kind
		assert dk.kind() == kind
		assert ek.bytes().len == kind.encapsulation_key_size()
		assert dk.bytes().len == kind.decapsulation_key_size()

		ek_reloaded := encapsulation_key_from_bytes(kind, ek.bytes()) or { panic(err) }
		assert ek.equal(&ek_reloaded)
		dk_reloaded := decapsulation_key_from_bytes(kind, dk.bytes()) or { panic(err) }
		embedded_ek := dk_reloaded.encapsulation_key() or { panic(err) }
		assert embedded_ek.equal(&ek)

		ct, ss := encaps(&ek_reloaded) or { panic(err) }
		assert ct.len == kind.ciphertext_size()
		assert ss.len == shared_secret_size
		ss_decaps := decaps(&dk_reloaded, ct) or { panic(err) }
		assert ss_decaps == ss, '${kind.name()}: decaps did not recover the shared secret'
		dk.zeroize()
	}
}

fn test_all_variants_tamper_rejection() {
	for kind in [Kind.ml_kem_512, .ml_kem_768, .ml_kem_1024] {
		ek, mut dk := keygen(kind) or { panic(err) }
		ct, ss := encaps(&ek) or { panic(err) }
		dk_raw := dk.bytes()
		z := dk_raw[dk_raw.len - 32..]

		for idx in [0, ct.len - 1] {
			mut bad_ct := ct.clone()
			bad_ct[idx] ^= 0x80
			ss_rejected := decaps(&dk, bad_ct) or { panic(err) }
			assert ss_rejected.len == shared_secret_size
			assert ss_rejected != ss, '${kind.name()}: tampered ciphertext returned the real secret'
			mut j_in := []u8{cap: 32 + bad_ct.len}
			j_in << z
			j_in << bad_ct
			assert ss_rejected == sha3.shake256(j_in, shared_secret_size)
		}
		dk.zeroize()
	}
}

fn test_wrong_key_decapsulation_is_implicit_rejection() {
	for kind in [Kind.ml_kem_512, .ml_kem_768, .ml_kem_1024] {
		ek_a, mut dk_a := keygen(kind) or { panic(err) }
		_, mut dk_b := keygen(kind) or { panic(err) }
		ct, ss := encaps(&ek_a) or { panic(err) }

		// Same parameter set, different keypair: FIPS 203 implicit rejection
		// returns J(z_b || ct) - never an error and never the real secret.
		ss_wrong := decaps(&dk_b, ct) or { panic(err) }
		assert ss_wrong.len == shared_secret_size
		assert ss_wrong != ss, '${kind.name()}: wrong key recovered the real secret'
		dk_b_raw := dk_b.bytes()
		z_b := dk_b_raw[dk_b_raw.len - 32..]
		mut j_in := []u8{cap: 32 + ct.len}
		j_in << z_b
		j_in << ct
		assert ss_wrong == sha3.shake256(j_in, shared_secret_size)

		dk_a.zeroize()
		dk_b.zeroize()
	}
}

fn test_cross_variant_keys_are_rejected() {
	ek_512, mut dk_512 := keygen(.ml_kem_512) or { panic(err) }
	ek_768, mut dk_768 := keygen(.ml_kem_768) or { panic(err) }
	ct_512, _ := encaps(&ek_512) or { panic(err) }
	ct_768, _ := encaps(&ek_768) or { panic(err) }

	if _ := decaps(&dk_512, ct_768) {
		assert false, 'ML-KEM-512 key must reject an ML-KEM-768 ciphertext'
	}
	if _ := decaps(&dk_768, ct_512) {
		assert false, 'ML-KEM-768 key must reject an ML-KEM-512 ciphertext'
	}
	if _ := encapsulation_key_from_bytes(.ml_kem_512, ek_768.bytes()) {
		assert false, 'ML-KEM-512 must reject an ML-KEM-768 encapsulation key'
	}
	if _ := decapsulation_key_from_bytes(.ml_kem_768, dk_512.bytes()) {
		assert false, 'ML-KEM-768 must reject an ML-KEM-512 decapsulation key'
	}

	dk_512.zeroize()
	dk_768.zeroize()
}
