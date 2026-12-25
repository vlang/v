module mlkem

import crypto.sha256
import encoding.hex

// DerandRegressionVector pins the deterministic API output for fixed seeds.
// These are regression vectors for THIS implementation, not NIST KATs: any
// change means keygen_derand/encaps_derand output changed and must be justified.
struct DerandRegressionVector {
	kind      Kind
	d_hex     string
	z_hex     string
	m_hex     string
	ek_sha256 string
	dk_sha256 string
	ct_sha256 string
	ss_hex    string
}

const derand_regression_vectors = [
	DerandRegressionVector{
		kind:      .ml_kem_512
		d_hex:     '000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f'
		z_hex:     '202122232425262728292a2b2c2d2e2f303132333435363738393a3b3c3d3e3f'
		m_hex:     '606162636465666768696a6b6c6d6e6f707172737475767778797a7b7c7d7e7f'
		ek_sha256: '3ae268dccc5456ac0d0f9b39257dc48fe081383b97c400512d712b739762daee'
		dk_sha256: '17fb29b8c4baf74fb81eea15ffd583b3e37f5a5b8dcf6db96c72c3b3751d6f17'
		ct_sha256: '7c28a2d31a0b5288b73476d9aa73920db8ab93e1fcd00bd0caf4e87b1e839671'
		ss_hex:    '7a5bc18a6cb1f95956973554de3d361069e83fccca45400af454f541218fd971'
	},
	DerandRegressionVector{
		kind:      .ml_kem_768
		d_hex:     '404142434445464748494a4b4c4d4e4f505152535455565758595a5b5c5d5e5f'
		z_hex:     '606162636465666768696a6b6c6d6e6f707172737475767778797a7b7c7d7e7f'
		m_hex:     'a0a1a2a3a4a5a6a7a8a9aaabacadaeafb0b1b2b3b4b5b6b7b8b9babbbcbdbebf'
		ek_sha256: '9af96e00098351ae9c790abe15d80d96e294dbca80f99039d9320f3152e5cdbf'
		dk_sha256: 'd30b033eb980518febe266f2835845a967c7a4a3e1408065157cc79416282f9a'
		ct_sha256: '06bb9e47f667d72c538a21af29da0f15f3799fcd0084b47eb8a3be354d3de3f6'
		ss_hex:    'b1dac4eb1ef2322eabc817f512d0f2d92c9ceb9febed6dc8b14c00a18b98908e'
	},
	DerandRegressionVector{
		kind:      .ml_kem_1024
		d_hex:     '808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9f'
		z_hex:     'a0a1a2a3a4a5a6a7a8a9aaabacadaeafb0b1b2b3b4b5b6b7b8b9babbbcbdbebf'
		m_hex:     'e0e1e2e3e4e5e6e7e8e9eaebecedeeeff0f1f2f3f4f5f6f7f8f9fafbfcfdfeff'
		ek_sha256: '94e3a1c12fa5f81c5e61fc902a57968142042befa04d62d533d6c94210f09d8d'
		dk_sha256: 'eaca40f8e34cb3585baf5905084f84a0298007227d3bcdd344f416ea6862f47c'
		ct_sha256: 'c6cfdf3dde8a2342b50ff248c4b19d178c633d2f193b7b5204412940df9bf8ea'
		ss_hex:    '8ab14d674c9877e128fffbffae6a648ab4d27dae6a932be48f0434b0b685bb2c'
	},
]

fn test_derand_is_deterministic_and_matches_regression_vectors() {
	for tv in derand_regression_vectors {
		d := hex.decode(tv.d_hex) or { panic(err) }
		z := hex.decode(tv.z_hex) or { panic(err) }
		m := hex.decode(tv.m_hex) or { panic(err) }

		ek1, mut dk1 := keygen_derand(tv.kind, d, z) or { panic(err) }
		ek2, mut dk2 := keygen_derand(tv.kind, d, z) or { panic(err) }
		assert ek1.equal(&ek2), '${tv.kind.name()}: keygen_derand is not deterministic (ek)'
		assert dk1.bytes() == dk2.bytes(), '${tv.kind.name()}: keygen_derand is not deterministic (dk)'

		ct1, ss1 := encaps_derand(&ek1, m) or { panic(err) }
		ct2, ss2 := encaps_derand(&ek2, m) or { panic(err) }
		assert ct1 == ct2, '${tv.kind.name()}: encaps_derand is not deterministic (ct)'
		assert ss1 == ss2, '${tv.kind.name()}: encaps_derand is not deterministic (ss)'

		ss_decaps := decaps(&dk1, ct1) or { panic(err) }
		assert ss_decaps == ss1

		assert sha256.sum(ek1.bytes()).hex() == tv.ek_sha256, '${tv.kind.name()}: ek regression'
		assert sha256.sum(dk1.bytes()).hex() == tv.dk_sha256, '${tv.kind.name()}: dk regression'
		assert sha256.sum(ct1).hex() == tv.ct_sha256, '${tv.kind.name()}: ct regression'
		assert ss1.hex() == tv.ss_hex, '${tv.kind.name()}: ss regression'

		dk1.zeroize()
		dk2.zeroize()
	}
}

fn keygen_derand_error(kind Kind, d []u8, z []u8) string {
	keygen_derand(kind, d, z) or { return err.msg() }
	return ''
}

fn encaps_derand_error(ek &EncapsulationKey, m []u8) string {
	encaps_derand(ek, m) or { return err.msg() }
	return ''
}

fn test_derand_rejects_invalid_seed_lengths() {
	d := []u8{len: seed_d_size}
	z := []u8{len: seed_z_size}
	m := []u8{len: encaps_random_size}

	assert keygen_derand_error(.ml_kem_768, d[..seed_d_size - 1], z).contains('invalid d seed length')
	assert keygen_derand_error(.ml_kem_768, d, z[..seed_z_size - 1]).contains('invalid z seed length')

	ek, mut dk := keygen_derand(.ml_kem_768, d, z) or { panic(err) }
	assert encaps_derand_error(&ek, m[..encaps_random_size - 1]).contains('invalid randomness length')
	dk.zeroize()
}
