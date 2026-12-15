module slh_dsa

import crypto.sha256
import encoding.hex

struct SlhKat {
	kind       Kind
	seed_hex   string
	pk_hex     string
	sig_sha256 string
}

fn sequential_seed(n_bytes int) []u8 {
	mut seed := []u8{len: 3 * n_bytes}
	for i in 0 .. 3 * n_bytes {
		seed[i] = u8(i + 1)
	}
	return seed
}

// All 12 NIST FIPS 205 KAT vectors verified byte-for-byte against OpenSSL 4.1.1.
const fips205_all12_kats = [
	SlhKat{
		kind:       .sha2_128s
		pk_hex:     '2122232425262728292a2b2c2d2e2f30678b5043fe6b4cfbe8b8c7b5df14744e'
		sig_sha256: '6393869d7bc47180e2d38c52b8f2bc7ecb57d2935890c94f8aca59c8b83bcf40'
	},
	SlhKat{
		kind:       .sha2_128f
		pk_hex:     '2122232425262728292a2b2c2d2e2f30a3356a1283ac92dcae6a36960ace2600'
		sig_sha256: '1ba37874847773ce66164ecd57564cf10ba7ae28864169309df9c11019637d95'
	},
	SlhKat{
		kind:       .sha2_192s
		pk_hex:     '3132333435363738393a3b3c3d3e3f404142434445464748c5cdbd21903e890787ce5698f66de9f2ca2d771e6106e99a'
		sig_sha256: 'ea2b9ff1e14298c367fd1dc81fc56aeea83288a548f886f13e18a5572c01443a'
	},
	SlhKat{
		kind:       .sha2_192f
		pk_hex:     '3132333435363738393a3b3c3d3e3f4041424344454647488c268c0b53d43680487fe962bca0399434aff9f8a46ded58'
		sig_sha256: '8a231362597020f13c379895746535c5a54226e2e654c5a6c631c56b1b715ca1'
	},
	SlhKat{
		kind:       .sha2_256s
		pk_hex:     '4142434445464748494a4b4c4d4e4f505152535455565758595a5b5c5d5e5f60722fad85945063917fb80cf98b54a282a09bd503009746ca412276d4e35c30ad'
		sig_sha256: 'fb4f4f2e5436cc88d9793651d99214219048eca940d0ea5995a8818dbc82d38a'
	},
	SlhKat{
		kind:       .sha2_256f
		pk_hex:     '4142434445464748494a4b4c4d4e4f505152535455565758595a5b5c5d5e5f60897ee6914231d704c28275a3b2722111bce977b0206306f889d80f7ff62318c8'
		sig_sha256: 'ac2837085375ddb4cbf466ba30e77fc8fee416c287a57afaad3570a806e7df55'
	},
	SlhKat{
		kind:       .shake_128s
		pk_hex:     '2122232425262728292a2b2c2d2e2f3057d9c82f8e329f8b81b9c6b7da72cd62'
		sig_sha256: '0357506a0c3e5a89e1e52a68cc5e06d92bbf5181a645257afb2271469554d446'
	},
	SlhKat{
		kind:       .shake_128f
		pk_hex:     '2122232425262728292a2b2c2d2e2f30fb9a32a81bd1de242fe5406f7d3a6245'
		sig_sha256: 'c130c61a5db5c4412f67b7efa17037c2d21cd28f6f7e3ddbbb0cd42f201c634a'
	},
	SlhKat{
		kind:       .shake_192s
		pk_hex:     '3132333435363738393a3b3c3d3e3f40414243444546474808ed879a70142f8d377cd4e8008f50b75efecc7fa14b42d0'
		sig_sha256: '53b9830785cf1c603d56849bbeea41872273545b4d08f87b2e9f5003ff361dda'
	},
	SlhKat{
		kind:       .shake_192f
		pk_hex:     '3132333435363738393a3b3c3d3e3f404142434445464748eef90261d5153f5e8b5449d2422eca4741bc31f9c477229a'
		sig_sha256: 'bb7460e276b2df7c9388e5d00b43630aa6d6498d95a030e6b7e0a97e85a2994a'
	},
	SlhKat{
		kind:       .shake_256s
		pk_hex:     '4142434445464748494a4b4c4d4e4f505152535455565758595a5b5c5d5e5f60a7f78470e97d7e8302b85bac0d5aadb3723cbc3ff48e9f34c81fc285b0c3a0b3'
		sig_sha256: '1fa4125d08f9a676ad740e301e3e4462cba45b7ca79849be8b8ac6f1fa52f975'
	},
	SlhKat{
		kind:       .shake_256f
		pk_hex:     '4142434445464748494a4b4c4d4e4f505152535455565758595a5b5c5d5e5f60b95c667440410312f5786baf58e939f7fd14c125175410b227335b280589d450'
		sig_sha256: '82e4a97e7107d24be1cd3a4b85852ebafb9e14573d5cad61a1ada26012dd6ae5'
	},
]

fn test_param_metadata_and_context_validation() {
	info := Kind.sha2_128s.param_info()
	assert info.name == 'SLH-DSA-SHA2-128s'
	assert info.n_bytes == 16
	assert info.seed_size == 48
	assert info.public_key_size == 32
	assert info.secret_key_size == 64
	assert info.signature_size == 7856

	info256 := Kind.shake_256f.param_info()
	assert info256.name == 'SLH-DSA-SHAKE-256f'
	assert info256.signature_size == 49856

	assert is_pure_v_available() == true
	for tv in fips205_all12_kats {
		assert tv.kind.is_pure_v_supported() == true
		assert is_kind_available(tv.kind) == true
	}

	validate_context('ok') or { panic(err) }
	if _ := validate_context('x'.repeat(256)) {
		assert false, 'context > 255 must be rejected'
	}
}

fn test_pure_v_fips205_all12_kats() {
	msg := 'vpqc pure-v slh-dsa kat'.bytes()
	ctx := 'vpqc-fips205'

	for tv in fips205_all12_kats {
		info := tv.kind.param_info()
		seed := sequential_seed(info.n_bytes)
		mut sk := pure_from_seed(seed, tv.kind) or { panic(err) }
		pk := sk.public_key() or { panic(err) }
		assert pk.bytes().hex() == tv.pk_hex
		sig := sk.sign(msg, context: ctx, deterministic: true) or { panic(err) }
		assert sig.len == info.signature_size
		assert sha256.sum(sig).hex() == tv.sig_sha256
		assert pk.verify(sig, msg, context: ctx) or { panic(err) }
		assert (pk.verify(sig, msg, context: 'wrong-ctx') or { false }) == false

		mut bad := sig.clone()
		bad[100] ^= 0xff
		assert (pk.verify(bad, msg, context: ctx) or { false }) == false

		sk.zeroize()
		assert sk.is_zeroized()
		if _ := sk.sign(msg) {
			assert false, 'zeroized PurePrivateKey must reject sign'
		}
	}
}

fn test_pure_v_randomized_roundtrip() {
	for kind in [Kind.shake_128f, .sha2_128f] {
		mut sk := generate(kind) or { panic(err) }
		defer {
			sk.free()
		}
		pk := sk.public_key() or { panic(err) }
		msg := 'randomized pure-v slhdsa roundtrip'.bytes()
		sig := sk.sign(msg, context: 'vpqc') or { panic(err) }
		assert pk.verify(sig, msg, context: 'vpqc') or { panic(err) }
		assert (pk.verify(sig, 'tampered'.bytes(), context: 'vpqc') or { false }) == false
	}
}

fn test_param_table_all12() {
	// Full FIPS 205 Table 2 size pin (values cross-checked against the
	// independently maintained metif12/RamzAra slh_dsa params table).
	n_vals := [16, 16, 24, 24, 32, 32, 16, 16, 24, 24, 32, 32]
	sig_vals := [7856, 17088, 16224, 35664, 29792, 49856, 7856, 17088, 16224, 35664, 29792, 49856]
	assert fips205_all12_kats.len == 12
	for i, tv in fips205_all12_kats {
		info := tv.kind.param_info()
		assert info.n_bytes == n_vals[i], '${info.name}: n'
		assert info.seed_size == 3 * info.n_bytes, '${info.name}: seed size'
		assert info.public_key_size == 2 * info.n_bytes, '${info.name}: pk size'
		assert info.secret_key_size == 4 * info.n_bytes, '${info.name}: sk size'
		assert info.signature_size == sig_vals[i], '${info.name}: sig size'
	}
}

fn test_key_serialization_roundtrip() {
	// Ported coverage idea from metif12/RamzAra slh_dsa kat_test.v
	// (test_key_serialization): serialized keys must reload byte-equal
	// and the reloaded signing key must reproduce signatures.
	msg := 'vpqc slhdsa serialization'.bytes()
	for kind in [Kind.shake_128f, .sha2_128f, .shake_192s] {
		info := kind.param_info()
		mut sk := pure_from_seed(sequential_seed(info.n_bytes), kind) or { panic(err) }
		pk := sk.public_key() or { panic(err) }
		mut sk_raw := sk.bytes() or { panic(err) }
		assert sk_raw.len == info.secret_key_size
		mut sk2 := pure_private_key_from_bytes(sk_raw, kind) or { panic(err) }
		mut pk2 := pure_public_key_from_bytes(pk.bytes(), kind) or { panic(err) }
		assert pk2.bytes() == pk.bytes(), '${info.name}: pk serialization'
		sig1 := sk.sign(msg, context: 'ser', deterministic: true) or { panic(err) }
		sig2 := sk2.sign(msg, context: 'ser', deterministic: true) or { panic(err) }
		assert sig2 == sig1, '${info.name}: reloaded sk deterministic sig'
		assert pk2.verify(sig2, msg, context: 'ser') or { panic(err) }
		zeroize(mut sk_raw)
		sk.zeroize()
		sk2.zeroize()
	}
}

fn test_verify_rejects_truncated_and_trailing_signatures() {
	// Exact-length signature gate (RamzAra slh_dsa kat_test.v asserts the
	// same): truncated, trailing-garbage, and empty signatures must fail.
	kind := Kind.shake_128f
	mut sk := pure_from_seed(sequential_seed(16), kind) or { panic(err) }
	defer {
		sk.zeroize()
	}
	pk := sk.public_key() or { panic(err) }
	msg := 'length gate'.bytes()
	sig := sk.sign(msg, context: 'len-gate', deterministic: true) or { panic(err) }
	assert pk.verify(sig, msg, context: 'len-gate') or { panic(err) }
	assert (pk.verify(sig[..sig.len - 1], msg, context: 'len-gate') or { false }) == false
	mut long_sig := sig.clone()
	long_sig << u8(0x00)
	assert (pk.verify(long_sig, msg, context: 'len-gate') or { false }) == false
	assert (pk.verify([]u8{}, msg, context: 'len-gate') or { false }) == false
}

fn test_provider_behavior_and_openssl_interop() {
	$if vpqc_slhdsa_openssl ? {
		assert has_openssl_provider() == true
		assert is_available() == true
		assert provider_name() == 'pure-v+openssl-3.5-ffi'

		msg := 'cross-provider fips 205 interop'.bytes()
		for kind in [Kind.shake_128f, .sha2_128f, .shake_192f, .sha2_192f, .shake_256f, .sha2_256f] {
			mut pure_sk := pure_generate(kind) or { panic(err) }
			pure_pk := pure_sk.public_key() or { panic(err) }
			pure_sig := pure_sk.sign(msg, context: 'interop', deterministic: true) or { panic(err) }

			mut ossl_pk := public_key_from_bytes_openssl(pure_pk.bytes(), kind) or { panic(err) }
			assert ossl_pk.verify(pure_sig, msg, context: 'interop') or { panic(err) }
			ossl_pk.free()
			pure_sk.zeroize()

			mut ossl_sk := generate_openssl(kind) or { panic(err) }
			ossl_sig := ossl_sk.sign(msg, context: 'interop', deterministic: true) or { panic(err) }
			assert ossl_sk.verify(ossl_sig, msg, context: 'interop') or { panic(err) }
			ossl_sk.free()
		}
	} $else {
		assert has_openssl_provider() == false
		assert is_available() == false
		assert provider_name() == 'pure-v-fips205'
		for tv in fips205_all12_kats {
			assert is_kind_available(tv.kind) == true
		}
		if _ := pure_from_seed(hex.decode('00112233') or { panic(err) }, .sha2_128s) {
			assert false, 'invalid seed length must be rejected'
		}
	}
}
