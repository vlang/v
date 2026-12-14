// vtest build: !(openbsd && gcc) && !(sanitize-memory-clang || docker-ubuntu-musl)
//
// No present_openssl? conjunct: this file's own tests are genuinely
// backend-neutral (they exercise the default mbedTLS backend directly, with
// zero OpenSSL dependency) -- gating the whole file behind present_openssl?
// would incorrectly skip it on any machine lacking OpenSSL, exactly the
// class of machine this PR's own mbedTLS-default backend exists to newly
// support. The other two exclusions are unrelated to OpenSSL and are kept
// unchanged.
module ecdsa

fn test_generated_key_sign_and_verify() ! {
	pub_key, priv_key := generate_key()!
	defer {
		pub_key.free()
		priv_key.free()
	}

	// Check that the default and explicit recommended hash interoperate.
	greeting := 'Hello, ECDSA!'.bytes()
	signature := priv_key.sign(greeting)!
	assert pub_key.verify(greeting, signature)!
	assert pub_key.verify(greeting, signature, hash_config: .with_recommended_hash)!

	payload := 'generate_key produced a usable pair'.bytes()
	explicit_signature := priv_key.sign(payload, hash_config: .with_recommended_hash)!
	assert pub_key.verify(payload, explicit_signature)!

	message := 'Test message'.bytes()
	valid_signature := priv_key.sign(message)!
	assert pub_key.verify(message, valid_signature)!
	// Backends can reject malformed input with an error or a false result.
	result := pub_key.verify(message, [u8(1), 2, 3]) or {
		assert err.msg() == 'Failed to verify signature'
		return
	}
	assert !result
}

fn test_generated_key_pair_equality() ! {
	pub_a, priv_a := generate_key()!
	defer {
		pub_a.free()
		priv_a.free()
	}
	pub_b, priv_b := generate_key()!
	defer {
		pub_b.free()
		priv_b.free()
	}
	derived := priv_a.public_key()!
	defer {
		derived.free()
	}
	derived_again := priv_a.public_key()!
	defer {
		derived_again.free()
	}

	assert pub_a.equal(derived)
	assert derived.equal(derived_again)
	assert !derived.equal(pub_b)
	assert !priv_a.equal(priv_b)
}

// See https://discord.com/channels/592103645835821068/592114487759470596/1334319744098107423
fn test_key_with_msg_exceed_key_size() ! {
	pv := PrivateKey.new()!
	msg := 'a'.repeat(200).bytes()
	opt := SignerOpts{
		hash_config: .with_no_hash
	}
	signed := pv.sign(msg, opt)!
	pb := pv.public_key()!

	// should be verified
	st := pb.verify(msg, signed, opt)!
	assert st

	// different msg should not be verified
	other_msg := 'a'.repeat(392).bytes()
	ds := pb.verify(other_msg, signed, opt)!
	// This should assert to false.
	assert !ds

	pv.free()
	pb.free()
}

// The new_key_from_seed tests below were once split out into
// ecdsa_seed_use_openssl_test.v (forced under -d use_openssl) while the
// default mbedTLS backend still stubbed new_key_from_seed; both backends
// implement it now (fix #28505), so they live here with the rest of the
// backend-neutral tests again.

fn test_new_key_from_seed() ! {
	// Test generating a key from a seed
	seed := [u8(1), 2, 3, 4, 5]
	priv_key := new_key_from_seed(seed) or { panic(err) }
	retrieved_seed := priv_key.bytes() or { panic(err) }
	assert seed == retrieved_seed
	priv_key.free()
}

fn test_new_key_from_seed_with_leading_zeros_bytes() ! {
	// Test generating a key from a seed
	seed := [u8(0), u8(1), 2, 3, 4, 5]
	priv_key := new_key_from_seed(seed) or { panic(err) }
	retrieved_seed := priv_key.bytes() or { panic(err) }
	assert seed == retrieved_seed
	priv_key.free()
}

fn test_private_key_equality_from_seed_across_curves() ! {
	pub_key, original := generate_key()!
	defer {
		pub_key.free()
		original.free()
	}
	seed := original.bytes()!
	assert seed.len > 0

	reloaded := new_key_from_seed(seed)!
	defer {
		reloaded.free()
	}
	assert original.equal(reloaded)

	// The same seed on a different curve represents a different key.
	other_curve := new_key_from_seed(seed, nid: .secp384r1)!
	defer {
		other_curve.free()
	}
	assert !original.equal(other_curve)
}

fn test_sign_with_new_key_from_seed() ! {
	// Test signing with a key generated from a seed
	seed := [u8(10), 20, 30, 40, 50]
	priv_key := new_key_from_seed(seed) or { panic(err) }
	message := 'Another test message'.bytes()
	signature := priv_key.sign(message) or { panic(err) }
	pub_key := priv_key.public_key() or { panic(err) }
	is_valid := pub_key.verify(message, signature) or { panic(err) }
	assert is_valid
	priv_key.free()
	pub_key.free()
}

fn test_private_key_new_seed_roundtrip() ! {
	original := PrivateKey.new()!
	defer {
		original.free()
	}
	assert original.ks_flag == .fixed
	seed := original.bytes()!
	assert seed.len == 32 // Default P-256 keys use a fixed-width seed.
	pub_key := original.public_key()!
	defer {
		pub_key.free()
	}
	message := 'Another test message'.bytes()
	signature := original.sign(message)!
	assert pub_key.verify(message, signature)!

	reloaded := new_key_from_seed(seed)!
	defer {
		reloaded.free()
	}
	reloaded_pub := reloaded.public_key()!
	defer {
		reloaded_pub.free()
	}
	assert original.equal(reloaded)
	assert pub_key.equal(reloaded_pub)
	assert reloaded_pub.verify(message, signature)!

	other_curve := new_key_from_seed(seed, nid: .secp384r1)!
	defer {
		other_curve.free()
	}
	other_pub := other_curve.public_key()!
	defer {
		other_pub.free()
	}
	assert !other_curve.equal(reloaded)
	assert !other_pub.equal(reloaded_pub)
	assert !other_pub.verify(message, signature)!
}

// test_new_key_from_seed_fixed_size_roundtrip_all_curves is the exact
// scenario of issue #28505: a server saves its identity key via bytes() and
// reloads it on restart via new_key_from_seed(fixed_size: true), on every
// supported curve, with no build flags.
fn test_new_key_from_seed_fixed_size_roundtrip_all_curves() ! {
	for nid in [Nid.prime256v1, .secp384r1, .secp521r1, .secp256k1] {
		key := PrivateKey.new(nid: nid)!
		seed := key.bytes()!
		reloaded := new_key_from_seed(seed, nid: nid, fixed_size: true)!
		assert key.equal(reloaded), 'reloaded key differs on ${nid}'
		assert reloaded.bytes()! == seed, 'bytes() differs after reload on ${nid}'
		message := 'issue 28505 ${nid}'.bytes()
		sig := reloaded.sign(message)!
		pub_key := key.public_key()!
		assert pub_key.verify(message, sig)!, 'signature from reloaded key rejected on ${nid}'
		pub_key.free()
		reloaded.free()
		key.free()
	}
}

// test_new_key_from_seed_rejects_bad_sizes locks in the length checks both
// backends share (same messages as the OpenSSL backend).
fn test_new_key_from_seed_rejects_bad_sizes() ! {
	if _ := new_key_from_seed([]u8{}) {
		assert false, 'empty seed should be rejected'
	} else {
		assert err.msg() == 'Seed with null-length was not allowed'
	}
	if _ := new_key_from_seed([]u8{len: 33, init: 1}) {
		assert false, '33-byte seed on P-256 should be rejected'
	} else {
		assert err.msg() == 'Seed length exceeds key size'
	}
	if _ := new_key_from_seed([u8(1), 2, 3], fixed_size: true) {
		assert false, '3-byte fixed_size seed on P-256 should be rejected'
	} else {
		assert err.msg() == 'seed size doesnt match with curve key size'
	}
}

// test_new_key_from_seed_fixed_size_leading_zero_seed_keeps_width locks in
// the rule behind the fixed_size round trip on BOTH backends: a .fixed key's
// bytes() is always the curve's full width, zero-padded, even when the
// scalar's own top byte(s) are zero -- so it always reloads with
// `fixed_size: true`. Deterministic, unlike a random keygen where a
// leading-zero scalar only shows up ~1/2 of the time on P-521 and ~1/256
// on P-256 (the flake the OpenSSL backend's bytes() used to have).
fn test_new_key_from_seed_fixed_size_leading_zero_seed_keeps_width() ! {
	for nid, size in {
		Nid.prime256v1: 32
		.secp384r1:     48
		.secp521r1:     66
		.secp256k1:     32
	} {
		mut seed := []u8{len: size, init: 0x5a}
		seed[0] = 0
		seed[1] = 0
		key := new_key_from_seed(seed, nid: nid, fixed_size: true)!
		got := key.bytes()!
		assert got.len == size, 'bytes() must be ${size} wide on ${nid}, got ${got.len}'
		assert got == seed, 'bytes() must round-trip the zero-padded seed on ${nid}'
		reloaded := new_key_from_seed(got, nid: nid, fixed_size: true)!
		assert key.equal(reloaded), 'reloaded key differs on ${nid}'
		reloaded.free()
		key.free()
	}
}
