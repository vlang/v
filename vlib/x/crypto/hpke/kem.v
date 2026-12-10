// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module hpke

import crypto.rand
import x.crypto.curve25519

// x25519_npk is Npk, the length of an encoded X25519 public key.
const x25519_npk = 32

// x25519_nsk is Nsk, the length of an encoded X25519 private key.
const x25519_nsk = 32

// x25519_nenc is Nenc, the length of an encapsulated X25519 key.
const x25519_nenc = 32

// x25519_nsecret is Nsecret, the length of a DHKEM(X25519) shared secret.
const x25519_nsecret = 32

// x25519_base_point is the u-coordinate of the X25519 base point, 9.
const x25519_base_point = [u8(9), 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
	0, 0, 0, 0, 0, 0, 0, 0, 0, 0]

// validate_kem checks that the KEM is supported.
fn validate_kem(kem_id KemId) ! {
	if kem_id != .dhkem_x25519_sha256 {
		return error('hpke: unsupported KEM: ${kem_id}')
	}
}

// kem_suite_id returns the suite_id used inside the KEM:
// "KEM" || I2OSP(kem_id, 2).
fn kem_suite_id(kem_id KemId) []u8 {
	mut out := 'KEM'.bytes()
	out << u16_bytes(u16(int(kem_id)))
	return out
}

// dhkem_x25519_derive_key_pair implements DeriveKeyPair for
// DHKEM(X25519, HKDF-SHA256) as described in RFC 9180, Section 7.1.3.
fn dhkem_x25519_derive_key_pair(ikm []u8) !KeyPair {
	suite_id := kem_suite_id(.dhkem_x25519_sha256)
	dkp_prk := labeled_extract(.hkdf_sha256, suite_id, []u8{}, 'dkp_prk', ikm)!
	sk := labeled_expand(.hkdf_sha256, suite_id, dkp_prk, 'sk', []u8{}, x25519_nsk)!
	pk := x25519_public_key(sk)!
	return KeyPair{
		public_key: pk
		secret_key: sk
	}
}

// kem_encap implements Encap(pkR) for DHKEM(X25519, HKDF-SHA256), generating a
// fresh ephemeral key pair. It returns the KEM shared secret and the
// encapsulated (serialized ephemeral public) key.
fn kem_encap(pk_r []u8) !([]u8, []u8) {
	if pk_r.len != x25519_npk {
		return error('hpke: invalid recipient public key length: ${pk_r.len}')
	}
	for _ in 0 .. 8 {
		sk_e := rand.bytes(x25519_nsk)!
		pk_e := x25519_public_key(sk_e) or { continue }
		return kem_encap_with_sk(pk_r, sk_e, pk_e)!
	}
	return error('hpke: failed to generate an ephemeral key')
}

// kem_encap_with_sk implements Encap(pkR) with a caller-provided ephemeral key
// pair. It exists so tests can reproduce the deterministic official vectors.
fn kem_encap_with_sk(pk_r []u8, sk_e []u8, pk_e []u8) !([]u8, []u8) {
	dh := x25519_dh(sk_e, pk_r)!
	mut kem_context := pk_e.clone()
	kem_context << pk_r
	shared_secret := extract_and_expand(dh, kem_context)!
	return shared_secret, pk_e
}

// kem_decap implements Decap(enc, skR) for DHKEM(X25519, HKDF-SHA256).
fn kem_decap(enc []u8, sk_r []u8) ![]u8 {
	if enc.len != x25519_nenc {
		return error('hpke: invalid encapsulated key length: ${enc.len}')
	}
	pk_r := x25519_public_key(sk_r)!
	dh := x25519_dh(sk_r, enc)!
	mut kem_context := enc.clone()
	kem_context << pk_r
	return extract_and_expand(dh, kem_context)
}

// extract_and_expand implements ExtractAndExpand(dh, kem_context) for
// DHKEM(X25519, HKDF-SHA256) as described in RFC 9180, Section 4.1.
fn extract_and_expand(dh []u8, kem_context []u8) ![]u8 {
	suite_id := kem_suite_id(.dhkem_x25519_sha256)
	eae_prk := labeled_extract(.hkdf_sha256, suite_id, []u8{}, 'eae_prk', dh)!
	return labeled_expand(.hkdf_sha256, suite_id, eae_prk, 'shared_secret',
		kem_context, x25519_nsecret)
}

// x25519_public_key returns the X25519 public key for the private key `sk`.
fn x25519_public_key(sk []u8) ![]u8 {
	if sk.len != x25519_nsk {
		return error('hpke: invalid X25519 private key length: ${sk.len}')
	}
	mut scalar := sk.clone()
	return curve25519.x25519(mut scalar, x25519_base_point)
}

// x25519_dh performs the X25519 Diffie-Hellman exchange and rejects an all-zero
// shared secret, as required by RFC 9180, Section 7.1.4.
fn x25519_dh(sk []u8, pk []u8) ![]u8 {
	if sk.len != x25519_nsk {
		return error('hpke: invalid X25519 private key length: ${sk.len}')
	}
	if pk.len != x25519_npk {
		return error('hpke: invalid X25519 public key length: ${pk.len}')
	}
	mut scalar := sk.clone()
	dh := curve25519.x25519(mut scalar, pk)!
	mut acc := u8(0)
	for b in dh {
		acc |= b
	}
	if acc == 0 {
		return error('hpke: X25519 shared secret is all zeros')
	}
	return dh
}
