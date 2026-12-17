// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module hpke

import encoding.hex
import json2

// vectors_json embeds the official HPKE test vectors, filtered to base mode,
// DHKEM(X25519, HKDF-SHA256), HKDF-SHA256 and the AES-128-GCM and
// ChaCha20-Poly1305 AEADs, from
// https://raw.githubusercontent.com/cfrg/draft-irtf-cfrg-hpke/master/test-vectors.json
const vectors_json = $embed_file('testdata/hpke_vectors.json').to_string()

struct TestVector {
	mode                 int
	kem_id               int
	kdf_id               int
	aead_id              int
	info                 string
	ikm_r                string @[json: 'ikmR']
	ikm_e                string @[json: 'ikmE']
	sk_rm                string @[json: 'skRm']
	sk_em                string @[json: 'skEm']
	pk_rm                string @[json: 'pkRm']
	pk_em                string @[json: 'pkEm']
	enc                  string
	shared_secret        string
	key_schedule_context string
	secret               string
	key                  string
	base_nonce           string
	exporter_secret      string
	encryptions          []TestEncryption
	exports              []TestExport
}

struct TestEncryption {
	aad   string
	ct    string
	nonce string
	pt    string
}

struct TestExport {
	exporter_context string
	l                int @[json: 'L']
	exported_value   string
}

fn unhex(s string) []u8 {
	return hex.decode(s) or { panic(err) }
}

fn load_vectors() ![]TestVector {
	return json2.decode[[]TestVector](vectors_json)!
}

fn test_official_vectors() ! {
	vectors := load_vectors()!
	assert vectors.len == 2
	mut encryption_count := 0
	mut export_count := 0
	for v in vectors {
		assert v.mode == 0
		kem_id := unsafe { KemId(v.kem_id) }
		kdf_id := unsafe { KdfId(v.kdf_id) }
		aead_id := unsafe { AeadId(v.aead_id) }
		info := unhex(v.info)

		// DeriveKeyPair must reproduce the vector's recipient and ephemeral keys.
		rkp := derive_key_pair(kem_id, unhex(v.ikm_r))!
		assert rkp.public_key == unhex(v.pk_rm)
		assert rkp.secret_key == unhex(v.sk_rm)
		ekp := derive_key_pair(kem_id, unhex(v.ikm_e))!
		assert ekp.public_key == unhex(v.pk_em)
		assert ekp.secret_key == unhex(v.sk_em)

		// Decap(enc, skR) and Encap(pkR) with the vector's ephemeral key.
		enc := unhex(v.enc)
		shared_secret := unhex(v.shared_secret)
		assert kem_decap(enc, rkp.secret_key)! == shared_secret
		ss_e, enc_e := kem_encap_with_sk(rkp.public_key, ekp.secret_key, ekp.public_key)!
		assert enc_e == enc
		assert ss_e == shared_secret

		// Key schedule intermediates and outputs.
		ks := key_schedule_base(kem_id, kdf_id, aead_id, shared_secret, info)!
		assert ks.key_schedule_context == unhex(v.key_schedule_context)
		assert ks.secret == unhex(v.secret)
		assert ks.key == unhex(v.key)
		assert ks.base_nonce == unhex(v.base_nonce)
		assert ks.exporter_secret == unhex(v.exporter_secret)

		// Seal every vector message from the sender context, checking the
		// nonce sequence along the way.
		mut ctx_s := new_context(kem_id, kdf_id, aead_id, ks, true)
		for e in v.encryptions {
			aad := unhex(e.aad)
			pt := unhex(e.pt)
			assert ctx_s.compute_nonce() == unhex(e.nonce)
			ct := ctx_s.seal(aad, pt)!
			assert ct == unhex(e.ct)
			encryption_count++
		}

		// The recipient context, set up from the wire `enc`, opens them all.
		mut ctx_r := setup_base_r(kem_id, kdf_id, aead_id, enc, rkp.secret_key, info)!
		for e in v.encryptions {
			pt := ctx_r.open(unhex(e.aad), unhex(e.ct))!
			assert pt == unhex(e.pt)
		}

		// Export vectors, from both the sender and the recipient context.
		for e in v.exports {
			exporter_context := unhex(e.exporter_context)
			expected := unhex(e.exported_value)
			assert ctx_s.export(exporter_context, e.l)! == expected
			assert ctx_r.export(exporter_context, e.l)! == expected
			export_count++
		}
	}
	assert encryption_count == 514
	assert export_count == 6
	println('hpke: verified ${vectors.len} official base-mode suites, ${encryption_count} encryptions and ${export_count} exports')
}

fn test_base_roundtrip() ! {
	kem_id := KemId.dhkem_x25519_sha256
	kdf_id := KdfId.hkdf_sha256
	for aead_id in [AeadId.aes128_gcm, AeadId.chacha20poly1305] {
		recipient := generate_key_pair(kem_id)!
		info := 'round trip'.bytes()
		sender, enc := setup_base_s(kem_id, kdf_id, aead_id, recipient.public_key, info)!
		mut ctx_s := sender
		mut ctx_r := setup_base_r(kem_id, kdf_id, aead_id, enc, recipient.secret_key, info)!
		messages := [[]u8{}, 'a'.bytes(), 'hello world'.bytes(), [u8(0x42)].repeat(1000)]
		for i, pt in messages {
			aad := if i % 2 == 0 { []u8{} } else { 'aad'.bytes() }
			ct := ctx_s.seal(aad, pt)!
			assert ctx_r.open(aad, ct)! == pt
		}
		assert ctx_s.export('export'.bytes(), 32)! == ctx_r.export('export'.bytes(), 32)!
	}
}

fn test_kem_keeps_the_callers_secret_key() ! {
	// X25519 fixes five bits of a scalar; these keys have all of them the other way.
	mut sk_r := []u8{len: 32, init: u8(index + 1)}
	mut sk_e := []u8{len: 32, init: u8(index + 2)}
	sk_r[0], sk_r[31] = 0x07, 0x80
	sk_e[0], sk_e[31] = 0x0f, 0x81
	before_r := sk_r.clone()
	before_e := sk_e.clone()
	pk_r := x25519_public_key(sk_r)!
	pk_e := x25519_public_key(sk_e)!
	sent, enc := kem_encap_with_sk(pk_r, sk_e, pk_e)!
	received := kem_decap(enc, sk_r)!
	assert sent == received
	assert sk_r == before_r
	assert sk_e == before_e
}

fn open_error(mut ctx Context, aad []u8, ciphertext []u8) string {
	ctx.open(aad, ciphertext) or { return err.msg() }
	return ''
}

fn test_tamper_rejection() ! {
	kem_id := KemId.dhkem_x25519_sha256
	kdf_id := KdfId.hkdf_sha256
	for aead_id in [AeadId.aes128_gcm, AeadId.chacha20poly1305] {
		recipient := generate_key_pair(kem_id)!
		info := 'tamper'.bytes()
		sender, enc := setup_base_s(kem_id, kdf_id, aead_id, recipient.public_key, info)!
		mut ctx_s := sender
		mut ctx_r := setup_base_r(kem_id, kdf_id, aead_id, enc, recipient.secret_key, info)!
		aad := 'aad'.bytes()
		ct := ctx_s.seal(aad, 'secret message'.bytes())!

		mut bad_ct := ct.clone()
		bad_ct[0] ^= 0x01
		assert open_error(mut ctx_r, aad, bad_ct) != ''

		mut bad_aad := aad.clone()
		bad_aad[0] ^= 0x01
		assert open_error(mut ctx_r, bad_aad, ct) != ''

		assert open_error(mut ctx_r, aad, ct[..ct.len - 1]) != ''

		// A different recipient key produces a different shared secret, so
		// the AEAD tag no longer verifies.
		other := generate_key_pair(kem_id)!
		mut wrong_key_ctx := setup_base_r(kem_id, kdf_id, aead_id, enc, other.secret_key, info)!
		assert open_error(mut wrong_key_ctx, aad, ct) != ''

		// Different `info` also leads to a different key.
		mut wrong_info_ctx := setup_base_r(kem_id, kdf_id, aead_id, enc, recipient.secret_key,
			'other info'.bytes())!
		assert open_error(mut wrong_info_ctx, aad, ct) != ''

		// The original context still opens the untampered ciphertext.
		assert ctx_r.open(aad, ct)! == 'secret message'.bytes()
	}
}

fn setup_s_error(kem_id KemId, kdf_id KdfId, aead_id AeadId, pk []u8) string {
	setup_base_s(kem_id, kdf_id, aead_id, pk, []u8{}) or { return err.msg() }
	return ''
}

fn setup_r_error(kem_id KemId, kdf_id KdfId, aead_id AeadId, enc []u8, sk []u8) string {
	setup_base_r(kem_id, kdf_id, aead_id, enc, sk, []u8{}) or { return err.msg() }
	return ''
}

fn derive_error(kem_id KemId) string {
	derive_key_pair(kem_id, [u8(1)].repeat(32)) or { return err.msg() }
	return ''
}

fn export_error(ctx &Context, exporter_context []u8, length int) string {
	ctx.export(exporter_context, length) or { return err.msg() }
	return ''
}

fn test_invalid_parameters() ! {
	kem_id := KemId.dhkem_x25519_sha256
	kdf_id := KdfId.hkdf_sha256
	aead_id := AeadId.aes128_gcm
	recipient := generate_key_pair(kem_id)!
	assert recipient.public_key.len == 32
	assert recipient.secret_key.len == 32

	// Unsupported algorithms.
	assert setup_s_error(.dhkem_p256_sha256, kdf_id, aead_id,
		recipient.public_key).contains('unsupported KEM')
	assert setup_s_error(kem_id, .hkdf_sha384, aead_id, recipient.public_key).contains('unsupported KDF')
	assert setup_s_error(kem_id, kdf_id, .aes256_gcm,
		recipient.public_key).contains('unsupported AEAD')
	assert setup_s_error(kem_id, kdf_id, .export_only,
		recipient.public_key).contains('unsupported AEAD')
	assert derive_error(.dhkem_p256_sha256).contains('unsupported KEM')

	// Bad key lengths.
	assert setup_s_error(kem_id, kdf_id, aead_id,
		recipient.public_key[..31]).contains('invalid recipient public key length')
	assert setup_r_error(kem_id, kdf_id, aead_id, [u8(9)].repeat(31),
		recipient.secret_key).contains('invalid encapsulated key length')
	assert setup_r_error(kem_id, kdf_id, aead_id, [u8(9)].repeat(32),
		recipient.secret_key[..31]).contains('invalid X25519 private key length')

	// All-zero and low-order public keys are rejected.
	assert setup_s_error(kem_id, kdf_id, aead_id, []u8{len: 32}) != ''
	mut low_order := []u8{len: 32}
	low_order[0] = 1
	assert setup_s_error(kem_id, kdf_id, aead_id, low_order) != ''

	// Export length limits: L must be in [0, 255 * Nh].
	sender, _ := setup_base_s(kem_id, kdf_id, aead_id, recipient.public_key, []u8{})!
	mut ctx_s := sender
	assert ctx_s.export([]u8{}, 0)!.len == 0
	assert ctx_s.export([]u8{}, 255 * 32)!.len == 255 * 32
	assert export_error(&ctx_s, []u8{}, -1) != ''
	assert export_error(&ctx_s, []u8{}, 255 * 32 + 1) != ''
}

fn test_context_direction_and_shared_sequence() ! {
	kp := generate_key_pair(.dhkem_x25519_sha256)!
	empty := []u8{}
	sender, enc := setup_base_s(.dhkem_x25519_sha256, .hkdf_sha256, .aes128_gcm, kp.public_key, empty)!
	mut first := sender
	mut second := sender
	mut recipient := setup_base_r(.dhkem_x25519_sha256, .hkdf_sha256, .aes128_gcm, enc, kp.secret_key, empty)!
	if _ := recipient.seal(empty, empty) {
		assert false, 'recipient sealed a message'
	}
	ct := first.seal(empty, empty)!
	assert open_error(mut second, empty, ct).contains('only a recipient')
	next := second.seal(empty, empty)!
	assert ct != next
	assert recipient.open(empty, ct)! == empty
	assert recipient.open(empty, next)! == empty
}
