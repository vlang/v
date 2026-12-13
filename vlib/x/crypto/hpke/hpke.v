// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// Package hpke implements Hybrid Public Key Encryption (HPKE) as specified in
// RFC 9180. It currently supports base mode (mode_base) with the
// DHKEM(X25519, HKDF-SHA256) key encapsulation mechanism, the HKDF-SHA256 key
// derivation function, and the AES-128-GCM and ChaCha20-Poly1305 AEADs.
module hpke

import crypto.rand

// mode_base is the identifier of the unauthenticated HPKE mode.
const mode_base = u8(0x00)

// KemId identifies a key encapsulation mechanism registered for HPKE.
pub enum KemId {
	dhkem_p256_sha256   = 0x0010
	dhkem_p384_sha384   = 0x0011
	dhkem_p521_sha512   = 0x0012
	dhkem_x25519_sha256 = 0x0020
	dhkem_x448_sha512   = 0x0021
}

// KdfId identifies a key derivation function registered for HPKE.
pub enum KdfId {
	hkdf_sha256 = 0x0001
	hkdf_sha384 = 0x0002
	hkdf_sha512 = 0x0003
}

// AeadId identifies an AEAD algorithm registered for HPKE.
pub enum AeadId {
	aes128_gcm       = 0x0001
	aes256_gcm       = 0x0002
	chacha20poly1305 = 0x0003
	export_only      = 0xffff
}

// KeyPair holds a KEM public key and its corresponding secret key.
pub struct KeyPair {
pub:
	public_key []u8
	secret_key []u8
}

// generate_key_pair creates a fresh KEM key pair for `kem_id`.
pub fn generate_key_pair(kem_id KemId) !KeyPair {
	validate_kem(kem_id)!
	for _ in 0 .. 8 {
		kp := derive_key_pair(kem_id, rand.bytes(32)!) or { continue }
		return kp
	}
	return error('hpke: failed to generate a key pair')
}

// derive_key_pair deterministically derives a KEM key pair from `ikm`, as
// described in RFC 9180, Section 7.1.3.
pub fn derive_key_pair(kem_id KemId, ikm []u8) !KeyPair {
	validate_kem(kem_id)!
	return dhkem_x25519_derive_key_pair(ikm)
}

// Context is an HPKE encryption context. It holds the AEAD key, the base
// nonce and the sequence number used to derive per-message nonces, plus the
// exporter secret.
pub struct Context {
	sender  bool
	kem_id  KemId
	kdf_id  KdfId
	aead_id AeadId
mut:
	key             []u8
	base_nonce      []u8
	exporter_secret []u8
	sequence        &Sequence
}

struct Sequence {
mut:
	value u64
}

// setup_base_s creates a sender context for base mode, encapsulating a fresh
// ephemeral key to the recipient public key `pk_r`. It returns the context and
// the encapsulated key `enc`, which the recipient needs to set up its side.
pub fn setup_base_s(kem_id KemId, kdf_id KdfId, aead_id AeadId, pk_r []u8, info []u8) !(Context, []u8) {
	validate_suite(kem_id, kdf_id, aead_id)!
	shared_secret, enc := kem_encap(pk_r)!
	ks := key_schedule_base(kem_id, kdf_id, aead_id, shared_secret, info)!
	return new_context(kem_id, kdf_id, aead_id, ks, true), enc
}

// setup_base_r creates a recipient context for base mode from the encapsulated
// key `enc` and the recipient secret key `sk_r`.
pub fn setup_base_r(kem_id KemId, kdf_id KdfId, aead_id AeadId, enc []u8, sk_r []u8, info []u8) !Context {
	validate_suite(kem_id, kdf_id, aead_id)!
	shared_secret := kem_decap(enc, sk_r)!
	ks := key_schedule_base(kem_id, kdf_id, aead_id, shared_secret, info)!
	return new_context(kem_id, kdf_id, aead_id, ks, false)
}

// seal encrypts and authenticates `plaintext` with `aad` and advances the
// context's nonce sequence.
pub fn (mut c Context) seal(aad []u8, plaintext []u8) ![]u8 {
	if !c.sender {
		return error('hpke: only a sender can seal')
	}
	c.check_seq()!
	nonce := c.compute_nonce()
	ciphertext := aead_seal(c.aead_id, c.key, nonce, aad, plaintext)!
	c.sequence.value++
	return ciphertext
}

// open decrypts and verifies `ciphertext` with `aad` and advances the context's
// nonce sequence. It returns an error when authentication fails.
pub fn (mut c Context) open(aad []u8, ciphertext []u8) ![]u8 {
	if c.sender {
		return error('hpke: only a recipient can open')
	}
	c.check_seq()!
	nonce := c.compute_nonce()
	plaintext := aead_open(c.aead_id, c.key, nonce, aad, ciphertext)!
	c.sequence.value++
	return plaintext
}

// export derives `length` bytes of secret keying material from the context,
// bound to `exporter_context`, as described in RFC 9180, Section 5.3.
pub fn (c &Context) export(exporter_context []u8, length int) ![]u8 {
	suite_id := hpke_suite_id(c.kem_id, c.kdf_id, c.aead_id)
	return labeled_expand(c.kdf_id, suite_id, c.exporter_secret, 'sec', exporter_context, length)
}

// compute_nonce returns base_nonce XOR I2OSP(seq, Nn) for the current sequence
// number.
fn (c &Context) compute_nonce() []u8 {
	mut nonce := c.base_nonce.clone()
	mut seq := c.sequence.value
	mut i := nonce.len - 1
	for seq > 0 && i >= 0 {
		nonce[i] ^= u8(seq)
		seq >>= 8
		i--
	}
	return nonce
}

// check_seq returns an error when the sequence number is exhausted. The
// sequence number is a u64 here, which RFC 9180, Section 5.2 explicitly allows
// as a shorter-than-nonce sequence number padded with zeros on the left.
fn (c &Context) check_seq() ! {
	if c.sequence.value == max_u64 {
		return error('hpke: message limit reached')
	}
}

// validate_suite checks that the KEM, KDF and AEAD combination is supported.
fn validate_suite(kem_id KemId, kdf_id KdfId, aead_id AeadId) ! {
	validate_kem(kem_id)!
	if kdf_id != .hkdf_sha256 {
		return error('hpke: unsupported KDF: ${kdf_id}')
	}
	if aead_id != .aes128_gcm && aead_id != .chacha20poly1305 {
		return error('hpke: unsupported AEAD: ${aead_id}')
	}
}

// hpke_suite_id returns the suite_id used outside the KEM:
// "HPKE" || I2OSP(kem_id, 2) || I2OSP(kdf_id, 2) || I2OSP(aead_id, 2).
fn hpke_suite_id(kem_id KemId, kdf_id KdfId, aead_id AeadId) []u8 {
	mut out := 'HPKE'.bytes()
	out << u16_bytes(u16(int(kem_id)))
	out << u16_bytes(u16(int(kdf_id)))
	out << u16_bytes(u16(int(aead_id)))
	return out
}

// u16_bytes returns the big-endian two-byte encoding of n.
fn u16_bytes(n u16) []u8 {
	return [u8(n >> 8), u8(n)]
}

// KeySchedule holds the outputs of the HPKE key schedule.
struct KeySchedule {
	key_schedule_context []u8
	secret               []u8
	key                  []u8
	base_nonce           []u8
	exporter_secret      []u8
}

// key_schedule_base runs the HPKE key schedule for base mode, where psk and
// psk_id are the empty string, as described in RFC 9180, Section 5.1.
fn key_schedule_base(kem_id KemId, kdf_id KdfId, aead_id AeadId, shared_secret []u8, info []u8) !KeySchedule {
	suite_id := hpke_suite_id(kem_id, kdf_id, aead_id)
	psk_id_hash := labeled_extract(kdf_id, suite_id, []u8{}, 'psk_id_hash', []u8{})!
	info_hash := labeled_extract(kdf_id, suite_id, []u8{}, 'info_hash', info)!
	mut key_schedule_context := [mode_base]
	key_schedule_context << psk_id_hash
	key_schedule_context << info_hash
	secret := labeled_extract(kdf_id, suite_id, shared_secret, 'secret', []u8{})!
	nh := kdf_hash_length(kdf_id)!
	nk := aead_key_length(aead_id)!
	nn := aead_nonce_length
	key := labeled_expand(kdf_id, suite_id, secret, 'key', key_schedule_context, nk)!
	base_nonce := labeled_expand(kdf_id, suite_id, secret, 'base_nonce',
		key_schedule_context, nn)!
	exporter_secret := labeled_expand(kdf_id, suite_id, secret, 'exp', key_schedule_context, nh)!
	return KeySchedule{
		key_schedule_context: key_schedule_context
		secret:               secret
		key:                  key
		base_nonce:           base_nonce
		exporter_secret:      exporter_secret
	}
}

// new_context builds an encryption context from a key schedule result.
fn new_context(kem_id KemId, kdf_id KdfId, aead_id AeadId, ks KeySchedule, sender bool) Context {
	return Context{
		kem_id:          kem_id
		kdf_id:          kdf_id
		aead_id:         aead_id
		key:             ks.key
		base_nonce:      ks.base_nonce
		exporter_secret: ks.exporter_secret
		sender:          sender
		sequence:        &Sequence{}
	}
}
