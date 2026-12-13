// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// age implements the age v1 file encryption format (https://c2sp.org/age)
// with X25519 recipients and scrypt passphrase recipients.
module age

import crypto.hkdf
import crypto.hmac
import crypto.rand
import crypto.scrypt
import crypto.sha256
import crypto.subtle
import x.crypto.chacha20
import x.crypto.chacha20poly1305
import x.crypto.curve25519

// file_key_size is the size of the symmetric age file key in bytes.
const file_key_size = 16

// x25519_key_size is the size of an X25519 public key or scalar.
const x25519_key_size = 32

// x25519_info is the HKDF info string for the X25519 recipient type.
const x25519_info = 'age-encryption.org/v1/X25519'

// scrypt_label prefixes the scrypt salt, per the age specification.
const scrypt_label = 'age-encryption.org/v1/scrypt'

// scrypt_salt_size is the size of the random scrypt salt.
const scrypt_salt_size = 16

// default_work_factor is the scrypt log2(N) used when encrypting with a
// passphrase and none is given.
const default_work_factor = 18

// max_work_factor is the largest scrypt log2(N) accepted when decrypting.
// With r = 8, scrypt needs 1024 * 2^factor bytes. A factor of 21
// exceeds crypto.scrypt's signed array size limit.
const max_work_factor = 20

// zero_nonce is the fixed all-zero 12-byte ChaCha20-Poly1305 nonce used to
// wrap the file key.
const zero_nonce = [u8(0), 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]

// ErrorKind classifies an age error.
pub enum ErrorKind {
	header
	hmac
	no_match
	payload
	armor
}

// str returns the lowercase name of the error kind.
pub fn (kind ErrorKind) str() string {
	return match kind {
		.header { 'header' }
		.hmac { 'hmac' }
		.no_match { 'no match' }
		.payload { 'payload' }
		.armor { 'armor' }
	}
}

// AgeError is returned by the age functions for format and decryption errors.
pub struct AgeError {
	Error
pub:
	kind   ErrorKind
	reason string
}

// msg formats an AgeError for `IError.msg()`.
pub fn (err AgeError) msg() string {
	return 'age: ${err.kind.str()}: ${err.reason}'
}

// header_error builds a malformed-header error.
fn header_error(reason string) AgeError {
	return AgeError{
		kind:   .header
		reason: reason
	}
}

// payload_error builds a malformed-payload error.
fn payload_error(reason string) AgeError {
	return AgeError{
		kind:   .payload
		reason: reason
	}
}

// no_match_error builds the error returned when no key unwraps the file key.
fn no_match_error() AgeError {
	return AgeError{
		kind:   .no_match
		reason: 'no identity matched any recipient stanza'
	}
}

// UnwrapResult is the result of trying to unwrap the file key with one key.
struct UnwrapResult {
	matched  bool
	file_key []u8
}

// generate_identity returns a new random X25519 identity string.
pub fn generate_identity() !string {
	seed := rand.bytes(x25519_key_size)!
	return bech32_encode(bech32_hrp_identity, convert_bits(seed, 8, 5, true)!).to_upper()
}

// identity_to_recipient returns the X25519 recipient string for an identity.
pub fn identity_to_recipient(identity string) !string {
	seed := decode_identity(identity)!
	mut private_key := curve25519.PrivateKey.new_from_seed(seed)!
	public_key := private_key.public_key()!.bytes()!
	return bech32_encode(bech32_hrp_recipient, convert_bits(public_key, 8, 5, true)!)
}

// decode_identity decodes an X25519 identity string into its 32-byte scalar.
fn decode_identity(identity string) ![]u8 {
	hrp, data := bech32_decode(identity)!
	if hrp != bech32_hrp_identity {
		return error('invalid age identity: expected the "${bech32_hrp_identity}" prefix')
	}
	key := convert_bits(data, 5, 8, false)!
	if key.len != x25519_key_size {
		return error('invalid age identity: expected a ${x25519_key_size}-byte key')
	}
	return key
}

// decode_recipient decodes an X25519 recipient string into its 32-byte
// public key.
fn decode_recipient(recipient string) ![]u8 {
	hrp, data := bech32_decode(recipient)!
	if hrp != bech32_hrp_recipient {
		return error('invalid age recipient: expected the "age" prefix')
	}
	key := convert_bits(data, 5, 8, false)!
	if key.len != x25519_key_size {
		return error('invalid age recipient: expected a ${x25519_key_size}-byte key')
	}
	return key
}

// wrap_x25519 wraps file_key for an X25519 recipient public key.
fn wrap_x25519(file_key []u8, recipient []u8) !Stanza {
	mut ephemeral := curve25519.PrivateKey.new()!
	ephemeral_share := ephemeral.public_key()!.bytes()!
	shared_secret := ephemeral.x25519(recipient)!
	mut salt := ephemeral_share.clone()
	salt << recipient
	wrap_key := hkdf.key(sha256.new, shared_secret, salt, x25519_info, 32)!
	body := chacha20poly1305.encrypt(file_key, wrap_key, zero_nonce, []u8{}, chacha20.Options{})!
	return Stanza{
		args: ['X25519', b64_encode(ephemeral_share)]
		body: body
	}
}

// unwrap_x25519 tries to unwrap the file key of an X25519 stanza with a
// 32-byte identity scalar. Structural problems are errors; a stanza that
// simply does not decrypt is reported as unmatched.
fn unwrap_x25519(stanza Stanza, seed []u8) !UnwrapResult {
	if stanza.args.len != 2 {
		return header_error('X25519 stanza must have exactly one argument')
	}
	share := b64_decode(stanza.args[1]) or {
		return header_error('invalid X25519 share: ${err.msg()}')
	}
	if share.len != x25519_key_size {
		return header_error('X25519 share must be ${x25519_key_size} bytes')
	}
	if stanza.body.len != file_key_size + stream_tag_size {
		return header_error('X25519 stanza body must be ${file_key_size + stream_tag_size} bytes')
	}
	mut private_key := curve25519.PrivateKey.new_from_seed(seed)!
	shared_secret := private_key.x25519(share) or {
		return header_error('invalid X25519 share: ${err.msg()}')
	}
	recipient := private_key.public_key()!.bytes()!
	mut salt := share.clone()
	salt << recipient
	wrap_key := hkdf.key(sha256.new, shared_secret, salt, x25519_info, 32)!
	file_key := chacha20poly1305.decrypt(stanza.body, wrap_key, zero_nonce, []u8{}, chacha20.Options{}) or {
		return UnwrapResult{}
	}
	return UnwrapResult{
		matched:  true
		file_key: file_key
	}
}

// wrap_scrypt wraps file_key with a passphrase-derived key.
fn wrap_scrypt(file_key []u8, passphrase string, salt []u8, work_factor int) !Stanza {
	if work_factor < 1 || work_factor > max_work_factor {
		return error('age: scrypt work factor must be between 1 and ${max_work_factor}')
	}
	mut full_salt := scrypt_label.bytes()
	full_salt << salt
	wrap_key := scrypt.scrypt(passphrase.bytes(), full_salt, u64(1) << u64(work_factor), 8, 1, 32)!
	body := chacha20poly1305.encrypt(file_key, wrap_key, zero_nonce, []u8{}, chacha20.Options{})!
	return Stanza{
		args: ['scrypt', b64_encode(salt), work_factor.str()]
		body: body
	}
}

// unwrap_scrypt tries to unwrap the file key of an scrypt stanza with a
// passphrase. Structural problems are errors; a wrong passphrase or work
// factor is reported as unmatched.
fn unwrap_scrypt(stanza Stanza, passphrase string) !UnwrapResult {
	if stanza.args.len != 3 {
		return header_error('scrypt stanza must have exactly two arguments')
	}
	salt := b64_decode(stanza.args[1]) or {
		return header_error('invalid scrypt salt: ${err.msg()}')
	}
	if salt.len != scrypt_salt_size {
		return header_error('scrypt salt must be ${scrypt_salt_size} bytes')
	}
	work_factor := parse_work_factor(stanza.args[2])!
	if stanza.body.len != file_key_size + stream_tag_size {
		return header_error('scrypt stanza body must be ${file_key_size + stream_tag_size} bytes')
	}
	mut full_salt := scrypt_label.bytes()
	full_salt << salt
	wrap_key := scrypt.scrypt(passphrase.bytes(), full_salt, u64(1) << u64(work_factor), 8, 1, 32)!
	file_key := chacha20poly1305.decrypt(stanza.body, wrap_key, zero_nonce, []u8{}, chacha20.Options{}) or {
		return UnwrapResult{}
	}
	return UnwrapResult{
		matched:  true
		file_key: file_key
	}
}

// parse_work_factor parses the decimal scrypt log2(N) argument, rejecting
// leading zeroes, non-digits, overflow and excessive work factors.
fn parse_work_factor(s string) !int {
	if s.len == 0 {
		return header_error('missing scrypt work factor')
	}
	if s.starts_with('0') {
		return header_error('invalid scrypt work factor')
	}
	mut n := u64(0)
	for c in s {
		if c < `0` || c > `9` {
			return header_error('invalid scrypt work factor')
		}
		digit := u64(c - `0`)
		if n > (max_u64 - digit) / 10 {
			return header_error('scrypt work factor is too large')
		}
		n = n * 10 + digit
	}
	if n > max_work_factor {
		return header_error('scrypt work factor is too large')
	}
	return int(n)
}

// check_scrypt_alone rejects headers that mix an scrypt stanza with others.
fn check_scrypt_alone(stanzas []Stanza) ! {
	mut has_scrypt := false
	for stanza in stanzas {
		if stanza.args.len > 0 && stanza.args[0] == 'scrypt' {
			has_scrypt = true
		}
	}
	if has_scrypt && stanzas.len != 1 {
		return header_error('scrypt stanzas must be the only stanza in the header')
	}
}

// finish_decrypt verifies the header MAC with file_key and decrypts the payload.
fn finish_decrypt(ciphertext []u8, header ParsedHeader, file_key []u8) ![]u8 {
	header_key := hkdf.key(sha256.new, file_key, []u8{}, mac_label, 32)!
	expected_mac := hmac.new(header_key, header.mac_input, sha256.sum256, sha256.block_size)
	if subtle.constant_time_compare(expected_mac, header.mac) != 1 {
		return AgeError{
			kind:   .hmac
			reason: 'header MAC mismatch'
		}
	}
	return decrypt_payload(ciphertext[header.payload_offset..], file_key)
}

// encrypt_with_stanzas builds a complete age file from stanzas and file_key.
fn encrypt_with_stanzas(plaintext []u8, stanzas []Stanza, file_key []u8) ![]u8 {
	mut out := build_header(stanzas, file_key)!
	out << encrypt_payload(plaintext, file_key)!
	return out
}

// encrypt encrypts plaintext to one or more X25519 recipients.
pub fn encrypt(plaintext []u8, recipients []string) ![]u8 {
	if recipients.len == 0 {
		return error('age: at least one recipient is required')
	}
	file_key := rand.bytes(file_key_size)!
	mut stanzas := []Stanza{cap: recipients.len}
	for recipient in recipients {
		public_key := decode_recipient(recipient)!
		stanzas << wrap_x25519(file_key, public_key)!
	}
	return encrypt_with_stanzas(plaintext, stanzas, file_key)!
}

// encrypt_with_passphrase encrypts plaintext with a passphrase, using the
// default scrypt work factor of 2^18.
pub fn encrypt_with_passphrase(plaintext []u8, passphrase string) ![]u8 {
	return encrypt_with_passphrase_work_factor(plaintext, passphrase, default_work_factor)
}

// encrypt_with_passphrase_work_factor encrypts plaintext with a passphrase,
// using 2^work_factor as the scrypt N parameter. work_factor must be between
// 1 and 20.
pub fn encrypt_with_passphrase_work_factor(plaintext []u8, passphrase string, work_factor int) ![]u8 {
	file_key := rand.bytes(file_key_size)!
	salt := rand.bytes(scrypt_salt_size)!
	stanza := wrap_scrypt(file_key, passphrase, salt, work_factor)!
	return encrypt_with_stanzas(plaintext, [stanza], file_key)!
}

// decrypt decrypts ciphertext with one or more X25519 identities.
pub fn decrypt(ciphertext []u8, identities []string) ![]u8 {
	if identities.len == 0 {
		return error('age: at least one identity is required')
	}
	header := parse_header(ciphertext)!
	check_scrypt_alone(header.stanzas)!
	mut file_key := []u8{}
	mut matched := false
	outer: for identity in identities {
		seed := decode_identity(identity)!
		for stanza in header.stanzas {
			if stanza.args.len == 0 || stanza.args[0] != 'X25519' {
				continue
			}
			result := unwrap_x25519(stanza, seed)!
			if result.matched {
				file_key = result.file_key
				matched = true
				break outer
			}
		}
	}
	if !matched {
		return no_match_error()
	}
	return finish_decrypt(ciphertext, header, file_key)!
}

// decrypt_with_passphrase decrypts ciphertext with a passphrase.
pub fn decrypt_with_passphrase(ciphertext []u8, passphrase string) ![]u8 {
	header := parse_header(ciphertext)!
	check_scrypt_alone(header.stanzas)!
	mut file_key := []u8{}
	mut matched := false
	for stanza in header.stanzas {
		if stanza.args.len == 0 || stanza.args[0] != 'scrypt' {
			continue
		}
		result := unwrap_scrypt(stanza, passphrase)!
		if result.matched {
			file_key = result.file_key
			matched = true
			break
		}
	}
	if !matched {
		return no_match_error()
	}
	return finish_decrypt(ciphertext, header, file_key)!
}
