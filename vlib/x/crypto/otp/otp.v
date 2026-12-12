// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

// Module otp implements one-time passwords: HOTP (RFC 4226) and TOTP (RFC 6238).
module otp

import crypto.hmac
import crypto.rand
import crypto.sha1
import crypto.sha256
import crypto.sha512
import crypto.subtle
import encoding.base32
import strings
import time

// Algorithm is the HMAC hash function used to derive one-time passwords.
pub enum Algorithm {
	sha1
	sha256
	sha512
}

// str returns the otpauth URI name of the algorithm ('SHA1', 'SHA256', 'SHA512').
pub fn (a Algorithm) str() string {
	return match a {
		.sha1 { 'SHA1' }
		.sha256 { 'SHA256' }
		.sha512 { 'SHA512' }
	}
}

// min_digits and max_digits bound the truncation length accepted by this module.
pub const min_digits = 6
pub const max_digits = 8

const default_digits = 6
const default_period = 30

const upper_hex = [u8(`0`), `1`, `2`, `3`, `4`, `5`, `6`, `7`, `8`, `9`, `A`, `B`, `C`, `D`, `E`,
	`F`]

// Key holds a shared secret together with the parameters both sides of a
// one-time password exchange must agree on. A zero-valued Key field means the
// RFC default: 6 digits, a 30 second period and HMAC-SHA1.
pub struct Key {
pub:
	secret    []u8
	digits    int       = default_digits
	period    int       = default_period
	algorithm Algorithm = .sha1
	issuer    string
	account   string
}

// new_key validates `secret` and returns a Key with the RFC defaults.
pub fn new_key(secret []u8) !Key {
	if secret.len == 0 {
		return error('otp: the secret must not be empty')
	}
	return Key{
		secret: secret.clone()
	}
}

// new_key_from_base32 decodes a base32-encoded secret (as used in otpauth
// URIs), ignoring case, surrounding whitespace and trailing '=' padding.
pub fn new_key_from_base32(secret string) !Key {
	normalized := secret.trim_space().trim_right('=').to_upper()
	if normalized == '' {
		return error('otp: the secret must not be empty')
	}
	encoding := base32.new_std_encoding_with_padding(base32.no_padding)
	decoded := encoding.decode_string(normalized)!
	return new_key(decoded)
}

// generate_secret returns `length` cryptographically random bytes, encoded as
// unpadded base32, suitable for use as a Key secret.
pub fn generate_secret(length int) !string {
	if length <= 0 {
		return error('otp: the secret length must be positive')
	}
	encoding := base32.new_std_encoding_with_padding(base32.no_padding)
	return encoding.encode_to_string(rand.bytes(length)!)
}

// secret_base32 returns the key secret as unpadded base32.
pub fn (k Key) secret_base32() string {
	encoding := base32.new_std_encoding_with_padding(base32.no_padding)
	return encoding.encode_to_string(k.secret)
}

// hotp returns the RFC 4226 HOTP value for `counter` with HMAC-SHA1.
pub fn hotp(key []u8, counter u64, digits int) !string {
	return hotp_with_algorithm(key, counter, digits, .sha1)
}

// hotp_with_algorithm returns the HOTP value for `counter`, truncated to
// `digits` decimal digits, using `algorithm` as the HMAC hash.
pub fn hotp_with_algorithm(key []u8, counter u64, digits int, algorithm Algorithm) !string {
	if key.len == 0 {
		return error('otp: the secret must not be empty')
	}
	if digits < min_digits || digits > max_digits {
		return error('otp: digits must be between ${min_digits} and ${max_digits}')
	}
	mut message := []u8{len: 8}
	for i in 0 .. 8 {
		message[7 - i] = u8(counter >> (u64(i) * 8))
	}
	digest := hmac_digest(algorithm, key, message)
	return truncate(digest, digits)
}

// totp returns the RFC 6238 TOTP value for `timestamp` with the given period,
// digits and HMAC algorithm.
pub fn totp(key []u8, timestamp time.Time, period int, digits int, algorithm Algorithm) !string {
	if period <= 0 {
		return error('otp: the period must be positive')
	}
	seconds := timestamp.unix()
	if seconds < 0 {
		return error('otp: the timestamp must not be before the Unix epoch')
	}
	return hotp_with_algorithm(key, u64(seconds) / u64(period), digits, algorithm)!
}

// hotp returns this key's HOTP value for `counter`.
pub fn (k Key) hotp(counter u64) !string {
	return hotp_with_algorithm(k.secret, counter, k.digits, k.algorithm)
}

// totp returns this key's TOTP value at `timestamp`.
pub fn (k Key) totp(timestamp time.Time) !string {
	return totp(k.secret, timestamp, k.period, k.digits, k.algorithm)!
}

// validate_hotp reports whether `code` is the HOTP value for `counter`.
// The comparison is constant time.
pub fn (k Key) validate_hotp(code string, counter u64) bool {
	expected := k.hotp(counter) or { return false }
	return subtle.constant_time_compare(code.bytes(), expected.bytes()) == 1
}

// validate_totp reports whether `code` is the TOTP value for the time step
// containing `timestamp`.
pub fn (k Key) validate_totp(code string, timestamp time.Time) bool {
	return k.validate_totp_window(code, timestamp, 0)
}

// validate_totp_window reports whether `code` matches any time step within
// `window` steps before or after the one containing `timestamp`. A window of
// 1 accepts the previous, current and next code, which tolerates clock skew
// and a code entered just as it rotates. Callers must still rate limit
// attempts: every extra step multiplies the number of guesses accepted.
pub fn (k Key) validate_totp_window(code string, timestamp time.Time, window int) bool {
	if window < 0 || k.period <= 0 {
		return false
	}
	seconds := timestamp.unix()
	if seconds < 0 {
		return false
	}
	counter := u64(seconds) / u64(k.period)
	span := u64(window)
	start := if span > counter { u64(0) } else { counter - span }
	for c in start .. counter + span + 1 {
		if k.validate_hotp(code, c) {
			return true
		}
	}
	return false
}

// provisioning_uri returns an otpauth://totp/ URI (as understood by
// authenticator apps) for this key, including the secret and any non-default
// parameters. The issuer and account name are percent-encoded.
pub fn (k Key) provisioning_uri() string {
	mut label := percent_encode(k.account)
	if k.issuer != '' {
		label = if k.account == '' {
			percent_encode(k.issuer)
		} else {
			'${percent_encode(k.issuer)}:${percent_encode(k.account)}'
		}
	}
	mut params := ['secret=${k.secret_base32()}']
	if k.issuer != '' {
		params << 'issuer=${percent_encode(k.issuer)}'
	}
	if k.algorithm != .sha1 {
		params << 'algorithm=${k.algorithm.str()}'
	}
	if k.digits != default_digits {
		params << 'digits=${k.digits}'
	}
	if k.period != default_period {
		params << 'period=${k.period}'
	}
	return 'otpauth://totp/${label}?${params.join('&')}'
}

fn hmac_digest(algorithm Algorithm, key []u8, data []u8) []u8 {
	return match algorithm {
		.sha1 { hmac.new(key, data, sha1.sum, sha1.block_size) }
		.sha256 { hmac.new(key, data, sha256.sum256, sha256.block_size) }
		.sha512 { hmac.new(key, data, sha512.sum512, sha512.block_size) }
	}
}

fn truncate(digest []u8, digits int) string {
	offset := int(digest[digest.len - 1] & 0x0f)
	value := (u32(digest[offset]) & 0x7f) << 24 | u32(digest[offset + 1]) << 16 |
		u32(digest[offset + 2]) << 8 | u32(digest[offset + 3])
	mut modulus := u32(1)
	for _ in 0 .. digits {
		modulus *= 10
	}
	return strings.pad_left((value % modulus).str(), digits, '0')
}

fn percent_encode(s string) string {
	mut b := strings.Builder{}
	for c in s.bytes() {
		if (c >= `A` && c <= `Z`) || (c >= `a` && c <= `z`) || (c >= `0` && c <= `9`)
			|| c in [`-`, `.`, `_`, `~`] {
			b.write_u8(c)
		} else {
			b.write_u8(`%`)
			b.write_u8(upper_hex[c >> 4])
			b.write_u8(upper_hex[c & 0xf])
		}
	}
	return b.str()
}
