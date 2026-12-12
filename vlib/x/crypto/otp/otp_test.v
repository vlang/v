// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

import time
import x.crypto.otp

const rfc4226_secret = '12345678901234567890'.bytes()

fn test_rejects_empty_secret() {
	if k := otp.new_key([]u8{}) {
		assert false, 'expected an error, got a key with ${k.secret.len} secret bytes'
	} else {
		assert err.msg() == 'otp: the secret must not be empty'
	}
	if k := otp.new_key_from_base32('') {
		assert false, 'expected an error, got a key with ${k.secret.len} secret bytes'
	} else {
		assert err.msg() == 'otp: the secret must not be empty'
	}
}

fn test_rfc4226_hotp_vectors() {
	expected := ['755224', '287082', '359152', '969429', '338314', '254676', '287922', '162583',
		'399871', '520489']
	for counter, want in expected {
		got := otp.hotp(rfc4226_secret, u64(counter), 6)!
		assert got == want, 'counter ${counter}: got ${got}, want ${want}'
	}
}

fn test_rfc6238_totp_vectors() {
	timestamps := [59, 1111111109, 1111111111, 1234567890, 2000000000, 20000000000]
	// The RFC 6238 seed is the RFC 4226 seed repeated and truncated per algorithm.
	sha1_key := '12345678901234567890'.bytes()
	sha256_key := '12345678901234567890123456789012'.bytes()
	sha512_key := '1234567890123456789012345678901234567890123456789012345678901234'.bytes()
	sha1_expected := ['94287082', '07081804', '14050471', '89005924', '69279037', '65353130']
	sha256_expected := ['46119246', '68084774', '67062674', '91819424', '90698825', '77737706']
	sha512_expected := ['90693936', '25091201', '99943326', '93441116', '38618901', '47863826']
	for i, timestamp in timestamps {
		t := time.unix(i64(timestamp))
		assert otp.totp(sha1_key, t, 30, 8, .sha1)! == sha1_expected[i]
		assert otp.totp(sha256_key, t, 30, 8, .sha256)! == sha256_expected[i]
		assert otp.totp(sha512_key, t, 30, 8, .sha512)! == sha512_expected[i]
	}
}

fn test_defaults_match_rfc() {
	key := otp.new_key(rfc4226_secret)!
	assert key.digits == 6
	assert key.period == 30
	assert key.algorithm == .sha1
	assert key.hotp(0)! == '755224'
	assert key.totp(time.unix(59))! == '287082'
}

fn test_rejects_invalid_parameters() {
	assert (otp.hotp([]u8{}, 0, 6) or { err.msg() }) == 'otp: the secret must not be empty'
	assert (otp.hotp(rfc4226_secret, 0, 5) or { err.msg() }) == 'otp: digits must be between 6 and 8'
	assert (otp.hotp(rfc4226_secret, 0, 9) or { err.msg() }) == 'otp: digits must be between 6 and 8'
	assert (otp.totp(rfc4226_secret, time.unix(0), 0, 6, .sha1) or { err.msg() }) == 'otp: the period must be positive'
	assert (otp.totp(rfc4226_secret, time.unix(-1), 30, 6, .sha1) or { err.msg() }) == 'otp: the timestamp must not be before the Unix epoch'
	assert (otp.generate_secret(0) or { err.msg() }) == 'otp: the secret length must be positive'
}

fn test_validate_totp_window() {
	key := otp.new_key(rfc4226_secret)!
	t := time.unix(1111111111) // time step 37037037
	current := key.totp(t)!
	previous := key.totp(time.unix(1111111111 - 30))!
	next := key.totp(time.unix(1111111111 + 30))!
	too_far := key.totp(time.unix(1111111111 + 60))!

	assert key.validate_totp(current, t)
	assert key.validate_totp_window(previous, t, 1)
	assert key.validate_totp_window(next, t, 1)
	assert !key.validate_totp_window(too_far, t, 1)
	assert !key.validate_totp(previous, t)
	assert key.validate_totp_window(too_far, t, 2)
	// A window larger than the counter must not underflow.
	assert key.validate_totp_window(key.totp(time.unix(0))!, time.unix(0), 5)
	assert !key.validate_totp_window(current, t, -1)
}

fn test_base32_secret_roundtrip() {
	key := otp.new_key(rfc4226_secret)!
	assert key.secret_base32() == 'GEZDGNBVGY3TQOJQGEZDGNBVGY3TQOJQ'
	// Authenticator apps commonly show lower case secrets with padding.
	parsed := otp.new_key_from_base32('gezdgnbvgy3tqojqgezdgnbvgy3tqojq====')!
	assert parsed.secret == key.secret
}

fn test_generate_secret() {
	secret := otp.generate_secret(20)!
	assert secret.len == 32 // 20 bytes encode to 32 base32 characters
	key := otp.new_key_from_base32(secret)!
	assert key.secret.len == 20
	other := otp.generate_secret(20)!
	assert secret != other
}

fn test_provisioning_uri() {
	key := otp.Key{
		secret:  rfc4226_secret
		issuer:  'ACME Co'
		account: 'alice@example.com'
	}
	assert key.provisioning_uri() == 'otpauth://totp/ACME%20Co:alice%40example.com?secret=GEZDGNBVGY3TQOJQGEZDGNBVGY3TQOJQ&issuer=ACME%20Co'

	custom := otp.Key{
		secret:    rfc4226_secret
		digits:    8
		period:    60
		algorithm: .sha256
		account:   'bob'
	}
	assert custom.provisioning_uri() == 'otpauth://totp/bob?secret=GEZDGNBVGY3TQOJQGEZDGNBVGY3TQOJQ&algorithm=SHA256&digits=8&period=60'
}
