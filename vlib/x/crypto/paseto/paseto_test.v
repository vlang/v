module paseto

import crypto.ed25519
import encoding.base64
import time
import encoding.hex
import json2
import os

struct SessionClaims {
	StandardClaims
pub mut:
	user_id int
	role    string
}

fn test_pae_spec_examples() {
	assert pre_auth_encode([]).hex() == '0000000000000000'
	assert pre_auth_encode(['']).hex() == '01000000000000000000000000000000'
	assert pre_auth_encode(['test']).hex() == '0100000000000000040000000000000074657374'
	assert pre_auth_encode(['Paragon', 'Initiative']).hex() == '0200000000000000070000000000000050617261676f6e0a00000000000000496e6974696174697665'
}

fn test_local_round_trip() ! {
	key := []u8{len: local_key_size, init: 7}
	claims := SessionClaims{
		StandardClaims: StandardClaims{
			sub: 'user-1'
			iss: 'test-issuer'
			exp: time.now().unix() + 3600
		}
		user_id:        42
		role:           'admin'
	}
	token := sign_local(claims, key, SignOptions{
		footer: 'kid-1'.bytes()
	})!
	assert token.starts_with('v2.local.')

	tok := parse_local[SessionClaims](token, key, ParseOptions{
		expected_issuer:  'test-issuer'
		expected_subject: 'user-1'
	})!

	assert tok.claims.user_id == 42
	assert tok.claims.role == 'admin'
	assert tok.claims.sub or { '' } == 'user-1'
	assert tok.footer == 'kid-1'.bytes()
	assert tok.raw == token
}

fn test_public_round_trip() ! {
	public_key, private_key := ed25519.generate_key()!
	claims := SessionClaims{
		StandardClaims: StandardClaims{
			sub: 'user-2'
			exp: time.now().unix() + 3600
		}
		user_id:        7
		role:           'reader'
	}
	token := sign_public(claims, private_key, SignOptions{
		footer: 'key-2026'.bytes()
	})!
	assert token.starts_with('v2.public.')

	tok := parse_public[SessionClaims](token, public_key, ParseOptions{})!
	assert tok.claims.user_id == 7
	assert tok.claims.sub or { '' } == 'user-2'
	assert tok.footer == 'key-2026'.bytes()

	wrong_public_key, _ := ed25519.generate_key()!
	if _ := parse_public[SessionClaims](token, wrong_public_key, ParseOptions{}) {
		assert false, 'verified with the wrong public key'
	} else {
		assert err.msg().contains('signature verification failed')
	}
}

fn test_local_nonce_is_fresh() ! {
	key := []u8{len: local_key_size}
	message := 'same message'.bytes()
	first := encrypt_local(message, key, []u8{})!
	second := encrypt_local(message, key, []u8{})!
	assert first != second
}

fn test_local_tampering_rejected() ! {
	key := []u8{len: local_key_size, init: 3}
	token := encrypt_local('hello'.bytes(), key, 'footer'.bytes())!
	parts := token.split('.')

	mut payload := base64.url_decode(parts[2])
	payload[nonce_size] = payload[nonce_size] ^ 1
	tampered_payload := '${parts[0]}.${parts[1]}.${base64.url_encode(payload)}.${parts[3]}'
	if _ := decrypt_local(tampered_payload, key) {
		assert false, 'decrypted a tampered ciphertext'
	} else {
		assert err.msg().contains('decryption failed')
	}

	mut footer := base64.url_decode(parts[3])
	footer[0] = footer[0] ^ 1
	tampered_footer := '${parts[0]}.${parts[1]}.${parts[2]}.${base64.url_encode(footer)}'
	if _ := decrypt_local(tampered_footer, key) {
		assert false, 'decrypted with a tampered footer'
	} else {
		assert err.msg().contains('decryption failed')
	}

	wrong_key := []u8{len: local_key_size, init: 4}
	if _ := decrypt_local(token, wrong_key) {
		assert false, 'decrypted with the wrong key'
	} else {
		assert err.msg().contains('decryption failed')
	}
}

fn test_public_tampering_rejected() ! {
	public_key, private_key := ed25519.generate_key()!
	token := sign_public_raw('hello'.bytes(), private_key, []u8{})!
	parts := token.split('.')

	mut payload := base64.url_decode(parts[2])
	payload[0] = payload[0] ^ 1
	tampered := '${parts[0]}.${parts[1]}.${base64.url_encode(payload)}'
	if _ := verify_public(tampered, public_key) {
		assert false, 'verified a tampered signature'
	} else {
		assert err.msg().contains('signature verification failed')
	}

	with_footer := sign_public_raw('hello'.bytes(), private_key, 'footer'.bytes())!
	footer_parts := with_footer.split('.')
	mut footer := base64.url_decode(footer_parts[3])
	footer[0] = footer[0] ^ 1
	tampered_footer := '${footer_parts[0]}.${footer_parts[1]}.${footer_parts[2]}.${base64.url_encode(footer)}'
	if _ := verify_public(tampered_footer, public_key) {
		assert false, 'verified a tampered footer'
	} else {
		assert err.msg().contains('signature verification failed')
	}

	wrong_public_key, _ := ed25519.generate_key()!
	if _ := verify_public(token, wrong_public_key) {
		assert false, 'verified with the wrong public key'
	} else {
		assert err.msg().contains('signature verification failed')
	}
}

fn test_expiry_and_not_before() ! {
	key := []u8{len: local_key_size}
	now := time.now().unix()

	expired := sign_local(StandardClaims{
		sub: 'old'
		exp: now - 100
	}, key, SignOptions{})!
	if _ := parse_local[StandardClaims](expired, key, ParseOptions{
		current_time: now
	}) {
		assert false, 'accepted an expired token'
	} else {
		assert err.msg().contains('expired')
	}
	expired_tok := parse_local[StandardClaims](expired, key, ParseOptions{
		current_time: now
		validate_exp: false
	})!
	assert expired_tok.claims.sub or { '' } == 'old'
	leeway_tok := parse_local[StandardClaims](expired, key, ParseOptions{
		current_time: now
		leeway:       200
	})!
	assert leeway_tok.claims.sub or { '' } == 'old'

	future := sign_local(StandardClaims{
		sub: 'future'
		nbf: now + 500
	}, key, SignOptions{})!
	if _ := parse_local[StandardClaims](future, key, ParseOptions{
		current_time: now
	}) {
		assert false, 'accepted a token that is not valid yet'
	} else {
		assert err.msg().contains('not valid yet')
	}
	future_tok := parse_local[StandardClaims](future, key, ParseOptions{
		current_time: now
		validate_nbf: false
	})!
	assert future_tok.claims.sub or { '' } == 'future'
}

fn test_expected_claims() ! {
	key := []u8{len: local_key_size}
	token := sign_local(StandardClaims{
		iss: 'issuer-a'
		aud: 'audience-a'
		sub: 'subject-a'
	}, key, SignOptions{})!

	if _ := parse_local[StandardClaims](token, key, ParseOptions{ expected_issuer: 'issuer-b' }) {
		assert false, 'accepted the wrong issuer'
	} else {
		assert err.msg().contains('issuer mismatch')
	}
	if _ := parse_local[StandardClaims](token, key, ParseOptions{ expected_audience: 'audience-b' }) {
		assert false, 'accepted the wrong audience'
	} else {
		assert err.msg().contains('audience mismatch')
	}
	if _ := parse_local[StandardClaims](token, key, ParseOptions{ expected_subject: 'subject-b' }) {
		assert false, 'accepted the wrong subject'
	} else {
		assert err.msg().contains('subject mismatch')
	}
	if _ := parse_local[StandardClaims](token, key, ParseOptions{ leeway: -1 }) {
		assert false, 'accepted a negative leeway'
	} else {
		assert err.msg().contains('leeway must be nonnegative')
	}
}

fn test_fixed_header_rejects_other_versions_and_purposes() ! {
	key := []u8{len: local_key_size}
	local_token := encrypt_local('payload'.bytes(), key, []u8{})!
	public_key, _ := ed25519.generate_key()!

	if _ := verify_public(local_token, public_key) {
		assert false, 'verified a v2.local token as v2.public'
	} else {
		assert err.msg().contains('expected header "v2.public."')
	}

	for header in ['v1.local.', 'v3.local.', 'v4.local.', 'v2.secret.'] {
		other := header + local_token.after('v2.local.')
		if _ := decrypt_local(other, key) {
			assert false, 'accepted token with header ${header}'
		} else {
			assert err.msg().contains('expected header "v2.local."')
		}
	}

	// The purpose is chosen by the called function, never by the token.
	public_token := sign_public_raw('payload'.bytes(), ed25519.new_key_from_seed([]u8{len: ed25519.seed_size}), []u8{})!
	if _ := decrypt_local(public_token, key) {
		assert false, 'decrypted a v2.public token as v2.local'
	}
}

fn test_malformed_tokens_rejected() ! {
	key := []u8{len: local_key_size}
	public_key, _ := ed25519.generate_key()!

	for token in ['', 'v2.local', 'v2.local.', 'v2.local..', 'v2.local.payload.'] {
		if _ := decrypt_local(token, key) {
			assert false, 'accepted malformed token "${token}"'
		}
	}

	// A v2.public payload without a full signature must not be accepted.
	short := 'v2.public.${base64.url_encode('{}'.bytes())}'
	if _ := verify_public(short, public_key) {
		assert false, 'verified a payload without a signature'
	} else {
		assert err.msg().contains('too short')
	}

	// Padded, foreign and noncanonical base64url segments are rejected.
	valid := encrypt_local('x'.bytes(), key, []u8{})!
	parts := valid.split('.')
	for segment in ['${parts[2]}==', '${parts[2]}!', 'AR'] {
		if _ := decrypt_local('${parts[0]}.${parts[1]}.${segment}', key) {
			assert false, 'accepted invalid base64url segment "${segment}"'
		} else {
			assert err.msg().contains('base64url')
		}
	}
}

fn test_invalid_claims_rejected() ! {
	key := []u8{len: local_key_size}
	for payload in [
		'not json',
		'{"exp":null}',
		'{"exp":1,"exp":2}',
		'{"exp":1.5}',
		'{"sub":1}',
		'{"nbf":"tomorrow"}',
	] {
		token := encrypt_local(payload.bytes(), key, []u8{})!
		for validate_times in [true, false] {
			if _ := parse_local[StandardClaims](token, key, ParseOptions{
				current_time: 200
				validate_exp: validate_times
				validate_nbf: validate_times
			}) {
				assert false, 'accepted invalid claims: ${payload}'
			}
		}
	}
}

fn test_custom_claims_with_rfc3339_timestamps() ! {
	key := []u8{len: local_key_size}
	token := encrypt_local('{"sub":"user","exp":"2030-01-01T00:00:00+00:00"}'.bytes(), key, []u8{})!

	// StandardClaims uses Unix seconds and rejects the RFC 3339 string ...
	if _ := parse_local[StandardClaims](token, key, ParseOptions{ validate_exp: false }) {
		assert false, 'decoded an RFC 3339 timestamp into StandardClaims'
	}
	// ... while a custom claims struct can model it explicitly.
	tok := parse_local[map[string]string](token, key, ParseOptions{ current_time: 0 })!
	assert tok.claims['sub'] == 'user'
	assert tok.claims['exp'] == '2030-01-01T00:00:00+00:00'
}

fn test_key_lengths_validated() ! {
	if _ := encrypt_local('x'.bytes(), []u8{len: 16}, []u8{}) {
		assert false, 'accepted a short local key'
	} else {
		assert err.msg().contains('key must be 32 bytes')
	}
	if _ := decrypt_local('v2.local.AAAA', []u8{len: 16}) {
		assert false, 'accepted a short local key'
	}
	if _ := sign_public_raw('x'.bytes(), []u8{len: 32}, []u8{}) {
		assert false, 'accepted a short private key'
	} else {
		assert err.msg().contains('private key must be 64 bytes')
	}
	if _ := verify_public('v2.public.AAAA', []u8{len: 31}) {
		assert false, 'accepted a short public key'
	} else {
		assert err.msg().contains('public key must be 32 bytes')
	}
}

// V2Vector is one entry of the official PASETO v2 test-vector file.
struct V2Vector {
	name               string
	expect_fail        bool @[json: 'expect-fail']
	nonce              ?string
	key                ?string
	token              string
	payload            ?string
	footer             string
	implicit_assertion string  @[json: 'implicit-assertion']
	public_key         ?string @[json: 'public-key']
	secret_key         ?string @[json: 'secret-key']
}

// V2VectorFile is the official PASETO v2 test-vector file.
struct V2VectorFile {
	name  string
	tests []V2Vector
}

fn load_v2_vectors() !V2VectorFile {
	path := os.join_path(os.dir(@FILE), 'testdata', 'v2.json')
	return json2.decode[V2VectorFile](os.read_file(path)!)
}

fn test_official_v2_vectors() ! {
	vectors := load_v2_vectors()!
	assert vectors.tests.len == 15
	for vector in vectors.tests {
		// implicit-assertion is a v3/v4 feature. v2 has no implicit assertions,
		// so the field is deliberately discarded here; its values are either
		// "discarded-anyway" or only meaningful to other protocol versions.
		if vector.token.starts_with('v2.local.') {
			check_local_vector(vector)!
		} else if vector.token.starts_with('v2.public.') {
			check_public_vector(vector)!
		} else {
			// 2-F-3 is a v1.local token: the fixed v2 header must reject it.
			key := hex.decode(vector.key or { '' })!
			if _ := decrypt_local(vector.token, key) {
				assert false, '${vector.name}: accepted a non-v2 token'
			} else {
				assert err.msg().contains('expected header "v2.local."')
			}
		}
	}
}

fn check_local_vector(vector V2Vector) ! {
	if vector.expect_fail {
		if key := vector.key {
			if _ := decrypt_local(vector.token, hex.decode(key)!) {
				assert false, '${vector.name}: expected decryption to fail'
			}
		} else {
			// 2-F-1 supplies public keys only. It must fail both as a local
			// token (wrong key) and as a public token (wrong purpose).
			public_key := hex.decode(vector.public_key or { '' })!
			if _ := verify_public(vector.token, public_key) {
				assert false, '${vector.name}: expected public verification to fail'
			}
			if _ := decrypt_local(vector.token, []u8{len: local_key_size}) {
				assert false, '${vector.name}: expected decryption to fail'
			}
		}
		return
	}
	key := hex.decode(vector.key or { panic('${vector.name}: missing key') })!
	expected_payload := (vector.payload or { '' }).bytes()
	expected_footer := vector.footer.bytes()

	raw := decrypt_local(vector.token, key)!
	assert raw.payload == expected_payload, '${vector.name}: payload mismatch'
	assert raw.footer == expected_footer, '${vector.name}: footer mismatch'

	// Re-encrypt deterministically. The vector "nonce" is the random seed that
	// the v2 spec hashes with BLAKE2b over the message; deriving it again must
	// reproduce the token byte for byte.
	seed := hex.decode(vector.nonce or { panic('${vector.name}: missing nonce') })!
	nonce := derive_nonce(raw.payload, seed)!
	rebuilt := encrypt_local_with_nonce(raw.payload, key, expected_footer, nonce)!
	assert rebuilt == vector.token, '${vector.name}: re-encryption mismatch'
}

fn check_public_vector(vector V2Vector) ! {
	public_key := if encoded := vector.public_key {
		hex.decode(encoded)!
	} else {
		// 2-F-2 provides no keys: an expect-fail token must not verify with any key.
		[]u8{len: ed25519.public_key_size}
	}
	if vector.expect_fail {
		if _ := verify_public(vector.token, public_key) {
			assert false, '${vector.name}: expected verification to fail'
		}
		return
	}
	expected_payload := (vector.payload or { '' }).bytes()
	expected_footer := vector.footer.bytes()

	raw := verify_public(vector.token, public_key)!
	assert raw.payload == expected_payload, '${vector.name}: payload mismatch'
	assert raw.footer == expected_footer, '${vector.name}: footer mismatch'

	// Ed25519 signatures are deterministic, so signing must reproduce the token.
	secret_key := hex.decode(vector.secret_key or { panic('${vector.name}: missing secret key') })!
	rebuilt := sign_public_raw(raw.payload, secret_key, expected_footer)!
	assert rebuilt == vector.token, '${vector.name}: re-signing mismatch'
}
