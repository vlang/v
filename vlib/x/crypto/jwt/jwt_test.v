module jwt

import crypto.hmac
import crypto.sha256
import encoding.base64
import encoding.hex
import time

// RFC 8032 section 7.1, tests 1 and 2. V stores the seed followed by the public key.
const ed25519_seed_hex = '9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60'
const ed25519_public_hex = 'd75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a'
const other_ed25519_public_hex = '3d4017c3e843895a92b70aa74d1b7ebc9c982ccf2ec4968cc0cd55f12af4660c'

struct CustomUserClaims {
	StandardClaims
pub mut:
	user_id int
	role    string
}

fn test_hs256_sign_and_verify() {
	secret := 'my-super-secret-key-12345'
	claims := StandardClaims{
		sub: '1234567890'
		iss: 'vlang-test'
		exp: time.now().unix() + 3600
	}

	tok_str := sign_with_secret(claims, secret, SignOptions{ algorithm: .hs256 })!
	assert tok_str.split('.').len == 3

	tok := verify_with_secret[StandardClaims](tok_str, secret, VerifyOptions{
		algorithm:        .hs256
		expected_issuer:  'vlang-test'
		expected_subject: '1234567890'
	})!

	assert tok.header.alg == 'HS256'
	assert tok.header.typ == 'JWT'
	assert tok.claims.sub or { '' } == '1234567890'
	assert tok.claims.iss or { '' } == 'vlang-test'
	assert tok.claims.is_valid_at(time.now().unix())
}

fn test_hs384_sign_and_verify() {
	secret := 'my-hs384-secret-key'
	claims := StandardClaims{
		sub: 'alice'
		exp: time.now().unix() + 1800
	}

	tok_str := sign_with_secret(claims, secret, SignOptions{ algorithm: .hs384 })!
	tok := verify_with_secret[StandardClaims](tok_str, secret, VerifyOptions{
		algorithm: .hs384
	})!

	assert tok.header.alg == 'HS384'
	assert tok.claims.sub or { '' } == 'alice'
}

fn test_hs512_sign_and_verify() {
	secret := 'my-hs512-secret-key'
	claims := StandardClaims{
		sub: 'bob'
		exp: time.now().unix() + 1800
	}

	tok_str := sign_with_secret(claims, secret, SignOptions{ algorithm: .hs512 })!
	tok := verify_with_secret[StandardClaims](tok_str, secret, VerifyOptions{
		algorithm: .hs512
	})!

	assert tok.header.alg == 'HS512'
	assert tok.claims.sub or { '' } == 'bob'
}

fn test_eddsa_sign_and_verify() {
	pubkey := hex.decode(ed25519_public_hex)!
	privkey := hex.decode(ed25519_seed_hex + ed25519_public_hex)!
	claims := StandardClaims{
		sub: 'charlie'
		iss: 'auth-server'
		exp: time.now().unix() + 600
	}

	tok_str := sign(claims, privkey, SignOptions{ algorithm: .eddsa, kid: 'ed25519-key-1' })!

	// Verify header inspectability
	hdr := decode_header(tok_str)!
	assert hdr.alg == 'EdDSA'
	assert hdr.kid or { '' } == 'ed25519-key-1'

	// Verify with public key
	tok := verify[StandardClaims](tok_str, pubkey, VerifyOptions{
		algorithm:       .eddsa
		expected_issuer: 'auth-server'
	})!

	assert tok.header.alg == 'EdDSA'
	assert tok.claims.sub or { '' } == 'charlie'

	// Verification with wrong public key should fail
	wrong_pubkey := hex.decode(other_ed25519_public_hex)!
	if _ := verify[StandardClaims](tok_str, wrong_pubkey, VerifyOptions{ algorithm: .eddsa }) {
		assert false
	} else {
		assert true
	}
}

fn test_custom_claims_struct() {
	secret := 'custom-claims-secret'
	now := time.now().unix()
	claims := CustomUserClaims{
		StandardClaims: StandardClaims{
			sub: 'user-42'
			iss: 'admin-portal'
			exp: now + 3600
		}
		user_id:        42
		role:           'admin'
	}

	tok_str := sign_with_secret(claims, secret, SignOptions{})!
	tok := verify_with_secret[CustomUserClaims](tok_str, secret, VerifyOptions{
		algorithm:       .hs256
		expected_issuer: 'admin-portal'
	})!

	assert tok.claims.user_id == 42
	assert tok.claims.role == 'admin'
	assert tok.claims.sub or { '' } == 'user-42'
}

fn test_map_claims() {
	secret := 'map-claims-secret'
	claims := {
		'sub':  'service-worker'
		'role': 'worker'
	}

	tok_str := sign_with_secret(claims, secret, SignOptions{})!
	tok := verify_with_secret[map[string]string](tok_str, secret, VerifyOptions{ algorithm: .hs256 })!

	assert tok.claims['sub'] == 'service-worker'
	assert tok.claims['role'] == 'worker'
}

fn test_expiration_validation() {
	secret := 'exp-secret'
	now := time.now().unix()
	expired_claims := StandardClaims{
		sub: 'expired-user'
		exp: now - 100 // expired 100 seconds ago
	}

	tok_str := sign_with_secret(expired_claims, secret, SignOptions{})!

	// Default validation should reject expired token
	if _ := verify_with_secret[StandardClaims](tok_str, secret, VerifyOptions{
		algorithm:    .hs256
		current_time: now
	}) {
		assert false
	} else {
		assert err.msg().contains('token has expired')
	}

	// With validate_exp = false, it should succeed
	tok := verify_with_secret[StandardClaims](tok_str, secret, VerifyOptions{
		algorithm:    .hs256
		validate_exp: false
	})!
	assert tok.claims.sub or { '' } == 'expired-user'
}

fn test_not_before_validation() {
	secret := 'nbf-secret'
	now := time.now().unix()
	future_claims := StandardClaims{
		sub: 'future-user'
		nbf: now + 500 // valid in 500 seconds
	}

	tok_str := sign_with_secret(future_claims, secret, SignOptions{})!

	// Default validation should reject premature token
	if _ := verify_with_secret[StandardClaims](tok_str, secret, VerifyOptions{
		algorithm:    .hs256
		current_time: now
	}) {
		assert false
	} else {
		assert err.msg().contains('not valid yet')
	}

	// With validate_nbf = false, it should succeed
	tok := verify_with_secret[StandardClaims](tok_str, secret, VerifyOptions{
		algorithm:    .hs256
		validate_nbf: false
	})!
	assert tok.claims.sub or { '' } == 'future-user'
}

fn test_leeway() {
	secret := 'leeway-secret'
	now := time.now().unix()
	expired_claims := StandardClaims{
		sub: 'clock-skew-user'
		exp: now - 5 // expired 5 seconds ago
	}

	tok_str := sign_with_secret(expired_claims, secret, SignOptions{})!

	// Without leeway, it fails
	if _ := verify_with_secret[StandardClaims](tok_str, secret, VerifyOptions{
		algorithm:    .hs256
		current_time: now
		leeway:       0
	}) {
		assert false
	} else {
		assert true
	}

	// With 10 seconds leeway, it passes
	tok := verify_with_secret[StandardClaims](tok_str, secret, VerifyOptions{
		algorithm:    .hs256
		current_time: now
		leeway:       10
	})!
	assert tok.claims.sub or { '' } == 'clock-skew-user'
}

fn test_tampered_token_fails() {
	secret := 'tamper-secret'
	claims := StandardClaims{
		sub: 'legit-user'
	}
	tok_str := sign_with_secret(claims, secret, SignOptions{})!
	parts := tok_str.split('.')

	// Tamper payload
	tampered_tok := '${parts[0]}.eyabc.${parts[2]}'
	if _ := verify_with_secret[StandardClaims](tampered_tok, secret, VerifyOptions{ algorithm: .hs256 }) {
		assert false
	} else {
		assert true
	}
}

fn test_wrong_secret_fails() {
	claims := StandardClaims{
		sub: 'user'
	}
	tok_str := sign_with_secret(claims, 'correct-secret', SignOptions{})!

	if _ := verify_with_secret[StandardClaims](tok_str, 'wrong-secret', VerifyOptions{ algorithm: .hs256 }) {
		assert false
	} else {
		assert err.msg().contains('invalid token signature')
	}
}

fn test_algorithm_mismatch_fails() {
	secret := 'mismatch-secret'
	claims := StandardClaims{
		sub: 'user'
	}
	// Signed with HS256
	tok_str := sign_with_secret(claims, secret, SignOptions{ algorithm: .hs256 })!

	// Verifier insists on HS512
	if _ := verify_with_secret[StandardClaims](tok_str, secret, VerifyOptions{
		algorithm: .hs512
	}) {
		assert false
	} else {
		assert err.msg().contains('algorithm mismatch')
	}
}

fn test_decode_without_verify() {
	claims := StandardClaims{
		sub: 'inspect-me'
		iss: 'issuer-abc'
	}
	tok_str := sign_with_secret(claims, 'some-key', SignOptions{ kid: 'key-42' })!

	tok := decode[StandardClaims](tok_str)!
	assert tok.header.kid or { '' } == 'key-42'
	assert tok.claims.sub or { '' } == 'inspect-me'
	assert tok.claims.iss or { '' } == 'issuer-abc'
}

fn test_rfc7515_vector() {
	// RFC 7515 Appendix A.1
	key := base64.url_decode('AyM1SysPpbyDfgZld3umj1qzKObwVMkoqQ-EstJQLr_T-1qS0gZH75aKtMN3Yj0iPS4hcgUuTwjAzZr1Z9CAow')
	rfc_token := 'eyJ0eXAiOiJKV1QiLA0KICJhbGciOiJIUzI1NiJ9.eyJpc3MiOiJqb2UiLA0KICJleHAiOjEzMDA4MTkzODAsDQogImh0dHA6Ly9leGFtcGxlLmNvbS9pc19yb290Ijp0cnVlfQ.dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk'

	hdr, payload := decode_raw(rfc_token)!
	assert hdr.alg == 'HS256'
	assert hdr.typ == 'JWT'

	verified_payload := verify_raw(rfc_token, key, VerifyOptions{
		algorithm:    .hs256
		validate_exp: false
	})!
	assert verified_payload == payload
}

fn test_eddsa_verification_rejects_hmac_with_public_key() {
	pubkey := hex.decode(ed25519_public_hex)!
	for algorithm in [Algorithm.hs256, .hs384, .hs512] {
		// An attacker knows the public key and can use it as an HMAC secret.
		forged := sign(StandardClaims{ sub: 'admin' }, pubkey, SignOptions{
			algorithm: algorithm
		})!
		if _ := verify_raw(forged, pubkey, VerifyOptions{ algorithm: .eddsa }) {
			assert false, 'accepted ${algorithm} token with an Ed25519 verification key'
		} else {
			assert err.msg().contains('algorithm mismatch')
		}
		if _ := verify[StandardClaims](forged, pubkey, VerifyOptions{ algorithm: .eddsa }) {
			assert false, 'accepted ${algorithm} token with an Ed25519 verification key'
		} else {
			assert err.msg().contains('algorithm mismatch')
		}
	}
}

fn test_invalid_registered_claims_are_rejected() {
	key := 'claims-secret'.bytes()
	for payload in [
		'not json',
		'{"exp":1.5}',
		'{"exp":1,"iat":"not-a-date"}',
		'{"exp":1,"nbf":9223372036854775808}',
		'{"exp":1,"iat":9223372036854775808}',
		'{"nbf":1000,"exp":9223372036854775808}',
	] {
		token := sign_raw(Header{}, payload, key)!
		for validate_times in [true, false] {
			if _ := verify_raw(token, key, VerifyOptions{
				algorithm:    .hs256
				current_time: 200
				validate_exp: validate_times
				validate_nbf: validate_times
			}) {
				assert false, 'accepted invalid registered claims: ${payload}'
			} else {
				assert err.msg().starts_with('invalid JWT claims:')
			}
		}
	}
}

fn payload_of(token string) string {
	_, payload := decode_raw(token) or { panic(err) }
	return payload
}

// StandardClaims.aud reads both forms of RFC 7519 §4.1.3, and writes a single
// recipient as a string.
fn test_standard_claims_audience() {
	options := VerifyOptions{
		algorithm: .hs256
	}
	one := sign_with_secret(StandardClaims{ aud: Audience.new('api') }, 'secret', SignOptions{})!
	assert payload_of(one).contains('"aud":"api"')
	got := verify_with_secret[StandardClaims](one, 'secret', options)!
	assert got.claims.aud or { Audience{} }.values == ['api']
	many := sign_with_secret(StandardClaims{ aud: Audience.new('account', 'api') }, 'secret', SignOptions{})!
	assert payload_of(many).contains('"aud":["account","api"]')
	got_many := verify_with_secret[StandardClaims](many, 'secret', VerifyOptions{
		...options
		expected_audience: 'api'
	})!
	audience := got_many.claims.aud or { Audience{} }
	assert audience.values == ['account', 'api']
	assert audience.contains('account') && !audience.contains('other')
	absent := sign_with_secret(StandardClaims{ sub: 'x' }, 'secret', SignOptions{})!
	assert !payload_of(absent).contains('aud')
	assert verify_with_secret[StandardClaims](absent, 'secret', options)!.claims.aud == none
}

fn test_decode_rejects_invalid_audiences() {
	for aud in ['1', '["api",2]', '{}', 'null'] {
		token := '${base64.url_encode('{"alg":"HS256"}'.bytes())}.${base64.url_encode('{"aud":${aud}}'.bytes())}.c2ln'
		if _ := decode[StandardClaims](token) {
			assert false, 'decoded the audience ${aud}'
		}
	}
}

fn signed_security_token(header string, payload string) string {
	input := '${base64.url_encode(header.bytes())}.${base64.url_encode(payload.bytes())}'
	signature := hmac.new('secret'.bytes(), input.bytes(), sha256.sum, sha256.block_size)
	return '${input}.${base64.url_encode(signature)}'
}

fn test_security_rejects_invalid_claims_and_headers() {
	for payload in ['{"exp":"200"}', '{"exp":true}', '{"exp":1.5}', 'null', '[]', '{"iss":123}',
		'{"aud":[1]}', '{"aud":["service",null]}', '{"aud":{}}', '{"aud":123}', '{"exp":null}',
		'{"nbf":null}', '{"aud":null}', '{"exp":1,"exp":200}', r'{"exp":1,"\u0065xp":200}',
		'{"sub":"user"} {}', '{"sub":"user"} trailing'] {
		token := signed_security_token('{"alg":"HS256"}', payload)
		if _ := verify_raw(token, 'secret'.bytes(), VerifyOptions{ algorithm: .hs256, current_time: 100 }) {
			assert false, 'accepted invalid claims: ${payload}'
		}
	}
	for header in ['{}', '{"alg":null}', '{"alg":123}', '{"alg":"none"}',
		'{"alg":"HS256","crit":["custom"],"custom":true}', '{"alg":"HS256","b64":false}',
		'{"alg":"HS256","b64":true}', '{"alg":"HS512","alg":"HS256"}',
		r'{"alg":"HS512","\u0061lg":"HS256"}', '{"alg":"HS256"} {}'] {
		token := signed_security_token(header, '{}')
		if _ := verify_raw(token, 'secret'.bytes(), VerifyOptions{ algorithm: .hs256 }) {
			assert false, 'accepted invalid header: ${header}'
		}
	}
}

// RFC 7519 §4.1.3 allows the audience as a string or an array of strings; an
// expected audience must be one of them.
fn test_security_audience_arrays() {
	token := signed_security_token('{"alg":"HS256"}', '{"aud":["account","service"]}')
	verify_raw(token, 'secret'.bytes(), VerifyOptions{ algorithm: .hs256 })!
	verify_raw(token, 'secret'.bytes(), VerifyOptions{
		algorithm:         .hs256
		expected_audience: 'service'
	})!
	if _ := verify_raw(token, 'secret'.bytes(), VerifyOptions{
		algorithm:         .hs256
		expected_audience: 'other'
	})
	{
		assert false, 'accepted a token for other audiences'
	}
	empty := signed_security_token('{"alg":"HS256"}', '{"aud":[]}')
	if _ := verify_raw(empty, 'secret'.bytes(), VerifyOptions{
		algorithm:         .hs256
		expected_audience: 'service'
	})
	{
		assert false, 'accepted an empty audience array'
	}
}

fn test_security_rejects_noncanonical_base64url_segments() {
	token := signed_security_token('{"alg":"HS256"}', '{}')
	parts := token.split('.')
	for segment in 0 .. 3 {
		mut changed := parts.clone()
		changed[segment] += '='
		if _ := verify_raw(changed.join('.'), 'secret'.bytes(), VerifyOptions{ algorithm: .hs256 }) {
			assert false, 'accepted padded segment ${segment}'
		}
	}
	for malformed in ['', 'A', 'AA=', 'AA+', 'AA/', 'AA\n', 'AB'] {
		if _ := decode_segment(malformed) {
			assert false, 'accepted malformed segment ${malformed}'
		}
	}
}

fn test_security_leeway_does_not_overflow() {
	maximum := i64(9223372036854775807)
	minimum := i64(-9223372036854775807) - 1
	for entry in [StandardClaims{ exp: minimum }, StandardClaims{ nbf: maximum }] {
		token := sign_with_secret(entry, 'secret', SignOptions{})!
		now := if entry.exp != none { maximum } else { minimum }
		if _ := verify_raw(token, 'secret'.bytes(), VerifyOptions{
			algorithm:    .hs256
			current_time: now
			leeway:       maximum
		}) {
			assert false, 'overflow bypassed a timestamp bound'
		}
	}
	token := sign_with_secret(StandardClaims{ exp: maximum }, 'secret', SignOptions{})!
	assert verify_raw(token, 'secret'.bytes(), VerifyOptions{
		algorithm:    .hs256
		current_time: maximum
		leeway:       1
	})!.len > 0
	if _ := verify_raw(token, 'secret'.bytes(), VerifyOptions{ algorithm: .hs256, leeway: -1 }) {
		assert false, 'negative leeway accepted'
	}
}
