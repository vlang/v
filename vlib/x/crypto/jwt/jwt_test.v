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

fn test_rs256_sign_and_verify() {
	priv_pem := r"-----BEGIN RSA PRIVATE KEY-----
MIIEowIBAAKCAQEAz94vGjx8XQvlIbesc3gZnH8wVbakxLv9eujqz6yYavtiWTG6
//AeYJvktEwFlMJO22YI0TQK+/HasAuGMXvT7bMxFeFTlCYS/Q8QGZoPtx0apYvb
w0cvIxvrAVFReykl9SuGc5YxsT+Ep98a4SKw0HOGLDHAqaTqWVENvsk6ZZVE+l/q
iDODPfBh18TEbiIvi3tGNMMT/GUERrKFH9PlXOBp95oPgbEiSK/xHlStG9yx371F
QP1SF0gIIsRUIsVJXGN83SoSNh8uiXIgklVhFC4t7ANbVpjUtpvbyVd5Z/PqyAXY
siW1wsdP0wVtMZOm0An7M8gnDFJN+JOis68jhQIDAQABAoIBAALs4aUELX94hhV6
F1m0QRWd1QLOMRxs3tpzdUm0TpxqBEGbSXWGBHXS/wSqJNJdBHoVW56brzBJ5r94
5T8ROvOXhLA5PXfFkplwGrrMtPFPqtfVYFbe5UltTUEPMWipaBWlGRCYXQOqQ3lc
H1QEYBBwh8NbqEmOGH3NF7a6VnGM6G8z6TXZz8xKxPBCHE/XlSVWkl7+0z1PYX1z
QitSscMU66LJAv+oVeHEESE0jRiPs3fnU2Qu8BpQ8OihzI6xB7QbQXn8IbG0KN9A
k4lY9DZnvkEND9GAgrqEFKrs34696jqlv1mgv12gEAQkuOKUfdUz49Ldc8c7AfdH
HKNJJUMCgYEA6Yy3sJoCE79fgec+Db2N0gwAypJJw8zTT2rWxtYwAZWwToVJUKlk
as6sGRgZJ0yVbgfZbgI9MKTTSd4wqHKnCL8TERvg7QwC5zSTJGIx3k247q9fic6i
e+IX7b7fMwfUqxFb3RiMVFpWTjACEtLc7VwxRgL6rGFHkMkpueOPrW8CgYEA49l6
s6BbchMg+qJEN4WO5obpkAuBmlBtba6Z+3fyzmJhZfGmYR58pD2ojaTlJL21j9cA
4C4k1fYtWJpCdR70QgUbk6+E6UF3d1HN6vjn0ToazJp0AI+ddildb5Row3+bFF41
vQsRtSE1u/5Zh5XDBF6UHRiwUpedvUzeplYb7EsCgYAfnAIIju+VCKO+izOk3HDj
auh4glAlhgVbjFRBWR/qNv5Dwlpn5mVG5233f4F4Bi97UuiksPzjJovKRZ5ETjA5
SNMlz6Yjryp9bGo11Gx3cAGFnIrLtgHbzn/6l4jR+U9ZT+IlDHuBtzBTKMA/F/b6
0S2CEkknJ4tuFyvkkt4RVQKBgQCp/3xmAvHXheAoP+NHzZVV+DjRKVSUTwemOwxW
LCNzysFCr25krbtvSzW0IOB6bjTF0jOsD6GaJeelYMrO2b6Cd48gvGcdJaQ92UIa
24USfRi7qU19kal5HNnCw2b63f1V0AimOFkI3HNcBSTFXX64htxZbS85IDgnoe/J
CRwiSwKBgAMRI9w7///HyH7rS3khSxTolPkZp8qQ4W2t5Xr3tFPTkyFBHB0Ppfz4
A/K/QSBrsbMJjpu440yQ8ux4cKs/03BWxFHtvH+0/35Tciel26g8fyjvtXxk0z0Y
k69h4VOTYpdFKBpNEvaLNA3NhTzf3aJEZwks/5/LkoiwXzSN8dKn
-----END RSA PRIVATE KEY-----"
	pub_pem := r"-----BEGIN RSA PUBLIC KEY-----
MIIBCgKCAQEAz94vGjx8XQvlIbesc3gZnH8wVbakxLv9eujqz6yYavtiWTG6//Ae
YJvktEwFlMJO22YI0TQK+/HasAuGMXvT7bMxFeFTlCYS/Q8QGZoPtx0apYvbw0cv
IxvrAVFReykl9SuGc5YxsT+Ep98a4SKw0HOGLDHAqaTqWVENvsk6ZZVE+l/qiDOD
PfBh18TEbiIvi3tGNMMT/GUERrKFH9PlXOBp95oPgbEiSK/xHlStG9yx371FQP1S
F0gIIsRUIsVJXGN83SoSNh8uiXIgklVhFC4t7ANbVpjUtpvbyVd5Z/PqyAXYsiW1
wsdP0wVtMZOm0An7M8gnDFJN+JOis68jhQIDAQAB
-----END RSA PUBLIC KEY-----"
	claims := StandardClaims{
		sub: 'alice'
		iss: 'auth-server'
		exp: time.now().unix() + 600
	}
	tok_str := sign_with_secret(claims, priv_pem, SignOptions{ algorithm: .rs256 })!
	hdr := decode_header(tok_str)!
	assert hdr.alg == 'RS256'
	tok := verify_with_secret[StandardClaims](tok_str, pub_pem, VerifyOptions{
		algorithm:       .rs256
		expected_issuer: 'auth-server'
	})!
	assert tok.claims.sub or { '' } == 'alice'

	if _ := verify_with_secret[StandardClaims](tok_str, priv_pem, VerifyOptions{ algorithm: .rs256 }) {
		assert false
	} else {
		assert true
	}
}

fn test_rs256_rejects_non_rsa_key() {
	priv_pem := r"-----BEGIN RSA PRIVATE KEY-----
MIIEowIBAAKCAQEAz94vGjx8XQvlIbesc3gZnH8wVbakxLv9eujqz6yYavtiWTG6
//AeYJvktEwFlMJO22YI0TQK+/HasAuGMXvT7bMxFeFTlCYS/Q8QGZoPtx0apYvb
w0cvIxvrAVFReykl9SuGc5YxsT+Ep98a4SKw0HOGLDHAqaTqWVENvsk6ZZVE+l/q
iDODPfBh18TEbiIvi3tGNMMT/GUERrKFH9PlXOBp95oPgbEiSK/xHlStG9yx371F
QP1SF0gIIsRUIsVJXGN83SoSNh8uiXIgklVhFC4t7ANbVpjUtpvbyVd5Z/PqyAXY
siW1wsdP0wVtMZOm0An7M8gnDFJN+JOis68jhQIDAQABAoIBAALs4aUELX94hhV6
F1m0QRWd1QLOMRxs3tpzdUm0TpxqBEGbSXWGBHXS/wSqJNJdBHoVW56brzBJ5r94
5T8ROvOXhLA5PXfFkplwGrrMtPFPqtfVYFbe5UltTUEPMWipaBWlGRCYXQOqQ3lc
H1QEYBBwh8NbqEmOGH3NF7a6VnGM6G8z6TXZz8xKxPBCHE/XlSVWkl7+0z1PYX1z
QitSscMU66LJAv+oVeHEESE0jRiPs3fnU2Qu8BpQ8OihzI6xB7QbQXn8IbG0KN9A
k4lY9DZnvkEND9GAgrqEFKrs34696jqlv1mgv12gEAQkuOKUfdUz49Ldc8c7AfdH
HKNJJUMCgYEA6Yy3sJoCE79fgec+Db2N0gwAypJJw8zTT2rWxtYwAZWwToVJUKlk
as6sGRgZJ0yVbgfZbgI9MKTTSd4wqHKnCL8TERvg7QwC5zSTJGIx3k247q9fic6i
e+IX7b7fMwfUqxFb3RiMVFpWTjACEtLc7VwxRgL6rGFHkMkpueOPrW8CgYEA49l6
s6BbchMg+qJEN4WO5obpkAuBmlBtba6Z+3fyzmJhZfGmYR58pD2ojaTlJL21j9cA
4C4k1fYtWJpCdR70QgUbk6+E6UF3d1HN6vjn0ToazJp0AI+ddildb5Row3+bFF41
vQsRtSE1u/5Zh5XDBF6UHRiwUpedvUzeplYb7EsCgYAfnAIIju+VCKO+izOk3HDj
auh4glAlhgVbjFRBWR/qNv5Dwlpn5mVG5233f4F4Bi97UuiksPzjJovKRZ5ETjA5
SNMlz6Yjryp9bGo11Gx3cAGFnIrLtgHbzn/6l4jR+U9ZT+IlDHuBtzBTKMA/F/b6
0S2CEkknJ4tuFyvkkt4RVQKBgQCp/3xmAvHXheAoP+NHzZVV+DjRKVSUTwemOwxW
LCNzysFCr25krbtvSzW0IOB6bjTF0jOsD6GaJeelYMrO2b6Cd48gvGcdJaQ92UIa
24USfRi7qU19kal5HNnCw2b63f1V0AimOFkI3HNcBSTFXX64htxZbS85IDgnoe/J
CRwiSwKBgAMRI9w7///HyH7rS3khSxTolPkZp8qQ4W2t5Xr3tFPTkyFBHB0Ppfz4
A/K/QSBrsbMJjpu440yQ8ux4cKs/03BWxFHtvH+0/35Tciel26g8fyjvtXxk0z0Y
k69h4VOTYpdFKBpNEvaLNA3NhTzf3aJEZwks/5/LkoiwXzSN8dKn
-----END RSA PRIVATE KEY-----"
	// Valid P-256 public key (the SEC2 base point, SEC 2 §2.7.1) as
	// SubjectPublicKeyInfo PEM: parseable by mbedtls_pk_parse_public_key but
	// not an RSA key, so RS256 verification must refuse it explicitly.
	ec_pub_pem := '-----BEGIN PUBLIC KEY-----\n' + 'MFkwEwYHKoZIzj0CAQYIKoZIzj0DAQcDQgAEaxfR8uEsQkf4vOblY6RA8ncDfYEt6zOg9KE5RdiY\n' + 'wpZP40Li/hp/m47n60p8D54WK84zV2sxXs7LtkBoN79R9Q==\n' + '-----END PUBLIC KEY-----'
	claims := StandardClaims{
		sub: 'alice'
		iss: 'auth-server'
		exp: time.now().unix() + 600
	}
	tok_str := sign_with_secret(claims, priv_pem, SignOptions{ algorithm: .rs256 })!
	if _ := verify_with_secret[StandardClaims](tok_str, ec_pub_pem, VerifyOptions{
		algorithm: .rs256
	}) {
		assert false, 'RS256 verification accepted a non-RSA public key'
	} else {
		assert err.msg().contains('RSA'), 'expected RSA key-type rejection, got: ${err.msg()}'
	}
}

fn test_rs256_rejects_rsa_keys_below_2048_bits() {
	small_priv_pem := r"-----BEGIN RSA PRIVATE KEY-----
MIICXwIBAAKBgQCBrmdFbTz+kFP6FGDvThQG7a2pMnnjV1aU9Jyal5kC0t10x7ZI
dmDutBgcDDsyL2hqwJN+Ndg8zX6aZgfFhQ3ddYt/ENiLmOg4zea/FaRS8vwFLijs
KvZejpg6+mfNv/XLrNsQ6ucddUts3GqygupBQoz8pCF+GsoUIGTDF7lVpQIDAQAB
AoGADAPUnaIZXJySq0DoGkPppxquVFbQ5DdbVkGzoL8a9iADVKaMRPpy0Kru8OpR
Mb0it4FQKQlkF34SlMuPLGnVTXp+uEjIoeIOi15Fot/aTujS8bSfZZ1OSsZVoLU7
0Mr41GNgmCr995b+PDb5tNnH4n2Gkvp749701zWsVHk8MKECRQCwkMls0G9iaiDL
ZJlD5WuV8RBlfAXtlBCfGNtlgdj4z7CcU1Crv9YvUoM34TqbB3LDfSRCzx9aTjvA
xiLpjMoDZucmSwI9ALwF6L0FO2k8eVr6fJ30NIZ/zXi8JK1sNPsSG6DEWBDfwfR7
zHvw+tUILAY8SIxOToZbZdMXPsvm6yS9zwJEVAhkxTQifu1RtFupkiXjYVZ83j/7
tknM61tyN8pn0GtQe+YvM762mokjyHmaYeRWm3G4y082dc1cJPBn9025a4sTIicC
PCD3nEZAO5mJG/Iix2Teo7MNh5ZqzreFqIh5NVTr+FEFGrnmVwVITIK7yxRQz5ui
Q0x1jBYGFmGkHIi1qwJEFvXww4oHg5nos+R4SQp/rIteRCFfeNgrmGlCXZhUjYkY
g/k6dgEEvvfrb/FExmg1Bq67LqDqPDiymI9PGSi6hHIF6wU=
-----END RSA PRIVATE KEY-----"
	small_pub_pem := r"-----BEGIN RSA PUBLIC KEY-----
MIGJAoGBAIGuZ0VtPP6QU/oUYO9OFAbtrakyeeNXVpT0nJqXmQLS3XTHtkh2YO60
GBwMOzIvaGrAk3412DzNfppmB8WFDd11i38Q2IuY6DjN5r8VpFLy/AUuKOwq9l6O
mDr6Z82/9cus2xDq5x11S2zcarKC6kFCjPykIX4ayhQgZMMXuVWlAgMBAAE=
-----END RSA PUBLIC KEY-----"
	if _ := sign_with_secret(StandardClaims{
		sub: 'alice'
	}, small_priv_pem, SignOptions{
		algorithm: .rs256
	}) {
		assert false, 'RS256 signed with a 1024-bit key'
	} else {
		assert err.msg().contains('2048'), err.msg()
	}
	if _ := rsa_verify_pkcs1v15_sha256(small_pub_pem.bytes(), 'data'.bytes(), []u8{len: 128}) {
		assert false, 'RS256 verified with a 1024-bit key'
	} else {
		assert err.msg().contains('2048'), err.msg()
	}
}

fn signed_security_token(header string, payload string) string {
	input := '${base64.url_encode(header.bytes())}.${base64.url_encode(payload.bytes())}'
	signature := hmac.new('secret'.bytes(), input.bytes(), sha256.sum, sha256.block_size)
	return '${input}.${base64.url_encode(signature)}'
}

fn test_security_rejects_invalid_claims_and_headers() {
	for payload in ['{"exp":"200"}', '{"exp":true}', '{"exp":1.5}', 'null', '[]', '{"iss":123}',
		'{"aud":["service"]}', '{"exp":null}', '{"nbf":null}', '{"aud":null}', '{"exp":1,"exp":200}',
		r'{"exp":1,"\u0065xp":200}', '{"sub":"user"} {}', '{"sub":"user"} trailing'] {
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
