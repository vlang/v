module jwk

import encoding.base64

// RFC 7517 Appendix A.1: an EC public key.
const rfc7517_ec_json = '{"kty":"EC","crv":"P-256","x":"MKBCTNIcKUSDii11ySs3526iDZ8AiTo7Tu6KPAqv7D4","y":"4Etl6SRW2YiLUrN5vfvVHuhp7x8PxltmWWlbbM4IFyM","use":"enc","kid":"1"}'

// The RSA modulus shared by RFC 7517 Appendix A.2 and RFC 7638 section 3.1.
const rfc7638_rsa_n = '0vx7agoebGcQSuuPiLJXZptN9nndrQmbXEps2aiAFbWhM78LhWx4cbbfAAtVT86zwu1RK7aPFFxuhDR1L6tSoc_BJECPebWKRXjBZCiFV4n3oknjhMstn64tZ_2W-5JsGY4Hc5n9yBXArwl93lqt7_RN5w6Cf0h4QyQ5v-65YGjQR0_FDW2QvzqY368QQMicAtaSqzs8KJZgnYb9c7d0zgdAZHzu6qMQvRL5hajrn1n91CbOpbISD08qNLyrdkt-bFTWhAI4vMQFh6WeZu0fM4lFd2NcRwr3XPksINHaQ-G_xBniIqbw0Ls1jF44-csFCur-kEgU8awapJzKnqDKgw'

const ed25519_x = '11qYAYKxCrfVS_7TyWQHOg7hcvPapiMlrwIaaPcHURo'

fn rsa_json() string {
	return '{"kty":"RSA","n":"${rfc7638_rsa_n}","e":"AQAB","alg":"RS256","kid":"2011-04-29"}'
}

fn ec_with_x(x string) string {
	return '{"kty":"EC","crv":"P-256","x":"${x}","y":"4Etl6SRW2YiLUrN5vfvVHuhp7x8PxltmWWlbbM4IFyM"}'
}

fn parse_error(source string) string {
	parse(source) or { return err.msg() }
	return 'no error'
}

fn parse_set_error(source string) string {
	parse_set(source) or { return err.msg() }
	return 'no error'
}

fn test_rfc7517_ec_key() {
	key := parse(rfc7517_ec_json)!
	assert key.kty == 'EC'
	assert key.crv == 'P-256'
	assert key.x == 'MKBCTNIcKUSDii11ySs3526iDZ8AiTo7Tu6KPAqv7D4'
	assert key.y == '4Etl6SRW2YiLUrN5vfvVHuhp7x8PxltmWWlbbM4IFyM'
	assert key.use == 'enc'
	assert key.kid == '1'
	assert key.alg == ''
	assert key.n == ''
	assert key.thumbprint()!.len == 43
}

fn test_rfc7517_rsa_key() {
	key := parse(rsa_json())!
	assert key.kty == 'RSA'
	assert key.n == rfc7638_rsa_n
	assert key.e == 'AQAB'
	assert key.alg == 'RS256'
	assert key.kid == '2011-04-29'
	assert key.crv == ''
}

fn test_rfc7517_oct_key_rejected() {
	// RFC 7517 Appendix A.3: a symmetric key.
	message := parse_error('{"kty":"oct","alg":"A128KW","k":"GawgguFyGrWKav7AX4VKUg"}')
	assert message.contains('symmetric')
}

fn test_rfc7638_thumbprint() {
	// RFC 7638 section 3.1.
	key := parse(rsa_json())!
	assert key.thumbprint()! == 'NzbLsXh8uDCcd-6MNwXF4W_7noWXFZAfHkxZsRGC9Xs'
}

fn test_parse_set_and_lookup() {
	source := '{"keys":[' + rfc7517_ec_json + ',' + rsa_json() +
		',{"kty":"OKP","crv":"Ed25519","x":"${ed25519_x}","kid":"ed-1"}]}'
	set := parse_set(source)!
	assert set.keys.len == 3

	ec := set.key('1') or { panic('missing EC key') }
	assert ec.kty == 'EC'
	assert ec.crv == 'P-256'

	rsa := set.key('2011-04-29') or { panic('missing RSA key') }
	assert rsa.kty == 'RSA'
	assert rsa.alg == 'RS256'

	ed := set.key('ed-1') or { panic('missing Ed25519 key') }
	assert ed.kty == 'OKP'

	if _ := set.key('missing') {
		assert false, 'looking up a missing kid must return none'
	}
}

fn test_parse_set_errors() {
	assert parse_set_error('{}').contains('keys')
	assert parse_set_error('{"keys":{}}').contains('invalid JWKS JSON')
	assert parse_set_error('{"keys":[1]}').contains('invalid JWKS JSON')
	assert parse_set_error('{"keys":[').contains('invalid JWKS JSON')
	assert parse_set_error('{"keys":[{"kty":"oct","k":"AQAB"}]}').contains('symmetric')
	assert parse_set_error('{"keys":[{"kty":"RSA","n":"AQAB","e":"AQAB","d":"AQAB"}]}').contains('private JWK member "d"')
}

fn test_malformed_json() {
	for source in ['', 'not json', '{"kty":"EC",}', '{"kty":"EC"', '[]'] {
		message := parse_error(source)
		assert message.contains('invalid JWK JSON'), 'unexpected error for `${source}`: ${message}'
	}
}

fn test_bad_base64url() {
	// Padding is not allowed in base64url JWK members.
	assert parse_error(ec_with_x('MKBCTNIcKUSDii11ySs3526iDZ8AiTo7Tu6KPAqv7D4=')).contains('invalid base64url character')
	// The standard base64 alphabet is not allowed.
	assert parse_error(ec_with_x('MKBCTNIcKUSDii11ySs3526iDZ8AiTo7Tu6KPAqv7D+')).contains('invalid base64url character')
	// The last symbol must have its unused bits cleared.
	assert parse_error(ec_with_x('MKBCTNIcKUSDii11ySs3526iDZ8AiTo7Tu6KPAqv7D5')).contains('noncanonical base64url')
	// A length of 1 modulo 4 can never be valid.
	assert parse_error(ec_with_x('A')).contains('invalid length')
	// The decoded coordinate must match the curve size.
	short_x := base64.url_encode([]u8{len: 31})
	assert parse_error(ec_with_x(short_x)).contains('coordinates must be 32 bytes')
}

fn test_private_members_rejected() {
	for member in ['d', 'p', 'q', 'dp', 'dq', 'qi', 'oth'] {
		source := '{"kty":"RSA","n":"AQAB","e":"AQAB","${member}":"AQAB"}'
		assert parse_error(source).contains('private JWK member "${member}"')
	}
}

fn test_symmetric_member_rejected() {
	message := parse_error('{"kty":"RSA","n":"AQAB","e":"AQAB","k":"AQAB"}')
	assert message.contains('symmetric JWK member "k"')
}

fn test_crv_alg_mismatch() {
	assert parse_error('{"kty":"EC","crv":"P-256","x":"${base64.url_encode([]u8{len: 32})}","y":"${base64.url_encode([]u8{len: 32})}","alg":"ES384"}').contains('requires an EC P-384 key')
	assert parse_error('{"kty":"EC","crv":"P-384","x":"${base64.url_encode([]u8{len: 48})}","y":"${base64.url_encode([]u8{len: 48})}","alg":"ES512"}').contains('requires an EC P-521 key')
	assert parse_error('{"kty":"OKP","crv":"Ed25519","x":"${ed25519_x}","alg":"ES256"}').contains('requires an EC P-256 key')
	assert parse_error(rsa_json().replace('"RS256"', '"EdDSA"')).contains('requires an OKP Ed25519 key')
	assert parse_error(rsa_json().replace('"RS256"', '"ES256"')).contains('requires an EC P-256 key')
}

fn test_valid_algorithm_combinations() {
	ec := parse('{"kty":"EC","crv":"P-256","x":"${base64.url_encode([]u8{len: 32})}","y":"${base64.url_encode([]u8{len: 32})}","alg":"ES256"}')!
	assert ec.alg == 'ES256'
	okp := parse('{"kty":"OKP","crv":"Ed25519","x":"${ed25519_x}","alg":"EdDSA"}')!
	assert okp.alg == 'EdDSA'
	rsa := parse(rsa_json())!
	assert rsa.alg == 'RS256'
}

fn test_unknown_and_missing_members() {
	assert parse_error('{}').contains('missing required member "kty"')
	assert parse_error('{"kty":"EC"}').contains('missing required member "crv"')
	assert parse_error('{"kty":"OKP","crv":"Ed25519"}').contains('missing required member "x"')
	assert parse_error('{"kty":"RSA","n":"AQAB"}').contains('missing required member "e"')
	assert parse_error('{"kty":"foo"}').contains('unsupported JWK key type "foo"')
	assert parse_error('{"kty":"EC","crv":"secp256k1","x":"AQAB","y":"AQAB"}').contains('unsupported EC curve "secp256k1"')
	assert parse_error('{"kty":"OKP","crv":"Ed448","x":"${ed25519_x}"}').contains('unsupported OKP curve "Ed448"')
	assert parse_error('{"kty":"RSA","n":"AQAB","e":"AQAB","alg":"HS256"}').contains('unsupported JWK algorithm "HS256"')
	assert parse_error('{"kty":"EC","crv":"P-256","x":"${base64.url_encode([]u8{len: 32})}","y":"${base64.url_encode([]u8{len: 32})}","kid":1}').contains('member "kid" must be a string')
}

fn test_duplicate_members_rejected() {
	message := parse_error('{"kty":"EC","kty":"EC","crv":"P-256","x":"${base64.url_encode([]u8{len: 32})}","y":"${base64.url_encode([]u8{len: 32})}"}')
	assert message.contains('duplicate JSON member: kty')
}

fn test_okp_public_key_bytes() {
	key := parse('{"kty":"OKP","crv":"Ed25519","x":"${ed25519_x}"}')!
	bytes := key.public_key_bytes()!
	assert bytes.len == 32
	assert base64.url_encode(bytes) == ed25519_x

	ec := parse(rfc7517_ec_json)!
	if _ := ec.public_key_bytes() {
		assert false, 'public_key_bytes must reject non-OKP keys'
	}
}

fn test_str_roundtrip() {
	key := parse(rfc7517_ec_json)!
	expected := '{"kty":"EC","crv":"P-256","x":"MKBCTNIcKUSDii11ySs3526iDZ8AiTo7Tu6KPAqv7D4","y":"4Etl6SRW2YiLUrN5vfvVHuhp7x8PxltmWWlbbM4IFyM","kid":"1","use":"enc"}'
	assert key.str() == expected
	again := parse(key.str())!
	assert again.kty == key.kty
	assert again.crv == key.crv
	assert again.x == key.x
	assert again.y == key.y
	assert again.kid == key.kid
	assert again.use == key.use
}

fn test_rsa_integers_require_minimal_positive_encodings() {
	for invalid in ['AA', 'AAE'] {
		assert parse_error('{"kty":"RSA","n":"${invalid}","e":"AQAB"}').contains('leading zeros')
		assert parse_error('{"kty":"RSA","n":"AQAB","e":"${invalid}"}').contains('leading zeros')
	}
}
