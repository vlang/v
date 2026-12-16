// vtest build: !(openbsd && gcc) && !(sanitize-memory-clang || docker-ubuntu-musl)
// Byte-exact test cases from RFC 9421 Appendix B. Deterministic
// algorithms (Ed25519, HMAC) reproduce the reference signature
// exactly; ECDSA can only verify the reference (RFC 9421 §B.2.4
// notes its non-determinism).
module signature

import crypto.ed25519
import encoding.base64

const sample_request_date = 'Tue, 20 Apr 2021 02:07:55 GMT'

// b64u_decode is base64.url_decode with manual padding restoration —
// JWK encodes raw key coordinates without trailing '=' padding.
fn b64u_decode(s string) []u8 {
	mut padded := s
	for padded.len % 4 != 0 {
		padded += '='
	}
	return base64.url_decode(padded)
}

// RFC 9421 §B.2.6: Ed25519 over the standard test request, byte-exact
// reproduction of the reference signature.
fn test_b26_ed25519_signature_base_matches_rfc() {
	c := Components{
		method:    'POST'
		path:      '/foo'
		authority: 'example.com'
		fields:    {
			'date':           ['Tue, 20 Apr 2021 02:07:55 GMT']
			'content-type':   ['application/json']
			'content-length': ['18']
		}
	}
	p := SignatureParams{
		components: ['date', '@method', '@path', '@authority', 'content-type', 'content-length']
		created:    1618884473
		keyid:      'test-key-ed25519'
	}
	got := signature_base_string(c, p)!
	want := '"date": Tue, 20 Apr 2021 02:07:55 GMT\n' + '"@method": POST\n' + '"@path": /foo\n' +
		'"@authority": example.com\n' + '"content-type": application/json\n' +
		'"content-length": 18\n' +
		'"@signature-params": ("date" "@method" "@path" "@authority" "content-type" "content-length");created=1618884473;keyid="test-key-ed25519"'
	assert got == want
}

fn test_b26_ed25519_signature_matches_rfc() {
	seed := b64u_decode('n4Ni-HpISpVObnQMW0wOhCKROaIKqKtW_2ZYb2p9KcU')
	priv := Key.ed25519_private(seed)
	c := b26_components()
	p := b26_params()
	out := sign(c, p, priv, 'sig-b26')!
	want_input := 'sig-b26=("date" "@method" "@path" "@authority" "content-type" "content-length");created=1618884473;keyid="test-key-ed25519"'
	want_signature := 'sig-b26=:wqcAqbmYJ2ji2glfAMaRy4gruYYnx2nEFN2HN6jrnDnQCK1u02Gb04v9EDgwUPiu4A0w6vuQv5lIp5WPpBKRCw==:'
	assert out.signature_input == want_input
	assert out.signature == want_signature
	parsed := parse_signature(out.signature)!
	assert parsed['sig-b26'].len == 64 // RFC 8032
}

fn test_b26_ed25519_verify_roundtrip() {
	x := b64u_decode('JrQLj5P_89iXES9-vFgrIy29clF9CC_oPPsw3c5D0bs')
	pub_key := Key.ed25519_public(x)
	verify(b26_components(),
		'sig-b26=("date" "@method" "@path" "@authority" "content-type" "content-length");created=1618884473;keyid="test-key-ed25519"',
		'sig-b26=:wqcAqbmYJ2ji2glfAMaRy4gruYYnx2nEFN2HN6jrnDnQCK1u02Gb04v9EDgwUPiu4A0w6vuQv5lIp5WPpBKRCw==:',
		'sig-b26', pub_key)!
}

fn b26_components() Components {
	return Components{
		method:    'POST'
		path:      '/foo'
		authority: 'example.com'
		fields:    {
			'date':           [sample_request_date]
			'content-type':   ['application/json']
			'content-length': ['18']
		}
	}
}

fn b26_params() SignatureParams {
	return SignatureParams{
		components: ['date', '@method', '@path', '@authority', 'content-type', 'content-length']
		created:    1618884473
		keyid:      'test-key-ed25519'
	}
}

// RFC 9421 §B.2.5: HMAC-SHA256 — deterministic, byte-exact.
fn test_b25_hmac_sha256_matches_rfc() {
	secret :=
		base64.decode('uzvJfB4u3N0Jy4T7NZ75MDVcr8zSTInedJtkgcu46YW4XByzNJjxBdtjUkdJPBtbmHhIDi6pcl8jsasjlTMtDQ==')
	key := Key.hmac_sha256(secret)!
	c := Components{
		authority: 'example.com'
		fields:    {
			'date':         [sample_request_date]
			'content-type': ['application/json']
		}
	}
	p := SignatureParams{
		components: ['date', '@authority', 'content-type']
		created:    1618884473
		keyid:      'test-shared-secret'
	}
	out := sign(c, p, key, 'sig-b25')!
	assert out.signature_input == 'sig-b25=("date" "@authority" "content-type");created=1618884473;keyid="test-shared-secret"'
	assert out.signature == 'sig-b25=:pxcQw6G3AjtMBQjwo8XzkZf/bws5LelbaMk5rGIGtE8=:'
	verify(c, out.signature_input, out.signature, 'sig-b25', key)!
}

// RFC 9421 §B.2.4: ECDSA P-256 / SHA-256 over the test response.
// ECDSA is non-deterministic — only verification of the reference
// signature is checked here. A separate test does sign+verify roundtrip.
fn test_b24_ecdsa_p256_verify_rfc_signature() {
	x := b64u_decode('qIVYZVLCrPZHGHjP17CTW0_-D9Lfw0EkjqF7xB4FivA')
	y := b64u_decode('Mc4nN9LTDOBhfoUeg8Ye9WedFRhnZXZJA12Qp0zZ6F0')
	pub_key := Key.ecdsa_p256_public(x, y)!
	c := b24_components()
	verify(c,
		'sig-b24=("@status" "content-type" "content-digest" "content-length");created=1618884473;keyid="test-key-ecc-p256"',
		'sig-b24=:wNmSUAhwb5LxtOtOpNa6W5xj067m5hFrj0XQ4fvpaCLx0NKocgPquLgyahnzDnDAUy5eCdlYUEkLIj+32oiasw==:',
		'sig-b24', pub_key)!
}

fn test_b24_ecdsa_p256_sign_verify_roundtrip() {
	x := b64u_decode('qIVYZVLCrPZHGHjP17CTW0_-D9Lfw0EkjqF7xB4FivA')
	y := b64u_decode('Mc4nN9LTDOBhfoUeg8Ye9WedFRhnZXZJA12Qp0zZ6F0')
	d := b64u_decode('UpuF81l-kOxbjf7T4mNSv0r5tN67Gim7rnf6EFpcYDs')
	priv := Key.ecdsa_p256_private(x, y, d)!
	pub_key := Key.ecdsa_p256_public(x, y)!
	c := b24_components()
	p := SignatureParams{
		components: ['@status', 'content-type', 'content-digest', 'content-length']
		created:    1618884473
		keyid:      'test-key-ecc-p256'
	}
	out := sign(c, p, priv, 'sig-b24')!
	verify(c, out.signature_input, out.signature, 'sig-b24', pub_key)!
}

fn b24_components() Components {
	return Components{
		status: 200
		fields: {
			'content-type':   ['application/json']
			'content-digest': [
				'sha-512=:mEWXIS7MaLRuGgxOBdODa3xqM1XdEvxoYhvlCFJ41QJgJc4GTsPp29l5oGX69wWdXymyU0rjJuahq4l5aGgfLQ==:',
			]
			'content-length': ['23']
		}
	}
}

// Tests for Key.from_pem - the PEM blocks come from RFC 9421
// Appendix B.1.3 (ECDSA P-256) and B.1.4 (Ed25519). The verification
// roundtrip checks that the parsed key behaves identically to one
// built from raw coordinates.
const rfc_ed25519_public_pem = '-----BEGIN PUBLIC KEY-----
MCowBQYDK2VwAyEAJrQLj5P/89iXES9+vFgrIy29clF9CC/oPPsw3c5D0bs=
-----END PUBLIC KEY-----'

const rfc_ed25519_private_pem = '-----BEGIN PRIVATE KEY-----
MC4CAQAwBQYDK2VwBCIEIJ+DYvh6SEqVTm50DFtMDoQikTmiCqirVv9mWG9qfSnF
-----END PRIVATE KEY-----'

const secp256k1_private_pem = '-----BEGIN EC PRIVATE KEY-----
MHQCAQEEIOPU7WKsHTyVIXG8dgC7rRnWHs5aB4Ltm4evimpk/i3woAcGBSuBBAAK
oUQDQgAECSuyyabDUU2w1p22h1AGyfD7At+Cvb63E//kTmcXA55d1xZZH3WX6msE
9u0eNEe/4nVyHbTKoW+DKBFEGtHNpw==
-----END EC PRIVATE KEY-----'

fn key_test_b26_components() Components {
	return Components{
		method:    'POST'
		path:      '/foo'
		authority: 'example.com'
		fields:    {
			'date':           ['Tue, 20 Apr 2021 02:07:55 GMT']
			'content-type':   ['application/json']
			'content-length': ['18']
		}
	}
}

fn key_test_b26_params() SignatureParams {
	return SignatureParams{
		components: ['date', '@method', '@path', '@authority', 'content-type', 'content-length']
		created:    1618884473
		keyid:      'test-key-ed25519'
	}
}

fn test_from_pem_ed25519_private_reproduces_rfc_signature() {
	priv := Key.from_pem(rfc_ed25519_private_pem)!
	assert priv.algorithm == .ed25519
	assert priv.is_private
	c := key_test_b26_components()
	out := sign(c, key_test_b26_params(), priv, 'sig-b26')!
	// RFC 9421 §B.2.6 reference value, byte-exact.
	assert out.signature == 'sig-b26=:wqcAqbmYJ2ji2glfAMaRy4gruYYnx2nEFN2HN6jrnDnQCK1u02Gb04v9EDgwUPiu4A0w6vuQv5lIp5WPpBKRCw==:'
}

fn test_from_pem_ed25519_public_verifies_rfc_signature() {
	pub_key := Key.from_pem(rfc_ed25519_public_pem)!
	assert pub_key.algorithm == .ed25519
	assert !pub_key.is_private
	verify(key_test_b26_components(),
		'sig-b26=("date" "@method" "@path" "@authority" "content-type" "content-length");created=1618884473;keyid="test-key-ed25519"',
		'sig-b26=:wqcAqbmYJ2ji2glfAMaRy4gruYYnx2nEFN2HN6jrnDnQCK1u02Gb04v9EDgwUPiu4A0w6vuQv5lIp5WPpBKRCw==:',
		'sig-b26', pub_key)!
}

fn test_from_pem_rejects_unsupported_same_width_curve() {
	if _ := Key.from_pem(secp256k1_private_pem) {
		assert false, 'secp256k1 must not be interpreted as NIST P-256'
	} else {
		assert err is UnsupportedAlgorithm
	}
}

fn test_pad_left_pads_to_width_and_rejects_overflow() {
	assert pad_left([u8(0x01)], 4)! == [u8(0x00), 0x00, 0x00, 0x01]
	assert pad_left([u8(0x01), 0x02, 0x03, 0x04], 4)! == [u8(0x01), 0x02, 0x03, 0x04]
	if _ := pad_left([u8(0x01), 0x02, 0x03, 0x04, 0x05], 4) {
		assert false, 'must reject scalars wider than the curve'
	} else {
		assert err is MalformedMessage
	}
}

fn test_raw_ecdsa_constructors_pad_coordinates() {
	p256 := Key.ecdsa_p256_private([u8(1)], [u8(2)], [u8(3)])!
	assert p256.bytes.len == 96
	assert p256.bytes[31] == 1
	assert p256.bytes[63] == 2
	assert p256.bytes[95] == 3
	p384 := Key.ecdsa_p384_public([u8(1)], [u8(2)])!
	assert p384.bytes.len == 96
	assert p384.bytes[47] == 1
	assert p384.bytes[95] == 2
	if _ := Key.ecdsa_p256_public([]u8{len: 33}, [u8(1)]) {
		assert false, 'raw constructors must reject oversized coordinates'
	} else {
		assert err is MalformedMessage
	}
}

fn test_hmac_rejects_empty_secret() {
	if _ := Key.hmac_sha256([]u8{}) {
		assert false, 'empty HMAC secrets must be rejected'
	} else {
		assert err is MalformedMessage
	}
	key := Key{
		algorithm: .hmac_sha256
	}
	if _ := sign_base('base'.bytes(), key) {
		assert false, 'directly constructed empty HMAC keys must not sign'
	} else {
		assert err is MalformedMessage
	}
}

fn test_verify_rejects_invalid_ed25519_private_seed_length() {
	key := Key.ed25519_private([u8(1)])
	if _ := verify_base('base'.bytes(), []u8{len: 64}, key, 'sig1') {
		assert false, 'verification must reject an invalid private seed without panicking'
	} else {
		assert err is MalformedMessage
	}
}

fn test_verify_rejects_invalid_ed25519_signature_length() {
	key := Key.ed25519_public([]u8{len: ed25519.public_key_size})
	if _ := verify_base('base'.bytes(), []u8{}, key, 'sig1') {
		assert false, 'verification must reject an invalid Ed25519 signature length without panicking'
	} else {
		assert err is VerificationFailed
	}
}

fn test_from_pem_rejects_garbage() {
	if _ := Key.from_pem('not a PEM block') {
		assert false, 'must reject non-PEM input'
	} else {
		assert err is MalformedMessage
	}
}

fn test_from_pem_rejects_unsupported_block_type() {
	src := '-----BEGIN RSA PRIVATE KEY-----\nMIIEvg==\n-----END RSA PRIVATE KEY-----'
	if _ := Key.from_pem(src) {
		assert false, 'must reject RSA PEM (no RSA support in this module)'
	} else {
		assert err is MalformedMessage
	}
}
