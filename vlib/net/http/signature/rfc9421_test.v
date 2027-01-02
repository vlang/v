// vtest build: !(openbsd && gcc) && !(sanitize-memory-clang || docker-ubuntu-musl)
// Byte-exact test cases from RFC 9421 Appendix B. Deterministic
// algorithms (Ed25519, HMAC) reproduce the reference signature
// exactly; ECDSA can only verify the reference (RFC 9421 §B.2.4
// notes its non-determinism).
module signature

import crypto.ed25519
import encoding.base64
import crypto.ecdsa
import net.http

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

// Tests for the http.Request / http.Response wrappers. The
// roundtrip cases exercise the full sign-then-verify pipeline through
// the public API; the negative paths cover the rejection branches
// callers depend on for security.

const test_secret = 'shh-this-is-a-secret-shared-with-the-server'

// empty_content_digest is the RFC 9530 §2 digest of zero-length content,
// which is what the default profile needs on a bodyless message.
const empty_content_digest = 'sha-256=:47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU=:'

fn build_request(url string) http.Request {
	mut req := http.Request{
		method: .post
		url:    url
	}
	req.header.add_custom('Date', 'Tue, 20 Apr 2021 02:07:55 GMT') or {}
	req.header.add_custom('Content-Type', 'application/json') or {}
	req.header.add_custom('Host', 'example.com') or {}
	return req
}

fn test_sign_and_verify_request_hmac_roundtrip() {
	mut req := build_request('https://example.com/foo?bar=1')
	key := Key.hmac_sha256(test_secret.bytes())!.with_keyid('shared-key')
	sign_request(mut req, key,
		components: ['@method', '@target-uri', '@authority', 'date', 'content-type']
		created:    1618884473
	)!
	assert !req.allow_redirect
	verify_request(req, key,
		required_components: ['@method', '@target-uri', '@authority', 'date', 'content-type']
	)!
}

fn test_request_defaults_require_content_digest() {
	key := Key.hmac_sha256(test_secret.bytes())!
	// The requirement does not depend on the body: a bodyless request is
	// refused exactly like a body-bearing one, because the matching default
	// verification policy cannot tell the two apart on the wire.
	for body in ['', 'hello'] {
		mut missing_digest := build_request('https://example.com/upload')
		missing_digest.data = body
		if _ := sign_request(mut missing_digest, key, created: 1) {
			assert false, 'default request signing must require a digest'
		} else {
			assert err is MalformedMessage
		}
		assert !missing_digest.header.contains_custom('Signature')
	}

	mut req := build_request('https://example.com/upload')
	req.data = 'hello'
	req.header.add_custom('Content-Digest', 'sha-256=:digest:')!
	sign_request(mut req, key, created: 1)!
	signature_input := req.header.get_custom('Signature-Input') or { '' }
	assert signature_input.contains('"content-digest"')
	verify_request(req, key)!
}

fn test_verify_request_requires_content_digest_coverage_for_body_by_default() {
	mut req := build_request('https://example.com/upload')
	req.data = 'hello'
	key := Key.hmac_sha256(test_secret.bytes())!
	sign_request(mut req, key,
		components: ['@method', '@target-uri', '@authority']
		created:    1
	)!
	if _ := verify_request(req, key) {
		assert false, 'default request verification must require digest coverage for a body'
	} else {
		assert err is MalformedMessage
	}
	verify_request(req, key,
		required_components: ['@method', '@target-uri', '@authority']
	)!
}

fn test_sign_and_verify_request_ed25519_roundtrip() {
	// Use the RFC 9421 Appendix B test key so verification has an independent public key.
	seed := base64.url_decode('n4Ni-HpISpVObnQMW0wOhCKROaIKqKtW_2ZYb2p9KcU=')
	pub_bytes := base64.url_decode('JrQLj5P_89iXES9-vFgrIy29clF9CC_oPPsw3c5D0bs=')

	priv_key := Key.ed25519_private(seed).with_keyid('alice-ed25519')
	pub_key := Key.ed25519_public(pub_bytes)

	mut req := build_request('https://example.com/foo')
	sign_request(mut req, priv_key,
		components: ['@method', '@target-uri', 'date']
		created:    1618884473
	)!
	verify_request(req, pub_key, required_components: ['@method', '@target-uri'])!
}

fn test_sign_and_verify_request_ecdsa_p256_roundtrip() {
	x, y, d := p256_test_key()
	priv_key := Key.ecdsa_p256_private(x, y, d)!.with_keyid('p256-key')
	pub_key := Key.ecdsa_p256_public(x, y)!
	mut req := build_request('https://example.com/api?id=42')
	sign_request(mut req, priv_key,
		components: ['@method', '@target-uri', '@path', '@query', 'content-type']
		created:    1618884473
	)!
	verify_request(req, pub_key,
		required_components: ['@method', '@target-uri', '@path', '@query', 'content-type']
	)!
}

fn test_sign_and_verify_request_ecdsa_p384_roundtrip() {
	// P-384 has no RFC 9421 vector; generate a fresh keypair via the
	// V ecdsa module so the test is self-contained.
	pub_obj, priv_obj := ecdsa.generate_key(nid: ecdsa.Nid.secp384r1)!
	defer {
		priv_obj.free()
		pub_obj.free()
	}
	pub_bytes := pub_obj.bytes()!
	// pub_bytes is the SEC1 uncompressed point: 0x04 || x || y. The
	// public-key constructor wants raw (x, y) — strip the prefix.
	x := pub_bytes[1..49]
	y := pub_bytes[49..97]
	d := priv_obj.bytes()!
	priv_key := Key.ecdsa_p384_private(x, y, d)!.with_keyid('p384-key')
	pub_key := Key.ecdsa_p384_public(x, y)!
	mut req := build_request('https://example.com/foo')
	sign_request(mut req, priv_key,
		components: ['@method', '@target-uri']
		created:    1618884473
	)!
	verify_request(req, pub_key, required_components: ['@method', '@target-uri'])!
}

fn test_verify_request_rejects_wrong_key() {
	mut req := build_request('https://example.com/foo')
	good := Key.hmac_sha256('secret-A'.bytes())!
	bad := Key.hmac_sha256('secret-B'.bytes())!
	sign_request(mut req, good, components: ['@method', '@target-uri'], created: 1)!
	if _ := verify_request(req, bad, required_components: ['@method', '@target-uri']) {
		assert false, 'wrong key must not verify'
	} else {
		assert err is VerificationFailed
	}
}

fn test_verify_request_rejects_tampered_target_uri() {
	mut req := build_request('https://example.com/foo')
	key := Key.hmac_sha256(test_secret.bytes())!
	sign_request(mut req, key, components: ['@method', '@target-uri'], created: 1)!
	// Mutate the URL after signing - the verifier rebuilds the
	// signature base from the (now-tampered) request and must fail.
	req.url = 'https://example.com/bar'
	if _ := verify_request(req, key, required_components: ['@method', '@target-uri']) {
		assert false, 'tampered @target-uri must not verify'
	} else {
		assert err is VerificationFailed
	}
}

fn test_verify_request_rejects_missing_signature_header() {
	mut req := build_request('https://example.com/foo')
	key := Key.hmac_sha256(test_secret.bytes())!
	sign_request(mut req, key, components: ['@method'], created: 1)!
	req.header.delete_custom('Signature')
	if _ := verify_request(req, key) {
		assert false, 'missing Signature header must error'
	} else {
		assert err is MalformedMessage
		assert err.msg().contains('no Signature header')
	}
}

fn test_verify_request_rejects_expired_signature() {
	mut req := build_request('https://example.com/foo')
	key := Key.hmac_sha256(test_secret.bytes())!
	sign_request(mut req, key,
		components: ['@method']
		created:    1000
		expires:    2000
	)!
	if _ := verify_request(req, key, now_unix: 5000, required_components: ['@method']) {
		assert false, 'expired signature must be rejected when now_unix > expires'
	} else {
		assert err is SignatureExpired
	}
	// Unchecked when now_unix is left at the default zero.
	verify_request(req, key, required_components: ['@method'])!
}

fn test_verify_request_rejects_signature_created_in_future() {
	mut req := build_request('https://example.com/foo')
	key := Key.hmac_sha256(test_secret.bytes())!
	sign_request(mut req, key, components: ['@method'], created: 2000)!
	if _ := verify_request(req, key, now_unix: 1000, required_components: ['@method']) {
		assert false, 'a signature created after now_unix must be rejected'
	} else {
		assert err is SignatureNotYetValid
	}
	// Time validation remains opt-in.
	verify_request(req, key, required_components: ['@method'])!
}

fn test_verify_request_requires_safe_default_component_coverage() {
	mut req := build_request('https://example.com/foo')
	key := Key.hmac_sha256(test_secret.bytes())!
	sign_request(mut req, key, components: ['date'], created: 1)!
	if _ := verify_request(req, key) {
		assert false, 'request verification must require method, target URI, and authority by default'
	} else {
		assert err is MalformedMessage
		assert err.msg().contains('@method')
	}
	// Applications with a different authorization profile can opt into its
	// required component set explicitly.
	verify_request(req, key, required_components: ['date'])!
}

fn test_origin_form_request_target_uri_reconstructed() {
	// Inbound HTTP/1.1 requests parsed by `http.parse_request*` carry
	// the request target verbatim (`/foo?bar=1`), not an absolute URI.
	// `request_components` must rebuild `<scheme>://<authority><url>`
	// so the verifier sees the same `@target-uri` as a peer that signs
	// with an absolute URL.
	mut signing_req := http.Request{
		method: .post
		url:    'https://example.com/foo?bar=1'
	}
	signing_req.header.add_custom('Host', 'example.com')!
	key := Key.hmac_sha256(test_secret.bytes())!
	sign_request(mut signing_req, key,
		components: ['@method', '@target-uri']
		created:    1
	)!

	// Receiver side: same request as it would land after parsing.
	mut received := http.Request{
		method: .post
		url:    '/foo?bar=1'
		host:   'example.com'
	}
	for k in signing_req.header.keys() {
		for v in signing_req.header.custom_values(k) {
			received.header.add_custom(k, v)!
		}
	}
	verify_request(received, key, required_components: ['@method', '@target-uri'])!
}

fn test_origin_form_uses_explicit_scheme() {
	// HTTP-only deployment: caller must pass `scheme: 'http'` so both
	// sides agree on the reconstructed target URI.
	mut signing_req := http.Request{
		method: .get
		url:    'http://api.example.com/v1/items'
	}
	signing_req.header.add_custom('Host', 'api.example.com')!
	key := Key.hmac_sha256(test_secret.bytes())!
	sign_request(mut signing_req, key,
		components: ['@method', '@target-uri']
		created:    1
		scheme:     'http'
	)!

	mut received := http.Request{
		method: .get
		url:    '/v1/items'
		host:   'api.example.com'
	}
	for k in signing_req.header.keys() {
		for v in signing_req.header.custom_values(k) {
			received.header.add_custom(k, v)!
		}
	}
	verify_request(received, key,
		scheme:              'http'
		required_components: ['@method', '@target-uri']
	)!
}

fn test_request_components_preserve_escaped_path() {
	req := build_request('https://example.com/files/a%2Fb?download=1')
	c := request_components(req, 'https', .outgoing)!
	assert c.component_value('@path')! == '/files/a%2Fb'
	assert c.component_value('@request-target')! == '/files/a%2Fb?download=1'
}

fn test_request_components_keep_consecutive_slashes_at_the_start_of_the_path() {
	key := Key.hmac_sha256(test_secret.bytes())!
	components := ['@method', '@target-uri', '@authority', '@path', '@query', '@request-target']
	for target, path in {
		'/a':          '/a'
		'/%2Fa':       '/%2Fa'
		'//a':         '//a'
		'//a/b':       '//a/b'
		'//a:x/b':     '//a:x/b'
		'///a':        '///a'
		'//a/b?x=1':   '//a/b'
		'//a%20b?x=1': '//a%20b'
	} {
		mut req := build_request('https://example.com${target}')
		sign_request(mut req, key, components: components)!
		// The server sees the request target that the client sends.
		mut received := req
		received.url = target
		received.host = 'example.com'
		verify_request(received, key, required_components: components)!

		outgoing := request_components(req, 'https', .outgoing)!
		incoming := request_components(received, 'https', .incoming)!
		for c in [outgoing, incoming] {
			assert c.component_value('@path')! == path
			assert c.component_value('@query')! == if target.contains('?') { '?x=1' } else { '?' }
			assert c.component_value('@request-target')! == target
			assert c.component_value('@authority')! == 'example.com'
			assert c.component_value('@target-uri')! == 'https://example.com${target}'
		}
	}
}

fn test_request_components_normalize_empty_absolute_path() {
	req := build_request('https://example.com')
	c := request_components(req, 'https', .outgoing)!
	assert c.component_value('@target-uri')! == 'https://example.com/'
	assert c.component_value('@request-target')! == '/'
}

fn test_outgoing_request_components_match_transmitted_query() {
	req := build_request('https://example.com/search?q=a%20b&flag=&bare')
	c := request_components(req, 'https', .outgoing)!
	assert c.component_value('@target-uri')! == 'https://example.com/search?q=a+b&flag&bare'
	assert c.component_value('@request-target')! == '/search?q=a+b&flag&bare'
	assert c.component_value('@query')! == '?q=a+b&flag&bare'
}

fn test_outgoing_request_components_trim_explicit_host_for_derived_values() {
	mut req := build_request('https://url.example/path')
	req.enable_http2 = false
	req.header.set(.host, ' example.com ')
	c := request_components(req, 'https', .outgoing)!
	assert c.component_value('@authority')! == 'example.com'
	assert c.component_value('@target-uri')! == 'https://example.com/path'
}

fn test_sign_request_rejects_empty_explicit_host() {
	mut req := build_request('https://example.com/path')
	req.enable_http2 = false
	req.header.set(.host, '   ')
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_request(mut req, key, created: 1) {
		assert false, 'an empty Host field suppresses the wire authority'
	} else {
		assert err is MalformedMessage
	}
	assert !req.header.contains_custom('Signature')
}

fn test_incoming_request_components_trim_host_for_derived_values() {
	req := http.parse_request_str('GET /path HTTP/1.1\r\nHost: example.com \r\n\r\n')!
	c := request_components(req, 'https', .incoming)!
	assert c.component_value('@authority')! == 'example.com'
	assert c.component_value('@target-uri')! == 'https://example.com/path'
}

fn test_outgoing_request_components_preserve_ipv6_authority_brackets() {
	req := http.Request{
		method: .get
		url:    'https://[2001:db8::1]/path'
	}
	c := request_components(req, 'https', .outgoing)!
	assert c.component_value('@authority')! == '[2001:db8::1]'
	assert c.component_value('@target-uri')! == 'https://[2001:db8::1]/path'

	req_nondefault := http.Request{
		method: .get
		url:    'https://[2001:db8::1]:8443/path'
	}
	c_nondefault := request_components(req_nondefault, 'https', .outgoing)!
	assert c_nondefault.component_value('@authority')! == '[2001:db8::1]:8443'
	assert c_nondefault.component_value('@target-uri')! == 'https://[2001:db8::1]:8443/path'
}

fn test_incoming_request_components_preserve_absolute_form() {
	req := build_request('http://example.com/search?q=a+b')
	c := request_components(req, 'http', .incoming)!
	assert c.component_value('@request-target')! == 'http://example.com/search?q=a+b'
}

fn test_incoming_connect_reconstructs_target_uri_from_authority_form() {
	req :=
		http.parse_request_str('CONNECT tunnel.example:443 HTTP/1.1\r\nHost: ignored.example\r\n\r\n')!
	c := request_components(req, 'https', .incoming)!
	assert c.component_value('@target-uri')! == 'https://tunnel.example:443'
	assert c.component_value('@authority')! == 'tunnel.example'
	assert c.component_value('@path')! == '/'
	assert c.component_value('@request-target')! == 'tunnel.example:443'
}

fn test_incoming_options_asterisk_reconstructs_target_uri_without_path() {
	req := http.parse_request_str('OPTIONS * HTTP/1.1\r\nHost: example.com:8443\r\n\r\n')!
	c := request_components(req, 'https', .incoming)!
	assert c.component_value('@target-uri')! == 'https://example.com:8443'
	assert c.component_value('@authority')! == 'example.com:8443'
	assert c.component_value('@path')! == '/'
	assert c.component_value('@request-target')! == '*'
}

fn test_outgoing_proxy_request_components_use_absolute_form() {
	proxy := http.new_http_proxy('http://localhost:8080')!
	mut req := build_request('http://example.com/search?q=a%20b')
	req.proxy = proxy
	c := request_components(req, 'http', .outgoing)!
	assert c.component_value('@request-target')! == 'http://example.com/search?q=a+b'
}

fn test_sign_proxy_request_rejects_covered_connection_field() {
	proxy := http.new_http_proxy('http://localhost:8080')!
	mut req := build_request('http://example.com/')
	req.proxy = proxy
	req.header.set(.connection, 'keep-alive')
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_request(mut req, key, components: ['connection'], created: 1) {
		assert false, 'proxy serialization appends Connection: close'
	} else {
		assert err is MalformedMessage
	}
	assert !req.header.contains_custom('Signature')
}

fn test_outgoing_proxy_request_components_preserve_url_authority() {
	proxy := http.new_http_proxy('http://localhost:8080')!
	mut req := build_request('http://origin.example:80/search')
	req.proxy = proxy
	req.header.set(.host, 'virtual.example')
	c := request_components(req, 'http', .outgoing)!
	assert c.component_value('@authority')! == 'origin.example'
	assert c.component_value('@target-uri')! == 'http://origin.example/search'
	assert c.component_value('@request-target')! == 'http://origin.example/search'
	assert c.component_value('host')! == 'virtual.example'
}

fn test_outgoing_request_components_use_host_override() {
	mut req := build_request('https://origin.example/path')
	req.header.set(.host, 'virtual.example')
	c := request_components(req, 'https', .outgoing)!
	assert c.component_value('@authority')! == 'virtual.example'
	assert c.component_value('@target-uri')! == 'https://virtual.example/path'
}

fn test_outgoing_request_components_match_repeated_header_serialization() {
	mut req := build_request('https://example.com/')
	req.header.add_custom('Accept', 'text/html')!
	req.header.add_custom('Accept', 'application/json')!
	c := request_components(req, 'https', .outgoing)!
	assert c.component_value('accept')! == 'text/html, application/json'
}

fn test_outgoing_request_components_deduplicate_header_name_casing() {
	mut req := build_request('https://example.com/')
	req.header.add_custom('X-Foo', 'a')!
	req.header.add_custom('x-foo', 'b')!
	c := request_components(req, 'https', .outgoing)!
	assert c.component_value('x-foo')! == 'a, b'
}

fn test_outgoing_request_components_include_generated_fields() {
	mut req := http.Request{
		method:     .post
		url:        'https://example.com/upload'
		data:       'body'
		user_agent: 'signature-test'
	}
	req.add_cookie(http.Cookie{
		name:  'sid'
		value: 'abc'
	})
	req.header.add_custom('cookie', 'theme=dark')!
	c := request_components(req, 'https', .outgoing)!
	assert c.component_value('host')! == 'example.com'
	assert c.component_value('user-agent')! == 'signature-test'
	assert c.component_value('content-length')! == '4'
	assert c.component_value('cookie')! == 'sid=abc; theme=dark'
}

fn test_incoming_http2_request_components_semicolon_combine_cookie_fields() {
	mut req := http.Request{
		method:  .get
		url:     '/'
		host:    'example.com'
		version: .v2_0
	}
	req.header.add_custom('cookie', 'a=1')!
	req.header.add_custom('cookie', 'b=2')!
	c := request_components(req, 'https', .incoming)!
	assert c.component_value('cookie')! == 'a=1; b=2'
}

fn test_incoming_http2_request_components_exclude_synthesized_host() {
	mut req := http.Request{
		method:  .get
		url:     '/'
		host:    'example.com'
		version: .v2_0
	}
	// H2ServerConn adds this compatibility field from :authority even though
	// no Host field was present in the HTTP/2 message.
	req.header.set(.host, 'example.com')
	c := request_components(req, 'https', .incoming)!
	assert c.component_value('@authority')! == 'example.com'
	if _ := c.component_value('host') {
		assert false, 'a synthesized HTTP/2 Host field must not be coverable'
	} else {
		assert err is MalformedMessage
	}
}

fn test_sign_request_rejects_control_bytes_in_parameters() {
	mut req := build_request('https://example.com/')
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_request(mut req, key,
		components: ['@method']
		keyid:      'safe\r\nInjected: true'
	)
	{
		assert false, 'control bytes in signature parameters must be rejected'
	} else {
		assert err is MalformedMessage
	}
	assert !req.header.contains_custom('Signature-Input')
}

fn test_append_dict_header_preserves_all_existing_field_lines() {
	mut header := http.Header{}
	header.add_custom('Signature-Input', 'sig-a=("@method")')!
	header.add_custom('Signature-Input', 'sig-b=("@path")')!
	append_dict_header(mut header, 'Signature-Input', 'sig-c=("@authority")')!
	assert header.custom_values('Signature-Input') == [
		'sig-a=("@method"), sig-b=("@path"), sig-c=("@authority")',
	]
	response := http.Response{
		status_code:  200
		status_msg:   'OK'
		http_version: '1.1'
		header:       header
	}
	wire := response.bytestr()
	assert wire.count('Signature-Input:') == 1
	assert !wire.contains('Signature-Input: \r\n')
}

fn test_sign_two_signatures_coexist() {
	mut req := build_request('https://example.com/foo')
	k1 := Key.hmac_sha256('one'.bytes())!
	k2 := Key.hmac_sha256('two'.bytes())!
	sign_request(mut req, k1, components: ['@method'], label: 'sig-a', created: 1)!
	sign_request(mut req, k2, components: ['@target-uri'], label: 'sig-b', created: 2)!
	verify_request(req, k1, label: 'sig-a', required_components: ['@method'])!
	verify_request(req, k2, label: 'sig-b', required_components: ['@target-uri'])!
	if _ := verify_request(req, k1,
		label:               'sig-b'
		required_components: [
			'@target-uri',
		]
	)
	{
		assert false, 'sig-b must not verify under k1'
	} else {
		assert err is VerificationFailed
	}
}

fn test_sign_request_rejects_existing_label_without_mutation() {
	mut req := build_request('https://example.com/foo')
	key := Key.hmac_sha256(test_secret.bytes())!
	sign_request(mut req, key, components: ['@method'], created: 1)!
	input_before := req.header.custom_values('Signature-Input')
	signature_before := req.header.custom_values('Signature')
	if _ := sign_request(mut req, key, components: ['@path'], created: 2) {
		assert false, 'an existing signature label must not be appended again'
	} else {
		assert err is MalformedMessage
	}
	assert req.header.custom_values('Signature-Input') == input_before
	assert req.header.custom_values('Signature') == signature_before
}

fn test_sign_request_rejects_empty_existing_signature_input() {
	mut req := build_request('https://example.com/foo')
	req.header.add_custom('Signature-Input', '')!
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_request(mut req, key, components: ['@method'], created: 1) {
		assert false, 'an empty existing Signature-Input dictionary must be rejected'
	} else {
		assert err is MalformedMessage
	}
	assert req.header.custom_values('Signature-Input') == ['']
	assert !req.header.contains_custom('Signature')
}

fn test_sign_request_rejects_http2_removed_covered_field() {
	mut req := build_request('https://example.com/foo')
	req.enable_http2 = true
	req.header.set(.connection, 'keep-alive')
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_request(mut req, key, components: ['connection'], created: 1) {
		assert false, 'fields removed by possible HTTP/2 negotiation cannot be covered'
	} else {
		assert err is MalformedMessage
	}
	assert !req.header.contains_custom('Signature')
}

fn test_sign_request_rejects_http2_replaced_host_field() {
	mut req := build_request('https://example.com/foo')
	req.enable_http2 = true
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_request(mut req, key, components: ['host'], created: 1) {
		assert false, 'Host is replaced by @authority during possible HTTP/2 negotiation'
	} else {
		assert err is MalformedMessage
	}
	assert !req.header.contains_custom('Signature')
}

fn test_sign_request_preflights_both_signature_header_slots() {
	mut req := http.Request{
		method: .get
		url:    'https://example.com/'
	}
	for i in 0 .. http.max_headers - 1 {
		req.header.add_custom('X-Fill-${i}', 'value')!
	}
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_request(mut req, key, components: ['@method'], created: 1) {
		assert false, 'signing must reject insufficient capacity before changing either header'
	} else {
		assert err is MalformedMessage
	}
	assert !req.header.contains_custom('Signature-Input')
	assert !req.header.contains_custom('Signature')
}

fn test_sign_request_rejects_generated_connection_close_coverage() {
	mut req := build_request('http://example.com/foo')
	req.disable_connection_reuse = true
	req.header.set(.connection, 'keep-alive')
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_request(mut req, key, components: ['connection'], created: 1) {
		assert false, 'a transport-generated Connection: close value cannot be omitted from coverage'
	} else {
		assert err is MalformedMessage
	}
	assert !req.header.contains_custom('Signature')
}

fn test_sign_request_rejects_http2_filtered_te_value() {
	mut req := build_request('https://example.com/foo')
	req.enable_http2 = true
	req.header.add_custom('TE', 'gzip')!
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_request(mut req, key, components: ['te'], created: 1) {
		assert false, 'TE values filtered during possible HTTP/2 negotiation cannot be covered'
	} else {
		assert err is MalformedMessage
	}
	assert !req.header.contains_custom('Signature')
}

fn test_sign_request_allows_http2_te_trailers() {
	mut req := build_request('https://example.com/foo')
	req.header.add_custom('TE', 'trailers')!
	key := Key.hmac_sha256(test_secret.bytes())!
	sign_request(mut req, key, components: ['te'], created: 1)!
	verify_request(req, key, required_components: ['te'])!
}

fn test_sign_request_rejects_self_referential_signature_field() {
	mut req := build_request('https://example.com/foo')
	req.header.add_custom('Signature-Input', 'old=()')!
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_request(mut req, key,
		components: ['signature-input']
		label:      'new'
		created:    1
	)
	{
		assert false, 'a field changed by signing cannot be covered'
	} else {
		assert err is MalformedMessage
	}
	assert req.header.custom_values('Signature-Input') == ['old=()']
	assert !req.header.contains_custom('Signature')
}

fn test_sign_response_and_verify() {
	mut resp := http.Response{
		status_code: 200
	}
	resp.header.add_custom('Content-Type', 'application/json')!
	resp.header.add_custom('Content-Length', '23')!
	key := Key.hmac_sha256(test_secret.bytes())!
	sign_response(mut resp, key,
		components: ['@status', 'content-type', 'content-length']
		created:    1
	)!
	verify_response(resp, key,
		required_components: ['@status', 'content-type', 'content-length']
	)!
}

fn test_verify_response_requires_status_coverage_by_default() {
	mut resp := http.Response{
		status_code: 200
	}
	resp.header.add_custom('Content-Type', 'application/json')!
	key := Key.hmac_sha256(test_secret.bytes())!
	sign_response(mut resp, key, components: ['content-type'], created: 1)!
	if _ := verify_response(resp, key) {
		assert false, 'response verification must require status coverage by default'
	} else {
		assert err is MalformedMessage
		assert err.msg().contains('@status')
	}
	verify_response(resp, key, required_components: ['content-type'])!
}

fn test_response_defaults_require_content_digest() {
	key := Key.hmac_sha256(test_secret.bytes())!
	for body in ['', 'hello'] {
		mut missing_digest := http.Response{
			status_code: 200
			body:        body
		}
		if _ := sign_response(mut missing_digest, key, created: 1) {
			assert false, 'default response signing must require a digest'
		} else {
			assert err is MalformedMessage
		}
		assert !missing_digest.header.contains_custom('Signature')
	}

	mut resp := http.Response{
		status_code: 200
		body:        'hello'
	}
	resp.header.add_custom('Content-Digest', 'sha-256=:digest:')!
	sign_response(mut resp, key, created: 1)!
	signature_input := resp.header.get_custom('Signature-Input') or { '' }
	assert signature_input.contains('"content-digest"')
	verify_response(resp, key)!
}

fn test_verify_response_requires_content_digest_coverage_for_body_by_default() {
	mut resp := http.Response{
		status_code: 200
		body:        'hello'
	}
	key := Key.hmac_sha256(test_secret.bytes())!
	sign_response(mut resp, key, components: ['@status'], created: 1)!
	if _ := verify_response(resp, key) {
		assert false, 'default response verification must require digest coverage for a body'
	} else {
		assert err is MalformedMessage
	}
	verify_response(resp, key, required_components: ['@status'])!
}

fn test_sign_response_normalizes_zero_status_to_wire_ok() {
	mut resp := http.Response{
		status_msg: 'custom reason without a status'
	}
	key := Key.hmac_sha256(test_secret.bytes())!
	sign_response(mut resp, key, components: ['@status'], created: 1)!
	received := http.Response{
		...resp
		status_code: 200
	}
	verify_response(received, key, required_components: ['@status'])!
}

fn test_sign_response_preserves_unassigned_three_digit_status() {
	mut resp := http.Response{
		status_code: 299
	}
	key := Key.hmac_sha256(test_secret.bytes())!
	sign_response(mut resp, key, components: ['@status'], created: 1)!
	verify_response(resp, key, required_components: ['@status'])!
	tampered := http.Response{
		...resp
		status_code: 250
	}
	if _ := verify_response(tampered, key, required_components: ['@status']) {
		assert false, 'the signature must bind the actual unassigned status code'
	} else {
		assert err is VerificationFailed
	}
}

fn test_sign_response_rejects_out_of_range_status_without_mutation() {
	mut resp := http.Response{
		status_code: 700
	}
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_response(mut resp, key, components: ['@status'], created: 1) {
		assert false, 'an out-of-range wire status must not be signed as a different code'
	} else {
		assert err is MalformedMessage
	}
	assert resp.status_code == 700
	assert !resp.header.contains_custom('Signature-Input')
	assert !resp.header.contains_custom('Signature')
}

fn test_sign_response_includes_generated_content_length() {
	mut resp := http.Response{
		body: 'hello'
	}
	key := Key.hmac_sha256(test_secret.bytes())!
	sign_response(mut resp, key, components: ['@status', 'content-length'], created: 1)!
	assert (resp.header.get(.content_length) or { '' }) == '5'
	mut received := resp
	received.status_code = 200
	verify_response(received, key, required_components: ['@status', 'content-length'])!
}

fn test_sign_response_failure_does_not_add_generated_content_length() {
	mut resp := http.Response{
		body: 'hello'
	}
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_response(mut resp, key,
		components: ['@status', 'content-length']
		created:    2
		expires:    1
	)
	{
		assert false, 'invalid signature parameters must fail'
	} else {
		assert err is MalformedMessage
	}
	assert !resp.header.contains(.content_length)
	assert !resp.header.contains_custom('Signature-Input')
	assert !resp.header.contains_custom('Signature')
}

fn test_outgoing_trace_components_do_not_synthesize_content_length() {
	req := http.Request{
		method: .trace
		url:    'https://example.com/'
	}
	c := request_components(req, 'https', .outgoing)!
	if _ := c.component_value('content-length') {
		assert false, 'TRACE must not synthesize a Content-Length field'
	} else {
		assert err is MalformedMessage
	}
}

fn test_sign_request_rejects_trace_body() {
	mut req := http.Request{
		method: .trace
		url:    'https://example.com/'
		data:   'body'
	}
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_request(mut req, key, components: ['@method'], created: 1) {
		assert false, 'TRACE request bodies cannot be sent safely'
	} else {
		assert err is MalformedMessage
	}
	assert !req.header.contains_custom('Signature')
}

fn test_sign_response_rejects_existing_label() {
	mut resp := http.Response{
		status_code: 200
	}
	resp.header.add_custom('Content-Digest', empty_content_digest)!
	key := Key.hmac_sha256(test_secret.bytes())!
	sign_response(mut resp, key, created: 1)!
	if _ := sign_response(mut resp, key, created: 2) {
		assert false, 'an existing response signature label must not be appended again'
	} else {
		assert err is MalformedMessage
	}
}

fn test_sign_response_rejects_empty_existing_signature() {
	mut resp := http.Response{
		status_code: 200
	}
	resp.header.add_custom('Signature', '')!
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_response(mut resp, key, created: 1) {
		assert false, 'an empty existing Signature dictionary must be rejected'
	} else {
		assert err is MalformedMessage
	}
	assert resp.header.custom_values('Signature') == ['']
	assert !resp.header.contains_custom('Signature-Input')
}

fn test_sign_response_rejects_self_referential_signature_field_without_mutation() {
	mut resp := http.Response{
		status_code: 200
		body:        'hello'
	}
	resp.header.add_custom('Signature', 'old=:b2xk:')!
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_response(mut resp, key,
		components: ['signature', 'content-length']
		label:      'new'
		created:    1
	)
	{
		assert false, 'a field changed by signing cannot be covered'
	} else {
		assert err is MalformedMessage
	}
	assert resp.header.custom_values('Signature') == ['old=:b2xk:']
	assert !resp.header.contains(.content_length)
}

fn test_sign_response_rejects_http2_removed_covered_field() {
	mut resp := http.Response{
		status_code: 200
	}
	resp.header.set(.connection, 'keep-alive')
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_response(mut resp, key, components: ['connection'], created: 1) {
		assert false, 'fields removed by an HTTP/2 response transport cannot be covered'
	} else {
		assert err is MalformedMessage
	}
	assert !resp.header.contains_custom('Signature')
}

fn test_sign_response_preflights_both_signature_header_slots() {
	mut resp := http.Response{
		status_code: 200
	}
	for i in 0 .. http.max_headers - 1 {
		resp.header.add_custom('X-Fill-${i}', 'value')!
	}
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_response(mut resp, key, components: ['@status'], created: 1) {
		assert false, 'signing must reject insufficient capacity before changing either header'
	} else {
		assert err is MalformedMessage
	}
	assert !resp.header.contains_custom('Signature-Input')
	assert !resp.header.contains_custom('Signature')
}

fn test_response_components_do_not_invent_content_length() {
	c := response_components(http.Response{
		body: 'hello'
	})!
	if _ := c.component_value('content-length') {
		assert false, 'an absent response Content-Length must remain absent'
	} else {
		assert err is MalformedMessage
	}
}

fn test_alg_param_must_match_key_algorithm() {
	x, y, d := p256_test_key()
	priv := Key.ecdsa_p256_private(x, y, d)!
	c := Components{
		method:     'GET'
		target_uri: 'https://example.com/'
	}
	p := SignatureParams{
		components: ['@method']
		alg:        'ed25519'
	}
	if _ := sign(c, p, priv, 'sig1') {
		assert false, 'alg mismatch must fail'
	} else {
		assert err is MalformedMessage
	}
}

fn test_label_validation_rejects_empty_and_uppercase() {
	p := SignatureParams{
		components: ['@method']
	}
	key := Key.hmac_sha256('k'.bytes())!
	c := Components{
		method: 'GET'
	}
	if _ := sign(c, p, key, '') {
		assert false, 'empty label must fail'
	} else {
		assert err is MalformedMessage
	}
	if _ := sign(c, p, key, 'Sig1') {
		assert false, 'uppercase label must fail (Structured Field key grammar)'
	} else {
		assert err is MalformedMessage
	}
}

// p256_test_key returns the (x, y, d) coordinates from RFC 9421
// Appendix B.1.3.
fn p256_test_key() ([]u8, []u8, []u8) {
	x := pad_b64u('qIVYZVLCrPZHGHjP17CTW0_-D9Lfw0EkjqF7xB4FivA', 32)
	y := pad_b64u('Mc4nN9LTDOBhfoUeg8Ye9WedFRhnZXZJA12Qp0zZ6F0', 32)
	d := pad_b64u('UpuF81l-kOxbjf7T4mNSv0r5tN67Gim7rnf6EFpcYDs', 32)
	return x, y, d
}

fn pad_b64u(s string, want int) []u8 {
	mut padded := s
	for padded.len % 4 != 0 {
		padded += '='
	}
	mut b := base64.url_decode(padded)
	for b.len < want {
		b.prepend(u8(0))
	}
	return b
}

fn test_default_request_policy_does_not_depend_on_the_received_body() {
	// An explicit profile may omit content-digest; the default verification
	// policy must then reject the message whether or not the body survived
	// the trip. Removing it used to select the weaker branch.
	key := Key.hmac_sha256(test_secret.bytes())!
	mut req := build_request('https://example.com/upload')
	req.data = 'hello'
	sign_request(mut req, key,
		components: ['@method', '@target-uri', '@authority']
		created:    1
	)!
	stripped := http.Request{
		...req
		data: ''
	}
	for candidate in [req, stripped] {
		if _ := verify_request(candidate, key) {
			assert false, 'default verification must require digest coverage'
		} else {
			assert err is MalformedMessage
		}
	}
	// The same signature still verifies under the profile it was made with.
	verify_request(stripped, key,
		required_components: ['@method', '@target-uri', '@authority']
	)!
}

fn test_default_response_policy_does_not_depend_on_the_received_body() {
	key := Key.hmac_sha256(test_secret.bytes())!
	mut resp := http.Response{
		status_code: 200
		body:        'hello'
	}
	sign_response(mut resp, key, components: ['@status'], created: 1)!
	stripped := http.Response{
		...resp
		body: ''
	}
	for candidate in [resp, stripped] {
		if _ := verify_response(candidate, key) {
			assert false, 'default verification must require digest coverage'
		} else {
			assert err is MalformedMessage
		}
	}
	verify_response(stripped, key, required_components: ['@status'])!
}

fn test_bodyless_default_profile_round_trips_with_an_empty_content_digest() {
	key := Key.hmac_sha256(test_secret.bytes())!
	mut req := build_request('https://example.com/foo')
	req.header.add_custom('Content-Digest', empty_content_digest)!
	sign_request(mut req, key, created: 1)!
	verify_request(req, key)!

	mut resp := http.Response{
		status_code: 200
	}
	resp.header.add_custom('Content-Digest', empty_content_digest)!
	sign_response(mut resp, key, created: 1)!
	verify_response(resp, key)!
}

fn test_sign_response_refuses_to_synthesize_a_forbidden_content_length() {
	key := Key.hmac_sha256(test_secret.bytes())!
	// RFC 9110 §8.6 (1xx, 204) and §15.4.5 (304, whose Content-Length would
	// describe the matching 200's content, not the zero bytes sent here).
	for status in [100, 103, 199, 204, 304] {
		mut resp := http.Response{
			status_code: status
		}
		if _ := sign_response(mut resp, key,
			components: ['@status', 'content-length']
			created:    1
		)
		{
			assert false, 'must not invent a Content-Length for ${status}'
		} else {
			assert err is MalformedMessage
		}
		assert !resp.header.contains(.content_length)
		assert !resp.header.contains_custom('Signature')
	}
}

fn test_sign_response_keeps_an_explicit_content_length_on_a_no_content_status() {
	key := Key.hmac_sha256(test_secret.bytes())!
	mut resp := http.Response{
		status_code: 304
	}
	// The caller declared the field, so the module signs what the transport
	// will emit instead of overwriting it with the body length.
	resp.header.add_custom('Content-Length', '123')!
	sign_response(mut resp, key, components: ['@status', 'content-length'], created: 1)!
	kept := resp.header.get_custom('Content-Length') or { '' }
	assert kept == '123'
	verify_response(resp, key, required_components: ['@status', 'content-length'])!
}

fn test_sign_response_synthesizes_the_real_length_for_a_content_status() {
	key := Key.hmac_sha256(test_secret.bytes())!
	mut resp := http.Response{
		status_code: 200
		body:        'hello'
	}
	sign_response(mut resp, key, components: ['@status', 'content-length'], created: 1)!
	synthesized := resp.header.get(.content_length) or { '' }
	assert synthesized == '5'
	verify_response(resp, key, required_components: ['@status', 'content-length'])!
}

fn test_sign_response_refuses_a_content_length_that_would_overflow_the_header() {
	// The two Signature-Input and two Signature lines are only collapsed when
	// each field is appended, so the inserted Content-Length still has to fit
	// in the full header before any of them is released.
	mut resp := http.Response{
		status_code: 200
		body:        'hello'
	}
	resp.header.add_custom('Signature-Input', 'old1=("@status");created=1')!
	resp.header.add_custom('Signature-Input', 'old2=("@status");created=1')!
	resp.header.add_custom('Signature', 'old1=:AAAA:')!
	resp.header.add_custom('Signature', 'old2=:AAAA:')!
	for i in 0 .. 46 {
		resp.header.add_custom('X-Pad-${i}', 'v')!
	}
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_response(mut resp, key,
		components: ['@status', 'content-length']
		label:      'sig9'
		created:    1
	)
	{
		assert false, 'a full header must be refused, not overflowed'
	} else {
		assert err is MalformedMessage
	}
	assert !resp.header.contains(.content_length)
}

fn test_sign_request_refuses_when_only_the_other_signature_field_frees_slots() {
	// Signature-Input is absent, so appending it costs a slot; the slots the
	// repeated Signature lines release only come back one append later.
	mut req := http.new_request(.get, 'https://example.com/foo', '')
	req.header.add_custom('Signature', 'old1=:AAAA:')!
	req.header.add_custom('Signature', 'old2=:AAAA:')!
	req.header.add_custom('Content-Digest', empty_content_digest)!
	for i in 0 .. 47 {
		req.header.add_custom('X-Pad-${i}', 'v')!
	}
	key := Key.hmac_sha256(test_secret.bytes())!
	if _ := sign_request(mut req, key, label: 'sig9', created: 1) {
		assert false, 'a full header must be refused, not overflowed'
	} else {
		assert err is MalformedMessage
	}
	assert !req.header.contains_custom('Signature-Input')
}

// Tests for the small RFC 8941 subset implemented in
// `structured_field.v`. We don't test general SF parsing - only what
// HTTP signatures actually use - and pin the output bytes that
// matter for interop.

fn test_serialize_inner_list_quotes_each_item() {
	got := serialize_inner_list(['@method', 'date', '@path'])!
	assert got == '("@method" "date" "@path")'
}

fn test_serialize_inner_list_handles_empty() {
	assert serialize_inner_list([]string{})! == '()'
}

fn test_serialize_params_keeps_input_order() {
	pairs := [
		ParamPair{
			name:  'created'
			value: i64(1)
		},
		ParamPair{
			name:  'keyid'
			value: 'k1'
		},
	]
	got := serialize_params(pairs)!
	assert got == ';created=1;keyid="k1"'
}

fn test_serialize_params_escapes_quotes_in_strings() {
	pairs := [
		ParamPair{
			name:  'tag'
			value: 'has"quote'
		},
	]
	assert serialize_params(pairs)! == ';tag="has\\"quote"'
}

fn test_serialize_params_emits_boolean_short_form() {
	pairs := [
		ParamPair{
			name:  'flag'
			value: true
		},
		ParamPair{
			name:  'other'
			value: false
		},
	]
	assert serialize_params(pairs)! == ';flag=?1;other=?0'
}

fn test_serialize_params_rejects_out_of_range_integers() {
	for value in [i64(1_000_000_000_000_000), i64(-1_000_000_000_000_000)] {
		if _ := serialize_params([
			ParamPair{
				name:  'created'
				value: value
			},
		])
		{
			assert false, 'Structured Field integers are limited to 15 digits'
		} else {
			assert err is MalformedMessage
		}
	}
}

fn test_serialize_params_rejects_control_bytes() {
	pairs := [
		ParamPair{
			name:  'keyid'
			value: 'safe\r\nInjected: true'
		},
	]
	if _ := serialize_params(pairs) {
		assert false, 'control bytes must not be serialized into a Structured Field string'
	} else {
		assert err is MalformedMessage
	}
}

fn test_serialize_params_rejects_invalid_names() {
	pairs := [
		ParamPair{
			name:  'safe\r\nInjected'
			value: true
		},
	]
	if _ := serialize_params(pairs) {
		assert false, 'parameter names must use the Structured Field key grammar'
	} else {
		assert err is MalformedMessage
	}
}

fn test_parse_signature_input_single_entry() {
	src := 'sig1=("@method" "host");created=1618884473;keyid="my-key"'
	entries := parse_signature_input(src)!
	assert entries.len == 1
	e := entries[0]
	assert e.label == 'sig1'
	assert e.components == ['@method', 'host']
	assert e.params['created'] or { ParamValue(i64(0)) } == ParamValue(i64(1618884473))
	assert e.params['keyid'] or { ParamValue('') } == ParamValue('my-key')
}

fn test_parse_signature_input_requires_inner_list_whitespace() {
	if _ := parse_signature_input('sig1=("@method""host")') {
		assert false, 'inner-list items must be separated by SP'
	} else {
		assert err is MalformedMessage
	}
}

fn test_parse_signature_input_rejects_inner_list_tab_padding() {
	if _ := parse_signature_input('sig1=(\t"@method")') {
		assert false, 'inner-list padding must use SP, not HTAB'
	} else {
		assert err is MalformedMessage
	}
}

fn test_parse_signature_input_rejects_unsupported_component_parameters() {
	if _ := parse_signature_input('sig1=("example-dict";key="a")') {
		assert false, 'unsupported covered-component parameters must not be discarded'
	} else {
		assert err is MalformedMessage
	}
}

fn test_parse_signature_input_rejects_duplicate_signature_parameters() {
	if _ := parse_signature_input('sig1=("@method");expires=1;expires=9999999999') {
		assert false, 'duplicate signature parameters must be rejected'
	} else {
		assert err is MalformedMessage
	}
}

fn test_parse_signature_input_rejects_whitespace_after_parameter_delimiter() {
	for value in ['sig1=("@method"); created=1', 'sig1=("@method");\tcreated=1'] {
		if _ := parse_signature_input(value) {
			assert false, 'a parameter key must immediately follow its semicolon'
		} else {
			assert err is MalformedMessage
		}
	}
}

fn test_parse_signature_input_accepts_extension_bare_item_types() {
	src := 'sig1=("@method");token=alpha/one;bytes=:YQ==:;decimal=1.25'
	entries := parse_signature_input(src)!
	assert entries.len == 1
	for name in ['token', 'bytes', 'decimal'] {
		value := entries[0].params[name] or { panic('missing extension parameter ${name}') }
		assert value is ExtensionParamValue
	}
	assert entries[0].signature_params_value == '("@method");token=alpha/one;bytes=:YQ==:;decimal=1.25'
}

fn test_verify_accepts_extension_signature_parameters() {
	c := Components{
		method: 'GET'
	}
	key := Key.hmac_sha256('shared-secret'.bytes())!
	params := '("@method");token=alpha/one;bytes=:YQ==:;decimal=1.25'
	base := '"@method": GET\n"@signature-params": ${params}'
	sig := sign_base(base.bytes(), key)!
	verify(c, 'sig1=${params}', signature_header_value('sig1', sig)!, 'sig1', key)!
}

fn test_serialize_extension_signature_parameter() {
	got := serialize_params([
		ParamPair{
			name:  'ext'
			value: ExtensionParamValue{
				raw: 'alpha/one'
			}
		},
	])!
	assert got == ';ext=alpha/one'
}

fn test_parse_signature_input_rejects_out_of_range_integers() {
	for value in ['1000000000000000', '-1000000000000000'] {
		if _ := parse_signature_input('sig1=("@method");created=${value}') {
			assert false, 'parsed Structured Field integers are limited to 15 digits'
		} else {
			assert err is MalformedMessage
		}
	}
}

fn test_parse_signature_input_rejects_invalid_string_bytes() {
	for value in ['bad\rvalue', 'bad\x7fvalue', 'café'] {
		if _ := parse_signature_input('sig1=("@method");keyid="${value}"') {
			assert false, 'Structured Field strings must contain only SP and visible ASCII bytes'
		} else {
			assert err is MalformedMessage
		}
	}
}

fn test_sign_and_verify_reject_invalid_signature_time_order() {
	c := Components{
		method: 'GET'
	}
	key := Key.hmac_sha256('shared-secret'.bytes())!
	p := SignatureParams{
		components: ['@method']
		created:    2
		expires:    2
	}
	if _ := sign(c, p, key, 'sig1') {
		assert false, 'expires must be later than created when signing'
	} else {
		assert err is MalformedMessage
	}
	if _ := verify(c, 'sig1=("@method");created=2;expires=1', 'sig1=:AA==:', 'sig1', key) {
		assert false, 'expires must be later than created when verifying'
	} else {
		assert err is MalformedMessage
	}
}

fn test_parse_signature_input_multiple_entries() {
	src := 'sig-a=("@method");created=1, sig-b=("date" "@authority");keyid="k"'
	entries := parse_signature_input(src)!
	assert entries.len == 2
	assert entries[0].label == 'sig-a'
	assert entries[0].components == ['@method']
	assert entries[1].label == 'sig-b'
	assert entries[1].components == ['date', '@authority']
}

fn test_parsers_reject_duplicate_labels() {
	if _ := parse_signature_input('sig1=("@method"), sig1=("@path")') {
		assert false, 'Signature-Input must reject duplicate dictionary labels'
	} else {
		assert err is MalformedMessage
	}
	if _ := parse_signature('sig1=:YQ==:, sig1=:Yg==:') {
		assert false, 'Signature must reject duplicate dictionary labels'
	} else {
		assert err is MalformedMessage
	}
}

fn test_parse_signature_returns_decoded_bytes() {
	src := 'sig1=:cGF5bG9hZA==:'
	parsed := parse_signature(src)!
	assert parsed.len == 1
	bytes := parsed['sig1'] or { []u8{} }
	assert bytes.bytestr() == 'payload'
}

fn test_dictionary_parsers_reject_trailing_commas() {
	if _ := parse_signature_input('sig1=("@method"), ') {
		assert false, 'Signature-Input must reject a trailing dictionary comma'
	} else {
		assert err is MalformedMessage
	}
	if _ := parse_signature('sig1=:YQ==:, ') {
		assert false, 'Signature must reject a trailing dictionary comma'
	} else {
		assert err is MalformedMessage
	}
}

fn test_dictionary_parsers_reject_htab_at_member_boundaries() {
	for input in ['\tsig1=("@method")', 'sig1=("@method"),\tsig2=("@path")', 'sig1=("@method")\t'] {
		if _ := parse_signature_input(input) {
			assert false, 'Signature-Input dictionary whitespace must be SP only'
		} else {
			assert err is MalformedMessage
		}
	}
	for input in ['\tsig1=:YQ==:', 'sig1=:YQ==:,\tsig2=:Yg==:', 'sig1=:YQ==:\t'] {
		if _ := parse_signature(input) {
			assert false, 'Signature dictionary whitespace must be SP only'
		} else {
			assert err is MalformedMessage
		}
	}
}

fn test_parse_signature_rejects_invalid_base64() {
	for value in ['!', 'YQ=', 'YQ===', 'Y=Q=', 'Zh=='] {
		if _ := parse_signature('sig1=:${value}:') {
			assert false, 'Signature must reject invalid or non-canonical base64 "${value}"'
		} else {
			assert err is MalformedMessage
		}
	}
}

fn test_parse_signature_input_rejects_uppercase_label() {
	if _ := parse_signature_input('Sig1=()') {
		assert false, 'uppercase label must be rejected by SF parser'
	} else {
		assert err is MalformedMessage
	}
}

fn test_parse_signature_input_rejects_uppercase_http_field_component() {
	if _ := parse_signature_input('sig1=("Content-Type")') {
		assert false, 'HTTP field component identifiers must be lowercase'
	} else {
		assert err is MalformedMessage
	}
}

fn test_parse_signature_input_rejects_invalid_http_field_components() {
	for component in ['', 'x y', 'x:y'] {
		if _ := parse_signature_input('sig1=("${component}")') {
			assert false, 'invalid HTTP field component identifier "${component}" must be rejected'
		} else {
			assert err is MalformedMessage
		}
	}
}

fn test_serialize_inner_list_rejects_invalid_http_field_components() {
	for component in ['', 'x y', 'x:y'] {
		if _ := serialize_inner_list([component]) {
			assert false, 'invalid HTTP field component identifier "${component}" must not be serialized'
		} else {
			assert err is MalformedMessage
		}
	}
}

fn test_parse_signature_input_preserves_signature_params_value() {
	src := 'sig1=("@method");created=1618884473;keyid="my-key"'
	entries := parse_signature_input(src)!
	// The verifier replays this verbatim into the signature base so
	// it MUST equal the input substring (including the inner list).
	assert entries[0].signature_params_value == '("@method");created=1618884473;keyid="my-key"'
}

fn test_verify_accepts_non_canonical_param_order() {
	// External signers might emit `;keyid=...;created=...` (keyid
	// before created). Our re-canonicalised order is the opposite, so
	// without the verbatim replay the bases would differ. Use HMAC so
	// we can synthesise a wire signature ourselves.
	c := Components{
		method: 'POST'
	}
	key := Key.hmac_sha256('shared-secret'.bytes())!
	// Hand-build the base with keyid first, sign it, then verify
	// using the same wire order.
	base := '"@method": POST\n"@signature-params": ("@method");keyid="k1";created=42'
	sig := sign_base(base.bytes(), key)!
	sig_input := 'sig1=("@method");keyid="k1";created=42'
	sig_header := signature_header_value('sig1', sig)!
	verify(c, sig_input, sig_header, 'sig1', key)!
}

fn test_public_header_serializers_reject_invalid_labels() {
	p := SignatureParams{
		components: ['@method']
	}
	if _ := signature_input_value('safe\r\nInjected', p) {
		assert false, 'Signature-Input labels must use the Structured Field key grammar'
	} else {
		assert err is MalformedMessage
	}
	if _ := signature_header_value('safe\r\nInjected', 'signature'.bytes()) {
		assert false, 'Signature labels must use the Structured Field key grammar'
	} else {
		assert err is MalformedMessage
	}
}

fn test_public_header_serializers_accept_dotted_labels() {
	p := SignatureParams{
		components: ['@method']
	}
	assert signature_input_value('sig.v1', p)! == 'sig.v1=("@method")'
	assert signature_header_value('sig.v1', 'signature'.bytes())!.starts_with('sig.v1=:')
}

fn test_verify_rejects_non_integer_expires() {
	c := Components{
		method: 'GET'
	}
	key := Key.hmac_sha256('shared-secret'.bytes())!
	if _ := verify(c, 'sig1=("@method");expires="1"', 'sig1=:AA==:', 'sig1', key,
		now_unix: 2
	)
	{
		assert false, 'expires must be an Integer'
	} else {
		assert err is MalformedMessage
	}
}

fn test_signature_base_string_rejects_duplicate_components() {
	c := Components{
		method: 'GET'
		fields: {
			'host': ['example.com']
		}
	}
	p := SignatureParams{
		components: ['@method', '@method']
	}
	if _ := signature_base_string(c, p) {
		assert false, 'duplicate components must error'
	} else {
		assert err is MalformedMessage
		assert err.msg().contains('duplicate')
	}
}

fn test_signature_base_string_normalizes_field_component_names() {
	c := Components{
		fields: {
			'content-type': ['application/json']
		}
	}
	p := SignatureParams{
		components: ['Content-Type']
	}
	base := signature_base_string(c, p)!
	assert base.starts_with('"content-type": application/json\n')
	assert base.ends_with('"@signature-params": ("content-type")')
	assert serialize_signature_params(p)! == '("content-type")'

	duplicate := SignatureParams{
		components: ['Content-Type', 'content-type']
	}
	if _ := signature_base_string(c, duplicate) {
		assert false, 'component names that collide after normalization must be rejected'
	} else {
		assert err is MalformedMessage
	}
}

fn test_signature_base_string_errors_on_missing_field() {
	c := Components{
		method: 'GET'
	}
	p := SignatureParams{
		components: ['@method', 'date']
	}
	if _ := signature_base_string(c, p) {
		assert false, 'missing component must error'
	} else {
		assert err is MalformedMessage
		assert err.msg().contains('"date"')
	}
}

fn test_components_lowercases_field_names_and_adds_in_order() {
	mut c := Components{}
	c.add_field('Accept', 'text/html')
	c.add_field('accept', 'application/json')
	values := c.fields['accept']
	assert values.len == 2
	assert values[0] == 'text/html'
	assert values[1] == 'application/json'
}

fn test_field_value_joins_multi_value_with_comma_space() {
	c := Components{
		fields: {
			'accept': ['text/html', 'application/json']
		}
	}
	p := SignatureParams{
		components: ['accept']
	}
	got := signature_base_string(c, p)!
	assert got.starts_with('"accept": text/html, application/json\n')
}

fn test_field_value_trims_ows() {
	c := Components{
		fields: {
			'foo': ['  hello   ', '\tworld\t']
		}
	}
	p := SignatureParams{
		components: ['foo']
	}
	got := signature_base_string(c, p)!
	assert got.starts_with('"foo": hello, world\n')
}

fn test_query_with_leading_question_mark_is_preserved() {
	c := Components{
		query: '?a=1'
	}
	p := SignatureParams{
		components: ['@query']
	}
	got := signature_base_string(c, p)!
	assert got.starts_with('"@query": ?a=1\n')
}

fn test_empty_query_emits_single_question_mark() {
	c := Components{
		query: ''
	}
	p := SignatureParams{
		components: ['@query']
	}
	got := signature_base_string(c, p)!
	// RFC 9421 §2.2.7: empty query is the single character "?".
	assert got.starts_with('"@query": ?\n')
}

fn test_authority_is_lowercased() {
	c := Components{
		authority: 'EXAMPLE.com'
	}
	p := SignatureParams{
		components: ['@authority']
	}
	got := signature_base_string(c, p)!
	assert got.starts_with('"@authority": example.com\n')
}

// Tests for derived component canonicalization rules from RFC 9421 §2.2.

fn test_authority_strips_default_https_port() {
	c := Components{
		authority: 'Example.com:443'
		scheme:    'https'
	}
	assert c.derived_value('@authority')! == 'example.com'
}

fn test_authority_strips_default_http_port() {
	c := Components{
		authority: 'example.com:80'
		scheme:    'http'
	}
	assert c.derived_value('@authority')! == 'example.com'
}

fn test_authority_keeps_non_default_port() {
	c := Components{
		authority: 'example.com:8443'
		scheme:    'https'
	}
	assert c.derived_value('@authority')! == 'example.com:8443'
}

fn test_authority_does_not_strip_when_scheme_mismatched() {
	// :80 with https scheme is *not* the default, so it must stay.
	c := Components{
		authority: 'example.com:80'
		scheme:    'https'
	}
	assert c.derived_value('@authority')! == 'example.com:80'
}

fn test_authority_no_port_unchanged() {
	c := Components{
		authority: 'Example.COM'
		scheme:    'https'
	}
	assert c.derived_value('@authority')! == 'example.com'
}

fn test_authority_ipv6_strips_default_port() {
	c := Components{
		authority: '[2001:db8::1]:443'
		scheme:    'https'
	}
	assert c.derived_value('@authority')! == '[2001:db8::1]'
}

fn test_authority_ipv6_keeps_non_default_port() {
	c := Components{
		authority: '[2001:db8::1]:8443'
		scheme:    'https'
	}
	assert c.derived_value('@authority')! == '[2001:db8::1]:8443'
}

fn test_authority_ipv6_no_port_unchanged() {
	c := Components{
		authority: '[2001:db8::1]'
		scheme:    'https'
	}
	assert c.derived_value('@authority')! == '[2001:db8::1]'
}

fn test_authority_no_scheme_keeps_port() {
	// Without a scheme we cannot know which port is the default, so
	// the port is preserved.
	c := Components{
		authority: 'example.com:443'
	}
	assert c.derived_value('@authority')! == 'example.com:443'
}
