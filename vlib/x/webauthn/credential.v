module webauthn

import crypto.ecdsa
import crypto.ed25519
import encoding.cbor
import encoding.cose

// parse_credential_public_key decodes the COSE public key found in the
// attested credential data. Algorithms this module cannot verify are rejected
// here with an explicit message instead of failing deep inside a backend.
fn parse_credential_public_key(raw []u8) !cose.Key {
	if raw.len == 0 {
		return error('webauthn: credential public key is empty')
	}
	value := cbor.decode[cbor.Value](raw, cbor.DecodeOpts{
		deny_duplicate_keys: true
	}) or {
		return error('webauthn: invalid credential public key CBOR: ${err}')
	}
	pairs := value.as_map() or {
		return error('webauthn: credential public key is not a CBOR map')
	}
	mut kty := i64(0)
	mut alg := i64(0)
	mut has_alg := false
	for pair in pairs {
		label := pair.key.as_int() or { continue }
		match label {
			1 {
				kty = pair.value.as_int() or { 0 }
			}
			3 {
				code := pair.value.as_int() or {
					return error('webauthn: credential public key alg is not an integer')
				}
				alg = code
				has_alg = true
			}
			else {}
		}
	}
	if kty == 3 {
		name := if has_alg { algorithm_name(alg) } else { 'RSA' }
		return error('webauthn: unsupported algorithm ${name}: vlib has no RSA implementation')
	}
	if has_alg && alg !in [i64(-7), i64(-8)] {
		return error('webauthn: unsupported algorithm ${algorithm_name(alg)}')
	}
	return cose.Key.decode(raw) or {
		return error('webauthn: invalid COSE credential public key: ${err}')
	}
}

// key_algorithm returns the signature algorithm of a credential public key,
// either from its COSE alg label or from its key type and curve.
fn key_algorithm(key cose.Key) !cose.Algorithm {
	if alg := key.alg {
		match alg {
			.es256, .eddsa {
				return alg
			}
			else {
				return error('webauthn: unsupported algorithm ${alg.name()}')
			}
		}
	}
	match key.kty {
		.ec2 {
			crv := key.crv or { return error('webauthn: EC2 credential key is missing crv') }
			if crv == .p_256 {
				return .es256
			}
			return error('webauthn: unsupported EC curve ${crv}: only P-256/ES256 is supported')
		}
		.okp {
			crv := key.crv or { return error('webauthn: OKP credential key is missing crv') }
			if crv == .ed25519 {
				return .eddsa
			}
			return error('webauthn: unsupported OKP curve ${crv}: only Ed25519/EdDSA is supported')
		}
		.rsa {
			return error('webauthn: unsupported algorithm RS256/PS256: vlib has no RSA implementation')
		}
		.symmetric {
			return error('webauthn: credential public key must be asymmetric')
		}
	}
}

// algorithm_name returns the common name of a COSE algorithm code, including
// codes that this module does not support, for error messages.
fn algorithm_name(code i64) string {
	return match code {
		-7 { 'ES256' }
		-8 { 'EdDSA' }
		-35 { 'ES384' }
		-36 { 'ES512' }
		-37 { 'PS256' }
		-38 { 'PS384' }
		-39 { 'PS512' }
		-257 { 'RS256' }
		-258 { 'RS384' }
		-259 { 'RS512' }
		else { 'algorithm ${code}' }
	}
}

// verify_credential_signature checks `signature` over `message` with the
// credential public key, dispatching on its COSE algorithm.
fn verify_credential_signature(key cose.Key, message []u8, signature []u8) ! {
	if signature.len == 0 {
		return error('webauthn: signature is empty')
	}
	alg := key_algorithm(key)!
	valid := match alg {
		.es256 { verify_es256(key, message, signature)! }
		.eddsa { verify_eddsa(key, message, signature)! }
		else { return error('webauthn: unsupported algorithm ${alg.name()}') }
	}
	if !valid {
		return error('webauthn: invalid signature')
	}
}

// verify_es256 verifies an ECDSA P-256/SHA-256 signature. COSE stores the
// public key as x/y coordinates; crypto.ecdsa wants an uncompressed point.
fn verify_es256(key cose.Key, message []u8, signature []u8) !bool {
	x := key.x or { return error('webauthn: ES256 credential key is missing x') }
	y := key.y or { return error('webauthn: ES256 credential key is missing y') }
	mut point := []u8{cap: 65}
	point << u8(0x04)
	point << x
	point << y
	public_key := ecdsa.PublicKey.from_uncompressed_bytes(point, nid: .prime256v1)!
	defer { public_key.free() }
	return public_key.verify(message, signature)!
}

// verify_eddsa verifies an Ed25519 signature. The COSE OKP x parameter is the
// raw 32-byte public key.
fn verify_eddsa(key cose.Key, message []u8, signature []u8) !bool {
	x := key.x or { return error('webauthn: EdDSA credential key is missing x') }
	return ed25519.verify(ed25519.PublicKey(x), message, signature)!
}
