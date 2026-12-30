// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module jwk

import crypto.ed25519
import crypto.sha256
import encoding.base64
import json2

// Jwk represents a JSON Web Key (RFC 7517) holding a public verification key.
// The common members are `kty`, `kid`, `use` and `alg`; the key material members
// depend on `kty`: `crv`, `x` and `y` for EC, `crv` and `x` for OKP, and `n` and
// `e` for RSA. An empty string means that the optional member is absent.
pub struct Jwk {
pub:
	kty string
	crv string @[omitempty]
	x   string @[omitempty]
	y   string @[omitempty]
	n   string @[omitempty]
	e   string @[omitempty]
	kid string @[omitempty]
	use string @[omitempty]
	alg string @[omitempty]
}

// JwkSet represents a JSON Web Key Set (RFC 7517 section 5).
pub struct JwkSet {
pub:
	keys []Jwk
}

struct JwkSetDocument {
	keys []map[string]json2.Any @[required]
}

// parse parses a single public JSON Web Key. Symmetric keys (`kty` `oct` or a
// `k` member) and private-key members (`d`, `p`, `q`, `dp`, `dq`, `qi`, `oth`)
// are rejected.
pub fn parse(source string) !Jwk {
	values := decode_object(source, 'JWK')!
	return parse_object(values) or { return error('invalid JWK: ${err.msg()}') }
}

// str returns the JWK serialized as a compact JSON object. Members that are
// not set are omitted.
pub fn (j Jwk) str() string {
	return json2.encode(j)
}

// parse_set parses a JSON Web Key Set. Keys with an unsupported type, curve, or
// algorithm are ignored per RFC 7517 section 5; malformed or private keys return an error.
pub fn parse_set(source string) !JwkSet {
	document := json2.decode[JwkSetDocument](source, strict: true) or {
		return error('invalid JWKS JSON: ${err.msg()}')
	}
	reject_duplicate_members(source)!
	mut keys := []Jwk{}
	for i, values in document.keys {
		key := parse_object(values) or {
			if err.msg().starts_with('unsupported ') {
				continue
			}
			return error('invalid JWKS key at index ${i}: ${err.msg()}')
		}
		keys << key
	}
	return JwkSet{
		keys: keys
	}
}

// key returns the first key in the set whose `kid` member equals `kid`.
pub fn (set JwkSet) key(kid string) ?Jwk {
	for key in set.keys {
		if key.kid == kid {
			return key
		}
	}
	return none
}

// thumbprint returns the RFC 7638 SHA-256 thumbprint of the key, encoded as
// base64url without padding.
pub fn (j Jwk) thumbprint() !string {
	j.validate()!
	canonical := match j.kty {
		'EC' {
			'{"crv":${json2.encode(j.crv)},"kty":"EC","x":${json2.encode(j.x)},"y":${json2.encode(j.y)}}'
		}
		'OKP' { '{"crv":${json2.encode(j.crv)},"kty":"OKP","x":${json2.encode(j.x)}}' }
		'RSA' { '{"e":${json2.encode(j.e)},"kty":"RSA","n":${json2.encode(j.n)}}' }
		else { return error('unsupported JWK key type "${j.kty}"') }
	}
	digest := sha256.sum(canonical.bytes())
	return base64.url_encode(digest)
}

// public_key_bytes returns the raw 32-byte public key for OKP Ed25519 keys.
pub fn (j Jwk) public_key_bytes() ![]u8 {
	j.validate()!
	if j.kty != 'OKP' || j.crv != 'Ed25519' {
		return error('public_key_bytes is only supported for OKP Ed25519 keys')
	}
	return decode_base64url(j.x, 'x')
}

// decode_object decodes a JSON object into its members and rejects duplicate
// member names, which RFC 7517 section 4 forbids.
fn decode_object(source string, label string) !map[string]json2.Any {
	values := json2.decode[map[string]json2.Any](source, strict: true) or {
		return error('invalid ${label} JSON: ${err.msg()}')
	}
	reject_duplicate_members(source)!
	return values
}

// reject_duplicate_members scans every JSON object in source and rejects a
// repeated member name. json2 keeps the last duplicate, so the scan works on
// the raw text of an already validated document.
fn reject_duplicate_members(source string) ! {
	mut objects := []map[string]bool{}
	mut i := 0
	for i < source.len {
		match source[i] {
			`{` {
				objects << map[string]bool{}
				i++
			}
			`}` {
				if objects.len > 0 {
					objects.delete_last()
				}
				i++
			}
			`"` {
				start := i
				i++
				for i < source.len && source[i] != `"` {
					if source[i] == `\\` {
						i++
					}
					i++
				}
				i++ // closing quote
				end := i
				mut next := i
				for next < source.len && source[next] in [` `, `\t`, `\r`, `\n`] {
					next++
				}
				// A string followed by a colon is an object member name.
				if next < source.len && source[next] == `:` && objects.len > 0 {
					name := json2.decode[string](source[start..end], strict: true)!
					last := objects.len - 1
					mut seen := objects[last]
					if name in seen {
						return error('duplicate JSON member: ${name}')
					}
					seen[name] = true
					objects[last] = seen
				}
			}
			else {
				i++
			}
		}
	}
}

// parse_object builds and validates a JWK from its decoded members.
fn parse_object(values map[string]json2.Any) !Jwk {
	for name in ['k', 'd', 'p', 'q', 'dp', 'dq', 'qi', 'oth'] {
		if name in values {
			if name == 'k' {
				return error('symmetric JWK member "k" is not supported; only public verification keys are accepted')
			}
			return error('private JWK member "${name}" is not supported; only public verification keys are accepted')
		}
	}
	kty := required_string(values, 'kty')!
	if kty == 'oct' {
		return error('symmetric JWK key type "oct" is not supported; only public verification keys are accepted')
	}
	key := Jwk{
		kty: kty
		crv: optional_string(values, 'crv')!
		x:   optional_string(values, 'x')!
		y:   optional_string(values, 'y')!
		n:   optional_string(values, 'n')!
		e:   optional_string(values, 'e')!
		kid: optional_string(values, 'kid')!
		use: optional_string(values, 'use')!
		alg: optional_string(values, 'alg')!
	}
	key.validate()!
	return key
}

// required_string returns a non-empty string member.
fn required_string(values map[string]json2.Any, name string) !string {
	value := values[name] or { return error('missing required member "${name}"') }
	if value is string {
		if value == '' {
			return error('member "${name}" must not be empty')
		}
		return value
	}
	return error('member "${name}" must be a string')
}

// optional_string returns a string member, or an empty string when absent.
fn optional_string(values map[string]json2.Any, name string) !string {
	value := values[name] or { return '' }
	if value is string {
		return value
	}
	return error('member "${name}" must be a string')
}

// validate checks the members required by kty, the base64url encoding of the
// key material, the curve, and the algorithm when it is set.
fn (j Jwk) validate() ! {
	match j.kty {
		'EC' {
			if j.crv == '' {
				return error('EC JWK is missing required member "crv"')
			}
			if j.x == '' {
				return error('EC JWK is missing required member "x"')
			}
			if j.y == '' {
				return error('EC JWK is missing required member "y"')
			}
			mut coordinate_size := 0
			match j.crv {
				'P-256' { coordinate_size = 32 }
				'P-384' { coordinate_size = 48 }
				'P-521' { coordinate_size = 66 }
				else {
					return error('unsupported EC curve "${j.crv}" (supported: P-256, P-384, P-521)')
				}
			}
			x := decode_base64url(j.x, 'x')!
			y := decode_base64url(j.y, 'y')!
			if x.len != coordinate_size || y.len != coordinate_size {
				return error('EC JWK coordinates must be ${coordinate_size} bytes each for curve ${j.crv}')
			}
		}
		'OKP' {
			if j.crv == '' {
				return error('OKP JWK is missing required member "crv"')
			}
			if j.x == '' {
				return error('OKP JWK is missing required member "x"')
			}
			if j.crv != 'Ed25519' {
				return error('unsupported OKP curve "${j.crv}" (supported: Ed25519)')
			}
			x := decode_base64url(j.x, 'x')!
			if x.len != ed25519.public_key_size {
				return error('OKP Ed25519 JWK member "x" must be ${ed25519.public_key_size} bytes')
			}
		}
		'RSA' {
			if j.n == '' {
				return error('RSA JWK is missing required member "n"')
			}
			if j.e == '' {
				return error('RSA JWK is missing required member "e"')
			}
			for member, encoded in {
				'n': j.n
				'e': j.e
			} {
				value := decode_base64url(encoded, member)!
				if value.len == 0 || value[0] == 0 {
					return error('RSA member "${member}" must be a positive integer without leading zeros')
				}
			}
		}
		else {
			return error('unsupported JWK key type "${j.kty}" (supported: EC, OKP, RSA)')
		}
	}
	j.validate_algorithm()!
}

// validate_algorithm rejects an `alg` member that is unknown or inconsistent
// with the key type and curve.
fn (j Jwk) validate_algorithm() ! {
	if j.alg == '' {
		return
	}
	match j.alg {
		'ES256' {
			if j.kty != 'EC' || j.crv != 'P-256' {
				return error('algorithm "ES256" requires an EC P-256 key')
			}
		}
		'ES384' {
			if j.kty != 'EC' || j.crv != 'P-384' {
				return error('algorithm "ES384" requires an EC P-384 key')
			}
		}
		'ES512' {
			if j.kty != 'EC' || j.crv != 'P-521' {
				return error('algorithm "ES512" requires an EC P-521 key')
			}
		}
		'EdDSA' {
			if j.kty != 'OKP' || j.crv != 'Ed25519' {
				return error('algorithm "EdDSA" requires an OKP Ed25519 key')
			}
		}
		'RS256', 'PS256' {
			if j.kty != 'RSA' {
				return error('algorithm "${j.alg}" requires an RSA key')
			}
		}
		else {
			return error('unsupported JWK algorithm "${j.alg}"')
		}
	}
}

// decode_base64url decodes an unpadded, canonical base64url member value.
fn decode_base64url(encoded string, member string) ![]u8 {
	if encoded.len == 0 {
		return error('JWK member "${member}" is empty')
	}
	if encoded.len % 4 == 1 {
		return error('invalid base64url in JWK member "${member}": invalid length')
	}
	for ch in encoded {
		if !((ch >= `a` && ch <= `z`) || (ch >= `A` && ch <= `Z`)
			|| (ch >= `0` && ch <= `9`) || ch == `-` || ch == `_`) {
			return error('invalid base64url character in JWK member "${member}"')
		}
	}
	decoded := base64.url_decode(encoded)
	if base64.url_encode(decoded) != encoded {
		return error('noncanonical base64url in JWK member "${member}"')
	}
	return decoded
}
