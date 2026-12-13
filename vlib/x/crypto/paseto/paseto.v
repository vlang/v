// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module paseto

import crypto.blake2b
import crypto.ed25519
import crypto.rand
import encoding.base64
import encoding.binary
import json2
import time
import x.crypto.chacha20
import x.crypto.chacha20poly1305

// local_key_size is the size in bytes of the symmetric key used by v2.local tokens.
pub const local_key_size = 32

// nonce_size is the size in bytes of the nonce used by v2.local tokens.
pub const nonce_size = 24

const header_local = 'v2.local.'
const header_public = 'v2.public.'

// StandardClaims contains the registered PASETO claims: iss, sub, aud, exp, nbf,
// iat and jti. The exp, nbf and iat timestamps are Unix seconds, matching
// x.crypto.jwt; a claims struct with RFC 3339 string timestamps can be used with
// the generic sign and parse functions instead.
pub struct StandardClaims {
pub mut:
	iss ?string // Issuer
	sub ?string // Subject
	aud ?string // Audience
	exp ?i64    // Expiration time (Unix seconds)
	nbf ?i64    // Not before (Unix seconds)
	iat ?i64    // Issued at (Unix seconds)
	jti ?string // Token identifier
}

// SignOptions configures token creation.
pub struct SignOptions {
pub:
	footer []u8 // Optional footer, authenticated but not encrypted
}

// ParseOptions configures token parsing, claim validation and verification.
pub struct ParseOptions {
pub:
	validate_exp      bool = true
	validate_nbf      bool = true
	leeway            i64
	current_time      ?i64
	expected_issuer   ?string
	expected_audience ?string
	expected_subject  ?string
}

// Token is a parsed and authenticated PASETO token.
pub struct Token[T] {
pub:
	claims T
	footer []u8
	raw    string
}

// RawToken is an authenticated PASETO payload before claims decoding.
pub struct RawToken {
pub:
	payload []u8
	footer  []u8
}

// TokenParts holds the decoded payload and footer of a PASETO token.
struct TokenParts {
	payload []u8
	footer  []u8
}

// RegisteredClaims holds the registered claim values extracted from a payload,
// with exp, nbf and iat normalized to Unix seconds.
struct RegisteredClaims {
mut:
	iss ?string
	sub ?string
	aud ?string
	exp ?i64
	nbf ?i64
	iat ?i64
	jti ?string
}

// pre_auth_encode encodes pieces using PASETO's pre-authentication encoding (PAE):
// the little-endian u64 piece count, then each piece's little-endian u64 length
// followed by its bytes.
pub fn pre_auth_encode(pieces []string) []u8 {
	mut total := 8
	for piece in pieces {
		total += 8 + piece.len
	}
	mut out := []u8{cap: total}
	out << le64(u64(pieces.len))
	for piece in pieces {
		out << le64(u64(piece.len))
		out << piece.bytes()
	}
	return out
}

// le64 encodes n as 8 little-endian bytes with the most significant bit cleared.
fn le64(n u64) []u8 {
	mut out := []u8{len: 8}
	binary.little_endian_put_u64(mut out, n & 0x7fff_ffff_ffff_ffff)
	return out
}

// sign_local serializes claims as JSON and encrypts them into a v2.local token
// using key, a 32-byte XChaCha20-Poly1305 key.
pub fn sign_local[T](claims T, key []u8, options SignOptions) !string {
	payload := json2.encode(claims, escape_unicode: true)
	return encrypt_local(payload.bytes(), key, options.footer)
}

// encrypt_local encrypts message into a v2.local token using key, a 32-byte
// XChaCha20-Poly1305 key. A fresh random 24-byte seed is generated and the nonce
// is its BLAKE2b hash (24-byte output) keyed over message, as the v2 specification
// prescribes.
pub fn encrypt_local(message []u8, key []u8, footer []u8) !string {
	seed := rand.bytes(nonce_size)!
	nonce := derive_nonce(message, seed)!
	return encrypt_local_with_nonce(message, key, footer, nonce)!
}

// derive_nonce derives a v2.local nonce from a random seed and the message.
fn derive_nonce(message []u8, seed []u8) ![]u8 {
	mut digest := blake2b.new_digest(u8(nonce_size), seed)!
	digest.write(message)!
	return digest.checksum()
}

// encrypt_local_with_nonce encrypts message into a v2.local token using the
// supplied 24-byte nonce. The nonce must never be reused with the same key.
pub fn encrypt_local_with_nonce(message []u8, key []u8, footer []u8, nonce []u8) !string {
	if key.len != local_key_size {
		return error('PASETO v2.local key must be ${local_key_size} bytes, got ${key.len}')
	}
	if nonce.len != nonce_size {
		return error('PASETO v2.local nonce must be ${nonce_size} bytes, got ${nonce.len}')
	}
	pre_auth := pre_auth_encode([header_local, nonce.bytestr(), footer.bytestr()])
	ciphertext := chacha20poly1305.encrypt(message, key, nonce, pre_auth, chacha20.Options{})!
	mut payload := []u8{cap: nonce.len + ciphertext.len}
	payload << nonce
	payload << ciphertext
	return encode_token(header_local, payload, footer)
}

// decrypt_local authenticates and decrypts a v2.local token with key, a 32-byte
// XChaCha20-Poly1305 key, returning the plaintext payload and footer.
pub fn decrypt_local(token string, key []u8) !RawToken {
	if key.len != local_key_size {
		return error('PASETO v2.local key must be ${local_key_size} bytes, got ${key.len}')
	}
	parts := split_token(token, header_local)!
	if parts.payload.len < nonce_size + chacha20poly1305.tag_size {
		return error('PASETO v2.local payload is too short')
	}
	nonce := parts.payload[..nonce_size]
	ciphertext := parts.payload[nonce_size..]
	pre_auth := pre_auth_encode([header_local, nonce.bytestr(), parts.footer.bytestr()])
	plaintext := chacha20poly1305.decrypt(ciphertext, key, nonce, pre_auth, chacha20.Options{}) or {
		return error('PASETO v2.local decryption failed (wrong key or tampered token): ${err.msg()}')
	}
	return RawToken{
		payload: plaintext
		footer:  parts.footer
	}
}

// parse_local authenticates and decrypts a v2.local token, validates the
// registered claims and decodes the payload into T.
pub fn parse_local[T](token string, key []u8, options ParseOptions) !Token[T] {
	raw := decrypt_local(token, key)!
	claims := decode_claims[T](raw.payload, options)!
	return Token[T]{
		claims: claims
		footer: raw.footer
		raw:    token
	}
}

// sign_public serializes claims as JSON and signs them into a v2.public token
// using private_key, a 64-byte Ed25519 private key.
pub fn sign_public[T](claims T, private_key []u8, options SignOptions) !string {
	payload := json2.encode(claims, escape_unicode: true)
	return sign_public_raw(payload.bytes(), private_key, options.footer)
}

// sign_public_raw signs message into a v2.public token using private_key, a
// 64-byte Ed25519 private key.
pub fn sign_public_raw(message []u8, private_key []u8, footer []u8) !string {
	if private_key.len != ed25519.private_key_size {
		return error('PASETO v2.public private key must be ${ed25519.private_key_size} bytes, got ${private_key.len}')
	}
	m2 := pre_auth_encode([header_public, message.bytestr(), footer.bytestr()])
	signature := ed25519.sign(private_key, m2)!
	mut payload := []u8{cap: message.len + signature.len}
	payload << message
	payload << signature
	return encode_token(header_public, payload, footer)
}

// verify_public verifies a v2.public token with public_key, a 32-byte Ed25519
// public key, returning the signed payload and footer.
pub fn verify_public(token string, public_key []u8) !RawToken {
	if public_key.len != ed25519.public_key_size {
		return error('PASETO v2.public public key must be ${ed25519.public_key_size} bytes, got ${public_key.len}')
	}
	parts := split_token(token, header_public)!
	if parts.payload.len < ed25519.signature_size {
		return error('PASETO v2.public payload is too short')
	}
	message := parts.payload[..parts.payload.len - ed25519.signature_size]
	signature := parts.payload[parts.payload.len - ed25519.signature_size..]
	m2 := pre_auth_encode([header_public, message.bytestr(), parts.footer.bytestr()])
	valid := ed25519.verify(public_key, m2, signature) or {
		return error('PASETO v2.public signature verification failed: ${err.msg()}')
	}
	if !valid {
		return error('PASETO v2.public signature verification failed')
	}
	return RawToken{
		payload: message
		footer:  parts.footer
	}
}

// parse_public verifies a v2.public token, validates the registered claims and
// decodes the payload into T.
pub fn parse_public[T](token string, public_key []u8, options ParseOptions) !Token[T] {
	raw := verify_public(token, public_key)!
	claims := decode_claims[T](raw.payload, options)!
	return Token[T]{
		claims: claims
		footer: raw.footer
		raw:    token
	}
}

// encode_token assembles a PASETO token, appending the footer only when non-empty.
fn encode_token(header string, payload []u8, footer []u8) string {
	mut token := '${header}${base64.url_encode(payload)}'
	if footer.len > 0 {
		token += '.${base64.url_encode(footer)}'
	}
	return token
}

// split_token parses a token, requiring the exact fixed header and canonical
// unpadded base64url segments.
fn split_token(token string, header string) !TokenParts {
	parts := token.split('.')
	if parts.len != 3 && parts.len != 4 {
		return error('invalid PASETO token: expected 3 or 4 dot-separated parts')
	}
	if parts.len == 4 && parts[3].len == 0 {
		return error('invalid PASETO token: empty footer segment (omit the trailing period)')
	}
	got_header := '${parts[0]}.${parts[1]}.'
	if got_header != header {
		return error('invalid PASETO token: expected header "${header}", got "${got_header}"')
	}
	payload := decode_segment(parts[2])!
	footer := if parts.len == 4 { decode_segment(parts[3])! } else { []u8{} }
	return TokenParts{
		payload: payload
		footer:  footer
	}
}

// decode_segment strictly decodes unpadded base64url, rejecting padding,
// foreign characters and noncanonical trailing bits.
fn decode_segment(encoded string) ![]u8 {
	if encoded.len == 0 || encoded.len % 4 == 1 {
		return error('invalid PASETO base64url segment')
	}
	for ch in encoded {
		if !((ch >= `a` && ch <= `z`) || (ch >= `A` && ch <= `Z`)
			|| (ch >= `0` && ch <= `9`) || ch == `-` || ch == `_`) {
			return error('invalid PASETO base64url character')
		}
	}
	decoded := base64.url_decode(encoded)
	if base64.url_encode(decoded) != encoded {
		return error('noncanonical PASETO base64url segment')
	}
	return decoded
}

// decode_claims validates the registered claims and decodes the JSON payload into T.
fn decode_claims[T](payload []u8, options ParseOptions) !T {
	payload_json := payload.bytestr()
	values := decode_object(payload_json, 'claims')!
	registered := registered_claims(values)!
	validate_claims(registered, options)!
	claims := json2.decode[T](payload_json, strict: true) or {
		return error('failed to decode PASETO claims into requested type: ${err.msg()}')
	}
	return claims
}

// registered_claims extracts and type-checks the registered claims. String
// timestamps are read as RFC 3339 and integer timestamps as Unix seconds.
fn registered_claims(values map[string]json2.Any) !RegisteredClaims {
	mut claims := RegisteredClaims{}
	for name in ['iss', 'sub', 'aud', 'jti'] {
		if value := values[name] {
			if value is json2.Null {
				return error('invalid PASETO claim: ${name} cannot be null')
			}
			if value is string {
				match name {
					'iss' { claims.iss = value }
					'sub' { claims.sub = value }
					'aud' { claims.aud = value }
					'jti' { claims.jti = value }
					else {}
				}
			} else {
				return error('invalid PASETO claim: ${name} must be a string')
			}
		}
	}
	for name in ['exp', 'nbf', 'iat'] {
		if value := values[name] {
			if value is json2.Null {
				return error('invalid PASETO claim: ${name} cannot be null')
			}
			timestamp := claim_time(value, name)!
			match name {
				'exp' { claims.exp = timestamp }
				'nbf' { claims.nbf = timestamp }
				'iat' { claims.iat = timestamp }
				else {}
			}
		}
	}
	return claims
}

// claim_time converts an integer Unix timestamp or an RFC 3339 string to Unix seconds.
fn claim_time(value json2.Any, name string) !i64 {
	if value is string {
		parsed := time.parse_rfc3339(value) or {
			return error('invalid PASETO claim "${name}": ${err.msg()}')
		}
		return parsed.unix()
	}
	if value is f64 {
		if value != value || value < -9.2233720368547758e18 || value >= 9.2233720368547758e18
			|| f64(i64(value)) != value {
			return error('invalid PASETO claim "${name}": expected an integer Unix timestamp or an RFC 3339 string')
		}
		return i64(value)
	}
	if value is i64 {
		return value
	}
	if value is int {
		return i64(value)
	}
	return error('invalid PASETO claim "${name}": expected an integer Unix timestamp or an RFC 3339 string')
}

// validate_claims checks exp, nbf, issuer, audience and subject against options.
fn validate_claims(claims RegisteredClaims, options ParseOptions) ! {
	if options.leeway < 0 {
		return error('PASETO leeway must be nonnegative')
	}
	now := options.current_time or { time.now().unix() }

	if options.validate_exp {
		if exp := claims.exp {
			if now >= exp && u64(now) - u64(exp) >= u64(options.leeway) {
				return error('PASETO token has expired (exp: ${exp}, now: ${now})')
			}
		}
	}
	if options.validate_nbf {
		if nbf := claims.nbf {
			if now < nbf && u64(nbf) - u64(now) > u64(options.leeway) {
				return error('PASETO token not valid yet (nbf: ${nbf}, now: ${now})')
			}
		}
	}
	if expected := options.expected_issuer {
		if iss := claims.iss {
			if iss != expected {
				return error('PASETO token issuer mismatch: expected "${expected}", got "${iss}"')
			}
		} else {
			return error('PASETO token missing required issuer claim ("iss")')
		}
	}
	if expected := options.expected_audience {
		if aud := claims.aud {
			if aud != expected {
				return error('PASETO token audience mismatch: expected "${expected}", got "${aud}"')
			}
		} else {
			return error('PASETO token missing required audience claim ("aud")')
		}
	}
	if expected := options.expected_subject {
		if sub := claims.sub {
			if sub != expected {
				return error('PASETO token subject mismatch: expected "${expected}", got "${sub}"')
			}
		} else {
			return error('PASETO token missing required subject claim ("sub")')
		}
	}
}

// decode_object rejects duplicate top-level members, including escaped spellings
// of a key, before returning the parsed JSON object.
fn decode_object(source string, label string) !map[string]json2.Any {
	value := json2.decode[map[string]json2.Any](source, strict: true) or {
		return error('invalid PASETO ${label}: ${err.msg()}')
	}
	mut keys := map[string]bool{}
	mut depth := 0
	mut i := 0
	for i < source.len {
		if source[i] in [`{`, `[`] {
			depth++
		} else if source[i] in [`}`, `]`] {
			depth--
		} else if source[i] == `"` {
			start := i
			i++
			for i < source.len && source[i] != `"` {
				if source[i] == `\\` {
					i++
				}
				i++
			}
			i++
			end := i
			for i < source.len && source[i] in [` `, `\t`, `\r`, `\n`] {
				i++
			}
			if depth == 1 && i < source.len && source[i] == `:` {
				key := json2.decode[string](source[start..end], strict: true)!
				if key in keys {
					return error('duplicate PASETO ${label} member: ${key}')
				}
				keys[key] = true
			}
			continue
		}
		i++
	}
	return value
}
