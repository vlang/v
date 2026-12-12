# x.crypto.paseto

`x.crypto.paseto` implements [PASETO](https://paseto.io) version 2 tokens, as
defined by the [PASETO specification](https://github.com/paseto-standard/paseto-spec):

- `v2.local`: encrypted tokens using XChaCha20-Poly1305 with a 32-byte symmetric key.
- `v2.public`: signed tokens using Ed25519 with a 64-byte private key or a
  32-byte public key.

Both purposes support an optional footer, which is authenticated but not encrypted.

## Security

The version and purpose are fixed by the function that creates or parses a token;
they are never taken from the token itself. `parse_local` only ever decrypts with
XChaCha20-Poly1305 and `parse_public` only ever verifies Ed25519 signatures, so a
token cannot choose its own cryptography.

Tokens are rejected unless they use the exact `v2.local.` or `v2.public.` header,
unpadded canonical Base64url segments, and a payload with a complete nonce,
authentication tag or signature. Registered claims are validated before the payload
is decoded into the requested claims type.

For `v2.local`, a fresh 24-byte random seed is hashed with BLAKE2b (24-byte output,
seed as key) over the message to produce the nonce, as the v2 specification
requires. A nonce must never be reused with the same key.

## Claims

`StandardClaims` has the registered claims `iss`, `sub`, `aud`, `exp`, `nbf`,
`iat` and `jti`. Like `x.crypto.jwt`, `exp`, `nbf` and `iat` are Unix seconds in
`StandardClaims`. When parsing, registered timestamps may also be RFC 3339 strings;
they are validated the same way, and a custom claims struct can keep them as
strings. Tokens are checked against the current time by default; `ParseOptions`
controls `validate_exp`, `validate_nbf`, `leeway` (seconds), `current_time`, and
expected issuer, audience and subject values.

## Usage

### Encrypting and parsing a v2.local token

```v
import time
import x.crypto.paseto

fn main() {
	key := []u8{len: paseto.local_key_size, init: 7}
	claims := paseto.StandardClaims{
		sub: 'user-123'
		iss: 'auth.example.com'
		exp: time.now().unix() + 3600
	}
	token := paseto.sign_local(claims, key, paseto.SignOptions{}) or { panic(err) }
	parsed := paseto.parse_local[paseto.StandardClaims](token, key, paseto.ParseOptions{
		expected_issuer: 'auth.example.com'
	}) or {
		panic(err)
	}
	println(parsed.claims.sub or { '' })
}
```

### Signing and verifying a v2.public token

```v
import crypto.ed25519
import x.crypto.paseto

struct MyClaims {
	paseto.StandardClaims
pub mut:
	role string
}

fn main() {
	public_key, private_key := ed25519.generate_key() or { panic(err) }
	claims := MyClaims{
		StandardClaims: paseto.StandardClaims{
			sub: 'user-42'
		}
		role:           'admin'
	}
	token := paseto.sign_public(claims, private_key, paseto.SignOptions{
		footer: 'key-2026'.bytes()
	}) or {
		panic(err)
	}
	parsed := paseto.parse_public[MyClaims](token, public_key, paseto.ParseOptions{}) or {
		panic(err)
	}
	println(parsed.claims.role)
	println(parsed.footer.bytestr())
}
```

### Working with raw payloads

```v
import x.crypto.paseto

fn main() {
	key := []u8{len: paseto.local_key_size, init: 1}
	token := paseto.encrypt_local('raw payload'.bytes(), key, []u8{}) or { panic(err) }
	raw := paseto.decrypt_local(token, key) or { panic(err) }
	println(raw.payload.bytestr())
}
```
