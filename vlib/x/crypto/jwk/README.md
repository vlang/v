# x.crypto.jwk

`x.crypto.jwk` parses JSON Web Keys (JWK) and JSON Web Key Sets (JWKS) as
defined by RFC 7517, and computes RFC 7638 key thumbprints. It is meant for
public verification keys, such as the keys published by an identity provider.

## Supported keys

- `EC` with curves `P-256`, `P-384` and `P-521` (`crv`, `x`, `y`)
- `OKP` with curve `Ed25519` (`crv`, `x`)
- `RSA` (`n`, `e`)

`kty`, `kid`, `use` and `alg` are the common members. `alg`, when present, must
agree with the key: `ES256` with EC P-256, `ES384` with EC P-384, `ES512` with
EC P-521, `EdDSA` with OKP Ed25519, and `RS256` or `PS256` with RSA. Unknown key
types, curves and algorithms are rejected.

Symmetric keys (`kty` `oct` or a `k` member) and private-key members (`d`,
`p`, `q`, `dp`, `dq`, `qi`, `oth`) are rejected with an error instead of being
silently ignored: this module only represents public keys. Member values must
be strings, and `x`, `y`, `n` and `e` must be canonical, unpadded base64url.
RSA integers must be positive and omit leading zero octets.
Duplicate member names are rejected.

## Usage

```v
import x.crypto.jwk

fn main() {
	ec_key := '{"kty":"EC","crv":"P-256",' +
		'"x":"MKBCTNIcKUSDii11ySs3526iDZ8AiTo7Tu6KPAqv7D4",' +
		'"y":"4Etl6SRW2YiLUrN5vfvVHuhp7x8PxltmWWlbbM4IFyM",' +
		'"use":"sig","kid":"ec-1"}'
	ed_key := '{"kty":"OKP","crv":"Ed25519",' +
		'"x":"11qYAYKxCrfVS_7TyWQHOg7hcvPapiMlrwIaaPcHURo","kid":"ed-1"}'
	set := jwk.parse_set('{"keys":[${ec_key},${ed_key}]}')!

	ec := set.key('ec-1') or {
		println('no key with that kid')
		return
	}
	println('key type: ${ec.kty}, curve: ${ec.crv}')
	thumbprint := ec.thumbprint()!
	println('thumbprint: ${thumbprint}')

	ed := set.key('ed-1') or { panic('missing Ed25519 key') }
	raw := ed.public_key_bytes()!
	println('Ed25519 public key: ${raw.len} bytes')

	if key := jwk.parse('{"kty":"oct","k":"AQAB"}') {
		println('unexpectedly accepted: ${key.kty}')
	} else {
		println('symmetric key rejected')
	}
}
```

`Jwk.str()` serializes a key back to compact JSON, omitting members that are
not set. `JwkSet.key(kid)` returns the first key with that `kid`, or `none`.
