## Description

`crypto.hkdf` implements HKDF, the HMAC-based Extract-and-Expand key
derivation function defined in [RFC 5869](https://tools.ietf.org/html/rfc5869).
It expands limited input keying material into one or more cryptographically
strong secret keys, for example to derive separate encryption and
authentication keys from one shared secret. The implementation is based on
Go's `crypto/hkdf`.

- `hkdf.key(h, secret, salt, info, key_length)` runs extract and expand in one
  call and is what most programs want. Salt and info may be empty.
- `hkdf.extract(h, secret, salt)` returns a pseudorandom key (PRK) for reuse
  with several `expand` calls and different context values.
- `hkdf.expand(h, pseudorandom_key, info, key_length)` expands a PRK to
  `key_length` bytes.

`h` is a hash constructor such as `sha256.new`, `sha512.new384` or `sha1.new`.

```v
import crypto.hkdf
import crypto.sha256

fn main() {
	secret := 'input key material'.bytes()
	salt := 'salt'.bytes()
	key := hkdf.key(sha256.new, secret, salt, 'context info', 32) or { panic(err) }
	assert key.len == 32
}
```
