## Description

`crypto` is a module that exposes cryptographic algorithms to V programs.

Each submodule implements things differently, so be sure to consider the documentation
of the specific algorithm you need, but in general, the method is to create a `cipher`
struct using one of the module functions, and then to call the `encrypt` or `decrypt`
method on that struct to actually encrypt or decrypt your data.

This module is a work-in-progress. For example, the AES implementation currently requires you
to create a destination buffer of the correct size to receive the decrypted data, and the AesCipher
`encrypt` and `decrypt` functions only operate on the first block of the `src`.

The implementations here are loosely based on [Go's crypto package](https://pkg.go.dev/crypto).

Use `crypto.rand.bytes(n)` to allocate `n` cryptographically secure random bytes, or
`crypto.rand.read(mut buffer)` to fill an existing buffer. Both APIs use the operating
system's cryptographically secure random source and can return an error. The separate
`rand` module provides faster, seedable pseudorandom generators for non-security-sensitive uses.

## Submodules

- Ciphers: `aes`, `blowfish`, `chacha20`, `des`, `rc4`; the shared interfaces and block
  modes (`cbc`, `ctr`, `ofb`, `cfb`) live in `cipher`.
- Authenticated encryption: `chacha20poly1305`.
- Hashes: `md5`, `sha1`, `sha256`, `sha512`, `sha3`, `blake2b`, `blake2s`,
  `blake3`, `ripemd160`.
- MACs and key derivation: `hmac`, `poly1305`, `hkdf`, `pbkdf2`, `scrypt`, `bcrypt`,
  `argon2`.
- Public key cryptography and certificates: `ecdsa`, `ed25519`, `x25519`, `x509`, `pem`.
- Authentication: `scram`.
- Randomness and constant-time helpers: `rand`, `subtle`.

## Examples

### Streamed SHA checksums

SHA-1 and SHA-2 digests accept a stream through repeated `write()` calls. The total stream
can exceed 2 GiB on 32-bit targets; each individual input buffer must fit in an array.
Call `sum([])` to obtain the current checksum while preserving the digest for further writes.

### HMAC for many messages with one key

`hmac.new` is a one-shot HMAC that accepts any hash function. To authenticate many messages
with the same key, use `hmac.new_hmac`: it processes the key once, and after that `write()`
and `sum_into()` do not allocate. Each `sum_into()` completes one message, and the next
`write()` starts a new one. It supports `crypto.sha1`, `crypto.sha256` and `crypto.sha512`
digests.

```v
import crypto.hmac
import crypto.sha256

fn main() {
	mut mac := hmac.new_hmac(sha256.new, 'secret key'.bytes())
	mut tag := []u8{len: mac.size()}
	for message in ['first message', 'second message'] {
		mac.write(message.bytes())!
		mac.sum_into(mut tag)
		println('${message}: ${tag.hex()}')
	}
}
```

### Prime generation

Use `crypto.rand.prime(bits)` to generate an odd prime with exactly `bits` bits. Its two
highest bits are set, so multiplying two primes of the same size produces a `2 * bits`-bit
RSA modulus. `crypto.rand.safe_prime(bits)` additionally requires `(p - 1) / 2` to be prime
and is considerably slower. Both functions use the operating system's cryptographically
secure random source and can return an error.

```v norun
import crypto.rand

fn main() {
	p := rand.prime(256)!
	safe := rand.safe_prime(256)!
	assert p.bit_len() == 256
	assert safe.bit_len() == 256
}
```

### Constant-time comparisons

Use `crypto.subtle` for low-level helpers whose running time does not depend on secret data:

```v
import crypto.subtle

fn main() {
	expected := [u8(1), 2, 3]
	actual := [u8(1), 2, 3]
	assert subtle.constant_time_compare(expected, actual) == 1
}
```

### Wiping secrets

Use `subtle.secure_zero` to wipe a secret once you are done with it.
The C compiler cannot optimize these writes away:

```v
import crypto.subtle

fn main() {
	mut key := [u8(1), 2, 3]
	subtle.secure_zero(mut key)
	assert key == [u8(0), 0, 0]
}
```

An `hmac.Hmac` keeps states that are equivalent to its key. Wipe them with
`unsafe { mac.wipe() }` when you are done with the key. See the README of `crypto.hmac`.
An AES cipher keeps round keys that are equivalent to its key; `wipe()` wipes them.
See the README of `crypto.aes`.
An `ed25519.PrivateKey` is a byte array: wipe it with `subtle.secure_zero` too. See the README of
`crypto.ed25519`.

### AES

```v
import crypto.aes
import crypto.rand

fn main() {
	// remember to save this key somewhere if you ever want to decrypt your data
	key := rand.bytes(32)!
	println('KEY: ${key}')

	// this data is one block (16 bytes) big
	mut data := 'THIS IS THE DATA'.bytes()

	println('generating cipher')
	mut cipher := aes.new_cipher(key)!

	println('performing encryption')
	mut encrypted := []u8{len: aes.block_size}
	cipher.encrypt(mut encrypted, data)
	println(encrypted)

	println('performing decryption')
	mut decrypted := []u8{len: aes.block_size}
	cipher.decrypt(mut decrypted, encrypted)
	println(decrypted)

	assert decrypted == data

	// wipe the round keys once the key is no longer needed
	if mut cipher is aes.AesCipher {
		unsafe { cipher.wipe() }
	}
}
```

### JWT

```v
import crypto.hmac
import crypto.sha256
import encoding.base64
import json2
import time

struct JwtHeader {
	alg string
	typ string
}

struct JwtPayload {
	sub  string
	name string
	iat  int
}

fn main() {
	sw := time.new_stopwatch()
	secret := 'your-256-bit-secret'
	token := make_token(secret)
	ok := auth_verify(secret, token)
	pl := decode_payload(token) or { panic(err) }
	dt := sw.elapsed().microseconds()
	println('token: ${token}')
	println('auth_verify(secret, token): ${ok}')
	println('decode_payload(token): ${pl}')
	println('Elapsed time: ${dt} uS')
}

fn make_token(secret string) string {
	header := base64.url_encode(
		json2.encode(JwtHeader{'HS256', 'JWT'}, escape_unicode: true).bytes(),
	)
	payload := base64.url_encode(json2.encode(JwtPayload{'1234567890', 'John Doe', 1516239022},
		escape_unicode: true
	).bytes())
	signature := base64.url_encode(
		hmac.new(secret.bytes(), '${header}.${payload}'.bytes(), sha256.sum, sha256.block_size),
	)
	jwt := '${header}.${payload}.${signature}'
	return jwt
}

fn auth_verify(secret string, token string) bool {
	token_split := token.split('.')
	signature_mirror := hmac.new(
		secret.bytes(),
		'${token_split[0]}.${token_split[1]}'.bytes(),
		sha256.sum,
		sha256.block_size,
	)
	signature_from_token := base64.url_decode(token_split[2])
	return hmac.equal(signature_from_token, signature_mirror)
}

fn decode_payload(token string) !JwtPayload {
	token_split := token.split('.')
	payload := json2.decode[JwtPayload](base64.url_decode_str(token_split[1]))!
	return payload
}
```

### HKDF

```v
import crypto.hkdf
import crypto.sha256

fn main() {
	secret := 'shared secret'.bytes()
	salt := 'salt'.bytes()
	info := 'session keys'
	key := hkdf.key(sha256.new, secret, salt, info, 32)!
	assert key.len == 32
}
```

### Argon2 Password Hashing

```v
import crypto.argon2

fn main() {
	hash := argon2.generate_from_password('correct horse battery staple'.bytes())!
	println(hash)

	argon2.compare_hash_and_password('correct horse battery staple'.bytes(), hash.bytes())!
}
```

### bcrypt Password Hashing

```v
import crypto.bcrypt

fn main() {
	password := 'correct horse battery staple'.bytes()
	hash := bcrypt.generate_from_password(password, bcrypt.default_cost)!
	println(hash)

	bcrypt.compare_hash_and_password(password, hash.bytes())!
}
```

### scrypt

`scrypt` is a memory-hard key derivation function (RFC 7914). `n` must be a power of two.
For password storage OWASP recommends at least `(n: 2^17, r: 8, p: 1)` (or `(n: 2^14, r: 8, p: 5)`);
tune the parameters for your hardware. Smaller values such as `(n: 16384, r: 8, p: 1)` are only a
low-cost interactive/demo profile, not a password-storage profile.

```v
import crypto.rand
import crypto.scrypt

fn main() {
	password := 'correct horse battery staple'.bytes()
	// generate and persist a unique random salt per password
	salt := rand.bytes(16)!
	// tune the work factor for your deployment (OWASP suggests n >= 2^17 for password storage)
	key := scrypt.scrypt(password, salt, 131072, 8, 1, 32)!
	assert key.len == 32
}
```

### PBKDF2

`pbkdf2` derives a key from a password (RFC 8018). For password storage prefer a
memory-hard function such as `argon2` or `scrypt`; if you must use PBKDF2, use a high
iteration count and tune it for your hardware. OWASP currently recommends at least
600_000 iterations for PBKDF2-HMAC-SHA256.

```v
import crypto.pbkdf2
import crypto.rand
import crypto.sha256

fn main() {
	password := 'correct horse battery staple'.bytes()
	// generate and persist a unique random salt per password
	salt := rand.bytes(16)!
	// tune the iteration count for your deployment (OWASP suggests 600_000+ for SHA-256)
	key := pbkdf2.key(password, salt, 600_000, 32, sha256.new())!
	assert key.len == 32
}
```
