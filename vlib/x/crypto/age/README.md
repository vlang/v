# x.crypto.age

`x.crypto.age` implements the [age v1 file encryption format](https://c2sp.org/age),
a modern file encryption format built around a textual header that wraps a
128-bit file key, and a binary STREAM payload encrypted with
ChaCha20-Poly1305.

## Supported features

- X25519 recipients and identities, encoded with Bech32 (`age1...` recipients
  and `AGE-SECRET-KEY-1...` identities).
- scrypt passphrase recipients and identities (`-> scrypt` stanzas).
- ASCII armor (`-----BEGIN AGE ENCRYPTED FILE-----`).
- Multiple recipients per file.

Not implemented: plugin recipients, SSH recipients, the hybrid post-quantum
(X-Wing) recipient, tagged hardware-key recipients, and a streaming
reader/writer API. The whole file is processed in memory.

## Usage

```v
import x.crypto.age

fn main() {
	identity := age.generate_identity() or { panic(err) }
	recipient := age.identity_to_recipient(identity) or { panic(err) }

	ciphertext := age.encrypt('hello age'.bytes(), [recipient]) or { panic(err) }
	plaintext := age.decrypt(ciphertext, [identity]) or { panic(err) }
	println(plaintext.bytestr())
}
```

Passphrase encryption and ASCII armor:

```v
import x.crypto.age

fn main() {
	ciphertext := age.encrypt_with_passphrase('secret'.bytes(), 'password') or { panic(err) }
	plaintext := age.decrypt_with_passphrase(ciphertext, 'password') or { panic(err) }
	println(plaintext.bytestr())

	armored := age.armor(ciphertext)
	decoded := age.dearmor(armored) or { panic(err) }
	println(decoded.len == ciphertext.len)
}
```

`encrypt_with_passphrase` uses a scrypt work factor of 2^18. Use
`encrypt_with_passphrase_work_factor` to choose another value between 1 and 20.
The default requires 256 MiB of scrypt working memory. The maximum requires 1 GiB.

## Errors

File format and decryption errors use `age.AgeError`. Its `kind` field is
`.header`, `.hmac`, `.no_match`, `.payload` or `.armor`. Invalid arguments,
such as an empty recipient list, can return a plain error instead.

Decryption returns no plaintext if authentication fails.

## Test vectors

The `testdata` directory contains the official age testkit vectors from
[C2SP/CCTV](https://github.com/C2SP/CCTV), covering X25519, scrypt, STREAM,
header parsing and ASCII armor. See `testdata/README.md` for provenance and
coverage.
