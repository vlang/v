# chacha20poly1305

Chacha20Poly1305 Authenticated Encryption with Additional Data (AEAD) module for V Language

This module provides authenticated encryption with additional data (AEAD) algorithm in V Language.
It's backed by experimental `x.crypto.chacha20` symmetric key stream cipher encryption
module and `x.crypto.poly1305` message authentication code (MAC) module.

> [!Warning]
> This is an absolutely experimental module, which is subject to change.
> Please use it carefully, thoroughly and wisely.

## Supported features
The implemented features at the time of writing (2025/10/08) are: 
- The standard ChaCha20 and Poly1305 construct for IETF Protocols defined in [RFC 8439](https://datatracker.ietf.org/doc/html/rfc8439)
- ChaCha20 Poly1305 AEAD construct with 8-bytes nonce.
- Support for eXtended ChaCha20 Poly1305 AEAD construct with 24 bytes nonce.
- Support for nonce-misuse resistant and key-committing AEAD through ChaCha20-Poly1305-PSIV construction defined in the [A Robust Variant of ChaCha20-Poly1305](https://eprint.iacr.org/2025/222) paper. 

## Examples

```v
import encoding.hex
import x.crypto.chacha20poly1305

fn main() {
	// plaintext message to be encrypted and authenticated
	message := "Ladies and Gentlemen of the class of '99: If I could offer you only one 
	tip for the future, sunscreen would be it.".bytes()

	// sets your secure random key
	key := hex.decode('808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9f')!
	// give yours nonce
	nonce := hex.decode('070000004041424344454647')!
	// yours additional data
	aad := hex.decode('50515253c0c1c2c3c4c5c6c7')!

	// lets doing authenticated encryption
	ciphertext := chacha20poly1305.encrypt(message, key, nonce, aad)!

	// lets perform decryption back
	plaintext := chacha20poly1305.decrypt(ciphertext, key, nonce, aad)!

	assert plaintext == message
}
```

## Wiping the key

`new` and `new_psiv` copy the key, so you can wipe yours as soon as they return. The one-shot
functions wipe their own copies. For an instance from `new`, call `wipe` when you are done with
it; afterward `encrypt` and `decrypt` return an error. For one from `new_psiv`, call `free`.
Values that the compiler keeps on the stack or in registers are not wiped.

```v
import crypto.rand
import crypto.subtle
import x.crypto.chacha20poly1305

fn main() {
	mut key := rand.bytes(32)!
	mut c := chacha20poly1305.new(key, chacha20poly1305.nonce_size)!
	subtle.secure_zero(mut key)
	ciphertext := c.encrypt('hello'.bytes(), rand.bytes(12)!, [])!
	assert ciphertext.len == 5 + chacha20poly1305.tag_size
	if mut c is chacha20poly1305.Chacha20Poly1305 {
		c.wipe()
	}
}
```
