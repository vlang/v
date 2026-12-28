# module chacha20

## chacha20

Chacha20 (and XChacha20) stream cipher encryption algorithm in pure V.
Its mostly based on [RFC 8439](https://datatracker.ietf.org/doc/html/rfc8439) 
and inspired by Go version of the same library.

## Status
This module already supports a 32-bit counter mode, and recently expanded 
to support a 64-bit counter mode. 
The implemented features at the time of writing (2025/09/22) are:
- Support for standard IETF ChaCha20 with 32-bit counter and 12 bytes nonce
- Support for eXtended ChaCha20 (XChaCha20) constructions with 24 bytes nonce, 
  with 32 or 64-bit counter. 
- Support for original ChaCha20 with 8 bytes nonce and 64-bit counter.

Example
-------

```v
import crypto.rand
import x.crypto.chacha20

fn main() {
	// 1. Creates a standard IETF variant, supplied with 12-bytes nonce
	key0 := rand.bytes(32)!
	nonce0 := rand.bytes(12)!

	mut c0 := chacha20.new_cipher(key0, nonce0)!
	// and then, do work with the c0 that was just created

	// 2. Creates an original (DJ Bernstein) variant, supplied with 8-bytes nonce
	key1 := rand.bytes(32)!
	nonce1 := rand.bytes(8)!

	mut c1 := chacha20.new_cipher(key1, nonce1)!
	// do with yours cipher

	// 3. Creates an eXtended ChaCha20 construction with 64-bit counter
	key2 := rand.bytes(32)!
	nonce2 := rand.bytes(24)!

	mut c2 := chacha20.new_cipher(key2, nonce2, use_64bit_counter: true)!
	// do with yours cipher
}
```

`c.clone()` copies the current stream position and any buffered bytes, just like `*c`.
Both forms work with `-autofree`. Never use the copies to encrypt different messages
with the same key and nonce.

## Wiping the key

`Cipher.wipe` overwrites the key, the nonce and the buffered key stream with zeros. `Cipher.free`
does the same, and the one-shot `encrypt` and `decrypt` functions wipe their own copies. Every
copy of a `Cipher` value has its own key and buffer, so wipe each copy. The key that you pass in
is yours to wipe, with `crypto.subtle.secure_zero`. Values that the compiler keeps on the stack or
in registers are not wiped.

```v
import crypto.rand
import crypto.subtle
import x.crypto.chacha20

fn main() {
	mut key := rand.bytes(32)!
	mut c := chacha20.new_cipher(key, rand.bytes(12)!)!
	// the cipher has its own copy of the key
	subtle.secure_zero(mut key)
	mut out := []u8{len: 5}
	c.xor_key_stream(mut out, 'hello'.bytes())
	c.wipe()
}
```

## Complete example

```v
module main

import encoding.hex
import x.crypto.chacha20

fn main() {
	// example of random key
	// you should make sure the key (and nonce) are random enough.
	// The security guarantees of the ChaCha20 require that the same nonce
	// value is never used twice with the same key.
	key := hex.decode('bf32a829ebf86d23f6a32a74ef0333401e54a6b2900d35bfadef82c5d49da15f')!
	nonce := hex.decode('a7d7cf3405631f25cc1054bd')!

	input := 'Good of gambler'.bytes()

	// encrypt and the decrypt back
	output := chacha20.encrypt(key, nonce, input)!
	input_back := chacha20.decrypt(key, nonce, output)!

	// should true
	assert input == input_back
}
```
