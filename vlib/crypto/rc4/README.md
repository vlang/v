## Description

`crypto.rc4` implements the RC4 stream cipher: `new_cipher(key) !&Cipher`
creates a keyed cipher, `xor_key_stream(mut dst, src)` encrypts or decrypts
(the same operation), `reset()` restores the keyed state, and `free()`
releases the cipher.

RC4 is cryptographically broken and must not be used in new protocols; it is
provided for compatibility with existing data.

```v
import crypto.rc4

fn main() {
	key := 'secret key'.bytes()
	plaintext := 'hello'.bytes()

	mut enc := rc4.new_cipher(key) or { panic(err) }
	mut encrypted := []u8{len: plaintext.len}
	enc.xor_key_stream(mut encrypted, plaintext)

	mut dec := rc4.new_cipher(key) or { panic(err) }
	mut decrypted := []u8{len: plaintext.len}
	dec.xor_key_stream(mut decrypted, encrypted)
	assert decrypted == plaintext
}
```
