## Description

`crypto.blowfish` implements the Blowfish block cipher, which is also the core
of `crypto.bcrypt`.

- `new_cipher(key) !Blowfish` creates a cipher from a key of 4 to 56 bytes.
- `new_salted_cipher(key, salt) !Blowfish` mixes in a salt as well.
- `expand_key(key, mut bf)` and `expand_key_with_salt(key, salt, mut bf)`
  re-key an existing instance.
- `Blowfish.encrypt(mut dst, src)` encrypts one 8-byte block.

```v
import crypto.blowfish

fn main() {
	mut bf := blowfish.new_cipher('12345678'.bytes()) or { panic(err) }
	plaintext := '12345678'.bytes()
	mut encrypted := []u8{len: 8}
	bf.encrypt(mut encrypted, plaintext)
	assert encrypted != plaintext
}
```
