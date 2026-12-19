## Description

`crypto.des` implements the DES and Triple DES block ciphers as
`cipher.Block` values:

- `new_cipher(key)` creates DES from an 8-byte key.
- `new_triple_des_cipher(key)` creates Triple DES (3DES) from a 24-byte key.
- `encrypt_block(subkeys, mut dst, src)` is the low-level single-block
  function exposed by the module.

Both ciphers have `encrypt(mut dst, src)` and `decrypt(mut dst, src)`
methods, and can be combined with the modes in `crypto.cipher`.

DES has a 56-bit effective key length and is obsolete for protecting data;
use `crypto.aes` for new code.

```v
import crypto.des

fn main() {
	key := []u8{len: 8}
	block := des.new_cipher(key)
	plaintext := '12345678'.bytes()
	mut encrypted := []u8{len: 8}
	block.encrypt(mut encrypted, plaintext)

	block2 := des.new_cipher(key)
	mut decrypted := []u8{len: 8}
	block2.decrypt(mut decrypted, encrypted)
	assert decrypted == plaintext
}
```
