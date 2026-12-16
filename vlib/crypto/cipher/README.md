## Description

`crypto.cipher` defines the block cipher interfaces shared by the cipher
modules and provides the common block modes:

- `Block` - a block cipher (`block_size()`, `encrypt(dst, src)`,
  `decrypt(dst, src)`), implemented by `crypto.aes`, `crypto.des`,
  `crypto.blowfish` and others.
- `BlockMode` - a stateful mode over a `Block` (`crypt_blocks(dst, src)`).
- `Stream` - a key stream (`xor_key_stream(dst, src)`).
- `AEAD` - authenticated encryption with associated data (`nonce_size()`,
  `overhead()`, `encrypt(plaintext, nonce, ad)`, `decrypt(ciphertext, nonce, ad)`).
- `new_cbc(block, iv)`, `new_ctr(block, iv)`, `new_ofb(block, iv)`,
  `new_cfb_encrypter(block, iv)` and `new_cfb_decrypter(block, iv)` build the
  corresponding modes.

```v
import crypto.aes
import crypto.cipher

fn main() {
	key := []u8{len: 16}
	iv := []u8{len: 16}
	plaintext := 'sixteen byte msg'.bytes()

	mut block := aes.new_cipher(key) or { panic(err) }
	mut cbc := cipher.new_cbc(block, iv)
	mut encrypted := []u8{len: plaintext.len}
	cbc.encrypt_blocks(mut encrypted, plaintext)

	mut block2 := aes.new_cipher(key) or { panic(err) }
	mut dec := cipher.new_cbc(block2, iv)
	mut decrypted := []u8{len: plaintext.len}
	dec.decrypt_blocks(mut decrypted, encrypted)
	assert decrypted == plaintext
}
```
