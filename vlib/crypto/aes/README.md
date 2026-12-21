## Description

`crypto.aes` implements the AES block cipher (FIPS 197) and AES-GCM
authenticated encryption. Keys of 16, 24 or 32 bytes select AES-128, AES-192
or AES-192 respectively. Other modes such as CBC, CTR, OFB and CFB are built
on the AES block through `crypto.cipher`.

- `aes.new_cipher(key) !cipher.Block` returns the raw AES block cipher.
- `aes.new_aes_gcm(key) !&AesGcm` returns a GCM AEAD with `nonce_size()`,
  `overhead()`, `encrypt(plaintext, nonce, ad)` and `decrypt(ciphertext, nonce, ad)`.
  `gcm.free()` releases the cipher state; the caller still owns the `&AesGcm` itself.
- `aes.block_size` is the AES block size in bytes (16).

The nonce must be unique for every message encrypted with the same key, and
the additional data (`ad`) passed to `decrypt` must match the one used for
`encrypt`.

```v
import crypto.aes

fn main() {
	key := []u8{len: 16, init: u8(index)}
	mut gcm := aes.new_aes_gcm(key) or { panic(err) }
	nonce := []u8{len: gcm.nonce_size()}
	plaintext := 'secret message'.bytes()
	encrypted := gcm.encrypt(plaintext, nonce, []u8{}) or { panic(err) }
	assert encrypted.len == plaintext.len + gcm.overhead()
	decrypted := gcm.decrypt(encrypted, nonce, []u8{}) or { panic(err) }
	assert decrypted == plaintext
}
```
