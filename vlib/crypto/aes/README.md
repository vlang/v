## Description

`crypto.aes` implements the AES block cipher (FIPS 197) and AES-GCM
authenticated encryption. Keys of 16, 24 or 32 bytes select AES-128, AES-192
or AES-256 respectively. Other modes such as CBC, CTR, OFB and CFB are built
on the AES block through `crypto.cipher`.

- `aes.new_cipher(key) !cipher.Block` returns the raw AES block cipher.
- `aes.new_aes_gcm(key) !&AesGcm` returns a GCM AEAD with `nonce_size()`,
  `overhead()`, `encrypt(plaintext, nonce, ad)` and `decrypt(ciphertext, nonce, ad)`.
  `unsafe { gcm.wipe() }` wipes the round keys and the GHASH key, then releases the cipher (with
  `-prealloc` it wipes them but releases nothing). It acts for every copy of the `AesGcm` value:
  after it, `encrypt` and `decrypt` return an error through any copy, and a second `wipe`
  through any copy does nothing. The small state the copies share stays allocated, with nothing
  secret left in it, and the caller still owns the `&AesGcm` itself.
- `aes.block_size` is the AES block size in bytes (16).
- `aes.key_wrap(kek, key)` and `aes.key_unwrap(kek, wrapped)` implement AES Key Wrap (RFC 3394).
  They wipe their own copies of the round keys and of the unwrapped key. The key that
  `key_unwrap` returns is the caller's to wipe.

## Wiping the key

The round keys of a cipher are equivalent to its key. `aes.new_cipher` returns a
`cipher.Block`, which has no `wipe` method, so check for `aes.AesCipher` to wipe them:

```v
import crypto.aes

fn main() {
	mut block := aes.new_cipher([]u8{len: 16, init: u8(index)})!
	mut out := []u8{len: aes.block_size}
	block.encrypt(mut out, []u8{len: aes.block_size})
	if mut block is aes.AesCipher {
		unsafe { block.wipe() }
	}
}
```

After `wipe`, the cipher panics if it is used again, and so does every copy of it, for example one
made with `block as aes.AesCipher`: all copies share the round keys. A second `wipe` does nothing.
With `-prealloc` the round keys are wiped but their memory is not released.
For both AES and AES-GCM, wait until all threads have finished using the cipher before wiping
it. Calls to `wipe` on copies of the same cipher must also be serialized.

AES-GCM wipes the tag mask E(K, J0), the expected tag and the last keystream block before
returning. Other working values may remain on the stack and in registers. Modes from
`crypto.cipher` keep their own buffers, which `wipe` does not reach. A CTR stream uses
the remaining keystream from the last block and panics only when it needs a new block.

Replace `unsafe { gcm.free() }` with `unsafe { gcm.wipe() }`. The deprecated `AesGcm.free()`
alias is excluded from `-autofree` builds to prevent automatic cleanup of a copy from wiping
a cipher still in use. **With `-autofree`, an explicit `gcm.free()` can compile to a no-op.**
Use `wipe()` in every build mode.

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
	unsafe { gcm.wipe() }
}
```
