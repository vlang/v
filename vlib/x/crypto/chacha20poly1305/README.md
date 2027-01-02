# chacha20poly1305

ChaCha20-Poly1305 and XChaCha20-Poly1305 moved to `crypto.chacha20poly1305`. The functions `new`,
`encrypt` and `decrypt` and the type `Chacha20Poly1305` are deprecated here: they still work, but
the compiler prints a notice for the functions. Switch before 2027-06-30. To switch, change the
import. The names, arguments and results are the same:

```
import x.crypto.chacha20poly1305                            // before
import crypto.chacha20poly1305                              // after
```

What stays here is ChaCha20-Poly1305-PSIV, a variant that is nonce-misuse resistant and
key-committing. It is defined in the paper
[A Robust Variant of ChaCha20-Poly1305](https://eprint.iacr.org/2025/222).

> [!Warning]
> PSIV is experimental and subject to change.

## Example

```v
import crypto.rand
import x.crypto.chacha20poly1305

fn main() {
	key := rand.bytes(32)!
	nonce := rand.bytes(12)!
	ad := 'header'.bytes()
	ciphertext := chacha20poly1305.psiv_encrypt('hello'.bytes(), key, nonce, ad)!
	assert chacha20poly1305.psiv_decrypt(ciphertext, key, nonce, ad)! == 'hello'.bytes()
}
```

## Wiping the key

`new_psiv` copies the key, so you can wipe yours as soon as it returns. `psiv_encrypt` and
`psiv_decrypt` wipe their own copies. For an instance from `new_psiv`, call `free` when you are done
with it; afterward `encrypt` and `decrypt` return an error. Values that the compiler keeps on the
stack or in registers are not wiped.
