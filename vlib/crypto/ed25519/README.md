## Description

`crypto.ed25519` implements the `ed25519` public key digital signature algorithm for the V Language.
The module is ported from the `Go` version of `crypto.ed25519`.

See [Ed25519](http://ed25519.cr.yp.to/) for more detail about `ed25519`.

## Wiping the private key

`sign`, `new_key_from_seed` and `generate_key` wipe what they compute from the private key on the
way: the hash of the seed, the secret scalar, the nonce and its digest, and the scalar digits. A
`PrivateKey` is a plain byte array that you own. Wipe it with `subtle.secure_zero` when you are
done with it; the C compiler cannot optimize those writes away.

```v
import crypto.ed25519
import crypto.subtle

fn main() {
	public_key, mut private_key := ed25519.generate_key()!
	message := 'message'.bytes()
	signature := ed25519.sign(private_key, message)!
	// wipe the private key
	subtle.secure_zero(mut private_key)
	assert ed25519.verify(public_key, message, signature)!
}
```

Values kept on the stack and in registers are not wiped.
