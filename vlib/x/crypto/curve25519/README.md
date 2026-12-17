# curve25519

This module moved to `crypto.x25519`. The old path is deprecated: it still works, but the compiler
prints a notice for it. Switch before 2027-06-30.

The types, methods and functions here are the same as before the move. Only the curve arithmetic
now comes from `crypto.x25519`.

The types of the two modules are separate. To pass a key from one to the other, use its bytes:
`x25519.PrivateKey.new_from_seed(old_key.bytes()!)!` for a private key and
`x25519.PublicKey.new_from_bytes(old_key.bytes()!)!` for a public key.

To switch, change the import and remove `mut` from the arguments:

```
import x.crypto.curve25519                                  // before
curve25519.x25519(mut scalar, point)!
curve25519.derive_shared_secret(mut private_key, public_key)!

import crypto.x25519                                        // after
x25519.x25519(scalar, point)!
x25519.derive_shared_secret(private_key, public_key)!
```

The new module has the same name as its function `x25519`. If your program has a function or a
variable of that name, the compiler reports a duplicate of an import symbol. Import the module under
another name then, for example `import crypto.x25519 as curve25519`.

In `crypto.x25519` the methods `public_key` and `x25519` of `PrivateKey` do not take the key as
`mut` either. Code that uses them, or the functions, as values changes too:

| Before | After |
|---|---|
| `f := key.public_key` | `f := unsafe { key.public_key }` |
| `f := PrivateKey.public_key`, then `f(mut key)` | `f(key)` |
| `fn (mut curve25519.PrivateKey) !&curve25519.PublicKey` | `fn (&x25519.PrivateKey) !&x25519.PublicKey` |
| `fn (mut []u8, []u8) ![]u8` for the function `x25519` | `fn ([]u8, []u8) ![]u8` |
