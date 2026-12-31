# poly1305

Poly1305 is a one-time authenticator originally designed by D. J. Bernstein.
Poly1305 takes a 32-byte one-time key and a message and produces a
16-byte tag. It can be used to verify the data integrity and the authenticity of a message.

This module provides generic `poly1305` message authentication code (MAC) module in pure V.

As a note, **a key must only be used for a single message**. Authenticating two different
messages with the same key allows an attacker to forge authenticators for other
messages with the same key.

> [!Warning]
> This is an experimental module, which is subject to change, please use it carefully and thoroughly

## Examples

```v
module main

import encoding.hex
import x.crypto.poly1305

fn main() {
	// this examples mostly based on rfc
	// provide yours secure key
	yourkey := '0000000000000000000000000000000036e5f6b5c5e06070f0efca96227a863e'
	key := hex.decode(yourkey)!

	// messages to be authenticated
	msg := 'Sample messages'.bytes()

	mut out := []u8{len: 16}
	// lets create tag (mac) stored into out
	poly1305.create_tag(mut out, msg, key)!
	status := poly1305.verify_tag(out, msg, key)
	assert status == true
}
```

`Poly1305.clone` copies the internal buffer so subsequent updates and finalization of either
instance do not change the other instance's state.

`Poly1305.finish` and `Poly1305.free` overwrite the key with zeros, and the one-shot functions
do so before they return. `Poly1305.verify` keeps the key, so call `free` after it. The key that
you pass in is yours to wipe, with `crypto.subtle.secure_zero`. Values that the compiler keeps on
the stack or in registers are not wiped.
