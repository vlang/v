# hpke

This module implements Hybrid Public Key Encryption (HPKE) as specified in
[RFC 9180](https://www.rfc-editor.org/rfc/rfc9180.txt), in base mode (`mode_base`).

Supported algorithms:

- KEM: DHKEM(X25519, HKDF-SHA256) (`0x0020`)
- KDF: HKDF-SHA256 (`0x0001`)
- AEAD: AES-128-GCM (`0x0001`) and ChaCha20-Poly1305 (`0x0003`)

The sender encapsulates a fresh secret to the recipient's public key and
encrypts messages with the resulting context. The recipient decapsulates the
encapsulated key with its secret key and opens the messages.

## Example

```v
import x.crypto.hpke

fn main() {
	// The recipient generates a key pair and shares the public key.
	recipient := hpke.generate_key_pair(.dhkem_x25519_sha256)!
	info := 'my application'.bytes()

	// The sender encapsulates a fresh secret for the recipient.
	sender_ctx, enc := hpke.setup_base_s(.dhkem_x25519_sha256, .hkdf_sha256, .aes128_gcm,
		recipient.public_key, info)!
	mut ctx_s := sender_ctx
	ciphertext := ctx_s.seal('associated data'.bytes(), 'hello hpke'.bytes())!

	// The recipient decapsulates `enc` with its secret key.
	mut ctx_r := hpke.setup_base_r(.dhkem_x25519_sha256, .hkdf_sha256, .aes128_gcm, enc,
		recipient.secret_key, info)!
	plaintext := ctx_r.open('associated data'.bytes(), ciphertext)!
	assert plaintext == 'hello hpke'.bytes()

	// Both sides can derive the same exported secret.
	exported_s := ctx_s.export('context'.bytes(), 32)!
	exported_r := ctx_r.export('context'.bytes(), 32)!
	assert exported_s == exported_r
}
```

## Notes

- Senders can only seal and recipients can only open. Create a separate
  context for the other direction. Copies share the same sequence counter.
  Serialize access to a context and its copies.
- The sequence number is limited to `u64`, so a context is good for at most
  `2^64 - 1` messages. RFC 9180 allows a sequence number shorter than the nonce.
- The KEM is validated through `x.crypto.curve25519`, which rejects all-zero
  Diffie-Hellman shared secrets and low-order points.
