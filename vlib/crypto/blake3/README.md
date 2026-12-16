## Description

`crypto.blake3` implements the BLAKE3 cryptographic hash, which also supports
keyed hashing and key derivation.

- `sum256(data)` returns the 32-byte hash of `data`.
- `sum_keyed256(data, key)` returns a keyed hash, and
  `sum_derive_key256(context, key_material)` derives a key for a context.
- Streaming input uses `Digest.new_hash()`, `Digest.new_keyed_hash(key)` or
  `Digest.new_derive_key_hash(context)`, followed by `write(data)` and
  `checksum(size)` for an output of any length.

`size256`, `key_length`, `block_size` and `chunk_size` describe the
algorithm's sizes.

```v
import crypto.blake3

fn main() {
	data := 'hello'.bytes()
	sum := blake3.sum256(data)
	assert sum.len == blake3.size256
	key := []u8{len: blake3.key_length}
	keyed := blake3.sum_keyed256(data, key)
	assert keyed.len == blake3.size256
}
```
