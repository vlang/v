## Description

`crypto.ripemd160` implements the RIPEMD-160 hash.

- `new()` returns a `Digest` for streaming input: `write(data)` adds bytes,
  `sum(prefix)` returns the 20-byte digest, `reset()` restores the initial
  state and `checksum_into(mut out)` writes the digest without allocating.
- `hexhash(text)` returns the digest of `text` as a hexadecimal string.
- `size()` and `block_size()` describe the digest and block lengths.

```v
import crypto.ripemd160

fn main() {
	mut d := ripemd160.new()
	d.write('hello'.bytes()) or { panic(err) }
	digest := d.sum([]u8{})
	assert digest.len == d.size()
	assert ripemd160.hexhash('hello').len == 2 * d.size()
}
```
