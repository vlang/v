## Description

`crypto.ripemd160` implements the RIPEMD-160 hash.

- `new()` returns a `Digest` for streaming input: `write(data)` adds bytes,
  `sum([]u8{})` returns the 20-byte digest and `reset()` restores the initial
  state.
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
