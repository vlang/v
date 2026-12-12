## Description

`crypto.sha1` implements the SHA-1 hash algorithm (FIPS 180-4).

- `sha1.sum(data)` returns the 20-byte digest of `data`.
- `sha1.new()` returns a `Digest` for streaming input: `write(data)` adds
  bytes, and `sum(prefix)` returns the digest without changing the state.
- `sha1.hexhash(text)` returns the digest as a hexadecimal string.
- `sha1.size` is the digest length in bytes, `sha1.block_size` the internal
  block size.

SHA-1 is no longer considered collision resistant; prefer `crypto.sha256` or
`crypto.sha512` for new code.

```v
import crypto.sha1

fn main() {
	data := 'V language'.bytes()
	digest := sha1.sum(data)
	assert digest.len == sha1.size
	assert sha1.hexhash('V language').len == 2 * sha1.size

	mut d := sha1.new()
	d.write(data) or { panic(err) }
	assert d.sum([]u8{}) == digest
}
```
