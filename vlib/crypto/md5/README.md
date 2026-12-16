## Description

`crypto.md5` implements the MD5 message digest (RFC 1321).

- `md5.sum(data)` returns the 16-byte digest of `data`.
- `md5.new()` returns a `Digest` for streaming input: `write(data)` adds
  bytes, and `sum(prefix)` returns the digest without changing the state.
- `md5.hexhash(text)` returns the digest as a hexadecimal string.
- `md5.size` is the digest length in bytes, `md5.block_size` the internal
  block size.

MD5 is broken for collision resistance and must not be used for signatures or
password hashing; it remains fine for non-adversarial checksums.

```v
import crypto.md5

fn main() {
	data := 'V language'.bytes()
	digest := md5.sum(data)
	assert digest.len == md5.size
	assert md5.hexhash('V language').len == 2 * md5.size

	mut d := md5.new()
	d.write(data) or { panic(err) }
	assert d.sum([]u8{}) == digest
}
```
