## Description

`crypto.sha512` implements the SHA-512 hash algorithm and its SHA-384,
SHA-512/224 and SHA-512/256 variants (FIPS 180-4).

- `sha512.sum512(data)`, `sha512.sum384(data)`, `sha512.sum512_224(data)` and
  `sha512.sum512_256(data)` return the digests of `data`.
- `sha512.new()`, `sha512.new384()`, `sha512.new512_224()` and
  `sha512.new512_256()` return a `Digest` for streaming input: `write(data)`
  adds bytes, and `sum(prefix)` returns the digest without changing the state.
- `sha512.hexhash(text)` and its `_384`, `_512_224`, `_512_256` variants
  return hexadecimal strings.
- `sha512.size`, `sha512.size384`, `sha512.size256`, `sha512.size224` and
  `sha512.block_size` describe the digest and block lengths in bytes.

```v
import crypto.sha512

fn main() {
	data := 'V language'.bytes()
	digest := sha512.sum512(data)
	assert digest.len == sha512.size
	assert sha512.hexhash('V language').len == 2 * sha512.size
	assert sha512.sum384(data).len == sha512.size384

	mut d := sha512.new()
	d.write(data) or { panic(err) }
	assert d.sum([]u8{}) == digest
}
```
