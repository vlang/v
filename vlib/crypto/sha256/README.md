## Description

`crypto.sha256` implements the SHA-256 hash algorithm and its SHA-224 variant
(FIPS 180-4).

- `sha256.sum(data)` and `sha256.sum224(data)` return the 32-byte and 28-byte
  digests of `data`; `sha256.sum256` is an alias for the SHA-256 digest.
- `sha256.new()` and `sha256.new224()` return an initialized `&sha256.Digest`.
  Use either constructor for streaming input. Call `write(data)` to add bytes
  and `sum(prefix)` to obtain the digest without changing its state.
- `sha256.hexhash(text)` and `sha256.hexhash_224(text)` return hexadecimal
  strings.
- `sha256.size`, `sha256.size224` and `sha256.block_size` describe the
  digest and block lengths in bytes.

```v
import crypto.sha256

struct Stream {
mut:
	digest &sha256.Digest = sha256.new()
}

fn main() {
	data := 'V language'.bytes()
	digest := sha256.sum(data)
	assert digest.len == sha256.size
	assert digest == sha256.sum256(data)
	assert sha256.hexhash('V language').len == 2 * sha256.size

	mut stream := Stream{}
	stream.digest.write(data) or { panic(err) }
	assert stream.digest.sum([]u8{}) == digest
}
```
