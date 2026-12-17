## Description

`hash.adler32` computes the Adler-32 checksum.

- `sum(data)` and `checksum(data)` return the checksum of `data`.
- `update(adler, data)` continues a checksum from a previous value, and
  `update_state(state, data)` is the low-level variant.
- `base` and `nmax` are the modulus and the largest block processed before
  reducing.

```v
import hash.adler32

fn main() {
	sum := adler32.sum('hello'.bytes())
	assert sum == adler32.checksum('hello'.bytes())
	next := adler32.update(sum, ' world'.bytes())
	assert next == adler32.sum('hello world'.bytes())
}
```
