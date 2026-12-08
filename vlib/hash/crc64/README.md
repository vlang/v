## Description

`hash.crc64` computes 64-bit CRC checksums (the ECMA polynomial is exported
as `ecma`).

- `sum(data)` returns the CRC-64 of `data` with the default polynomial, and
  `sum_with_poly(poly, data)` lets you choose one.
- `new(poly)` returns a `&Crc64` with `checksum(data)`, `update(crc, data)`
  and `update_state(state, data)` for incremental hashing.

```v
import hash.crc64

fn main() {
	value := crc64.sum('hello'.bytes())
	assert value == crc64.sum_with_poly(crc64.ecma, 'hello'.bytes())
	h := crc64.new(crc64.ecma)
	assert h.checksum('hello'.bytes()) == value
}
```
