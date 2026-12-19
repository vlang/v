## Description

`hash.fnv1a` implements the FNV-1a non-cryptographic hash.

- `sum32(data)`, `sum32_string(text)`, `sum32_bytes(ptr, len)` and
  `sum32_struct(value)` return 32-bit hashes; the `sum64_*` variants do the
  same for 64 bits. `sum32_struct` and `sum64_struct` hash the raw bytes of
  the value, including padding, so padded structs must have zeroed padding.
- `new_fnv1a64()` returns a `&Fnv1a64` with `write(data)`, `finish()` and
  `sum(data)` for incremental hashing.

```v
import hash.fnv1a

fn main() {
	data := 'hello'.bytes()
	assert fnv1a.sum32(data) == fnv1a.sum32_string('hello')
	assert fnv1a.sum64(data) == fnv1a.sum64_string('hello')
	mut h := fnv1a.new_fnv1a64()
	h.write(data) or { panic(err) }
	assert h.finish() == fnv1a.sum64(data)
}
```
