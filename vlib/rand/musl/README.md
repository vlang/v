## Description

`rand.musl` implements the PRNG used by musl libc as `MuslRNG`. The struct
embeds `buffer.PRNGBuffer` and exposes `seed(data)` (taking `seed_len` `u32`
values), `u8()`, `u16()`, `u32()`, `u64()`, `block_size()` and `free()`.

The state is seeded from the current time by default; call `seed()` for a
reproducible sequence.

```v
import rand.musl

fn main() {
	mut rng := musl.MuslRNG{}
	rng.seed([u32(1)])
	a := rng.u64()
	b := rng.u64()
	assert a != b
}
```
