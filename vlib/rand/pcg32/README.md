## Description

`rand.pcg32` implements the PCG32 PRNG as `PCG32RNG`. The struct embeds
`buffer.PRNGBuffer` and exposes `seed(data)` (taking `seed_len` `u32` values),
`u8()`, `u16()`, `u32()`, `u64()`, `block_size()` and `free()`.

The state is seeded from the current time by default; call `seed()` for a
reproducible sequence.

```v
import rand.pcg32

fn main() {
	mut rng := pcg32.PCG32RNG{}
	rng.seed([u32(1), u32(2), u32(3), u32(4)])
	a := rng.u64()
	b := rng.u64()
	assert a != b
}
```
