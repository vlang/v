## Description

`rand.wyrand` implements the wyrand PRNG as `WyRandRNG`. The struct embeds
`buffer.PRNGBuffer` and exposes `seed(data)` (taking `seed_len` `u32` values),
`u8()`, `u16()`, `u32()`, `u64()`, `block_size()` and `free()`.

The state is seeded from the current time by default; call `seed()` for a
reproducible sequence.

```v
import rand.wyrand

fn main() {
	mut rng := wyrand.WyRandRNG{}
	rng.seed([u32(1), u32(2)])
	a := rng.u64()
	b := rng.u64()
	assert a != b
}
```
