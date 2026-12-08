## Description

`rand.mt19937` implements the Mersenne Twister MT19937 PRNG as `MT19937RNG`.
The struct embeds `buffer.PRNGBuffer` and exposes `seed(data)` (taking
`seed_len` `u32` values), `u8()`, `u16()`, `u32()`, `u64()`, `block_size()` and
`free()`.

The state is seeded from the current time by default; call `seed()` for a
reproducible sequence.

```v
import rand.mt19937

fn main() {
	mut rng := mt19937.MT19937RNG{}
	rng.seed([u32(1), u32(2)])
	a := rng.u64()
	b := rng.u64()
	assert a != b
}
```
