## Description

`rand.sys` provides `SysRNG`, one of the PRNG implementations behind `rand`.
It seeds itself from the current time (`seed_len` `u32` values), embeds
`buffer.PRNGBuffer`, and exposes `seed(data)`, `u8()`, `u16()`, `u32()`,
`u64()`, `default_rand()`, `block_size()` and `free()`.

```v
import rand.sys

fn main() {
	mut rng := sys.SysRNG{}
	println(rng.u64())
}
```

Calling `seed` discards any remaining buffered bytes from earlier draws.

On JavaScript, `default_rand()` uses WyRand with BigInt arithmetic.
