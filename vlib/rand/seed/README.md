## Description

`rand.seed` produces seed material from the current time. `time_seed_32()` and
`time_seed_64()` return a 32-bit or 64-bit seed, and `time_seed_array(count)`
returns `count` `u32` values. The PRNG structs use these for their default
state, and you can feed the result to their `seed()` method for reproducible
sequences.

```v
import rand.seed

fn main() {
	println(seed.time_seed_64())
	println(seed.time_seed_array(4))
}
```
