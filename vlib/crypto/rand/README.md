## Description

`crypto.rand` exposes the operating system's cryptographically secure random
source. It is the right source for keys, tokens, salts and anything else an
attacker must not predict; the separate `rand` module provides faster,
seedable generators for non-security uses.

- `rand.bytes(n) ![]u8` returns `n` random bytes.
- `rand.read(mut buffer) !` fills an existing buffer and reports errors.
- `rand.int_u64(max) !u64` returns a random number below `max`.
- `rand.int_big(n) !Integer` returns a random big integer below `n`.
- `rand.prime(bits) !Integer` and `rand.safe_prime(bits) !Integer` generate
  odd primes (safe primes are considerably slower) with exactly `bits` bits.

```v
import crypto.rand

fn main() {
	token := rand.bytes(16) or { panic(err) }
	assert token.len == 16
	mut buffer := []u8{len: 8}
	rand.read(mut buffer) or { panic(err) }
	n := rand.int_u64(100) or { panic(err) }
	assert n < 100
}
```
