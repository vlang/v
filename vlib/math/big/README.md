# math.big

The `math.big` module provides arbitrary-precision signed integers and arithmetic.

## Primality testing

`Integer.is_probably_prime(rounds)` combines trial division, Miller-Rabin, and a Lucas
probable-prime test. For values below `3317044064679887385961981`, its fixed Miller-Rabin
bases make the result deterministic. Above that bound, it performs every requested random
round in addition to the fixed bases, so a composite has probability below `1 / 4^rounds`
of being reported as probably prime. Passing zero or a negative round count selects the
default of 40 rounds.

Use `Integer.is_probably_prime_checked(rounds)` when an operating-system entropy failure
must be distinguished from a composite result. The boolean form fails closed and returns
`false` if entropy is unavailable.

The result remains probabilistic for large values. Protocols that validate untrusted
parameters may require additional checks.

```v
import math.big

fn main() {
	n := big.integer_from_string('170141183460469231731687303715884105727')!
	assert n.is_probably_prime(40)
}
```

`big.jacobi(a, n)` returns the Jacobi symbol `-1`, `0`, or `1`. The modulus `n` must be
positive and odd; invalid moduli cause a panic.

`integer_from_string` and `integer_from_radix` accept an optional leading sign followed by
at least one digit. Empty strings and bare `+` or `-` signs return an error.
Parsed integers own their digit buffers, so they remain valid after the parser returns
in `-autofree` builds.

`Integer.get_bit(index)` reads the infinite two's-complement representation. Every bit
of `-1` is set, and bits above a negative integer's magnitude are set. `set_bit` and
the `bitwise_and`, `bitwise_or`, and `bitwise_xor` methods operate on magnitudes.

`Integer.mod_pow` and `Integer.big_mod_pow` reduce negative bases into nonnegative
residues less than the absolute modulus. `mod_pow` panics for a zero modulus;
`big_mod_pow` returns zero for a zero modulus or an absolute modulus of one.
`Integer.mod_inverse(n)` requires `n > 1` and returns a nonnegative inverse less than `n`,
also when the operand is negative. `%` continues to return a truncated remainder.

## Rounding division

`Integer.divide(other, mode)` rounds a non-exact quotient according to `DivideMode`:
`.trunc` toward zero, `.floor` toward negative infinity, `.ceil` toward positive infinity,
and `.round` to the nearest integer with halfway cases away from zero. It panics for a zero
divisor, like `/`.

```v
import math.big

assert big.integer_from_int(-7).divide(big.integer_from_int(2), .floor).str() == '-4'
assert big.integer_from_int(7).divide(big.integer_from_int(2), .round).str() == '4'
```
