## Description

`math.unsigned` provides fixed-width unsigned integers wider than the native
ones: `Uint128` (two `u64` halves, `lo` and `hi`) and `Uint256` (two `Uint128`
halves). Both support arithmetic (`+`, `-`, `*`, `/`, `%`), comparisons,
bitwise operations (`and`, `or_`, `xor`, `not`), shifts, rotations, bit
counting and conversion to and from decimal strings, without depending on
`math.big`.

Decimal strings must contain at least one digit and may include underscore separators.

Values are built with `uint128_from_64`, `uint128_new(lo, hi)`,
`uint128_from_dec_str`, `uint256_from_64`, `uint256_from_128`,
`uint256_from_dec_str` and `uint256_new`. Low-level helpers with explicit
carry, borrow and quotient-remainder pairs are also exported (`add_128`,
`sub_128`, `mul_128`, `div_128` and the `_256` variants).

```v
import math.unsigned

fn main() {
	a := unsigned.uint128_from_64(100)
	b := unsigned.uint128_from_64(3)
	assert (a + b).equals_64(103)
	q, r := a.quo_rem(b)
	assert q.equals_64(33)
	assert r.equals_64(1)
	assert a.str() == '100'
	parsed := unsigned.uint128_from_dec_str('123456789012345678901234567890') or {
		panic(err)
	}
	assert parsed.str() == '123456789012345678901234567890'
}
```
