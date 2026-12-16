## Description

`math.bits` provides bit manipulation helpers for unsigned integers, ported
from Go's `math/bits`. Every operation exists for 8, 16, 32 and 64-bit inputs,
where applicable:

- bit counting: `len_*` (minimum bits to represent a value), `leading_zeros_*`,
  `trailing_zeros_*` and `ones_count_*` (population count).
- rotations: `rotate_left_*`, which rotates right for a negative count.
- reversal: `reverse_*` reverses bits, `reverse_bytes_*` reverses byte order.
- arithmetic on wide values: `add_*` and `sub_*` with carry/borrow in and out,
  `mul_*`, `mul_add_*`, `div_*` and `rem_*` operating on high and low halves.
- floating point bit access: `f32_bits`, `f32_from_bits`, `f64_bits`,
  `f64_from_bits` and `normalize`.

Zero-counting functions treat `0` as having a full word of bits, so for example
`leading_zeros_8(0)` is `8` and `trailing_zeros_64(0)` is `64`.

```v
import math.bits

fn main() {
	assert bits.ones_count_8(0b1011) == 3
	assert bits.leading_zeros_8(1) == 7
	assert bits.reverse_8(0b1000_0000) == 1
	hi, lo := bits.mul_32(0xffff_ffff, 2)
	assert hi == 1 && lo == 0xffff_fffe
	quo, rem := bits.div_32(hi, lo, 3)
	assert quo == 0xaaaa_aaaa && rem == 0
}
```
