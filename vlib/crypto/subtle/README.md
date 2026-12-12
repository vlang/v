## Description

`crypto.subtle` provides low-level helpers whose running time does not depend
on secret data, ported from Go's `crypto/subtle`. They are building blocks for
constant-time comparisons and selections in cryptographic code.

- `constant_time_compare(x, y)` returns `1` when the byte slices are equal and
  `0` otherwise.
- `constant_time_eq(x, y)` compares two integers the same way.
- `constant_time_select(v, x, y)` returns `x` when `v` is 1 and `y` when `v` is
  0.
- `constant_time_copy(v, mut x, y)` copies `y` into `x` when `v` is 1, and
  leaves `x` untouched when `v` is 0.
- `constant_time_less_or_eq(x, y)` returns `1` when `x <= y`.

```v
import crypto.subtle

fn main() {
	a := 'secret'.bytes()
	b := 'secret'.bytes()
	assert subtle.constant_time_compare(a, b) == 1
	assert subtle.constant_time_compare(a, 'other!'.bytes()) == 0
	assert subtle.constant_time_select(1, 10, 20) == 10
	assert subtle.constant_time_less_or_eq(2, 3) == 1
}
```
