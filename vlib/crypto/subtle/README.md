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

Each helper passes the value it derives from its secret inputs through
`value_barrier(x)`. That function stores `x` in a volatile variable and returns what it
reads back. When `v` builds with GCC, Clang or MSVC, it marks the function so that the compiler
does not inline it, and a helper then has only the result of a call. Without it,
an optimizing compiler can work out that a mask is either 0 or all ones, and turn the masked
selection back into a branch on the secret. `value_barrier` is public, for code that builds
its own masks.

The barrier stays a function call in a `-prod` build that `v` runs with GCC, Clang or MSVC.
The value passes through the stack, and stays there until that memory is used again.

`crypto.subtle` also wipes secrets, with writes that the C compiler cannot remove:

- `secure_zero(mut b)` overwrites a byte array with zeros.
- `secure_zero_memory(ptr, size)` does the same for other memory, such as an array of `u32`. It is
  `unsafe`, because it cannot check `size`.

```v
import crypto.subtle

fn main() {
	a := 'secret'.bytes()
	b := 'secret'.bytes()
	assert subtle.constant_time_compare(a, b) == 1
	assert subtle.constant_time_compare(a, 'other!'.bytes()) == 0
	assert subtle.constant_time_select(1, 10, 20) == 10
	assert subtle.constant_time_less_or_eq(2, 3) == 1
	assert subtle.value_barrier(7) == 7
}
```

### Limits

Constant time is a property of the machine code, and V generates C. What has been checked is
a `-prod` build for amd64: on Linux with GCC and Clang, by a test that reads the machine code
of selections made with `constant_time_select`, and on Windows with MSVC, by reading its
listing. No test reads the machine code of `constant_time_copy`. Beyond that:

- For a C compiler other than GCC, Clang and MSVC, the barrier may carry no mark against
  inlining. It carries none for MSVC either, when MSVC builds C that `v` wrote for another
  compiler: `v -o file.c` without `-cc msvc`. The barrier can then be inlined, and constant
  time relies on that compiler.
- Code that builds a mask without the barrier relies on the C compiler as well, on every
  target. A compiler may turn such a mask back into a jump on the secret.
- The barrier covers what is done with its result, not the work that produces its argument.
  Compiled by Clang at `-O2` for `thumbv6m`, a copy of the zero test that feeds a mask in
  `crypto.rsa` held a conditional jump before the call.
- `v verify` does not know that the barrier returns its argument. It takes the result for any
  `u64`, and reports a cast of it as one that can fail.
- In `$comptime`, the barrier is one more call inside each helper. It counts toward the limits
  on call depth and on evaluation steps; `-meta-limit` raises the limit on steps.
- The generated C of the six helpers is compared with a saved text for one target only, Linux
  on amd64. The comments in `value_barrier_cgen_test.v` say what that test reads.
