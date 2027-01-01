## Description

`math` provides commonly used mathematical functions for
trigonometry, logarithms, etc.

`math.bits.div_64(hi, lo, y)` divides an unsigned 128-bit dividend by `y`, returning a
64-bit quotient and remainder. It panics on division by zero or quotient overflow.
On Windows amd64, both MSVC and Clang support this operation in portable C snapshots.

`factorial(n)` returns `n!` for nonnegative integers and uses `gamma(n + 1)` for other
values. When the result overflows `f64`, it returns positive infinity, including for
`n >= 171` and positive infinity. For nonnegative inputs, use `is_inf(result, 1)`
to detect this overflow; `factorial(170)` remains finite. The gamma extension also
returns positive infinity at the pole `n = -1`, so infinity alone does not indicate
overflow for arbitrary inputs.

`log_factorial(n)` computes the natural logarithm of `n!` without forming the factorial.
Its large-argument expansion uses `f64` even when `n` or its square exceeds the platform's
`int` range.

For floating point values, `math.abs` maps both signs of zero to positive zero.
`math.expm1` preserves its input's zero sign, so `math.expm1(-0.0)` returns negative zero.
`math.min` and `math.max` return NaN when either floating point argument is NaN.
For equal non-NaN values, including opposite signs of zero, both return their second argument.

`dim(x, y)` computes the positive difference: `x - y` when positive, and positive zero
otherwise. It returns NaN if either input is NaN or if both inputs are infinities with
the same sign. A positive difference that overflows `f64` returns positive infinity.

`modf` preserves the input sign on both its integer and fractional results, including zero.
`log_gamma` returns the logarithm of the absolute value of Gamma; either positive or negative
infinity as input returns positive infinity.
`log2(x)` returns an exact integer exponent for every representable positive power of two,
including subnormal inputs.
`log1p(x)` returns positive infinity for positive infinity, negative infinity for `-1`,
and NaN for values below `-1`.
`logf(x)` provides the natural logarithm for `f32` inputs, including in pure V builds.
Its special cases are the same as for `log`.
`sqrt(x)` rounds its result to the nearest `f64`, including in pure V builds and for
subnormal inputs. It preserves signed zero and returns NaN for negative inputs.

The trigonometric functions `sin`, `cos`, `sincos`, `tan` and `cot` reduce large finite angles
with multiword arithmetic before evaluation, including inputs near a multiple of pi/2 and
values up to `math.max_f64`. Infinite angles produce NaN.

`lgamma` aliases `log_gamma`. `remainder(x, y)` uses the IEEE nearest-integer,
ties-to-even remainder and preserves the dividend's sign on zero.
`fma(x, y, z)` computes one rounded multiply-add, including intermediate product overflow,
on every backend. Portable builds use exact multiword arithmetic without allocating.
Windows TinyCC imports `fma` from the Universal CRT (`ucrtbase.dll`), included in Windows 10
and later. Older Windows systems require the Universal CRT update or redistributable.
The hosted C backend uses its math library for both operations. Other backends and pure V builds
use portable implementations.
Portable `pow` evaluates integer powers by scaled successive squaring with product residuals;
its work grows logarithmically with the exponent. Scaling also preserves representable tiny
reciprocals when the corresponding positive power would overflow.
`floor_mod(x, y)` instead follows the divisor's sign, including zero.
`to_degrees` and `to_radians` convert angle units.
`is_power_of_two` and `next_power_of_two` operate on `u64`; the latter returns zero when the
next power cannot fit. `classify` distinguishes NaN, infinite, normal, subnormal and zero.

`fmaf(x, y, z)` computes a single-rounded binary32 multiply-add in pure V using exact
128-bit fixed-point arithmetic, without forming an intermediate rounded product.
`truncf`, `ceilf`, `floorf`, `nearbyint` and `nearbyintf` provide portable rounding
toward zero, toward +inf, toward -inf, and to nearest ties-to-even (the default
FE_TONEAREST rounding mode) for both binary32 and binary64. Signed zero, infinities
and NaN are preserved as specified by IEEE 754.

Pure-V fallbacks for `sin`, `cos`, `sincos`, `exp`, `exp2` and `pow` are exposed as
`pure_sin`, `pure_cos`, `pure_sincos`, `pure_exp`, `pure_exp2`, `pure_pow` and
`pure_powf`, so freestanding and WASM builds can call them directly. Passing
`-d vmath_pure` selects these implementations for the default `sin`/`cos`/`sinf`/
`cosf`/`exp`/`exp2`/`pow`/`powf` entry points on the C backend as well; without it,
the hosted math library remains the default. Accuracy against libm on normal ranges
is within 2 ulp for `pure_sin`/`pure_cos`/`pure_sincos`, 1 ulp for `pure_exp`, and
a few ulp for `pure_pow` on moderate exponents. Near zeros of `sin`/`cos` the fixed
absolute argument-reduction error (~1e-18) can reach ~50 ulp relative to a tiny
result, and large `pow` exponents amplify the error of `log(x)` proportionally;
use libm when full 1-ulp accuracy is required in those regions.

To run the pure V math tests, use `v -d pure_v_math -exclude '@vlib/math/*.c.v' test vlib/math/`.
The define selects the portable implementations for tests that exercise both source families.
Both families test the same single-round `fma` behavior.

`wrapping(value)` and `saturating(value)` create integer arithmetic wrappers for
`i8`, `i16`, `i32`, `i64`, `u8`, `u16`, `u32`, `u64`, and `int`.
Their `+`, `-`, and `*` operators wrap modulo the integer width or clamp to its bounds,
respectively. `neg()` applies the corresponding negation policy.
For signed minimum divided by `-1`, wrapping returns the minimum and saturation returns
the maximum. Both `%` operators return zero for that pair without overflowing the backend's
division operation. Zero divisors follow ordinary integer division behavior.

`gcd(a, b)` and `lcm(a, b)` accept matching integer types from `i8` through `i64`,
`u8` through `u64`, and `int`. They compute with unsigned magnitudes, including signed minimum
values, and clamp an unrepresentable result to the type maximum.
`gcd_many(values)` computes the common divisor before applying that clamp; its empty result is zero.
`lcm_many(values)` returns one for an empty input and zero when any element is zero.
`log1mexp(x)` computes `log(1 - exp(x))` for `x <= 0` without catastrophic cancellation, using
`expm1` above `-ln(2)` and `log1p` below. Zero maps to `-inf`, `-inf` maps to `+0`, and positive
or NaN inputs return NaN.
