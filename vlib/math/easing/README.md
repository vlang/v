## Description

`math.easing` provides the standard easing functions used to animate a value
over time: each function maps a progress value in `[0.0, 1.0]` to an eased
value. The families are `linear`, `sine`, `quad`, `cubic`, `quart`, `quint`,
`expo`, `circ`, `back`, `elastic` and `bounce`, each with `in_`, `out_` and
`in_out_` variants. `EasingFN` is the `fn (f64) f64` type shared by all of them.

```v
import math.easing

fn main() {
	assert easing.linear(0.5) == 0.5
	assert easing.in_quad(0.5) == 0.25
	assert easing.in_cubic(0.5) == 0.125
	halfway := easing.in_out_sine(0.5)
	assert halfway > 0.0 && halfway < 1.0
}
```
