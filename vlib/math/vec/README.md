## Description

`math.vec` provides generic 2D, 3D and 4D vectors - `Vec2[T]`, `Vec3[T]` and
`Vec4[T]` - over any numeric element type. They are created with `vec2(x, y)`,
`vec3(x, y, z)` and `vec4(x, y, z, w)`.

The vectors support component-wise `+`, `-`, `*` and `/` (returning new
values) plus in-place and scalar variants, magnitude, dot and cross products,
normalization and unit vectors, perpendiculars and projection, rotation around
a point, distance (Euclidean and Manhattan), angles and conversions between
the dimensions. Comparisons include exact equality, `eq_epsilon`,
`eq_approx` and `is_approx_zero`. Each component can satisfy either the absolute
or the relative tolerance in `eq_approx`. The relative tolerance is measured
against the larger absolute component value.

For `Vec3` and `Vec4` with `f32` or `f64` components, `magnitude` and `normalize`
use double precision and rescale extreme values. Normalization can return
a unit vector even when the magnitude would overflow.

```v
import math.vec

fn main() {
	a := vec.vec2(1, 2)
	b := vec.vec2(3, 4)
	assert (a + b).eq(vec.vec2(4, 6))
	assert a.dot(b) == 11
	assert a.cross(b) == -2
	assert vec.vec2(3.0, 4.0).magnitude() == 5.0
}
```
