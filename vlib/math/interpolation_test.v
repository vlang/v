import math

const decay = 100

fn test_mix() {
	assert math.mix(0.0, 100.0, 0.0) == 0.0
	assert math.mix(0.0, 100.0, 0.1) == 10.0
	assert math.mix(0.0, 100.0, 0.2) == 20.0
	assert math.mix(0.0, 100.0, 0.5) == 50.0
	assert math.mix(0.0, 100.0, 0.8) == 80.0
	assert math.mix(0.0, 100.0, 0.9) == 90.0
	assert math.mix(0.0, 100.0, 1.0) == 100.0

	assert math.mix(100.0, 500.0, 0.0) == 100.0
	assert math.mix(100.0, 500.0, 0.1) == 140.0
	assert math.mix(100.0, 500.0, 0.2) == 180.0
	assert math.mix(100.0, 500.0, 0.5) == 300.0
	assert math.mix(100.0, 500.0, 0.8) == 420.0
	assert math.mix(100.0, 500.0, 0.9) == 460.0
	assert math.mix(100.0, 500.0, 1.0) == 500.0
}

fn test_exp_decay() {
	assert math.exp_decay(0.0, 100.0, decay, 0.0) == 0.0
	assert math.exp_decay(0.0, 100.0, decay, 1.0) == 100.0

	assert math.exp_decay(100.0, 500.0, decay, 0.0) == 100.0
	assert math.exp_decay(100.0, 500.0, decay, 1.0) == 500.0

	assert math.exp_decay(0, 100, decay, 0.0) == 0
	assert math.exp_decay(0, 100, decay, 1.0) == 100

	assert math.exp_decay(100, 500, decay, 0.0) == 100
	assert math.exp_decay(100, 500, decay, 1.0) == 500
}

fn test_clip() {
	assert math.clip(0.0, 10.0, 50.0) == 10.0
	assert math.clip(5.5, 10.0, 50.0) == 10.0
	assert math.clip(10.0, 10.0, 50.0) == 10.0
	assert math.clip(20.0, 10.0, 50.0) == 20.0
	assert math.clip(50.0, 10.0, 50.0) == 50.0
	assert math.clip(80.0, 10.0, 50.0) == 50.0
	assert math.clip(90.5, 10.0, 50.0) == 50.0

	assert math.clip(0, 10, 50) == 10
	assert math.clip(5, 10, 50) == 10
	assert math.clip(10, 10, 50) == 10
	assert math.clip(20, 10, 50) == 20
	assert math.clip(50, 10, 50) == 50
	assert math.clip(80, 10, 50) == 50
	assert math.clip(90, 10, 50) == 50
}

// The test curve control points are taken from: https://cubic-bezier.com/#.19,-0.09,.42,1.19
const curve = [
	math.BezierPoint{0, 0},
	math.BezierPoint{0.19, -0.09},
	math.BezierPoint{0.42, 1.19},
	math.BezierPoint{1.0, 1.0},
]
const bezier_x = curve.map(it.x)
const bezier_y = curve.map(it.y)
const bx_fa = [4]f64{init: curve[index].x}
const by_fa = [4]f64{init: curve[index].y}

fn test_cubic_bezier() {
	assert math.cubic_bezier(0.0, curve) == math.BezierPoint{curve[0].x, curve[0].x}
	assert math.cubic_bezier(0.5, curve) == math.BezierPoint{0.35375, 0.5375}
	assert math.cubic_bezier(1.0, curve) == math.BezierPoint{curve[3].x, curve[3].x}
}

fn test_cubic_bezier_a() {
	assert math.cubic_bezier_a(0.0, bezier_x, bezier_y) == math.BezierPoint{bezier_x[0], bezier_y[0]}
	assert math.cubic_bezier_a(0.5, bezier_x, bezier_y) == math.BezierPoint{0.35375, 0.5375}
	assert math.cubic_bezier_a(1.0, bezier_x, bezier_y) == math.BezierPoint{bezier_x[3], bezier_y[3]}
}

fn test_cubic_bezier_fa() {
	assert math.cubic_bezier_fa(0.0, bx_fa, by_fa) == math.BezierPoint{bx_fa[0], by_fa[0]}
	assert math.cubic_bezier_fa(0.5, bx_fa, by_fa) == math.BezierPoint{0.35375, 0.5375}
	assert math.cubic_bezier_fa(1.0, bx_fa, by_fa) == math.BezierPoint{bx_fa[3], by_fa[3]}
}

fn test_remap() {
	assert math.remap(20, 1, 100, 50, 5000) == 1000
	assert math.remap(20.0, 1, 100, 50, 5000) == 1000.0

	assert math.remap(55, 1, 100, 52, 5000) == 2750
	assert math.remap(55.0, 1, 100, 52, 5000) == 2750.909090909091

	assert math.remap(25, 1, 100, 50, 5000) == 1250
	assert math.remap(25, 1, 100, -50, -5000) == -1250
	assert math.remap(25, 1, 100, 5000, 50) == 3800
	assert math.remap(25, 1, 100, -5000, -50) == -3800
	assert math.remap(25, 100, 1, 50, 5000) == 3800
	assert math.remap(25, 100, 1, -50, -5000) == -3800
	assert math.remap(25, 100, 1, 5000, 50) == 1250
	assert math.remap(25, 100, 1, -5000, -50) == -1250
}

fn test_smoothstep() {
	assert math.smoothstep(0.0, 1, 0) == 0
	assert math.close(math.smoothstep(0.0, 1, 0.05), 0.00725)
	assert math.close(math.smoothstep(0.0, 1, 0.1), 0.028)
	assert math.smoothstep(0.0, 1, 0.5) == 0.5
	assert math.close(math.smoothstep(0.0, 1, 0.9), 0.972)
	assert math.close(math.smoothstep(0.0, 1, 0.95), 0.99275)
	assert math.smoothstep(0.0, 1, 1) == 1
}

fn test_smootherstep() {
	assert math.smootherstep(0.0, 1, 0) == 0
	assert math.close(math.smootherstep(0.0, 1, 0.05), 0.001158125)
	assert math.close(math.smootherstep(0.0, 1, 0.1), 0.00856)
	assert math.smootherstep(0.0, 1, 0.5) == 0.5
	assert math.close(math.smootherstep(0.0, 1, 0.9), 0.99144)
	assert math.close(math.smootherstep(0.0, 1, 0.95), 0.998841875)
	assert math.smootherstep(0.0, 1, 1) == 1
	assert math.close(math.smootherstep(0.0, 1, 0.12345), 0.01550187121622219)
	assert math.close(math.smootherstep(0.0, 1, 12345.12345), 1.0)
}

fn test_minmax_orders_the_pair_ascending() {
	mut lo, mut hi := math.minmax(3.0, 7.0)
	assert lo == 3.0
	assert hi == 7.0

	lo, hi = math.minmax(7.0, 3.0)
	assert lo == 3.0
	assert hi == 7.0

	lo, hi = math.minmax(-4.0, -1.5)
	assert lo == -4.0
	assert hi == -1.5

	lo, hi = math.minmax(5.0, 5.0)
	assert lo == 5.0
	assert hi == 5.0

	lo, hi = math.minmax(0.0, -0.0)
	assert lo == 0.0
	assert hi == 0.0
}

fn test_cubic_bezier_coords_endpoints() {
	// documented: t == 0.0 yields (x0,y0) and t == 1.0 yields (x3,y3)
	x0, x1, x2, x3 := f64(0.0), 0.25, 0.75, 1.0
	y0, y1, y2, y3 := f64(0.0), 2.0, 8.0, 9.0
	start := math.cubic_bezier_coords(0.0, x0, x1, x2, x3, y0, y1, y2, y3)
	assert start.x == x0
	assert start.y == y0
	finish := math.cubic_bezier_coords(1.0, x0, x1, x2, x3, y0, y1, y2, y3)
	assert finish.x == x3
	assert finish.y == y3
}

fn test_cubic_bezier_coords_halfway_is_symmetric() {
	// with the control points mirrored around the midpoint, t == 0.5 lands there
	mid := math.cubic_bezier_coords(0.5, 0.0, 0.0, 1.0, 1.0, 0.0, 0.0, 1.0, 1.0)
	assert mid.x == 0.5
	assert mid.y == 0.5
	// the Bernstein weights sum to 1 for every t, so the result stays inside the hull
	for t in [f64(0.0), 0.1, 0.25, 0.5, 0.75, 0.9, 1.0]! {
		p := math.cubic_bezier_coords(t, 0.0, 0.25, 0.75, 1.0, 0.0, 2.0, 8.0, 9.0)
		assert p.x >= 0.0 && p.x <= 1.0
		assert p.y >= 0.0 && p.y <= 9.0
	}
}

fn test_cubic_bezier_coords_independent_axes() {
	xc := [f64(0.0), 0.25, 0.75, 1.0]!
	yc := [f64(0.0), 2.0, 8.0, 9.0]!
	for t in [f64(0.0), 0.3, 0.6, 1.0]! {
		p := math.cubic_bezier_coords(t, xc[0], xc[1], xc[2], xc[3], yc[0], yc[1], yc[2], yc[3])
		// changing only x coordinates leaves y unchanged
		q := math.cubic_bezier_coords(t, 1.0, 0.25, 0.75, 1.5, yc[0], yc[1], yc[2], yc[3])
		assert p.y == q.y
		// changing only y coordinates leaves x unchanged
		r := math.cubic_bezier_coords(t, xc[0], xc[1], xc[2], xc[3], 5.0, 2.0, 8.0, 9.0)
		assert p.x == r.x
	}
	// at t == 0.5 all three x coordinate sets give different points
	half := math.cubic_bezier_coords(0.5, xc[0], xc[1], xc[2], xc[3], yc[0], yc[1], yc[2], yc[3])
	other := math.cubic_bezier_coords(0.5, 1.0, 0.25, 0.75, 1.5, yc[0], yc[1], yc[2], yc[3])
	assert half.y == other.y
	assert half.x != other.x
}
