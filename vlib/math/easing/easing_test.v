import math
import math.easing

// Note: most of the checks are done not here, but by comparing the produced table,
// in the .vv/.out pair, checked by:
// `v run vlib/v/slow_tests/inout/math_easing_tables.vv > vlib/v/slow_tests/inout/math_easing_tables.out`

fn test_linear() {
	for x := -10.0; x <= 10.0; x += 0.1 {
		assert easing.linear(x) == x
	}
}

fn test_in_out_back() {
	assert easing.in_out_back(0.333).eq_epsilon(-0.04451079425639395)
	assert easing.in_out_back(3).eq_epsilon(136.79638)
}

fn test_in_out_expo() {
	assert easing.in_out_expo(123).eq_epsilon(1.0)
}

fn test_in_bounce() {
	assert easing.in_bounce(0.333).eq_epsilon(0.1382769374999998)
	assert easing.in_bounce(33).eq_epsilon(-7743)
}

fn test_in_out_bounce() {
	assert easing.in_out_bounce(0.333).eq_epsilon(0.07817887500000009)
	assert easing.in_out_bounce(33).eq_epsilon(15511)
}

fn test_out_bounce() {
	assert easing.out_bounce(0.200).eq_epsilon(0.30250000000000005)
	assert easing.out_bounce(0.600).eq_epsilon(0.7725)
	assert easing.out_bounce(0.800).eq_epsilon(0.94)
	assert easing.out_bounce(33).eq_epsilon(7767)
}

const eps = 1e-9

fn approx(a f64, b f64) bool {
	return math.abs(a - b) < eps
}

fn test_linear_is_the_identity() {
	assert easing.linear(0.0) == 0.0
	assert easing.linear(0.25) == 0.25
	assert easing.linear(1.0) == 1.0
}

fn test_sine_endpoints_are_pinned() {
	assert easing.in_sine(0.0) == 0.0
	assert approx(easing.in_sine(1.0), 1.0)
	assert approx(easing.out_sine(0.0), 0.0)
	assert approx(easing.out_sine(1.0), 1.0)
	assert easing.in_out_sine(0.0) == 0.0
	assert approx(easing.in_out_sine(1.0), 1.0)
	assert approx(easing.in_out_sine(0.5), 0.5)
}

fn test_quad_follows_the_closed_form() {
	assert easing.in_quad(0.25) == 0.0625
	assert easing.in_quad(0.5) == 0.25
	assert easing.in_quad(0.0) == 0.0
	assert easing.in_quad(1.0) == 1.0
	assert easing.out_quad(0.5) == 0.75
	assert easing.out_quad(0.0) == 0.0
	assert easing.out_quad(1.0) == 1.0
	assert easing.in_out_quad(0.25) == 0.125
	assert easing.in_out_quad(0.75) == 0.875
	assert easing.in_out_quad(0.5) == 0.5
}

fn test_cubic_follows_the_closed_form() {
	assert easing.in_cubic(0.5) == 0.125
	assert easing.in_cubic(0.0) == 0.0
	assert easing.in_cubic(1.0) == 1.0
	assert easing.out_cubic(0.5) == 0.875
	assert easing.out_cubic(0.0) == 0.0
	assert easing.out_cubic(1.0) == 1.0
	assert easing.in_out_cubic(0.25) == 0.0625
	assert easing.in_out_cubic(0.75) == 0.9375
	assert easing.in_out_cubic(0.5) == 0.5
}

fn test_quart_follows_the_closed_form() {
	assert easing.in_quart(0.5) == 0.0625
	assert easing.in_quart(0.0) == 0.0
	assert easing.in_quart(1.0) == 1.0
	assert easing.out_quart(0.5) == 0.9375
	assert easing.out_quart(0.0) == 0.0
	assert easing.out_quart(1.0) == 1.0
	assert easing.in_out_quart(0.25) == 0.03125
	assert easing.in_out_quart(0.75) == 0.96875
	assert easing.in_out_quart(0.5) == 0.5
}

fn test_quint_follows_the_closed_form() {
	assert easing.in_quint(0.5) == 0.03125
	assert easing.in_quint(0.0) == 0.0
	assert easing.in_quint(1.0) == 1.0
	assert easing.out_quint(0.5) == 0.96875
	assert easing.out_quint(0.0) == 0.0
	assert easing.out_quint(1.0) == 1.0
	assert easing.in_out_quint(0.25) == 0.015625
	assert easing.in_out_quint(0.75) == 0.984375
	assert easing.in_out_quint(0.5) == 0.5
}

fn test_expo_endpoints_and_powers() {
	assert easing.in_expo(0.0) == 0.0
	assert easing.in_expo(1.0) == 1.0
	assert easing.in_expo(0.1) == 0.001953125
	assert easing.out_expo(0.0) == 0.0
	assert easing.out_expo(1.0) == 1.0
	assert easing.out_expo(0.9) == 0.998046875
	assert easing.in_out_expo(0.0) == 0.0
	assert easing.in_out_expo(1.0) == 1.0
	assert easing.in_out_expo(0.5) == 0.5
}

fn test_circ_stays_inside_the_unit_interval() {
	assert easing.in_circ(0.0) == 0.0
	assert easing.in_circ(1.0) == 1.0
	assert easing.out_circ(0.0) == 0.0
	assert easing.out_circ(1.0) == 1.0
	assert easing.in_out_circ(0.0) == 0.0
	assert approx(easing.in_out_circ(1.0), 1.0)
	assert approx(easing.in_out_circ(0.5), 0.5)
	// the circle arc must never leave [0, 1]
	mut x := 0.0
	for x <= 1.0 {
		assert easing.in_circ(x) >= 0.0 && easing.in_circ(x) <= 1.0
		assert easing.out_circ(x) >= 0.0 && easing.out_circ(x) <= 1.0
		assert easing.in_out_circ(x) >= 0.0 && easing.in_out_circ(x) <= 1.0
		x += 0.01
	}
}

fn test_back_overshoots_below_and_above_the_unit_interval() {
	assert easing.in_back(0.0) == 0.0
	assert approx(easing.in_back(1.0), 1.0)
	assert easing.in_back(0.25) < 0.0
	assert easing.out_back(1.0) == 1.0
	// anticipation: the anticipation dip makes out_back exceed 1 in the middle
	assert easing.out_back(0.5) > 1.0
	assert easing.in_out_back(0.0) == 0.0
	assert easing.in_out_back(1.0) == 1.0
	assert easing.in_out_back(0.5) == 0.5
	assert easing.in_out_back(0.25) < 0.0
	assert easing.in_out_back(0.75) > 1.0
}

fn test_elastic_oscillates_around_the_unit_interval() {
	assert easing.in_elastic(0.0) == 0.0
	assert easing.in_elastic(1.0) == 1.0
	assert easing.out_elastic(0.0) == 0.0
	assert easing.out_elastic(1.0) == 1.0
	assert easing.in_out_elastic(0.0) == 0.0
	assert easing.in_out_elastic(1.0) == 1.0
	assert easing.in_out_elastic(0.5) == 0.5
	// the elastic families are not monotonic: they overshoot above 1
	assert easing.out_elastic(0.1) > 1.0
	mut x := 0.0
	mut peak := 0.0
	for x <= 1.0 {
		v := easing.out_elastic(x)
		if v > peak {
			peak = v
		}
		x += 0.05
	}
	assert peak > 1.0
}

fn test_bounce_keeps_the_endpoints() {
	assert easing.in_bounce(0.0) == 0.0
	assert easing.in_bounce(1.0) == 1.0
	assert easing.out_bounce(0.0) == 0.0
	assert easing.out_bounce(1.0) == 1.0
	assert easing.in_out_bounce(0.0) == 0.0
	assert easing.in_out_bounce(1.0) == 1.0
	assert easing.in_out_bounce(0.5) == 0.5
	assert easing.out_bounce(0.9) < 1.0
}

fn test_in_out_families_are_symmetric_about_the_midpoint() {
	mut x := 0.0
	for x <= 1.0 {
		assert approx(easing.in_out_quad(x) + easing.in_out_quad(1 - x), 1.0)
		assert approx(easing.in_out_cubic(x) + easing.in_out_cubic(1 - x), 1.0)
		assert approx(easing.in_out_quart(x) + easing.in_out_quart(1 - x), 1.0)
		assert approx(easing.in_out_quint(x) + easing.in_out_quint(1 - x), 1.0)
		assert approx(easing.in_out_sine(x) + easing.in_out_sine(1 - x), 1.0)
		x += 0.05
	}
}

fn test_in_out_bounce_is_symmetric() {
	mut x := 0.0
	for x <= 1.0 {
		assert approx(easing.in_out_bounce(x) + easing.in_out_bounce(1 - x), 1.0)
		x += 0.05
	}
}

fn test_in_and_out_are_duals() {
	mut x := 0.0
	for x <= 1.0 {
		assert approx(easing.in_quad(x) + easing.out_quad(1 - x), 1.0)
		assert approx(easing.in_cubic(x) + easing.out_cubic(1 - x), 1.0)
		assert approx(easing.in_quart(x) + easing.out_quart(1 - x), 1.0)
		assert approx(easing.in_quint(x) + easing.out_quint(1 - x), 1.0)
		assert approx(easing.in_sine(x) + easing.out_sine(1 - x), 1.0)
		assert approx(easing.in_circ(x) + easing.out_circ(1 - x), 1.0)
		assert approx(easing.in_bounce(x) + easing.out_bounce(1 - x), 1.0)
		x += 0.05
	}
}

fn test_monotone_families_do_not_go_backwards() {
	mut x := 0.0
	mut prev := easing.in_quad(0.0)
	for x <= 1.0 {
		v := easing.in_quad(x)
		assert v >= prev
		prev = v
		x += 0.05
	}
}

fn test_easing_fn_accepts_any_easing() {
	fns := [easing.EasingFN(easing.in_quad), easing.out_quad, easing.in_out_cubic, easing.linear,
		easing.in_sine]
	assert fns.len == 5
	assert fns[0](0.5) == 0.25
	assert fns[1](0.5) == 0.75
	assert fns[2](0.5) == 0.5
	assert fns[3](0.5) == 0.5
	mut sum := 0.0
	for f in fns {
		sum += f(1.0)
	}
	assert approx(sum, 5.0)
}

fn test_animate_edge_cases() {
	assert easing.animate(easing.linear, 0.0, 100.0, -5).len == 0
	assert easing.animate(easing.linear, 0.0, 100.0, 0).len == 0
	single := easing.animate(easing.linear, 10.0, 50.0, 1)
	assert single.len == 1
	assert approx(single[0], 10.0)
}

fn test_animate_linear_and_curves() {
	lin := easing.animate(easing.linear, 0.0, 10.0, 5)
	assert lin.len == 5
	for i, expected in [0.0, 2.5, 5.0, 7.5, 10.0] {
		assert approx(lin[i], expected)
	}

	quad := easing.animate(easing.in_quad, 0.0, 100.0, 5)
	assert quad.len == 5
	for i, expected in [0.0, 6.25, 25.0, 56.25, 100.0] {
		assert approx(quad[i], expected)
	}

	// Descending range (from > to)
	desc := easing.animate(easing.out_quad, 100.0, 0.0, 3)
	assert desc.len == 3
	assert approx(desc[0], 100.0)
	assert approx(desc[1], 25.0)
	assert approx(desc[2], 0.0)
}
