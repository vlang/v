// pi.v - pi from a fixed-term alternating series with Kahan compensation.
// Stresses: floating-point divide/add chains, loop-carried dependencies.
// Usage: v -prod run bench/native/workloads/pi.v [scale]   (default 1 = 5000000 terms)
module main

import os

// size_arg reads an optional positive work scale from the command line.
// The scale multiplies the workload's base size; it is capped so that a
// silly argument cannot overflow the derived sizes.
fn size_arg() int {
	mut scale := 1
	if os.args.len > 1 {
		n := os.args[1].int()
		if n > 0 {
			scale = n
		}
	}
	if scale > 1024 {
		scale = 1024
	}
	return scale
}

// arctan_inv evaluates arctan(1/x) with a fixed number of series terms.
fn arctan_inv(x f64, terms int) f64 {
	x2 := x * x
	mut power := 1.0 / x
	mut sum := 0.0
	for k in 0 .. terms {
		sum += power / f64(2 * k + 1)
		power = -power / x2
	}
	return sum
}

// machin_pi evaluates Machin's formula and returns pi scaled by 1e15 as
// an integer, using `terms` series terms per arctangent.
fn machin_pi(terms int) i64 {
	pi := 4.0 * (4.0 * arctan_inv(5.0, terms) - arctan_inv(239.0, terms))
	return i64(pi * 1e15)
}

// leibniz_terms sums `terms` terms of pi/4 = 1 - 1/3 + 1/5 - ... with Kahan
// compensation, folding every partial sum into a checksum.
fn leibniz_terms(terms int) u64 {
	mut sum := 0.0
	mut comp := 0.0
	mut denom := 1.0
	mut sign := 1.0
	mut h := u64(1469598103934665603)
	for _ in 0 .. terms {
		term := sign / denom
		y := term - comp
		t := sum + y
		comp = (t - sum) - y
		sum = t
		h = h * 1099511628211 + u64(i64((sum * 4.0) * 1e15) & 0xFFFFFFFF)
		sign = -sign
		denom += 2.0
	}
	return h
}

fn main() {
	terms := 5_000_000 * size_arg()
	mut h := leibniz_terms(terms)
	h ^= u64(machin_pi(terms / 1000 + 1))
	println('checksum=${h}')
}
