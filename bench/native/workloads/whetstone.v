// whetstone.v - Whetstone-style mix of FP and integer kernel loops.
// Stresses: FP arithmetic, branches, array access, calls through fn values.
// Usage: v -prod run bench/native/workloads/whetstone.v [scale]   (default 1 = 100000 per kernel)
module main

import math
import os

struct Kernels {
mut:
	e1 []f64
	e2 []f64
	j  int
	k  int
	l  int
	x  f64
	y  f64
	z  f64
}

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

// array_elements runs the classic array-element-access kernel.
fn array_elements(mut s Kernels, n int) u64 {
	mut h := u64(1469598103934665603)
	mut t := 0
	for _ in 0 .. n {
		s.e1[t] = s.e1[t] + s.e2[t]
		t = (t + 1) & 31
		h = h * 1099511628211 + u64(s.e1[t] * 1e6)
	}
	return h
}

// array_param is the same kernel reached through slice parameters.
fn array_param(mut e []f64, f []f64, n int) u64 {
	mut h := u64(1469598103934665603)
	mut t := 0
	for _ in 0 .. n {
		e[t] = e[t] + f[t]
		t = (t + 1) & 31
		h ^= u64(e[t] * 1e6)
	}
	return h
}

// conditional_jumps exercises a branchy state machine.
fn conditional_jumps(mut s Kernels, n int) u64 {
	mut h := u64(1469598103934665603)
	for _ in 0 .. n {
		if s.j == 1 {
			s.j = 2
			s.k -= 1
		} else if s.j > 2 {
			s.j = 0
			s.k += 3
		} else {
			s.j = 1
			s.k += 1
		}
		s.l = (s.l + s.j + s.k) & 63
		h = h * 31 + u64(s.l)
	}
	return h
}

// integer_math is a small dependent chain of integer operations.
fn integer_math(mut s Kernels, n int) u64 {
	mut h := u64(1469598103934665603)
	for _ in 0 .. n {
		s.j = (s.j + s.k) & 15
		s.k = (s.k + s.l) & 15
		s.l = (s.l + s.j) & 15
		h = h * 1099511628211 + u64(s.j * 3 + s.k * 5 + s.l * 7)
	}
	return h
}

// trig_kernel keeps the FP unit busy with bounded sin/cos/sqrt work.
fn trig_kernel(mut s Kernels, n int) u64 {
	mut h := u64(1469598103934665603)
	mut x := s.x
	for _ in 0 .. n {
		x = math.sin(x) + math.cos(x) * 0.5
		y := math.sqrt(1.0 + x * x)
		z := y + x * 0.25
		h = h * 1099511628211 + u64(i64(z * 1e6) + (1 << 40))
	}
	s.x = x
	return h
}

// wobble is a bounded map used to exercise calls through fn values.
fn wobble(x f64) f64 {
	return x * 0.99 + 0.01
}

// call_kernel applies f repeatedly and folds the results into a checksum.
fn call_kernel(f fn (f64) f64, x f64, n int) u64 {
	mut y := x
	mut h := u64(1469598103934665603)
	for _ in 0 .. n {
		y = f(y)
		h = h * 31 + u64(i64(y * 1e6) + (1 << 40))
	}
	return h
}

fn main() {
	n := 100_000 * size_arg()
	mut s := Kernels{
		e1: []f64{len: 32, init: 1.0}
		e2: []f64{len: 32, init: 2.0}
		j:  1
		k:  2
		l:  3
		x:  0.5
		y:  0.5
		z:  0.5
	}
	mut h := array_elements(mut s, n)
	h ^= array_param(mut s.e1, s.e2, n)
	h ^= conditional_jumps(mut s, n)
	h ^= integer_math(mut s, n)
	h ^= trig_kernel(mut s, n)
	h ^= call_kernel(wobble, 0.5, n)
	println('checksum=${h}')
}
