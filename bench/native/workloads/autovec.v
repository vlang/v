// autovec.v - dense SAXPY plus a fixed-width integer dot product over large arrays.
// Stresses: auto-vectorisable elementwise FP and integer reduction loops, memory bandwidth.
// Usage: v -prod run bench/native/workloads/autovec.v [scale]   (default 1 = 2000000 elements)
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

// saxpy computes c = alpha * a + b and folds every element into a checksum.
fn saxpy(alpha f64, a []f64, b []f64, mut c []f64) u64 {
	mut h := u64(1469598103934665603)
	for i in 0 .. a.len {
		c[i] = alpha * a[i] + b[i]
		h = h * 1099511628211 + u64(c[i] * 1e9)
	}
	return h
}

// dot_i32 is an exact integer dot product; its result does not depend on
// the order in which the compiler accumulates the terms.
fn dot_i32(a []i32, b []i32) i64 {
	mut s := i64(0)
	for i in 0 .. a.len {
		s += i64(a[i]) * i64(b[i])
	}
	return s
}

fn main() {
	n := 2_000_000 * size_arg()
	mut state := u32(12345)
	mut a := []f64{len: n}
	mut b := []f64{len: n}
	mut c := []f64{len: n}
	mut ia := []i32{len: n}
	mut ib := []i32{len: n}
	for i in 0 .. n {
		state = state * 1664525 + 1013904223
		a[i] = f64(state >> 8) / 16777216.0
		state = state * 1664525 + 1013904223
		b[i] = f64(state >> 8) / 16777216.0
		ia[i] = i32(state >> 8) & 1023
		ib[i] = i32(state >> 16) & 1023
	}
	mut h := saxpy(1.5, a, b, mut c)
	h ^= u64(dot_i32(ia, ib))
	println('checksum=${h}')
}
