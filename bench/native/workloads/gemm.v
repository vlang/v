// gemm.v - dense square matrix multiplication.
// Stresses: cache locality, FP multiply-add, nested loop order.
// Usage: v -prod run bench/native/workloads/gemm.v [scale]   (default 1 = 200x200 matrices)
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

// matmul multiplies a and b into c using an ikj loop order.
fn matmul(a [][]f64, b [][]f64, mut c [][]f64) {
	n := a.len
	for i in 0 .. n {
		for k in 0 .. n {
			aik := a[i][k]
			for j in 0 .. n {
				c[i][j] += aik * b[k][j]
			}
		}
	}
}

// checksum_matrix folds every entry of c into a 64-bit checksum.
fn checksum_matrix(c [][]f64) u64 {
	mut h := u64(1469598103934665603)
	for row in c {
		for v in row {
			h = h * 1099511628211 + u64(i64(v * 1e6) + (1 << 40))
		}
	}
	return h
}

fn main() {
	n := 200 * size_arg()
	mut state := u32(99)
	mut a := [][]f64{len: n}
	mut b := [][]f64{len: n}
	mut c := [][]f64{len: n}
	for i in 0 .. n {
		a[i] = []f64{len: n}
		b[i] = []f64{len: n}
		c[i] = []f64{len: n}
		for j in 0 .. n {
			state = state * 1664525 + 1013904223
			a[i][j] = f64(state >> 8) / 16777216.0
			state = state * 1664525 + 1013904223
			b[i][j] = f64(state >> 8) / 16777216.0
		}
	}
	matmul(a, b, mut c)
	println('checksum=${checksum_matrix(c)}')
}
