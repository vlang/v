// fib.v - iterative Fibonacci modulo a prime.
// Stresses: integer ALU, loop-carried dependencies, one modulo per step.
// Usage: v -prod run bench/native/workloads/fib.v [scale]   (default 1 = 20000000 steps)
module main

import os

const fib_mod = u64(1_000_000_007)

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

// fib_checksum walks the Fibonacci recurrence `steps` times modulo fib_mod
// and folds every value into a 64-bit checksum.
fn fib_checksum(steps int) u64 {
	mut a := u64(0)
	mut b := u64(1)
	mut h := u64(1469598103934665603)
	for _ in 0 .. steps {
		c := (a + b) % fib_mod
		a = b
		b = c
		h = h * 1099511628211 + c
	}
	return h
}

fn main() {
	steps := 20_000_000 * size_arg()
	println('checksum=${fib_checksum(steps)}')
}
