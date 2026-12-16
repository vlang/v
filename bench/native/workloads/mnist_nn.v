// mnist_nn.v - tiny fully-connected network forward pass (784-64-10).
// Stresses: FP dot products, strided memory access, nested loops.
// Usage: v -prod run bench/native/workloads/mnist_nn.v [scale]   (default 1 = 256 samples)
module main

import os

const in_dim = 784
const hid_dim = 64
const out_dim = 10

struct Nn {
	w1 []f64 // hid_dim rows of in_dim weights
	b1 []f64
	w2 []f64 // out_dim rows of hid_dim weights
	b2 []f64
}

struct Lcg {
mut:
	state u32
}

// next advances the 32-bit LCG state and returns it.
fn (mut r Lcg) next() u32 {
	r.state = r.state * 1664525 + 1013904223
	return r.state
}

// unit returns a deterministic value in [0, 1).
fn (mut r Lcg) unit() f64 {
	return f64(r.next() >> 8) / 16777216.0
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

// new_nn builds the network with LCG-initialised weights and biases.
fn new_nn() Nn {
	mut rng := Lcg{
		state: 20241216
	}
	mut w1 := []f64{len: hid_dim * in_dim}
	mut b1 := []f64{len: hid_dim}
	for i in 0 .. w1.len {
		w1[i] = rng.unit() - 0.5
	}
	for i in 0 .. b1.len {
		b1[i] = rng.unit() - 0.5
	}
	mut w2 := []f64{len: out_dim * hid_dim}
	mut b2 := []f64{len: out_dim}
	for i in 0 .. w2.len {
		w2[i] = rng.unit() - 0.5
	}
	for i in 0 .. b2.len {
		b2[i] = rng.unit() - 0.5
	}
	return Nn{
		w1: w1
		b1: b1
		w2: w2
		b2: b2
	}
}

// forward runs one 784-64-10 forward pass with a ReLU hidden layer.
fn forward(nn &Nn, x []f64, mut hidden []f64, mut out []f64) {
	for h in 0 .. hid_dim {
		mut sum := nn.b1[h]
		base := h * in_dim
		for i in 0 .. in_dim {
			sum += nn.w1[base + i] * x[i]
		}
		hidden[h] = if sum > 0.0 { sum } else { 0.0 }
	}
	for o in 0 .. out_dim {
		mut sum := nn.b2[o]
		base := o * hid_dim
		for h in 0 .. hid_dim {
			sum += nn.w2[base + h] * hidden[h]
		}
		out[o] = sum
	}
}

fn main() {
	samples := 256 * size_arg()
	nn := new_nn()
	mut rng := Lcg{
		state: 7
	}
	mut x := []f64{len: in_dim}
	mut hidden := []f64{len: hid_dim}
	mut out := []f64{len: out_dim}
	mut h := u64(1469598103934665603)
	for _ in 0 .. samples {
		for i in 0 .. in_dim {
			x[i] = f64(rng.next() >> 9) / 8388608.0
		}
		forward(nn, x, mut hidden, mut out)
		for v in out {
			h = h * 1099511628211 + u64(i64(v * 1000.0) + (1 << 40))
		}
	}
	println('checksum=${h}')
}
