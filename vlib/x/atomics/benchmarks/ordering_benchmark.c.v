module main

import x.atomics
import time

$if windows {
	#include "@VEXEROOT/thirdparty/stdatomic/win/atomic.h"
} $else {
	#include "@VEXEROOT/thirdparty/stdatomic/nix/atomic.h"
}

fn C.atomic_fetch_add_u64(voidptr, u64) u64
fn C.atomic_store_u64(voidptr, u64)

const iterations = 5_000_000

fn bench_c_add_u64(iters int) f64 {
	mut v := u64(0)
	for i in 0 .. 100_000 {
		C.atomic_fetch_add_u64(voidptr(&v), u64(i))
	}
	mut sw := time.new_stopwatch()
	for i in 0 .. iters {
		C.atomic_fetch_add_u64(voidptr(&v), u64(i))
	}
	ns := f64(sw.elapsed().nanoseconds()) / f64(iters)
	C.atomic_store_u64(voidptr(&v), 0)
	return ns
}

fn bench_v_add_u64(iters int, order atomics.Ordering) f64 {
	mut v := u64(0)
	for i in 0 .. 100_000 {
		atomics.add(&v, u64(i), order)
	}
	mut sw := time.new_stopwatch()
	for i in 0 .. iters {
		atomics.add(&v, u64(i), order)
	}
	ns := f64(sw.elapsed().nanoseconds()) / f64(iters)
	atomics.store(&v, u64(0), .seq_cst)
	return ns
}

fn bench_c_cas_u64(iters int) f64 {
	mut v := u64(0)
	for i in 0 .. 100_000 {
		mut expected := u64(0)
		C.atomic_compare_exchange_strong_u64(voidptr(&v), voidptr(&expected), u64(i))
	}
	mut sw := time.new_stopwatch()
	for i in 0 .. iters {
		mut expected := u64(0)
		C.atomic_compare_exchange_strong_u64(voidptr(&v), voidptr(&expected), u64(i))
	}
	return f64(sw.elapsed().nanoseconds()) / f64(iters)
}

fn C.atomic_compare_exchange_strong_u64(voidptr, voidptr, u64) bool

fn bench_v_cas_u64(iters int, order atomics.Ordering) f64 {
	mut v := u64(0)
	for i in 0 .. 100_000 {
		atomics.cas(&v, u64(0), u64(i), order)
	}
	mut sw := time.new_stopwatch()
	for i in 0 .. iters {
		atomics.cas(&v, u64(0), u64(i), order)
	}
	return f64(sw.elapsed().nanoseconds()) / f64(iters)
}

fn main() {
	println('x.atomics ordering benchmark (ns/op, ${iterations} iterations)')
	println('operation        C stdatomic    native seq_cst    native relaxed')
	println('-----------------------------------------------------------------')
	add_c := bench_c_add_u64(iterations)
	add_seq := bench_v_add_u64(iterations, .seq_cst)
	add_rel := bench_v_add_u64(iterations, .relaxed)
	println('add_u64          ${add_c:10.3f}     ${add_seq:10.3f}       ${add_rel:10.3f}')
	cas_c := bench_c_cas_u64(iterations)
	cas_seq := bench_v_cas_u64(iterations, .seq_cst)
	cas_rel := bench_v_cas_u64(iterations, .relaxed)
	println('cas_u64          ${cas_c:10.3f}     ${cas_seq:10.3f}       ${cas_rel:10.3f}')
}
