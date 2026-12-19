// Benchmark comparison of the word-at-a-time (SWAR) fast paths in
// string.is_pure_ascii, string.to_lower_ascii and string.to_upper_ascii
// (compiled by the C backend; no -prod gate) against scalar reference
// implementations of the pre-SWAR byte loops.
//
// Timing note: on Windows time.ticks() is GetTickCount64 based and has a
// ~15.6 ms resolution, far too coarse for these loops, so the high resolution
// monotonic clock (time.sys_mono_now(), QueryPerformanceCounter) is used and
// reported in milliseconds.
module main

import time

const size = 1 << 20 // ~1MB of data per operation
const rounds = 100

// ms_since returns the milliseconds elapsed since the nanosecond timestamp `start`.
fn ms_since(start u64) f64 {
	return f64(time.sys_mono_now() - start) / 1e6
}

// ascii_scalar is the pre-SWAR is_pure_ascii loop.
@[direct_array_access; noinline]
fn ascii_scalar(s string) bool {
	for i in 0 .. s.len {
		if s[i] >= 0x80 {
			return false
		}
	}
	return true
}

// lower_scalar is the pre-SWAR to_lower_ascii loop.
@[direct_array_access; noinline]
fn lower_scalar(s string) string {
	unsafe {
		mut b := malloc(s.len + 1)
		for i in 0 .. s.len {
			if s.str[i] >= `A` && s.str[i] <= `Z` {
				b[i] = s.str[i] + 32
			} else {
				b[i] = s.str[i]
			}
		}
		b[s.len] = 0
		return tos(b, s.len)
	}
}

// upper_scalar is the pre-SWAR to_upper_ascii loop.
@[direct_array_access; noinline]
fn upper_scalar(s string) string {
	unsafe {
		mut b := malloc(s.len + 1)
		for i in 0 .. s.len {
			if s.str[i] >= `a` && s.str[i] <= `z` {
				b[i] = s.str[i] - 32
			} else {
				b[i] = s.str[i]
			}
		}
		b[s.len] = 0
		return tos(b, s.len)
	}
}

// Noinline wrappers keep the stdlib calls from being inlined into the timed loop.
@[noinline]
fn ascii_swar(s string) bool {
	return s.is_pure_ascii()
}

@[noinline]
fn lower_swar(s string) string {
	return s.to_lower_ascii()
}

@[noinline]
fn upper_swar(s string) string {
	return s.to_upper_ascii()
}

fn make_base() string {
	pat := 'The Quick Brown Fox Jumps Over The Lazy Dog 0123456789 abcdefghijklmnopqrstuvwxyz! '
	return pat.repeat(size / pat.len + 1)[..size]
}

fn bench_bool(label string, f fn (string) bool, a string, alt string, rounds int) f64 {
	mut flip := false
	mut acc := 0
	start := time.sys_mono_now()
	for _ in 0 .. rounds {
		x := if flip { alt } else { a }
		if f(x) {
			acc++
		}
		flip = !flip
	}
	elapsed := ms_since(start)
	println('${label:-26} ${elapsed:7.2f} ms  (acc ${acc})')
	return elapsed
}

fn bench_string(label string, f fn (string) string, a string, alt string, rounds int) f64 {
	mut flip := false
	mut acc := 0
	start := time.sys_mono_now()
	for _ in 0 .. rounds {
		x := if flip { alt } else { a }
		r := f(x)
		acc += r.len + int(r[0])
		flip = !flip
	}
	elapsed := ms_since(start)
	println('${label:-26} ${elapsed:7.2f} ms  (acc ${acc})')
	return elapsed
}

fn main() {
	base := make_base()
	upper := base.to_upper()
	mut late_bytes := base.bytes()
	late_bytes[late_bytes.len - 1] = u8(0x80)
	late := late_bytes.bytestr()

	println('is_pure_ascii, 1MB x ${rounds} (pure vs non-ASCII in last byte):')
	s := bench_bool('scalar', ascii_scalar, base, late, rounds)
	f := bench_bool('string.is_pure_ascii', ascii_swar, base, late, rounds)
	println('  speedup vs scalar: ${s / f:.2f}x')

	println('\nto_lower_ascii, 1MB x ${rounds} (base vs uppercased):')
	s2 := bench_string('scalar', lower_scalar, base, upper, rounds)
	f2 := bench_string('string.to_lower_ascii', lower_swar, base, upper, rounds)
	println('  speedup vs scalar: ${s2 / f2:.2f}x')

	println('\nto_upper_ascii, 1MB x ${rounds} (base vs uppercased):')
	s3 := bench_string('scalar', upper_scalar, base, upper, rounds)
	f3 := bench_string('string.to_upper_ascii', upper_swar, base, upper, rounds)
	println('  speedup vs scalar: ${s3 / f3:.2f}x')
}
