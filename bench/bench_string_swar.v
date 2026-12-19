// Benchmark comparison of the 64-bit word (SWAR) fast paths in strings.equal_fold and
// strings.hamming_distance (active in -prod and tcc builds)
// against scalar reference implementations of the byte-at-a-time loops.
module main

import strings
import time

const size = 1 << 20 // ~1MB of data per operation

// eq_scalar is the byte-at-a-time equal_fold loop: byte-wise ASCII case folding.
@[noinline]
fn eq_scalar(a string, b string) bool {
	if a.len != b.len {
		return false
	}
	for i in 0 .. a.len {
		mut ca := a[i]
		mut cb := b[i]
		if ca == cb {
			continue
		}
		if ca >= `A` && ca <= `Z` {
			ca += 32
		}
		if cb >= `A` && cb <= `Z` {
			cb += 32
		}
		if ca != cb {
			return false
		}
	}
	return true
}

// ham_scalar is the byte-at-a-time hamming_distance loop.
@[noinline]
fn ham_scalar(a string, b string) int {
	match_len := if a.len < b.len { a.len } else { b.len }
	mut diff_count := if a.len > b.len { a.len - b.len } else { b.len - a.len }
	for i in 0 .. match_len {
		if a[i] != b[i] {
			diff_count++
		}
	}
	return diff_count
}

fn make_base() string {
	pat := 'The Quick Brown Fox Jumps Over The Lazy Dog 0123456789 abcdefghijklmnopqrstuvwxyz! '
	return pat.repeat(size / pat.len + 1)[..size]
}

fn bench_bool(label string, f fn (string, string) bool, a string, alt string, b string, rounds int) i64 {
	mut flip := false
	mut acc := 0
	start := time.ticks()
	for _ in 0 .. rounds {
		x := if flip { alt } else { a }
		if f(x, b) {
			acc++
		}
		flip = !flip
	}
	elapsed := time.ticks() - start
	println('${label:-26} ${elapsed:6} ms  (acc ${acc})')
	return elapsed
}

fn bench_int(label string, f fn (string, string) int, a string, alt string, b string, rounds int) i64 {
	mut flip := false
	mut acc := 0
	start := time.ticks()
	for _ in 0 .. rounds {
		x := if flip { alt } else { a }
		acc += f(x, b)
		flip = !flip
	}
	elapsed := time.ticks() - start
	println('${label:-26} ${elapsed:6} ms  (acc ${acc})')
	return elapsed
}

fn main() {
	base := make_base()
	upper := base.to_upper()
	mut late_bytes := base.bytes()
	late_bytes[late_bytes.len - 1] = u8(`#`)
	late := late_bytes.bytestr()
	mut mixed_bytes := base.bytes()
	for i := 0; i < mixed_bytes.len; i += 10 {
		mixed_bytes[i] = mixed_bytes[i] ^ u8(0xff)
	}
	mixed := mixed_bytes.bytestr()

	rounds := 100
	println('equal_fold, equal-after-fold (1MB x ${rounds}):')
	s := bench_bool('scalar', eq_scalar, base, late, upper, rounds)
	f := bench_bool('strings.equal_fold', strings.equal_fold, base, late, upper, rounds)
	println('  speedup vs scalar: ${f64(s) / f64(f):.2f}x')

	println('\nhamming_distance, 10% differing (1MB x ${rounds}):')
	s2 := bench_int('scalar', ham_scalar, base, mixed, mixed, rounds)
	f2 := bench_int('strings.hamming_distance', strings.hamming_distance, base, mixed, mixed, rounds)
	println('  speedup vs scalar: ${f64(s2) / f64(f2):.2f}x')
}
