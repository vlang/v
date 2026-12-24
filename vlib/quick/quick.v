module quick

import math

// Rng is a small deterministic xorshift64* generator. Tests stay
// reproducible: the same seed always yields the same values.
//
// Every raw draw is recorded on an internal tape, so a failing run can be
// replayed exactly with new_replay_rng() or a Report token.
pub struct Rng {
mut:
	state u64
	// tape records every raw draw. During replay, draws are consumed from it
	// instead of the generator state.
	tape []u64
	// replay_pos is the next tape entry to consume.
	replay_pos int
	// replaying selects tape consumption over xorshift generation.
	replaying bool
	// exhausted is set when a replay ran out of recorded draws.
	exhausted bool
}

pub fn new_rng(seed u64) Rng {
	mut s := seed
	if s == 0 {
		s = 0x9e3779b97f4a7c15
	}
	return Rng{ state: s }
}

// new_replay_rng returns an Rng that reproduces the raw draws in tape.
//
// It is the low-level replay primitive: Report.token and replay() build on it.
// A replay that runs out of draws returns zeroes and reports exhausted().
pub fn new_replay_rng(tape []u64) Rng {
	return Rng{
		tape:      tape.clone()
		replaying: true
	}
}

// recorded_draws returns a copy of the raw draws recorded so far.
pub fn (r Rng) recorded_draws() []u64 {
	return r.tape.clone()
}

// exhausted reports whether a replay consumed more draws than its tape holds.
pub fn (r Rng) exhausted() bool {
	return r.exhausted
}

// next_u64 returns the next deterministic value, with xorshift64*'s wrapping product.
@[ignore_overflow]
pub fn (mut r Rng) next_u64() u64 {
	if r.replaying {
		if r.replay_pos >= r.tape.len {
			r.exhausted = true
			return 0
		}
		value := r.tape[r.replay_pos]
		r.replay_pos++
		return value
	}
	mut x := r.state
	x ^= x >> 12
	x ^= x << 25
	x ^= x >> 27
	r.state = x
	value := x * 0x2545f4914f6cdd1d
	r.tape << value
	return value
}

// next_int_range returns an integer in [lo, hi), or lo when hi <= lo.
@[ignore_overflow]
pub fn (mut r Rng) next_int_range(lo int, hi int) int {
	if hi <= lo {
		return lo
	}
	// The span and offset can exceed max_int. Unsigned subtraction and addition
	// intentionally wrap when an endpoint is negative, including in checked builds.
	span := u64(hi) - u64(lo)
	offset := r.next_u64() % span
	return int(u64(lo) + offset)
}

// Generator produces random values of type T for property tests.
pub interface Generator[T] {
mut:
	generate(mut rng Rng) T
	render(v T) string
}

// Config tunes a property check run.
@[params]
pub struct Config {
pub:
	max_count int = 100
	seed      u64 = 1
	// shrink_budget caps the number of property evaluations spent shrinking.
	// Zero disables shrinking; a negative value is treated as zero.
	shrink_budget int = 1000
}

// check runs `prop` against up to `cfg.max_count` values from `gen`,
// returning the number of cases passed. The first counterexample
// fails the check with its shrunken value and a replay token.
pub fn check[T](mut gen Generator[T], prop fn (v T) bool, cfg Config) !int {
	max := if cfg.max_count > 0 { cfg.max_count } else { 100 }
	if report := check_report[T](mut gen, prop, cfg) {
		return error('quick: counterexample after ${report.failure.cases - 1} cases: ${report.failure.rendered} (replay: ${report.token})')
	}
	return max
}

// BoolGenerator generates booleans.
pub struct BoolGenerator {}

pub fn (mut g BoolGenerator) generate(mut rng Rng) bool {
	return rng.next_u64() & 1 == 1
}

pub fn (mut g BoolGenerator) render(v bool) string {
	return v.str()
}

// IntGenerator generates ints in [lo, hi).
pub struct IntGenerator {
pub:
	lo int
	hi int
}

pub fn (mut g IntGenerator) generate(mut rng Rng) int {
	return rng.next_int_range(g.lo, g.hi)
}

pub fn (mut g IntGenerator) render(v int) string {
	return v.str()
}

// F64Generator generates f64 values in [lo, hi).
pub struct F64Generator {
pub:
	lo f64
	hi f64
}

pub fn (mut g F64Generator) generate(mut rng Rng) f64 {
	if !(g.hi > g.lo) {
		return g.lo
	}
	frac := f64(rng.next_u64() >> 11) / f64(u64(1) << 53)
	// Clamp infinite endpoints to the finite extremes. The clamped
	// interval is a subset of [lo, hi), so every value stays in contract
	// while remaining finite.
	lo := if math.is_inf(g.lo, -1) { -math.max_f64 } else { g.lo }
	hi := if math.is_inf(g.hi, 1) { math.max_f64 } else { g.hi }
	if !(hi > lo) {
		return g.lo
	}
	// Overflow-safe interpolation: each term is bounded by
	// max(|lo|, |hi|), so the sum cannot overflow to inf for finite
	// endpoints, unlike lo + frac * (hi - lo).
	v := lo * (1.0 - frac) + hi * frac
	// Enforce the exclusive upper bound: rounding can push v to hi,
	// notably when lo and hi are adjacent representable values.
	if v >= hi {
		return math.nextafter(hi, lo)
	}
	if v < lo {
		return lo
	}
	return v
}

pub fn (mut g F64Generator) render(v f64) string {
	return v.str()
}

const gen_alphabet = 'abcdefghijklmnopqrstuvwxyz0123456789'

// StringGenerator generates strings up to max_len runes from an
// alphanumeric alphabet.
pub struct StringGenerator {
pub:
	max_len int = 16
}

pub fn (mut g StringGenerator) generate(mut rng Rng) string {
	n := rng.next_int_range(0, g.max_len + 1)
	mut out := []u8{cap: n}
	for _ in 0 .. n {
		out << gen_alphabet[rng.next_int_range(0, gen_alphabet.len)]
	}
	return out.bytestr()
}

pub fn (mut g StringGenerator) render(v string) string {
	return '"${v}"'
}
