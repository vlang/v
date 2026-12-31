module quick

import math

// RngMode says how an Rng treats its tape: normal mode draws no tape,
// record mode appends every draw, replay mode returns the recorded draws.
enum RngMode {
	normal
	record
	replay
}

// Draw is the metadata of one raw draw. The shrinker uses the range of
// draws that went through next_int_range to propose smaller values.
struct Draw {
	value  u64
	lo     u64
	hi     u64
	ranged bool
}

// Rng is a small deterministic xorshift64* generator. Tests stay
// reproducible: the same seed always yields the same values.
pub struct Rng {
mut:
	state     u64
	tape      []u64 // recorded or replayed raw draws
	pos       int   // draws consumed from the tape
	mode      RngMode
	draws     []Draw // metadata of the draws in the current case
	exhausted bool   // a replay asked for more draws than the tape holds
}

// new_rng returns an Rng seeded with `seed`; a zero seed is replaced by a
// fixed non-zero constant so the xorshift state never sticks at zero.
pub fn new_rng(seed u64) Rng {
	mut s := seed
	if s == 0 {
		s = 0x9e3779b97f4a7c15
	}
	return Rng{ state: s }
}

// new_rng_replay returns an Rng that consumes `tape` instead of fresh values
// while still advancing its state exactly like the original run.
fn new_rng_replay(state u64, tape []u64) Rng {
	return Rng{
		state: state
		tape:  tape.clone()
		mode:  .replay
	}
}

// start_case begins recording a single property case: the tape is cleared
// (keeping its capacity) and the draw position restarts at zero.
fn (mut r Rng) start_case() {
	r.tape.clear()
	r.pos = 0
	r.draws.clear()
	r.exhausted = false
	r.mode = .record
}

// next_u64 returns the next deterministic value, with xorshift64*'s wrapping product.
@[ignore_overflow]
pub fn (mut r Rng) next_u64() u64 {
	mut x := r.state
	x ^= x >> 12
	x ^= x << 25
	x ^= x >> 27
	r.state = x
	mut value := x * 0x2545f4914f6cdd1d
	if r.mode == .replay {
		if r.pos < r.tape.len {
			value = r.tape[r.pos]
		} else {
			r.exhausted = true
		}
	}
	r.pos++
	if r.mode == .record {
		r.tape << value
	}
	if r.mode != .normal {
		r.draws << Draw{ value: value }
	}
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
	if r.mode != .normal && r.draws.len > 0 {
		last := r.draws[r.draws.len - 1]
		r.draws[r.draws.len - 1] = Draw{
			value:  last.value
			lo:     u64(lo)
			hi:     u64(hi)
			ranged: true
		}
	}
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
	max_count   int  = 100
	seed        u64  = 1
	shrink      bool = true
	max_shrinks int  = 1_000
}

// check runs `prop` against up to `cfg.max_count` values from `gen`,
// returning the number of cases passed. The first counterexample
// fails the check with its shrunken value and a replay token.
pub fn check[T](mut gen Generator[T], prop fn (v T) bool, cfg Config) !int {
	report := check_report(mut gen, prop, cfg)
	if f := report.failure {
		mut msg := 'quick: counterexample after ${f.cases} cases: ${f.rendered}'
		if f.shrinks > 0 {
			msg += ' (shrunk from ${f.original_draws} draws; replay: ${f.token()})'
		} else {
			msg += ' (replay: ${f.token()})'
		}
		return error(msg)
	}
	return report.passed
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
