module quick

import math

fn reverse_str(s string) string {
	r := s.runes()
	mut out := []rune{len: r.len}
	for i, c in r {
		out[r.len - 1 - i] = c
	}
	return out.string()
}

fn test_check_passing_property() {
	mut g := StringGenerator{}
	n := check(mut g, fn (s string) bool {
		return reverse_str(reverse_str(s)) == s
	})!
	assert n == 100
}

fn test_check_finds_counterexample() {
	mut g := IntGenerator{ lo: 0, hi: 100 }
	if _ := check(mut g, fn (x int) bool {
		return x < 50
	}) {
		assert false, 'expected a counterexample'
	} else {
		assert err.msg().contains('counterexample')
	}
}

fn test_check_bool_and_f64() {
	mut b := BoolGenerator{}
	assert check(mut b, fn (v bool) bool {
		return v == true || v == false
	})! == 100
	mut f := F64Generator{ lo: -1.0, hi: 1.0 }
	assert check(mut f, fn (v f64) bool {
		return v >= -1.0 && v <= 1.0
	})! == 100
}

fn test_rng_deterministic() {
	mut a := new_rng(42)
	mut b := new_rng(42)
	for _ in 0 .. 10 {
		assert a.next_u64() == b.next_u64()
	}
}

fn test_rng_tape_records_and_replays() {
	mut r := new_rng(123)
	state0 := r.state
	r.start_case()
	a := r.next_u64()
	b := r.next_int_range(10, 20)
	assert r.tape.len == 2
	assert r.tape[0] == a
	assert r.draws.len == 2
	assert !r.draws[0].ranged
	assert r.draws[1].ranged
	assert r.draws[1].lo == u64(10)
	assert r.draws[1].hi == u64(20)
	mut rr := new_rng_replay(state0, r.tape.clone())
	assert rr.next_u64() == a
	assert rr.next_int_range(10, 20) == b
	assert !rr.exhausted
	assert rr.pos == 2
}

fn test_rng_tape_exhaustion() {
	mut rr := new_rng_replay(1, [])
	_ := rr.next_u64()
	assert rr.exhausted
}

fn test_rng_normal_mode_keeps_no_tape() {
	mut r := new_rng(1)
	for _ in 0 .. 100 {
		r.next_u64()
	}
	assert r.tape.len == 0
	assert r.draws.len == 0
}

fn test_rng_int_range_metadata_with_negative_bounds() {
	mut r := new_rng(2)
	r.start_case()
	v := r.next_int_range(-10, 10)
	assert v >= -10 && v < 10
	assert r.draws.len == 1
	assert r.draws[0].ranged
	assert r.draws[0].lo == u64(-10)
	assert r.draws[0].hi == u64(10)
}

fn test_f64_wide_finite_range() {
	mut g := F64Generator{ lo: -1e308, hi: 1e308 }
	mut rng := new_rng(1)
	for _ in 0 .. 1000 {
		v := g.generate(mut rng)
		assert math.is_finite(v), 'expected finite, got ${v}'
		assert v >= -1e308 && v < 1e308, 'out of [lo, hi): ${v}'
	}
}

fn test_f64_adjacent_representable() {
	lo := 1.0
	hi := 1.0000000000000002
	assert hi > lo
	mut g := F64Generator{ lo: lo, hi: hi }
	mut rng := new_rng(1)
	for _ in 0 .. 1000 {
		v := g.generate(mut rng)
		assert v >= lo && v < hi, 'expected [lo, hi), got ${v}'
	}
}

fn test_int_generator_wide_range() {
	mut g := IntGenerator{ lo: min_int, hi: 1 }
	mut rng := new_rng(1)
	for _ in 0 .. 100 {
		v := g.generate(mut rng)
		assert v >= g.lo && v < g.hi, 'expected [${g.lo}, ${g.hi}), got ${v}'
	}
}
