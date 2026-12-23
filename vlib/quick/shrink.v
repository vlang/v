module quick

// Failure is a counterexample found by check_report. `value` is the
// smallest failing value the shrinker found, `original` is the rendered
// form of the first failing value, and `tape` is the draw sequence that
// reproduces `value` from `state`.
pub struct Failure[T] {
	original_draws int
	draws          []Draw
pub:
	value    T      // the shrunken counterexample
	rendered string // gen.render(value)
	original string // gen.render(first failing value)
	tape     []u64
	state    u64
	cases    int // 0-based case index of the first failure
	shrinks  int
}

// Report is the result of check_report: the number of cases that passed
// and, when one failed, the shrunken counterexample.
pub struct Report[T] {
pub:
	passed  int
	failure ?Failure[T]
}

// check_report runs `prop` like `check` but returns the counterexample as
// data instead of an error, so callers can inspect the shrunken value and
// its replay token.
pub fn check_report[T](mut gen Generator[T], prop fn (v T) bool, cfg Config) Report[T] {
	max := if cfg.max_count > 0 { cfg.max_count } else { 100 }
	mut rng := new_rng(cfg.seed)
	for i in 0 .. max {
		state0 := rng.state
		rng.start_case()
		v := gen.generate(mut rng)
		if !prop(v) {
			mut f := Failure[T]{
				original_draws: rng.tape.len
				draws:          rng.draws.clone()
				value:          v
				rendered:       gen.render(v)
				original:       gen.render(v)
				tape:           rng.tape.clone()
				state:          state0
				cases:          i
			}
			if cfg.shrink {
				f = shrink(mut gen, prop, cfg, f)
			}
			return Report[T]{
				passed:  i
				failure: f
			}
		}
	}
	return Report[T]{ passed: max }
}

// replay_case regenerates one value from `state` and `tape`. It returns the
// failure only when the property still fails and the tape was not exhausted;
// `failure.tape` is trimmed to the draws the generator actually consumed.
fn replay_case[T](mut gen Generator[T], prop fn (v T) bool, state u64, tape []u64) ?Failure[T] {
	mut rng := new_rng_replay(state, tape)
	v := gen.generate(mut rng)
	if rng.exhausted {
		return none
	}
	if prop(v) {
		return none
	}
	return Failure[T]{
		draws:    rng.draws.clone()
		value:    v
		rendered: gen.render(v)
		tape:     tape[..rng.pos].clone()
		state:    state
	}
}

// shortlex_less reports whether `a` precedes `b` in ShortLex order:
// shorter sequences are smaller, then the first differing value decides.
fn shortlex_less(a []u64, b []u64) bool {
	if a.len != b.len {
		return a.len < b.len
	}
	for i in 0 .. a.len {
		if a[i] != b[i] {
			return a[i] < b[i]
		}
	}
	return false
}

// push_unique appends `v` to `out` unless it is already there.
fn push_unique(mut out []u64, v u64) {
	if !out.contains(v) {
		out << v
	}
}

// value_candidates proposes smaller raw draws for one tape position. For a
// ranged draw the values are offsets into [0, hi - lo), so the generated
// integer becomes lo, lo + 1, the midpoint or a fraction of the current
// offset instead of an arbitrary raw u64.
@[ignore_overflow]
fn value_candidates(d Draw) []u64 {
	mut out := []u64{}
	if d.ranged {
		span := d.hi - d.lo
		if span == 0 {
			return out
		}
		off := d.value % span
		push_unique(mut out, u64(0))
		push_unique(mut out, u64(1))
		push_unique(mut out, span / 2)
		push_unique(mut out, off / 2)
		if off > 0 {
			push_unique(mut out, off - 1)
		}
	} else {
		push_unique(mut out, u64(0))
		push_unique(mut out, u64(1))
		push_unique(mut out, d.value / 2)
		if d.value > 0 {
			push_unique(mut out, d.value - 1)
		}
	}
	return out
}

// accept folds a newly found failure into the run: the original value and
// case index come from `start`, and `shrinks` counts replays spent so far.
fn accept[T](start Failure[T], found Failure[T], shrinks int) Failure[T] {
	mut f := found
	f.original = start.original
	f.original_draws = start.original_draws
	f.cases = start.cases
	f.shrinks = start.shrinks + shrinks
	return f
}

// shrink greedily minimizes `start` in ShortLex order, accepting a candidate
// only when the property still fails on it. At most `cfg.max_shrinks`
// candidates are replayed.
fn shrink[T](mut gen Generator[T], prop fn (v T) bool, cfg Config, start Failure[T]) Failure[T] {
	mut budget := cfg.max_shrinks
	if budget <= 0 {
		return start
	}
	mut best := start
	mut improved := true
	for improved && budget > 0 {
		improved = false
		// 1. Chunk deletion (ddmin style): remove contiguous runs of draws.
		mut chunk := best.tape.len / 2
		for chunk >= 1 && budget > 0 {
			mut at := 0
			for at + chunk <= best.tape.len && budget > 0 {
				mut cand := best.tape[..at].clone()
				cand << best.tape[at + chunk..]
				budget--
				if res := replay_case(mut gen, prop, best.state, cand) {
					if shortlex_less(res.tape, best.tape) {
						best = accept(start, res, cfg.max_shrinks - budget)
						improved = true
						break
					}
				}
				at += chunk
			}
			if improved {
				break
			}
			chunk /= 2
		}
		if improved {
			continue
		}
		// 2. Range-aware value minimization, one draw at a time.
		for i in 0 .. best.tape.len {
			if budget == 0 {
				break
			}
			draw := if i < best.draws.len {
				best.draws[i]
			} else {
				Draw{
					value: best.tape[i]
				}
			}
			for c in value_candidates(draw) {
				if budget == 0 {
					break
				}
				if c >= best.tape[i] {
					continue
				}
				mut cand := best.tape.clone()
				cand[i] = c
				budget--
				if res := replay_case(mut gen, prop, best.state, cand) {
					if shortlex_less(res.tape, best.tape) {
						best = accept(start, res, cfg.max_shrinks - budget)
						improved = true
						break
					}
				}
			}
			if improved {
				break
			}
		}
	}
	return best
}
