module verify

// Model describes a finite state machine for `explore` to check.
//
// `S` is the state type and `A` is the action type. Both should be value-like:
// the checker keeps every discovered state for the duration of a run.
pub struct Model[S, A] {
pub:
	// init returns the initial state.
	init fn () S @[required]
	// actions returns the actions enabled in state `s`. The order is the order
	// `explore` tries them, so it also orders the shortest witness trace.
	actions fn (s S) []A @[required]
	// step returns the state reached by action `a` in state `s`, or `none`
	// when `a` is disabled in `s`. It must be deterministic and pure: a step
	// that depends on time or I/O makes the proof meaningless.
	step fn (s S, a A) ?S @[required]
	// key returns the identity of state `s` used for deduplication.
	//
	// It must return the same string for behaviorally equivalent states and
	// different strings for states that must be distinguished. `explore`
	// cannot detect key collisions: two different states with the same key are
	// silently merged and the second one is never explored. Choosing a key
	// that separates all behaviorally different states is the caller's
	// responsibility.
	key fn (s S) string @[required]
	// check returns the invariants violated by state `s`, or an empty list when
	// `s` is valid. It must not mutate `s`.
	check fn (s S) []string @[required]
}

// Options configures a single `explore` run.
@[params]
pub struct Options {
pub:
	// max_states is the maximum number of states to discover. Reaching it
	// makes the result `.bounded`, never `.proved`.
	max_states int = 10_000
	// max_depth is the maximum distance from the initial state to explore.
	max_depth int = 100
	// deadlock reports a reachable state with no enabled action as a
	// violation.
	deadlock bool = true
}

// Verdict is the outcome of an exploration.
//
// - `.proved`: every reachable state was checked and no limit was hit.
// - `.bounded`: a `max_states` or `max_depth` limit was hit; the result is
//   evidence, not a proof.
// - `.violated`: an invariant failed or a deadlock was found.
pub enum Verdict {
	proved
	bounded
	violated
}

// Stats records how much of the state space an exploration covered.
pub struct Stats {
pub:
	// states is the number of discovered states, including the initial one.
	states int
	// edges is the number of enabled transitions examined.
	edges int
	// depth is the maximum explored distance from the initial state, or the
	// length of the witness trace when the verdict is `.violated`.
	depth int
}

// Proof is the result of exploring a model.
pub struct Proof[A] {
pub:
	// verdict is the outcome of the run.
	verdict Verdict
	// stats records the explored state space.
	stats Stats
	// trace is the shortest action sequence reaching the violated state. It
	// is empty unless `verdict` is `.violated`.
	trace []A
	// detail describes the violation or the limit that stopped the run.
	detail string
}

// str formats the proof as a short human readable report.
pub fn (p Proof[A]) str() string {
	mut lines := []string{}
	match p.verdict {
		.proved {
			lines << 'proved: all ${p.stats.states} reachable states checked'
		}
		.bounded {
			lines << 'bounded: ${p.detail}'
		}
		.violated {
			lines << 'violated: ${p.detail}'
			if p.trace.len > 0 {
				mut actions := []string{cap: p.trace.len}
				for a in p.trace {
					actions << a.str()
				}
				lines << 'trace: ${actions.join(', ')}'
			}
		}
	}
	lines << 'states: ${p.stats.states}, edges: ${p.stats.edges}, depth: ${p.stats.depth}'
	return lines.join('\n')
}

// assert_proved panics unless the proof verdict is `.proved`.
//
// Use it in tests and assertions where a bounded or violated run must fail the
// caller instead of passing silently.
pub fn (p Proof[A]) assert_proved() {
	if p.verdict != .proved {
		panic('verify: expected a proved model, got ${p.verdict}: ${p.detail}')
	}
}
