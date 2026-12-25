// x.verify is a small finite model checker for safety properties.
//
// A model describes a finite transition system: an initial state, the actions
// enabled in each state, and how an action moves to the next state. check()
// explores every reachable state and either proves that the invariant holds in
// all of them or returns the shortest action trace to a violation.
//
// Exploration is breadth first, so a reported trace is a shortest
// counterexample. Hitting a resource limit stops exploration and yields
// `bounded`, which is never a proof.
module verify

// Options bounds and configures exploration in check().
//
// Zero values are safe: a non-positive max_states is treated as 1 and a
// negative max_depth as 0, so an unconfigured limit cannot accidentally turn a
// bounded run into a proof.
@[params]
pub struct Options {
pub:
	// max_states stops exploration once this many distinct states are known.
	max_states int = 1_000_000
	// max_depth stops exploration beyond this many transitions from the
	// initial state.
	max_depth int = 10_000
	// check_deadlocks reports a reachable state with no enabled action as a
	// violation. It is off by default because many models have legitimate
	// terminal states.
	check_deadlocks bool
}

// Verdict is the outcome of check().
pub enum Verdict {
	// proved means the reachable state space was exhausted and the invariant
	// holds everywhere. It is the only verdict that is a proof.
	proved
	// violated means a reachable state breaks the invariant, or deadlocks when
	// deadlock detection is enabled. The proof trace is the shortest witness.
	violated
	// bounded means a limit in Options stopped exploration before it finished.
	// It is never a proof.
	bounded
}

// Stats records the work done by check().
pub struct Stats {
pub:
	// states is the number of states dequeued and inspected.
	states int
	// transitions is the number of enabled transitions followed.
	transitions int
	// max_depth is the greatest distance from the initial state that was
	// dequeued.
	max_depth int
}

// Proof is the result of check()[A].
//
// The type parameter A is the model's action type. trace is empty for a
// proved or bounded run, and is the shortest action sequence leading to the
// offending state for a violated one.
pub struct Proof[A] {
pub:
	verdict Verdict
	trace   []A
	stats   Stats
	// deadlock is true when the violation is a reachable state with no
	// enabled action, reported only when Options.check_deadlocks is set.
	deadlock bool
}

// assert_proved panics unless the run is an actual proof.
//
// Use it in tests and startup checks where a bounded run must not silently
// pass. bounded and violated both panic.
pub fn (p Proof[A]) assert_proved() {
	if p.verdict != .proved {
		panic('verify: model was not proved: ${p.verdict} after ${p.stats.states} states')
	}
}

// Model describes a finite transition system to check.
//
// Implementations should keep next() consistent with actions(): an action
// returned by actions() may still be rejected by next() (it returns none), but
// next() must not accept an action that actions() did not return.
//
// States are deduplicated by key(), so key() must be injective: two states
// that can be distinguished by the invariant or by their actions need
// different keys.
pub interface Model[S, A] {
	// init returns the initial state.
	init() S
	// actions returns the actions enabled in s. It may over-approximate.
	actions(s S) []A
	// next applies a to s, or returns none when a does not apply.
	next(s S, a A) ?S
	// key returns a unique string for s, used for deduplication.
	key(s S) string
	// invariant returns false when s violates the safety property.
	invariant(s S) bool
}

// Node is one explored state, linked to its parent for witness reconstruction.
struct Node[S, A] {
	state  S
	parent int
	depth  int
	action ?A
}

// check exhaustively explores the reachable states of model within options.
//
// It proves the invariant only when the whole reachable state space was
// explored. A violation yields the shortest action trace, because states are
// visited in breadth-first order and a state is expanded only on its first
// (and therefore shortest) discovery.
pub fn check[S, A](model Model[S, A], options Options) Proof[A] {
	max_states := if options.max_states < 1 { 1 } else { options.max_states }
	max_depth := if options.max_depth < 0 { 0 } else { options.max_depth }

	initial := model.init()
	mut nodes := []Node[S, A]{}
	mut seen := map[string]int{}
	seen[model.key(initial)] = 0
	nodes << Node[S, A]{
		state:  initial
		parent: -1
		action: none
	}

	mut stats := Stats{}
	mut head := 0
	mut bounded := false
	mut violated := -1
	mut deadlock := false

	for head < nodes.len {
		index := head
		node := nodes[head]
		head++
		stats.states++
		if node.depth > stats.max_depth {
			stats.max_depth = node.depth
		}
		if !model.invariant(node.state) {
			violated = index
			break
		}
		mut enabled := 0
		for action in model.actions(node.state) {
			next := model.next(node.state, action) or { continue }
			enabled++
			stats.transitions++
			key := model.key(next)
			if key in seen {
				continue
			}
			if nodes.len >= max_states || node.depth >= max_depth {
				bounded = true
				break
			}
			seen[key] = nodes.len
			nodes << Node[S, A]{
				state:  next
				parent: index
				depth:  node.depth + 1
				action: action
			}
		}
		if bounded {
			break
		}
		if options.check_deadlocks && enabled == 0 {
			violated = index
			deadlock = true
			break
		}
	}
	if violated >= 0 {
		return Proof[A]{
			verdict:  .violated
			trace:    build_trace[S, A](nodes, violated)
			stats:    stats
			deadlock: deadlock
		}
	}
	if bounded {
		return Proof[A]{
			verdict: .bounded
			stats:   stats
		}
	}
	return Proof[A]{
		verdict: .proved
		stats:   stats
	}
}

// build_trace walks parent links from index and returns the actions in order.
fn build_trace[S, A](nodes []Node[S, A], index int) []A {
	mut trace := []A{}
	mut i := index
	for i >= 0 {
		node := nodes[i]
		if action := node.action {
			trace << action
		}
		i = node.parent
	}
	trace.reverse_in_place()
	return trace
}
