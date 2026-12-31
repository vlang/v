module verify

// explore checks every state reachable from `model.init()` breadth-first,
// within `options`, and returns the result as a `Proof`.
//
// The verdict is `.proved` only when the reachable queue was exhausted. A
// `max_states` or `max_depth` limit produces `.bounded`, and a failed invariant
// or a deadlock produces `.violated` with the shortest witness trace. A
// violation found while a limit would also apply is still `.violated`.
//
// The trace is shortest with respect to breadth-first order and the order in
// which `actions` returns actions, not with respect to any other metric.
pub fn explore[S, A](model Model[S, A], options Options) Proof[A] {
	initial := model.init()
	mut states := [initial]
	mut keys := map[string]int{}
	keys[model.key(initial)] = 0
	mut incoming := []A{}
	mut parents := [-1]
	mut depths := [0]
	mut queue := [0]
	mut head := 0
	mut edges := 0
	mut max_depth := 0
	mut limit := ''
	initial_messages := model.check(initial)
	if initial_messages.len > 0 {
		return Proof[A]{
			verdict: .violated
			stats:   Stats{
				states: 1
			}
			detail:  initial_messages.join('; ')
		}
	}
	if options.max_states < 1 {
		return Proof[A]{
			verdict: .bounded
			stats:   Stats{
				states: 1
			}
			detail:  'max_states limit reached'
		}
	}
	for head < queue.len {
		idx := queue[head]
		head++
		state := states[idx]
		mut enabled := 0
		for action in model.actions(state) {
			next := model.step(state, action) or { continue }
			enabled++
			edges++
			next_key := model.key(next)
			if next_key in keys {
				continue
			}
			depth := depths[idx] + 1
			// Invariants win over limits: a reachable violation is always
			// reported, even when it lies beyond max_states or max_depth.
			messages := model.check(next)
			if messages.len > 0 {
				states << next
				keys[next_key] = states.len - 1
				incoming << action
				parents << idx
				depths << depth
				return Proof[A]{
					verdict: .violated
					stats:   Stats{
						states: states.len
						edges:  edges
						depth:  depth
					}
					trace:   witness(parents, incoming, states.len - 1)
					detail:  messages.join('; ')
				}
			}
			if depth > options.max_depth {
				limit = 'max_depth limit reached'
				continue
			}
			if states.len >= options.max_states {
				limit = 'max_states limit reached'
				continue
			}
			keys[next_key] = states.len
			states << next
			incoming << action
			parents << idx
			depths << depth
			if depth > max_depth {
				max_depth = depth
			}
			queue << states.len - 1
		}
		if enabled == 0 && options.deadlock {
			return Proof[A]{
				verdict: .violated
				stats:   Stats{
					states: states.len
					edges:  edges
					depth:  depths[idx]
				}
				trace:   witness(parents, incoming, idx)
				detail:  'deadlock'
			}
		}
	}
	if limit != '' {
		return Proof[A]{
			verdict: .bounded
			stats:   Stats{
				states: states.len
				edges:  edges
				depth:  max_depth
			}
			detail:  limit
		}
	}
	return Proof[A]{
		verdict: .proved
		stats:   Stats{
			states: states.len
			edges:  edges
			depth:  max_depth
		}
	}
}

// witness reconstructs the path from the initial state to `idx` by walking the
// parent links backwards and reversing the collected actions. `incoming` holds
// the action that reached state `i` at index `i - 1`, since the initial state
// has no incoming action.
fn witness[A](parents []int, incoming []A, idx int) []A {
	mut trace := []A{cap: idx}
	mut i := idx
	for parents[i] >= 0 {
		trace << incoming[i - 1]
		i = parents[i]
	}
	trace.reverse_in_place()
	return trace
}
