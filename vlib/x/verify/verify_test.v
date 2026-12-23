module verify

// A tiny airlock model: two doors that must never be open at the same time.
enum Move {
	open_inner
	close_inner
	open_outer
	close_outer
}

struct Airlock {
mut:
	inner bool
	outer bool
}

// SafeAirlock enforces the interlock: a door opens only while the other is shut.
struct SafeAirlock {}

fn (_ SafeAirlock) init() Airlock {
	return Airlock{}
}

fn (_ SafeAirlock) actions(s Airlock) []Move {
	mut out := []Move{}
	if s.inner {
		out << .close_inner
	} else if !s.outer {
		out << .open_inner
	}
	if s.outer {
		out << .close_outer
	} else if !s.inner {
		out << .open_outer
	}
	return out
}

fn (_ SafeAirlock) next(s Airlock, m Move) ?Airlock {
	mut n := s
	match m {
		.open_inner {
			if s.inner || s.outer {
				return none
			}
			n.inner = true
		}
		.close_inner {
			if !s.inner {
				return none
			}
			n.inner = false
		}
		.open_outer {
			if s.outer || s.inner {
				return none
			}
			n.outer = true
		}
		.close_outer {
			if !s.outer {
				return none
			}
			n.outer = false
		}
	}
	return n
}

fn (_ SafeAirlock) key(s Airlock) string {
	return '${s.inner},${s.outer}'
}

fn (_ SafeAirlock) invariant(s Airlock) bool {
	return !(s.inner && s.outer)
}

// BuggyAirlock forgets the interlock when opening the outer door.
struct BuggyAirlock {}

fn (_ BuggyAirlock) init() Airlock {
	return Airlock{}
}

fn (_ BuggyAirlock) actions(s Airlock) []Move {
	mut out := []Move{}
	if s.inner {
		out << .close_inner
	} else {
		out << .open_inner
	}
	if s.outer {
		out << .close_outer
	} else {
		out << .open_outer
	}
	return out
}

fn (_ BuggyAirlock) next(s Airlock, m Move) ?Airlock {
	mut n := s
	match m {
		.open_inner {
			if s.inner {
				return none
			}
			n.inner = true
		}
		.close_inner {
			if !s.inner {
				return none
			}
			n.inner = false
		}
		.open_outer {
			if s.outer {
				return none
			}
			n.outer = true
		}
		.close_outer {
			if !s.outer {
				return none
			}
			n.outer = false
		}
	}
	return n
}

fn (_ BuggyAirlock) key(s Airlock) string {
	return '${s.inner},${s.outer}'
}

fn (_ BuggyAirlock) invariant(s Airlock) bool {
	return !(s.inner && s.outer)
}

// BrokenAirlock starts in an unsafe state, so the shortest witness is empty.
struct BrokenAirlock {}

fn (_ BrokenAirlock) init() Airlock {
	return Airlock{
		inner: true
		outer: true
	}
}

fn (_ BrokenAirlock) actions(_s Airlock) []Move {
	return [Move.close_inner, .close_outer]
}

fn (_ BrokenAirlock) next(s Airlock, m Move) ?Airlock {
	mut n := s
	match m {
		.close_inner {
			n.inner = false
		}
		.close_outer {
			n.outer = false
		}
		else {
			return none
		}
	}
	return n
}

fn (_ BrokenAirlock) key(s Airlock) string {
	return '${s.inner},${s.outer}'
}

fn (_ BrokenAirlock) invariant(s Airlock) bool {
	return !(s.inner && s.outer)
}

// Counter counts up to three and then has no enabled action, which is a
// legitimate terminal state unless deadlock detection is requested.
struct Counter {}

fn (_ Counter) init() int {
	return 0
}

fn (_ Counter) actions(s int) []int {
	if s < 3 {
		return [1]
	}
	return []
}

fn (_ Counter) next(s int, step int) ?int {
	if s >= 3 {
		return none
	}
	return s + step
}

fn (_ Counter) key(s int) string {
	return s.str()
}

fn (_ Counter) invariant(_s int) bool {
	return true
}

fn test_safe_model_is_proved() {
	p := check(SafeAirlock{}, Options{})
	assert p.verdict == .proved
	// Only (closed, closed), (open inner), (open outer) are reachable.
	assert p.stats.states == 3
	assert p.trace.len == 0
	p.assert_proved()
}

fn test_buggy_model_is_violated_with_shortest_trace() {
	p := check(BuggyAirlock{}, Options{})
	assert p.verdict == .violated
	assert !p.deadlock
	assert p.trace == [Move.open_inner, Move.open_outer]
}

fn test_initial_violation_has_empty_trace() {
	p := check(BrokenAirlock{}, Options{})
	assert p.verdict == .violated
	assert p.trace.len == 0
}

fn test_bounded_is_never_proved() {
	p := check(Counter{}, Options{ max_states: 2 })
	assert p.verdict == .bounded
	p2 := check(Counter{}, Options{ max_depth: 1 })
	assert p2.verdict == .bounded
}

fn test_passing_model_is_proved() {
	p := check(Counter{}, Options{})
	assert p.verdict == .proved
	assert p.stats.states == 4
	assert p.stats.max_depth == 3
}

fn test_deadlock_is_opt_in() {
	p := check(Counter{}, Options{ check_deadlocks: true })
	assert p.verdict == .violated
	assert p.deadlock
	assert p.trace == [1, 1, 1]
	// Without the option a terminal state is just the end of the model.
	p2 := check(Counter{}, Options{})
	assert p2.verdict == .proved
	assert !p2.deadlock
}
