# x.verify

`x.verify` is a small finite model checker for safety properties. A model
describes a finite transition system, and `check` explores every reachable
state breadth first: it either proves the invariant or returns the shortest
action trace to a violation. Hitting a resource limit yields `bounded`, which
is never a proof.

Here is an airlock whose doors must never be open at the same time:

```v
import x.verify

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
			n.inner = false
		}
		.open_outer {
			if s.outer || s.inner {
				return none
			}
			n.outer = true
		}
		.close_outer {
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

fn main() {
	proof := verify.check[Airlock, Move](SafeAirlock{}, verify.Options{})
	proof.assert_proved()
	println('explored ${proof.stats.states} states')
}
```

`Model.key` must be injective: exploration deduplicates states by it.
`Options.max_states` and `Options.max_depth` bound exploration, and
`Options.check_deadlocks` reports a reachable state with no enabled action as
a violation.