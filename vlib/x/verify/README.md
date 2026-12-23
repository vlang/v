# x.verify

`x.verify` is a finite model checker for safety properties, written in pure V.

A *model* is a small state machine: an initial state, the actions enabled in a
state, the state each action leads to, and the invariants every state must
satisfy. `verify.explore()` walks every reachable state breadth-first and
returns a `Proof`:

- the whole reachable state space was checked (`proved`),
- a limit stopped the walk (`bounded`),
- an invariant failed or a state deadlocked (`violated`), with the shortest
  action sequence that reaches it.

The API never calls a partial exploration a proof: a bounded run is evidence,
not proof.

## The airlock

An airlock has an inner and an outer door. They must never be open together.
The doors are two booleans, the actions open and close each door, and the
invariant rejects a state where both are open:

```v
import x.verify

struct Airlock {
mut:
	inner bool
	outer bool
}

enum Act {
	open_inner
	open_outer
	close_inner
	close_outer
}

fn start() Airlock {
	return Airlock{}
}

fn actions(_ Airlock) []Act {
	return [.open_inner, .open_outer, .close_inner, .close_outer]
}

fn step(s Airlock, a Act) ?Airlock {
	mut n := s
	match a {
		.open_inner { n.inner = true }
		.open_outer { n.outer = true }
		.close_inner { n.inner = false }
		.close_outer { n.outer = false }
	}
	return n
}

fn key(s Airlock) string {
	return '${s.inner},${s.outer}'
}

fn check(s Airlock) []string {
	if s.inner && s.outer {
		return ['both doors open']
	}
	return []
}

fn main() {
	proof := verify.explore(verify.Model[Airlock, Act]{
		init:    start
		actions: actions
		step:    step
		key:     key
		check:   check
	}, verify.Options{ max_states: 1_000 })
	println(proof)
}
```

`step` returns `none` for a disabled action. Here every action is always
enabled, so opening both doors is possible, and the run reports:

```text
violated: both doors open
trace: open_inner, open_outer
states: 4, edges: 6, depth: 2
```

The trace is the shortest action sequence that reaches the violating state.
`str()` renders a proof, but the fields are public: `proof.verdict`,
`proof.stats`, `proof.trace` and `proof.detail`.

## Fixing the model

Guard each door: an action that would open a door while the other one is open
is disabled. Only `step` changes:

```v
import x.verify

struct Airlock {
mut:
	inner bool
	outer bool
}

enum Act {
	open_inner
	open_outer
	close_inner
	close_outer
}

fn start() Airlock {
	return Airlock{}
}

fn actions(_ Airlock) []Act {
	return [.open_inner, .open_outer, .close_inner, .close_outer]
}

fn step(s Airlock, a Act) ?Airlock {
	mut n := s
	match a {
		.open_inner {
			if s.outer {
				return none
			}
			n.inner = true
		}
		.open_outer {
			if s.inner {
				return none
			}
			n.outer = true
		}
		.close_inner { n.inner = false }
		.close_outer { n.outer = false }
	}
	return n
}

fn key(s Airlock) string {
	return '${s.inner},${s.outer}'
}

fn check(s Airlock) []string {
	if s.inner && s.outer {
		return ['both doors open']
	}
	return []
}

fn main() {
	proof := verify.explore(verify.Model[Airlock, Act]{
		init:    start
		actions: actions
		step:    step
		key:     key
		check:   check
	}, verify.Options{})
	proof.assert_proved()
	println(proof)
}
```

Now the reachable state space is exhausted and the proof is:

```text
proved: all 3 reachable states checked
states: 3, edges: 10, depth: 1
```

`assert_proved()` panics unless the verdict is `proved`, so a test using it
fails loudly when a model becomes bounded or violated later.

## Limits are not proofs

`verify.Options` bounds a run:

- `max_states` (default `10_000`): the maximum number of states to discover.
- `max_depth` (default `100`): the maximum distance from the initial state.
- `deadlock` (default `true`): report a reachable state with no enabled action
  as a violation.

A counter that increments forever can never be proved; with a limit the run
stops as `bounded`:

```v
import x.verify

struct Counter {
	value int
}

fn start() Counter {
	return Counter{}
}

fn actions(_ Counter) []int {
	return [1]
}

fn step(s Counter, a int) ?Counter {
	return Counter{ value: s.value + a }
}

fn key(s Counter) string {
	return s.value.str()
}

fn check(_ Counter) []string {
	return []
}

fn main() {
	proof := verify.explore(verify.Model[Counter, int]{
		init:    start
		actions: actions
		step:    step
		key:     key
		check:   check
	}, verify.Options{ max_states: 100 })
	assert proof.verdict == .bounded
	assert proof.verdict != .proved
	println(proof)
}
```

```text
bounded: max_states limit reached
states: 100, edges: 100, depth: 99
```

The verdicts are:

- `proved`: the reachable queue was exhausted; every reachable state was
  checked.
- `bounded`: `max_states` or `max_depth` was hit; the result is evidence, not
  a proof.
- `violated`: an invariant failed or a deadlock was found.
- `unknown`: the model was rejected or exploration could not continue.

A violation always wins over a limit: a violating state found beyond a limit
is still reported as `violated`, never hidden behind `bounded`.

## Deadlocks

With `deadlock: true` (the default), a reachable state with no enabled action
is a violation:

```v
import x.verify

struct Lock {
	held bool
}

fn start() Lock {
	return Lock{}
}

fn actions(s Lock) []int {
	if s.held {
		return []
	}
	return [1]
}

fn step(s Lock, a int) ?Lock {
	if !s.held && a == 1 {
		return Lock{ held: true }
	}
	return none
}

fn key(s Lock) string {
	return s.held.str()
}

fn check(_ Lock) []string {
	return []
}

fn main() {
	proof := verify.explore(verify.Model[Lock, int]{
		init:    start
		actions: actions
		step:    step
		key:     key
		check:   check
	}, verify.Options{})
	assert proof.verdict == .violated
	assert proof.detail == 'deadlock'
	println(proof)
}
```

```text
violated: deadlock
trace: 1
states: 2, edges: 1, depth: 1
```

Pass `verify.Options{ deadlock: false }` when a state with no enabled action is
a valid terminal state instead of a bug.

## Writing a model

- `key` must return the same string for behaviorally equivalent states and
  different strings for states that must be distinguished. The checker cannot
  detect key collisions: two different states with the same key are silently
  merged and the second one is never explored. Choosing a key that separates
  all behaviorally different states is the caller's responsibility.
- `actions` and `check` must not mutate the state.
- `step` must be deterministic and pure. A step that depends on time or I/O
  makes the proof meaningless.
- `S` and `A` should be value-like. The checker stores every discovered state
  for the duration of the run.
- The trace is shortest with respect to breadth-first order and the order in
  which `actions` returns actions, not with respect to any other metric.

Exploration is single-threaded and allocation-light: states live in a `[]S`,
keys in a `map[string]int`, and the frontier is a `[]int` queue with a head
index, so no element is ever shifted off the front.
