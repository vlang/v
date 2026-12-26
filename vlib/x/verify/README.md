# x.verify

`x.verify` is a finite model checker for safety and liveness properties,
written in pure V.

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

## Liveness

Safety asks whether something bad ever happens. Liveness asks whether
something good eventually happens. `verify.liveness()` explores the reachable
graph once, decomposes it into strongly connected components, and looks for a
fair cycle that breaks the property. A counterexample is a `Lasso`: a `stem`
from the initial state followed by a `cycle` that repeats forever.

Properties are predicates over states, built with four constructors:

- `verify.eventually(p)`: `<>p`, p holds at least once on every run.
- `verify.always_eventually(p)`: `[]<>p`, p holds infinitely often.
- `verify.eventually_always(p)`: `<>[]p`, p holds from some point on.
- `verify.leads_to(p, q)`: `p ~> q`, every p state is followed by a q state.

Fairness decides which cycles count as fair, because an unfair cycle must not
produce a counterexample:

- `verify.Fairness.none`: every cycle is fair.
- `verify.Fairness.weak` (default): every action enabled in every state of the
  cycle must be taken in the cycle.
- `verify.Fairness.strong`: every action enabled in some state of the cycle
  must be taken in the cycle.

Fairness is judged on the repeated cycle, which approximates the usual
run-based fairness. A terminal state (no enabled action) is a stuttering cycle
and is always fair. Like `explore`, `liveness` never calls a limited run
proved: `max_states` or `max_depth` produces `.bounded`, while a counterexample
found before the limit is still `.violated`. `liveness` ignores `Model.check`:
run `explore` for safety invariants. Fairness compares actions with `==`, so
`A` must support equality.

The example below checks a light that must be green infinitely often. Action 0
toggles the light and action 1 does nothing, so a run that stays red forever is
not weakly fair: the toggle is enabled in every red state but never taken.

```v
import x.verify

struct Light {
mut:
	green bool
}

fn start() Light {
	return Light{ green: true }
}

fn actions(_ Light) []int {
	return [0, 1]
}

fn step(s Light, a int) ?Light {
	mut n := s
	if a == 0 {
		n.green = !n.green
	}
	return n
}

fn key(s Light) string {
	return s.green.str()
}

fn check(_ Light) []string {
	return []
}

fn main() {
	model := verify.Model[Light, int]{
		init:    start
		actions: actions
		step:    step
		key:     key
		check:   check
	}
	proof := verify.liveness(model, verify.always_eventually(fn (s Light) bool {
		return s.green
	}), verify.LivenessOptions{})
	proof.assert_proved()
	println(proof)
}
```

```text
proved: all 2 reachable states checked
states: 2, edges: 4, depth: 1
```

`LivenessProof` mirrors `Proof`: `verdict` is `proved`, `bounded` or
`violated`, `stats` records the explored graph, `detail` names the violation or
the limit, and `lasso` holds the counterexample when the verdict is `violated`.
`Lasso.stem` and `Lasso.cycle` are the action sequences before and inside the
repeated cycle; `cycle` is empty when the counterexample is a terminal state.

## Mutation gate

A proof is only as strong as its property. `verify.breaks` injects faults into
a model and checks that each mutant is *killed* — that `explore` finds a
violation (an invariant failure or, with `Options.deadlock`, a deadlock). A
survivor means the property is too weak, or the exploration bound is too small.

```v
import x.verify

struct Slot {
mut:
	full   bool
	writes int
}

enum Act {
	put
	take
}

fn slot_init() Slot {
	return Slot{}
}

fn slot_actions(_ Slot) []Act {
	return [.put, .take]
}

fn slot_step(s Slot, a Act) ?Slot {
	mut n := s
	match a {
		.put {
			if s.full {
				return none
			}
			n.full = true
			n.writes++
		}
		.take {
			if !s.full {
				return none
			}
			n.full = false
			n.writes = 0
		}
	}
	return n
}

fn slot_broken_step(s Slot, a Act) ?Slot {
	mut n := s
	match a {
		.put {
			n.full = true
			n.writes++
		}
		.take {
			if !s.full {
				return none
			}
			n.full = false
			n.writes = 0
		}
	}
	return n
}

fn slot_key(s Slot) string {
	return '${s.full},${s.writes}'
}

fn slot_check(s Slot) []string {
	if s.full && s.writes > 1 {
		return ['overwrote a full slot']
	}
	return []
}

fn main() {
	base := verify.Model[Slot, Act]{
		init:    slot_init
		actions: slot_actions
		step:    slot_step
		key:     slot_key
		check:   slot_check
	}
	assert verify.explore(base, verify.Options{}).verdict == .proved
	mutants := [verify.mutate_step(base, 'allow overwrite', slot_broken_step)]
	report := verify.breaks(mutants, verify.Options{})
	assert report.all_killed
	println(report.str())
}
```

`mutate_step` keeps the base model's `init`, `actions`, `key` and `check`, and
replaces only `step`. `BreakReport` records each mutant's `Kill` with its
`Proof`, lists `survived` names, and offers `assert_all_killed()` for tests.

`verify.breaks_liveness(mutants, property, options)` is the liveness counterpart:
it runs `liveness` on each mutant and reports which ones are killed by a
`.violated` fair counterexample (including a terminal state that never satisfies
`eventually P`). `LiveBreakReport` mirrors `BreakReport` with `LivenessProof`
values.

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
