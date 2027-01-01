# x.det

`x.det` is a small, opt-in deterministic concurrency testing library for V.
It provides a virtual clock, cooperative tasks, seeded replay, and bounded
breadth-first exploration of interleavings. It uses no OS threads and no real
time, so a failing schedule can be reproduced exactly.

This is a test/verification aid, not a production concurrency runtime. It does
not replace `spawn`, channels, or `x.async`, and `x.async` still adds no
scheduler of its own.

## Model

A test owns a `Model[T]` containing the shared state `T` and a `Scheduler[T]`.
Each task is a pure step function `fn (mut Context[T]) Step` that performs one
atomic action and returns:

- `det.step_yield()` — task stays ready, scheduler may pick another task;
- `det.step_sleep(d)` — task parks until virtual time reaches `now + d`;
- `det.step_finish()` — task is done.

`ctx.shared` is a reference to the model's shared state; `ctx.now` is the
virtual time; `ctx.task_steps` is the task's own step count. An invariant
installed with `check_with` is evaluated after every step.

```v
import time
import x.det

struct Account {
mut:
	balance int
}

fn main() {
	mut m := det.new_model(Account{}, det.Config{ seed: 7 })
	m.go('deposit', fn (mut ctx det.Context[Account]) det.Step {
		ctx.shared.balance += 10
		return det.step_finish()
	})
	m.go('timer', fn (mut ctx det.Context[Account]) det.Step {
		if ctx.task_steps == 0 {
			return det.step_sleep(50 * time.millisecond)
		}
		assert ctx.now == 50 * time.millisecond
		return det.step_finish()
	})
	m.check_with(fn (mut ctx det.Context[Account]) bool {
		return ctx.shared.balance >= 0
	})
	res := m.run()
	assert res.status == .completed, res.message
	assert res.final_time == 50 * time.millisecond
	assert m.shared.balance == 10
	println(res.names)
}
```

## Seeded replay and exploration

`run()` uses a seeded xorshift64* order over the ready tasks. Two runs with the
same seed and the same task registration order produce the same trace.
`RunResult.trace` gives the task ids and `RunResult.names` their names, so a
failure can be reported with a seed and a readable schedule.

`det.replay(make, choices, cfg)` rebuilds the model from a factory function and
follows the supplied ready-list choice indices. Any remaining steps use
`cfg.seed`. A run with unfinished tasks at `max_steps` reports `.step_limit`.

`det.explore(make, cfg)` checks each choice prefix in breadth-first order.
It counts the empty prefix against `max_schedules`. The result reports
`.schedule_limit` when prefixes remain unchecked and `.step_limit` when
unfinished tasks reach the depth bound. The shortest failing trace is
directly replayable:

```v
import x.det

struct State {
mut:
	value int
}

fn make_model() det.Model[State] {
	mut m := det.new_model(State{}, det.Config{ max_steps: 20 })
	m.go('inc', fn (mut ctx det.Context[State]) det.Step {
		ctx.shared.value++
		return det.step_finish()
	})
	m.go('dec', fn (mut ctx det.Context[State]) det.Step {
		ctx.shared.value--
		return det.step_finish()
	})
	m.check_with(fn (mut ctx det.Context[State]) bool {
		return ctx.shared.value >= 0
	})
	return m
}

fn main() {
	res := det.explore(make_model, det.ExploreConfig{
		max_steps:     20
		max_schedules: 100
	})
	assert res.status == .invariant_failed
	println('failing schedule: ${res.names}')
	_, bad := det.replay(make_model, res.trace, det.Config{ max_steps: 20 })
	assert bad.shared.value < 0
}
```

`ExploreResult.trace` is a list of ready-list choice indices and can be passed
directly to `det.replay` to reproduce the same failing run.
`det.shrink(make, failing, cfg)` minimizes a failing choice trace by repeatedly
removing choices while the same `.invariant_failed` or `.deadlock` verdict still
reproduces, returning the shortest trace, its `RunResult`, and the model.

## Message-passing models

`det.Queue[T]` is a small FIFO mailbox for shared model state. It is ordinary
value-like state: the scheduler does not intercept it, and a task that needs to
wait for a message returns `step_yield()` when `pop()` is `none`. That keeps
waiting explicit and explores all orderings between senders and receivers:

```v
import x.det

struct Mailbox {
mut:
	inbox det.Queue[int]
	lost  int
}

fn make_mailbox() det.Model[Mailbox] {
	mut m := det.new_model(Mailbox{}, det.Config{ seed: 4, max_steps: 20 })
	m.go('sender', fn (mut ctx det.Context[Mailbox]) det.Step {
		ctx.shared.inbox.push(1)
		return det.step_finish()
	})
	m.go('receiver', fn (mut ctx det.Context[Mailbox]) det.Step {
		if _ := ctx.shared.inbox.pop() {
			return det.step_finish()
		}
		ctx.shared.lost++
		return det.step_finish()
	})
	m.check_with(fn (mut ctx det.Context[Mailbox]) bool {
		return ctx.shared.lost == 0
	})
	return m
}

fn main() {
	res := det.explore(make_mailbox, det.ExploreConfig{ max_steps: 20, max_schedules: 100 })
	assert res.status == .invariant_failed
	println('premature receiver: ${res.names}')
}
```

## Determinism contract

`x.det` is deterministic only for tasks that:

- use only `Context.shared` for shared state, and
- suspend only through `step_yield()` / `step_sleep()`, and
- avoid `spawn`, real `time.sleep`, blocking I/O, unsafe code, and foreign calls
  inside step functions.

The scheduler does not intercept arbitrary memory writes or OS calls. The
`@[nosuspend]` contract can express this restriction at compile time in code
that opts into it.

## Limits

- Tasks are cooperative: a step function must return, so CPU-bound loops inside
  one step are indivisible.
- Exploration has `max_steps` and `max_schedules` bounds; state-space growth is
  exponential without partial-order reduction.
- Without real threads, `x.det` cannot find data races on non-atomic memory; it
  finds interleaving bugs in explicitly modeled shared state and virtual-time
  protocols.
- Because task state is held in closures, exploration reconstructs models by
  replaying from the `make` factory rather than cloning them.