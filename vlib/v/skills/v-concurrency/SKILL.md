---
name: v-concurrency
description: V threads, channels, locks, sync.TaskGroup, atomics, parallel maps and race detection.
license: MIT
---

# Concurrency in V

V has three levels: `parallel.amap` when you have a collection to process, `go`
for a lightweight task or `spawn` for a native thread when you have a fixed set
of tasks, and channels, `shared` values and locks when the tasks have to talk to
each other.

## Resource Routing

- `references/CHANNELS.md` - Read when passing work or results between threads, or
  when a producer must not block.
- `references/PATTERNS.md` - Read for worker pools, fan-out, lazy initialisation,
  and the shapes that deadlock.

## Reach for these first

| Situation | Use |
| --- | --- |
| Process a slice, collect results | `parallel.amap(items, worker)` |
| Process a slice, discard results | `parallel.run(items, worker)` |
| A fixed number of independent tasks | `spawn f()`, then `.wait()` on the threads |
| A lightweight concurrent task | `go f()`; keep the handle and `.wait()` it |
| Tasks that return nothing to collect | `sync.WaitGroup` |
| Tasks that return values, joined as a scope | `sync.TaskGroup[T]` |
| Hand work to a pool | a channel plus a fixed set of consumers |
| Share mutable state | a `shared` value with `lock` / `rlock`, or a `sync.Mutex` |
| Initialise once, lazily | `sync.new_once()`, or `sync.new_once_lock[T]()` |
| Wait for any of several channels | `select` |

Reaching for `spawn` when `amap` would do is the most common mistake. With
`spawn` you have to wait for the work yourself; `amap` does it for you.

`sync.new_once()` covers an untyped once; for a typed cell,
`sync.new_once_lock[T]()` returns a `sync.OnceLock[T]` whose `get_or_init(f)`
runs `f` once, and `sync.new_lazy_lock(f)` computes it on first access:

```v
import sync

fn main() {
	mut once := sync.new_once_lock[int]()
	assert once.get_or_init(fn () int { return 42 }) == 42
	mut lazy := sync.new_lazy_lock(fn () int { return 7 })
	assert lazy.get() == 7
}
```

## parallel: do not hand-roll this

```v ignore
import arrays.parallel

fn main() {
	items := [1, 2, 3, 4]
	got := parallel.amap(items, fn (n int) int {
		return n * 2
	})
	assert got == [2, 4, 6, 8]
}
```

`amap` preserves order and returns a slice; `run` discards results. Both take an
optional `Params` whose `workers` defaults to `runtime.nr_jobs()`, which reads
`VJOBS`.

This is worth preferring over a hand-written loop of threads even when the loop is
short: there is no way to forget to wait.

## spawn returns a thread: wait for it

`spawn` starts a thread and returns a handle at once. Nothing waits for the thread
unless you do, so a program that ends, or a function that returns, can leave it
mid-write. `wait()` on the handle joins it and returns the function's result, and
an array of handles waits for all of them:

```v ignore
fn square(n int) int {
	return n * n
}

fn main() {
	mut threads := []thread int{}
	for n in [1, 2, 3] {
		threads << spawn square(n)
	}
	assert threads.wait() == [1, 4, 9]

	t := spawn square(4)
	assert t.wait() == 16
}
```

`go f()` runs `f()` as a lightweight task managed by the V runtime, while
`spawn` starts a native thread; a `go` handle is waitable the same way:

```v
fn double(n int) int {
	return n * 2
}

fn main() {
	h := go double(4)
	value := h.wait()
	assert value == 8
}
```

Pass what the thread needs as arguments. A closure only sees the variables it
lists in `fn [x] () {`, and gets a copy of each.

A `sync.WaitGroup` fits tasks that return nothing:

```v ignore
import sync

fn work(mut wg sync.WaitGroup, id int) {
	defer {
		wg.done()
	}
	println('task ${id}')
}

fn main() {
	mut wg := sync.new_waitgroup()
	for id in 0 .. 3 {
		wg.add(1)
		spawn work(mut wg, id)
	}
	wg.wait()
}
```

The rules that matter:

- **`wg.add(1)` before the spawn, `wg.done()` inside it**, in a `defer` so every
  return counts down. A `done()` without a matching `add()` panics.
- **All `add` / `wg.go()` calls before `wg.wait()`.** Adding after waiting is a
  race.
- **Wait, or document why not.** A detached spawn is a bug unless it is genuinely
  fire-and-forget.
- **Under `-ownership`, a local thread handle must be waited or passed on.**
  `_ = t` does not release it, and a handle that borrowed a local must be joined
  before that local dies. A scoped worker can borrow an immutable scalar or a
  supported `sync.arc` handle with an immediate `defer { worker.wait() }`.
  For a group, declare an empty local thread array and defer its wait before
  appending workers. See the scoped worker cases in
  `vlib/v/compiler_tests/ownership/ownership_test.v`.
- **Never let a spawned function panic.** It takes the whole process down.

`wg.go(f)` does the `add(1)` and starts the thread, which calls `done()` when `f`
returns.

## Structured concurrency with TaskGroup

`sync.TaskGroup[T]` runs closures concurrently, joins all of them, and returns
their results in submission order. The first child error cancels the group, and
`with_task_group` owns the join so a scope cannot forget it:

```v
import sync

fn square(n int) !int {
	return n * n
}

fn main() {
	values := sync.with_task_group[int](fn (mut group sync.TaskGroup[int]) ! {
		for n in [1, 2, 3] {
			group.spawn(fn [n] () !int {
				return square(n)
			})!
		}
	})!
	assert values == [1, 4, 9]
}
```

Spawning after `wait` has started is an error, and a group is single-use: wait
once. Cancellation is cooperative - `group.context()` gives a `TaskContext`
whose `check_cancelled()` returns an error once the group is cancelled, and a
child that never checks still runs to completion. The first error is returned
after every child has finished, so one slow sibling delays the error.

## Sharing state needs a lock

V's own model is a `shared` value. For a shared struct, every access goes
through `lock` (read and write) or `rlock` (read only), and the compiler rejects
an access outside one. A shared map locks each single operation by itself, like
`m[k]++`; a shared array auto-locks only some statements, such as `a[i]++` and
`a << x`, and an element assignment like `a[i] = x` still needs an explicit
`lock`. A sequence of operations that must stay consistent always needs a `lock`
block around it.

```v ignore
struct Counter {
mut:
	total int
}

fn add(shared c Counter, n int) {
	lock c {
		c.total += n
	}
}

fn main() {
	shared c := Counter{}
	mut threads := []thread{}
	for _ in 0 .. 4 {
		threads << spawn add(shared c, 1)
	}
	threads.wait()
	total := rlock c {
		c.total
	}
	assert total == 4
}
```

```v
fn main() {
	shared m := map[string]int{}
	m['a']++ // one statement on a shared map locks it by itself
	shared a := []int{len: 1}
	a[0]++ // a shared array auto-locks this too
	lock a {
		a[0] = 5 // but other array writes need the explicit lock
	}
}
```

A `sync.Mutex` is the library alternative. `lock` / `rlock` blocks only work on
`shared` values; a mutex is taken with its methods, and it must be initialised, so
create it with `sync.new_mutex()` or call `init()`:

```v ignore
import sync

struct Stats {
mut:
	mu    &sync.Mutex = sync.new_mutex()
	total int
}

fn (mut s Stats) add(n int) {
	s.mu.lock()
	defer {
		s.mu.unlock()
	}
	s.total += n
}

fn main() {
	mut s := &Stats{}
	s.add(2)
	assert s.total == 2
}
```

Hold a lock for the shortest possible span. Do not hold one across a channel
operation, a `spawn`, or anything that can block. Two locks taken in different
orders by two threads deadlock, so pick one order and hold to it.

`RwMutex` is for a structure read far more often than it is written. If the write
rate is not clearly lower, `Mutex` is simpler and fast enough.

## Channels are the typed default

A channel moves one value type between threads, with an optional buffer:

```v ignore
fn worker(jobs chan int, results chan int) {
	for {
		job := <-jobs or { break } // ends once `jobs` is closed and drained
		results <- job * 2
	}
	results.close()
}

fn main() {
	jobs := chan int{cap: 3}
	results := chan int{cap: 3}
	spawn worker(jobs, results)
	for i in 1 .. 4 {
		jobs <- i
	}
	jobs.close()
	mut sum := 0
	for {
		r := <-results or { break }
		sum += r
	}
	assert sum == 12
}
```

`cap` sets the buffer, which lets a producer get ahead instead of blocking on
every send. It is not part of the type: `chan int{}` and `chan int{cap: 16}` are
both `chan int`. Close with the method, `ch.close()`; a `for x in ch` loop does
not compile, so receive with `or { break }`.

See `references/CHANNELS.md` for closing, `select` and timeouts.

## Atomics for counters

For a single value — a counter, a flag — a lock is more than needed:

```v ignore
import sync.stdatomic

fn main() {
	mut hits := stdatomic.new_atomic(u64(0))
	hits.add(1)
	assert hits.load() == 1
}
```

The type is fixed when the atomic is created, and `load`, `store` and `add` need
`mut`. There are also plain functions taking a pointer
(`stdatomic.add_u64(&x, 1)`) for the cases where an `AtomicVal` is awkward.

Use atomics for one or two values. The moment you need two of them to change
together there is no transaction, and you want a lock:

```v ignore
// Two values that must stay consistent with each other.
lock c {
	c.total += n
	c.checks += 1
}
```

## Validation

Concurrency bugs are timing bugs, and reasoning about them is unreliable. Run
under the race detector and read what it reports:

```bash
v -race run main.v
v -race test dir/
```

A clean race run does not prove the absence of races, but a reported one is
real. Never disable a report without explaining it. See `v-workflow` for the rest
of the loop.

## Experimental explicit access hooks

Use `-d vrace -gc none` only when testing the experimental V-native runtime.
Annotate accesses with `vrace_read` / `vrace_write`, model actual handoffs with
`vrace_release` / `vrace_acquire`, and call `vrace_thread_exit()` before an annotated
worker returns. Check `vrace_capacity_exceeded()` before relying on a quiet run.
The C backend can report a blank read of a global variable after an unordered write.
See [access hooks](../../../../doc/vrace_reads.md) for current coverage.
Read [the runtime design](../../../../doc/vrace.md) before using it; fixed capacities
and eight-byte shadow words limit its accuracy.

The command and API examples are exercised by
`vlib/v/skills/vrace_runtime_test.v` and `vlib/builtin/vrace_test.v`.

## Coroutines with -use-coroutines

With `-use-coroutines` (hosted macOS/Linux/Windows C backend, `-gc none`), a detached
`go` queues work on the main thread's local scheduler. Drive that scheduler with
`coroutines.sleep()` from the main function. `spawn` and joinable `go` handles
still use native threads. Plain `net` socket waits yield to the scheduler;
other blocking calls (file I/O, DNS, TLS) still block the scheduler thread, so
use `spawn` for those.

```v
import coroutines as co
import time

fn ticker(done chan int) {
	for n in 1 .. 4 {
		co.sleep(1 * time.millisecond)
		done <- n
	}
}

fn main() {
	done := chan int{cap: 3}
	go ticker(done)
	for _ in 0 .. 1000 {
		co.sleep(1 * time.millisecond)
		if done.len == 3 {
			break
		}
	}
	mut total := 0
	for _ in 0 .. 3 {
		total += <-done
	}
	assert total == 6
}
```

## Related Skills

- **Mutability**: see [v-lang](../v-lang/SKILL.md) for `mut` parameters and
  receivers, and for what a closure capture copies.
- **The build loop**: see [v-workflow](../v-workflow/SKILL.md) for `-race`,
  `-prod` and the other flags.
- **Web servers**: see [v-veb](../v-veb/SKILL.md) when the shared state is a
  request counter and `veb` already gives you the locking idiom.
