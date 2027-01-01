# synctest

Deterministic virtual-time bubbles for V tests, inspired by Go's
`testing/synctest` (Go 1.24 experimental, Go 1.25 GA, and the Go 1.27
`synctest.Sleep` proposal golang/go#67434).

A bubble owns an independent virtual clock starting at a fixed UTC epoch
(2000-01-01 00:00:00 UTC) and a set of bubble-scoped virtual timers. Virtual
time advances instantly, so a test can sleep for hours with no real delay.

## Example

```v
import synctest
import time

fn main() {
	synctest.bubble(fn (mut b synctest.Bubble) {
		ch := b.after(3 * time.hour)
		b.wait()
		assert b.elapsed() == 3 * time.hour
		assert (<-ch).unix_nano() == synctest.now().unix_nano()
		b.sleep(2 * time.minute)
		assert b.elapsed() == 3 * time.hour + 2 * time.minute
	})
}
```

## API

- `new_bubble() &Bubble`, `bubble(f)`, `run(f)`, and `b.run(f)` create and
  enter bubbles. Bubbles nest; leaving one restores the previous bubble.
- `b.now()`, `b.elapsed()`, `b.sleep(d)` read or advance virtual time.
- `b.new_timer(d)`, `b.after(d)`, `Timer.stop()`, and `Timer.reset(d)`
  schedule virtual timers. Their channel receives the virtual fire time.
- `b.wait()` waits until all tracked bubble work is quiescent, then advances
  once to the earliest pending timer. `b.advance()` advances one timer step
  without waiting for quiescence.
- `b.spawn(f)` starts a tracked V goroutine. `b.block()` and `b.unblock()`
  explicitly mark a tracked goroutine as durably blocked / running again.
  Since raw channel operations are not intercepted, synchronize the wakeup
  with `unblock` (for example with a handshake channel) before calling
  `wait`, or `wait` can observe quiescence in the gap before `unblock`.
- Module-level `now()`, `elapsed()`, `sleep(d)`, `wait()`, `new_timer(d)`,
  and `after(d)` operate on the innermost active bubble.

## What is virtualized

- `Bubble` time (`now`, `elapsed`, `sleep`) and the fixed starting epoch.
- Bubble timers created with `Bubble.new_timer`, `Bubble.after`, and the
  module-level equivalents, plus their `stop`/`reset` operations.
- Quiescence tracking for work started through `Bubble.spawn` and explicitly
  marked with `Bubble.block` / `Bubble.unblock`.

## What is NOT virtualized

This package does not modify the V runtime or the `time` package. In
particular, none of the following are intercepted or made deterministic:

- `time.sleep`, `time.now`, `time.new_timer`, `time.new_ticker`, and
  `time.after` always use the real OS clock.
- `spawn` (the V keyword) and raw V channels are not associated with a
  bubble and are not tracked by `wait`. Use `Bubble.spawn` and `Bubble.block`
  / `Bubble.unblock` for work that must participate in quiescence.
- OS-level netpoll, file I/O, mutexes, and preemption of running goroutines
  are real. A goroutine that never returns or calls `block` keeps `wait`
  blocked.
- `Bubble.sleep` advances virtual time directly; it does not yield to or
  preempt concurrently running goroutines. Call `wait` before `sleep` when
  deterministic ordering with spawned work is required.
- The active-bubble pointer is process-global. Run bubbles sequentially on
  one OS thread; independent bubbles running concurrently on different OS
  threads would share the current-bubble pointer.

## Limitations versus Go

Go's `testing/synctest` hooks the runtime so that all goroutines, channels,
timers, and `time.Sleep` calls inside a bubble are transparently virtualized
and `synctest.Wait` observes true durable blocking. This port requires
explicit use of the bubble API; code using plain `time` or `spawn` inside a
bubble still executes against the real clock and scheduler.
