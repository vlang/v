# V-native race detector (experimental)

Tracking issue: https://github.com/vlang/v/issues/33387

`vrace` is an opt-in race detector implemented in V. It is the foundation for
making `-race` available on platforms without a ThreadSanitizer runtime,
notably `windows/amd64`. It is **not** wired into `-race` yet.

## Status

Phases 1 and part of 2 of the plan in the tracking issue: the runtime and its
API exist behind `-d vrace`, and the C backend emits a write barrier for each
V assignment with an addressable left-hand side. Read barriers and the other
backends are not done yet. Existing `-race` builds are unchanged and still use
ThreadSanitizer.

## Why a V detector

V's current `-race` builds depend on the C compiler's `-fsanitize=thread`
instrumentation and a TSan runtime. Clang does not ship a TSan runtime for
Windows; Go works there only with its own runtime. A detector written in V can
be built wherever V itself can be built.

## API

The module `builtin` exposes these functions when compiled with `-d vrace`:

- `vrace_read(addr voidptr)` / `vrace_write(addr voidptr)`
- `vrace_readrange(addr voidptr, len int)` / `vrace_writerange(addr voidptr, len int)`
- `vrace_acquire(addr voidptr)` / `vrace_release(addr voidptr)`
- `vrace_disable()` / `vrace_enable()`
- `vrace_report_count()` for tests

The names deliberately differ from `builtin.raceacquire` and friends so both
runtimes can coexist until the switch-over phase.

## Algorithm

Each thread has a vector clock, indexed by a slot assigned on first use. The
detector keeps a bounded table of shadow entries keyed by aligned address. An
entry stores the clock of the last write and of the last read.

- A read is a race if the last write does not happen-before the reader's clock.
- A write is a race if either the last write or the last read does not
  happen-before the writer's clock.
- `vrace_release(addr)` merges the calling thread's clock into `addr`'s
  release clock; `vrace_acquire(addr)` merges it back into the caller. This is
  how V's channels, locks and semaphores describe happens-before.

Reports are printed to stderr and counted; detection does not abort the
program, so one run can find several races.

## Limits

- The 4096-entry shadow and 1024-entry release tables are direct-mapped:
  addresses that collide on the index overwrite each other, so history can be
  lost and a race missed. There is no replacement policy.
- At most 64 thread slots are tracked (a larger clock array makes V emit a
  multi-megabyte stack temporary during global initialisation). Later threads
  reuse a slot, and an OS thread ID can be reused after a thread exits, which
  can hide or invent a
  happens-before edge. This makes the detector unsuitable as a production
  replacement until slots can be reclaimed safely.
- Reports and the disable flag are process-wide, not per-thread.
- Channels, WaitGroup, Mutex/RwMutex and Semaphore now publish/acquire
  V-native happens-before edges, so ordinary handoffs are not reported as
  races. The remaining sync primitives are not integrated yet, so they can
  still produce false positives. That work is required before phase 4.
- The native (assembly) backends do not emit barriers: `-b native` can build a
  `-d vrace` program, but it is not instrumented, so only explicit
  `vrace_*` calls are checked there.
- Only addresses that V explicitly reports are checked. The C backend currently
  emits write barriers for simple assignments; reads, compound assignments and
  non-C backends still need barriers, so some user races remain invisible.
- The detector is not a drop-in replacement for TSan yet and is not enabled by
  `-race`.

## Platform support

Thread identity and the global lock use small C ABI declarations from V:

- Windows: `GetCurrentThreadId` and `InterlockedExchange`.
- Linux/macOS/BSD: `pthread_self` and an atomic compare-and-swap builtin.

No third-party C library is added.

## Phases

1. Runtime foundation (this change).
2. Compiler barriers for the C backend, replacing `-fsanitize=thread` there.
3. Barriers for the remaining backends.
4. Switch `-race` to the V runtime on all platforms, update the target
   checks and diagnostics, and run the race suite in Windows CI.

## Testing

`v -d vrace test vlib/builtin/` runs the detector's own tests. The tests
create a deliberate race, assert that it is reported, then repeat with a
release/acquire handoff and assert that no report is produced.
