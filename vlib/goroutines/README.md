# goroutines

> `goroutines` is experimental.
> It landed after `0.5.1`, so `import goroutines` is not available in that release.

Go-style goroutine runtime for V, implementing the GMP
(Goroutine-Machine-Processor) scheduling model translated
from the Go runtime (`src/runtime/proc.go`, `runtime2.go`,
`chan.go`).

## Overview

This module provides V's lightweight goroutine scheduler. The C backend uses its
cooperative scheduler for detached `go` calls with `-use-coroutines`.

### GMP Model

- **G (Goroutine)**: Lightweight unit of execution with its own stack
  (1 MiB on Unix, 256 KiB on Windows)
- **M (Machine)**: OS thread that executes goroutines
- **P (Processor)**: Logical processor with a local run queue (one per CPU core)

### Key Features

- **Work stealing**: Idle processors steal work from busy ones
- **Local run queues**: Lock-free per-P queues minimize contention
- **Global run queue**: Overflow and fairness mechanism
- **Goroutine parking**: Efficient blocking/unblocking for channels
- **G reuse**: Dead goroutines are recycled to reduce allocation
- **Netpoller**: On Linux, socket waits park on epoll instead of blocking the scheduler

### Platforms

Coroutines run on Linux, macOS and Windows. On Linux/aarch64 the runtime was
exercised under QEMU user-mode emulation: a cross-built `v` compiled and ran the
full coroutine test suite for aarch64, so that path is tested but not on real
hardware. macOS uses ucontext (or the AArch64 context switch) and Windows uses
fibers.

## Usage

Build with `-use-coroutines` and call `coroutines.sleep()` to yield to the main
thread's scheduler. Under `-use-coroutines`, plain `net` socket waits also park
through this scheduler. The `goroutine_create` API also supports scheduling work on
the module's worker threads.

```v ignore
// `go` launches a goroutine (lightweight, scheduled by GMP)
go expensive_computation()

// `spawn` launches an OS thread (traditional V behavior)
spawn blocking_io_task()
```

## Architecture

Translated from Go's runtime source:

| Go Source | V Module File | Purpose |
|-----------|---------------|---------|
| `runtime2.go` | `goroutines.v` | Core data structures (G, M, P, Sched) |
| `proc.go` | `scheduler.v` | Scheduler loop, work stealing, run queues |
| `proc.go` | `park.v` | gopark/goready, Sudog, WaitQ |
| `proc.go` | `init.v` | Initialization (schedinit, procresize) |
| `chan.go` | `chan.v` | Channel implementation |
| goroutineleakprofile | `leak.v` | Reachability-based goroutine leak report |
| `netpoll.go` | `netpoll_linux.c.v` | Linux epoll poller that parks socket waiters |
| asm (gogo/gosave) | `context_nix.c.v` | Context switching (AArch64 registers or ucontext) |
| asm (gogo/gosave) | `context_windows.c.v` | Context switching (Windows fibers) |

On Windows, workers use native fibers. Completed fibers are deleted after returning to the
worker's scheduler. The main thread uses a semaphore when a channel operation blocks, so
it keeps every processor available to workers even on a single-core machine. With
`-use-coroutines`, the main thread is also converted to a fiber, so the local scheduler can
switch to goroutine fibers and back. Channel parking holds the channel lock until the
worker's context has been saved. Yielded and completed goroutines reach run queues and free
lists only after returning to the scheduler,
so another worker cannot resume or reuse an active context. Closing a channel wakes blocked
receivers with `ok == false`; a blocked send fails with `send on closed channel`.

Windows keeps the remaining C dependency small. Fiber switching and Win32 APIs are declared in
V (`context_windows.c.v`); `ConvertFiberToThread` is resolved through `GetProcAddress` at runtime
instead of relying on an import library or a native C shim, which also works with the bundled
TinyCC. TLS and scheduler atomics still use the native `tls.c` helper, and channel element copies
still use `memcpy`/`memset`; a zero-C Windows build is not possible while fibers are backed by the
Win32 fiber API. Fiber stacks are not scanned by Boehm GC, so the fiber backend pauses automatic
collection from creation of the first worker fiber until deletion of the last. This covers
parked fibers too. A long-lived or blocked goroutine can therefore keep collection paused
for the entire process. Each deletion releases one pause and preserves any pause the caller
already held.

## Goroutine leak detection

Inspired by Go's `goroutineleakprofile` (golang/go#74609), `goroutines` can report
goroutines that are blocked forever on a synchronization primitive that no live
goroutine can still reach. A goroutine parked on a channel can only be woken by
another goroutine holding that channel (to send, receive or close it). Starting
from runnable/running goroutines, `leak_report()` marks reachable channels and
the goroutines waiting on them, repeating to a fixpoint; parked goroutines left
unmarked are reported as leaks.

Detection is off by default and adds no work to the scheduler hot paths. Set
`V_GOROUTINE_LEAK_PROFILE=1` at process start, or call `set_leak_profile(true)`
at runtime, then call `report_leaks()` (prints and returns the report) or
`leak_report()` (returns it silently):

```v ignore
import goroutines

goroutines.report_leaks()
```

`LeakReport` exposes `leaks []Leak`, `len()` and `format()`. Each `Leak` has
`gid int`, `reason string` (the `gopark` wait reason) and `primitive string`
(`'nil chan'` or `'chan #N (recvq|sendq)'`, where `N` is the channel's
registration order). Calling `report_leaks()` while profiling is disabled
returns an empty report.

### Semantics and limits

- Only channel blocks (`'chan send'`, `'chan receive'`, and their nil-channel
  variants) are classified. Goroutines parked on other reasons (such as
  `netpoll` or custom `gopark` calls) are treated as externally woken roots to
  avoid false positives.
- V's Boehm GC cannot scan goroutine stacks, so stack references to a channel
  are not discovered automatically. The analysis follows the runtime's explicit
  edges: channel creator (`chan_make`), `Goroutine.fn_arg`, wait queues
  (`Sudog`), and declarations made with `leak_add_holder(gid, c)`.
- `leak_release_root(c)` clears the implicit creator edge when the creator has
  dropped `c`; `set_leak_profile()` resets the tracked-channel registry.
- Because reachability is approximated from explicit edges rather than a true
  heap scan, callers holding a channel only in a local variable or closure
  should declare it with `leak_add_holder`. Otherwise a live goroutine might be
  missed and reported as a leak (false positive). Conversely, a real reference
  that is never declared keeps its channel marked reachable (false negative).
- `leak_report()` snapshots `allgs` and channel wait queues; concurrent
  channel operations can race with the snapshot, so it is a diagnostic tool,
  not a synchronization or correctness mechanism.

## References

- [Go Scheduler Design Doc](https://golang.org/s/go11sched)
- [Go Runtime Source](https://github.com/golang/go/tree/master/src/runtime)
