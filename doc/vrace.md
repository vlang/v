# V-native race detector foundation

Tracking issue: [#33387](https://github.com/vlang/v/issues/33387).

The experimental `-d vrace` runtime records memory accesses in V. The C backend reports
simple and compound assignments and blank reads (`_ = value`) of globals in the current
module and their fields. Other accesses still require explicit hooks. Ordinary `-race` builds
continue to use ThreadSanitizer.

## Run the runtime tests

```sh
./v -d vrace -gc none test vlib/builtin/vrace_test.v vlib/v/skills/vrace_access_test.v
```

The builtin tests annotate accesses from separate threads. They assert a report for conflicting
accesses, no report for two reads, and silence after an explicit release/acquire handoff.
They also cover unaligned ranges, adjacent synchronization tokens, suppression, retired thread
identities and capacity exhaustion. Hook calls describe accesses; they do not read or write the
pointed-to data, so these tests do not need undefined concurrent C memory accesses.

The access tests use a real join before reading a worker’s global. The detector has no
implicit join edge, so the conflicting accesses exercise the automatic hooks without a real
data race. The tests also check channel, mutex, semaphore and wait group handoffs.

The platform adapters use `GetCurrentThreadId` and `InterlockedExchange` on Windows, and
`pthread_self` with atomic builtins on Unix. The initial target is the C backend on Windows and
Unix systems with those primitives. No third-party race runtime is added.

## API

The following builtin functions are available only with `-d vrace`.

| Function | Effect |
| --- | --- |
| `vrace_read(addr)`, `vrace_write(addr)` | Record the aligned word containing addr. |
| `vrace_readrange(addr, len)`, `vrace_writerange(addr, len)` | Record overlapping words. |
| `vrace_release(token)` | Accumulate this thread's clock on the exact token address. |
| `vrace_acquire(token)` | Merge the clock published on that token into this thread's clock. |
| `vrace_thread_exit()` | Retire the current thread identity without reusing its clock slot. |
| `vrace_disable()`, `vrace_enable()` | Toggle reports process-wide; keep history. |
| `vrace_report_count()` | Read the number of reports since reset. |
| `vrace_capacity_exceeded()` | Check whether the fixed thread capacity has been exceeded. |
| `vrace_reset()` | Clear all state when no annotated worker or hook is running. |

A range of zero or negative length does nothing. Suppression is a Boolean state, not a nesting
counter. Reset also clears suppression and the report count.

Use actual synchronization to arrange the transfer, then place release/acquire annotations on
the same token to describe its happens-before relationship. An annotation does not implement a
mutex, channel or memory fence for application data. Different token addresses remain distinct
even when they occupy the same aligned word.

Call `vrace_thread_exit()` before each annotated worker returns. Thread starters do not call it
automatically in this foundation. Without that call, operating-system thread-ID reuse can hide
races by inheriting the previous lifetime's identity.

## Algorithm and limits

Each thread has a vector clock. A read conflicts with previous writes not ordered before it; a
write conflicts with unordered reads or writes. Read and write histories accumulate vector
clocks. Release clocks accumulate too. All detector state, including suppression and report
counts, is protected by a single spinlock. Reporting happens after releasing that lock.

This foundation deliberately has fixed limits:

- Up to 64 thread lifetimes can be tracked between resets. A retired slot is never reassigned
  while its history remains in shadow or release entries. New untracked threads are ignored
  after capacity exhaustion, and `vrace_capacity_exceeded()` becomes true. Check that flag before
  treating a quiet run as useful evidence.
- The shadow table has 16,384 entries with two possible slots per address. When both are occupied,
  replacement can lose history. The 1,024-entry release table is direct-mapped; collisions can
  lose synchronization history and therefore also cause false reports.
- Memory accesses share an eight-byte shadow word. Disjoint byte accesses within one word may
  be reported as conflicting. Range traversal includes partial first and last words.
- Automatic hooks skip indexes, dereferences and calls so that instrumentation cannot
  repeat a side effect. They also skip the builtin and sync modules. Use explicit hooks for
  ordinary expression reads, other storage and other backends.
- Channel transfers, blocking lock operations, semaphore post/wait and WaitGroup completion
  supply synchronization hooks. Try and timed operations, spawn, join, atomics, allocation and
  deallocation lack full coverage. Shared synchronization tokens can hide independent races.
- Reusing memory addresses without retiring their history can cause false reports. Reset is a
  test-isolation operation requiring quiescence, not a concurrent allocation hook.
- Reports and suppression are process-wide. The runtime prints reports and continues; it does
  not change the program's exit status.
- Every access takes a global lock and compares fixed-size clocks. This is a runtime foundation,
  not a claim of production overhead or complete race detection.

## Remaining phases

1. Extend C-backend barriers and synchronization, allocation and thread-lifecycle hooks,
   without evaluating user expressions twice or instrumenting the detector itself.
2. Add equivalent instrumentation to the other backends as address information becomes available.
3. Address bounded-history and thread-identity limits, then switch `-race` deliberately and run
   platform regression suites, including Windows.

Do not enable the incomplete runtime through `-race` solely because it builds on a new platform.
