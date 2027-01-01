## Description

`sync` provides cross platform handling of concurrency primitives.

Linux amd64 and arm64 C builds with `-freestanding` use process-private futexes for
`Mutex`, `RwMutex`, and `Semaphore`, including without `-d vlibc`. Their zero values
are usable. Contended waits park in the kernel; semaphore timed waits retain a
monotonic deadline across signals and spurious wakes. Reader/writer locks give
queued writers priority over new readers. Semaphore counts range from zero through
`u32`'s maximum; posting beyond that maximum panics without wrapping the count.
`sync.thread_id()` uses the kernel thread ID on these targets. Other targets keep
their existing native synchronization backends.

On FreeBSD, mutexes store native `pthread_mutex_t` and `pthread_rwlock_t` values.

On macOS and default pthread platforms, zero-value `RwMutex` try locks initialize the native lock
and wait for concurrent first-use initialization to finish before acquiring it.

`WaitGroup.go` keeps callbacks and captured data visible to Boehm while Windows worker threads
are waiting to start.

Channels can carry function values, including aliases such as `type Task = fn ()`.
Function channels support explicit capacities and default initialization in structs
and globals. Arrays of channels can use an explicit `init` expression to initialize
each channel. A received function value can be called normally.

## Task groups

Use `with_task_group[T](body)` for a scope that joins every spawned task before
returning, including when `body` returns early or propagates an error:

```v
import sync

results := sync.with_task_group[int](fn (mut group sync.TaskGroup[int]) ! {
	for i in 0 .. 4 {
		id := i
		group.spawn(fn [id] () !int {
			return id * 10
		})!
	}
})!
assert results == [0, 10, 20, 30]
```

Results follow submission order. A child error cancels the group; the first child
error is returned after all tasks finish. If the body returns an error, the helper
cancels and joins the tasks before returning the body error, which takes precedence
over child errors. The helper owns waiting, so `wait()` on its group returns an error.

Tasks can use `ctx := group.context()` and `ctx.check_cancelled()!` to cooperate
with cancellation. A task that ignores cancellation must still finish before the
helper returns. Neither cancellation nor normal scope completion forcibly stops it.

`new_task_group[T]()` exposes manual lifetime management: spawn tasks and call `wait()`
once, including on early and error return paths. Dropping the group or calling `cancel()`
does not join its tasks. Spawning after `wait()` starts or calling it twice returns an error.

With `-ownership`, use `owner := sync.new_owned_task_group[int]()` and borrow
`mut group := owner.get()`. Keep every group reference and task context within
the owner's lifetime. If a child fails, `wait()` transfers the first error to
the caller and drops all other errors and successful results. If you skip
`wait()`, scope exit cancels the group, waits for all children, and drops all
results and errors.
A child that ignores cancellation can delay scope exit indefinitely.

## parallel_for

`sync.parallel_for(start, end, f, workers: n)` calls `f(i)` once for every index in
`[start, end)`. The range is split into `min(workers, end - start)` contiguous chunks that
run on separate threads; the calling thread runs the first chunk. Chunk boundaries are
static and deterministic, and no work item is allocated per index or chunk. `workers: 0`,
or omitting it, uses `runtime.nr_jobs()`, which honours `VJOBS` and otherwise uses the
number of logical CPUs. The callback may run concurrently, so it must only write data
private to each index or synchronize the accesses itself. With one worker the call is
exactly a sequential loop on the calling thread, and an empty range calls nothing.

```v
import sync

mut values := []i64{len: 1000}
mut values_ref := &values
sync.parallel_for(0, 1000, fn [mut values_ref] (i int) {
	unsafe {
		values_ref[i] = i64(i) * i64(i)
	}
}, workers: 4)
```

## Barrier

`new_barrier(n)` creates a reusable rendezvous for a positive, fixed number of
participants. Share the returned pointer between workers. Each participant calls
`wait()` once per round; all wait until the last participant arrives. Exactly one wait
returns `true` for that round, identifying its leader. Other waits return `false`.
A completed round resets the arrival count automatically. With one participant, every
wait returns immediately with `true`.

## Timers

Use a timer when a wait needs to participate in a `select`:

```v
import sync
import time

timer := sync.new_timer(500 * time.millisecond)
defer {
	timer.stop()
}
select {
	fired_at := <-timer.c {
		println('timer fired at ${fired_at}')
	}
	// another channel can be handled here
}
```

A successful `timer.stop()` prevents delivery, even if the duration has elapsed
and the worker is still waiting for a receiver. Once the timer has delivered its
value or been stopped, `stop()` returns `false`.

With `-ownership`, use `owner := sync.new_owned_timer(duration)` for scope cleanup.
Borrow the timer with `timer := owner.get()`. At scope exit the owner stops the timer,
joins its worker and releases all three channels and the timer allocation. This also
works after the timer fires or you call `timer.stop()` yourself.

The timer and any copies of `timer.c` are valid only while the owner is alive.
Finish all receives and join any borrowing threads before dropping the owner.
Do not close the channel yourself. The pointer returned by `sync.new_timer` has
no scope cleanup, and `stop()` alone does not release its storage.

### Concurrent maps

`sync.new_concurrent_map[K, V]()` creates a map with 32 independently locked shards.
Use `store`, `load`, `load_or_store`, and `delete` for concurrent access. Key types follow
builtin maps; pointer keys use pointer identity even when their pointed-to data changes.
`load_or_store` atomically returns the existing value (with `true`) or stores its argument
(with `false`). `len` visits shards separately and may reflect concurrent changes.
`range` snapshots each shard before calling the callback, so callbacks can mutate the map.
It visits each snapshot entry until the callback returns `false`; concurrent additions and
removals may or may not be reflected. Locks protect map operations, not objects stored as values.

`sync.new_map[K, V]()` creates a simpler map guarded by a single mutex. `sync.Map[K, V]{}`
is also ready to use. Share the same instance by reference between workers; do not copy it.
`load(key)` returns `(value, found)`, with the value type's default when the key is absent
(`nil` for pointer values). A stored `nil` is still present and returns `found == true`.
`store`, `delete`, `has`, `len`, and `clear` each run under the mutex. `keys()` and `values()`
return snapshots in unspecified order. Separate snapshot calls can observe different changes;
the returned values are shallow copies, so shared referenced data needs its own synchronization.

## Phaser and StampedLock

`new_phaser()` creates a reusable barrier. Register each participating worker before the
phase starts. Each registered party calls `arrive_and_wait()` once per phase, or calls
`arrive_and_deregister()` once to leave. The phase advances only when all remaining
parties have arrived. Both methods return the phase they arrived in. With no parties,
arrival and deregistration leave the phase unchanged. `phase_number()` observes the phase.

`new_stamped_lock()` offers shared `read_lock()`/`read_unlock()` and exclusive
`write_lock()`/`write_unlock()` pairs. A `try_optimistic_read()` stamp is nonzero while no
writer is active, and zero during a write. `validate(stamp)` rejects zero and stamps
invalidated by a write. Stamp operations briefly acquire an internal mutex; they do not
hold a read lock or wait for a writer to finish. Optimistic access does not make ordinary
concurrent reads and writes safe: use atomic data or other synchronization, and validate
the stamp after reading. Use a regular read lock for non-atomic shared data. Locks are
not reentrant and must be released once for each corresponding acquisition.

## Latch

`new_latch(n)` creates a one-shot countdown gate, with a nonnegative initial count.
Each `count_down()` decrements a positive count. `wait()` blocks until the count reaches
zero; all current and future waiters then pass immediately. Further countdowns do
nothing. `count()` reads the remaining count under the latch's lock. Construct the latch
with `new_latch`, and share the returned pointer between workers.

## Parker

Share a `new_parker()` pointer between a worker and its waker. The worker calls `park()`,
and the waker calls `unpark(worker_id)` with the worker's `sync.thread_id()`. An unpark
wakes a registered waiter; otherwise it retains one permit for that thread's next park.
Repeated unparks before a park coalesce into one permit. A wake consumes the current
park's permit, so another unpark may permit the next park even before the worker resumes.
Each thread's permits and waits are independent. Keep a Parker scoped to the workers
using it: permits for exited threads are not automatically removed.

With `-ownership`, `sync.new_owned_parker()` releases the mutex, both registries and the Parker
allocation when its owner leaves scope. The raw `new_parker()` constructor remains unmanaged.

For cross-thread use, wrap the owner in `sync.arc.Arc` and pass a clone to each worker.
Plain ownership rejects passing a mutable Parker directly to `spawn`. A `shared OwnedParker`
parameter borrows the caller's owner. Join all workers before the owner leaves scope.
Avoid holding a shared lock across `park()` if the waking thread needs the same lock.

Borrow the Parker separately in each thread. The first `get()` borrows the owner and the
second borrows the Parker, whose mutex
protects the permits and waiters. Return the worker's handle through `wait()` so the caller
can release it explicitly after joining. The last handle releases the owner on scope exit.

Run this example with `-ownership -gc none`, with or without `-autofree`.

```v okfmt
import sync
import sync.arc

fn worker(owner arc.Arc[sync.OwnedParker], ready chan u64) arc.Arc[sync.OwnedParker] {
	mut p := owner.get().get()
	ready <- sync.thread_id()
	p.park()
	return owner
}

fn main() {
	owner := arc.new(sync.new_owned_parker())
	ready := chan u64{cap: 1}
	t := spawn worker(owner.clone(), ready)
	tid := <-ready
	mut p := owner.get().get()
	p.unpark(tid)
	mut returned := t.wait()
	returned.drop()
	assert owner.strong_count() == 1
}
```

## OnceLock and LazyLock

`new_once_lock[T]()` creates an initially empty cell. `set(value)` stores the first value
and returns `true`; subsequent sets return `false` and keep that value. `get()` returns
`none` before initialization. `get_or_init(f)` runs one initializer and returns its value
to every caller. All three methods acquire the same mutex, so a `get()` during
initialization waits for the initializer to finish. The initializer must not call any
method on the same cell, since that would deadlock.

`new_lazy_lock(f)` binds an initializer to a cell. Its `get()` runs the initializer on
first use and returns the cached value thereafter. Concurrent calls wait for the same
initialization. The initializer must not reenter `get()` on the same LazyLock.

Construct these cells with their factory functions and share the returned pointers.
The locks protect initialization and retrieval; a returned pointer, map, or array may
alias the stored data. Synchronize any later mutation of shared returned data separately.

## Freestanding synchronization

AMD64 macOS C freestanding uses the same zero-value mutex, semaphore and reader-writer
lock algorithms as Linux freestanding, parking with XNU ULock word waits instead
of pthreads. Timed waits retain their original monotonic deadline across signals
and spurious wakes. Hosted builds and ARM64 macOS retain their native synchronization backend.

## Blocking contracts

Operations that can wait indefinitely are blocking by default; use a bounded
variant when a wait must not be unbounded:

- `Mutex` / `RwMutex` / `SpinLock`: `lock`, `rlock` block; `try_lock`,
  `try_rlock`, `try_wlock` do not.
- `Semaphore`: `wait` blocks; `try_wait` and `timed_wait(timeout)` are bounded.
  `timeout` is in nanoseconds.
- `Channel`: `push` / `pop` and `<-` / `chan <-` block; `try_push`, `try_pop`,
  and `channel_select(..., timeout)` are bounded.
- `Cond`: `wait` blocks indefinitely; `timed_wait(timeout)` waits at most
  `timeout` nanoseconds and reports whether a signal arrived. Both release the
  associated mutex while suspended and reacquire it before returning.
- `Latch`: `wait` blocks indefinitely; `try_wait` checks without waiting and
  `timed_wait(timeout)` waits at most `timeout` nanoseconds. Both report
  whether the latch is open.
- `StampedLock`: `read_lock` / `write_lock` block; `try_read_lock` /
  `try_write_lock` and `try_optimistic_read` do not wait for a conflict.
- `Parker`: `park` blocks until unparked; `try_park` only consumes an already
  stored permit.

`Once.do`, `Once.do_with_param`, `ManyTimes.do`, `WaitGroup.wait`,
`TaskGroup.wait`, `with_task_group`, `Barrier.wait`, `Phaser.arrive_and_wait`,
`OnceLock.get_or_init`, and `LazyLock.get` are inherently blocking rendezvous
or initializer waits and intentionally have no `try_` variant.

`@[nosuspend]` is not applied to `vlib/sync` functions: the conservative check
requires every reachable C declaration to carry a verified contract, and the
ownership mode rejects compiler-generated ownership operations, so even simple
accessors cannot satisfy the contract in all supported build modes.

## Reference-counted atomics

With ownership checking enabled, `sync.arc.new_atomic(value)` creates an
`arc.Atomic[T]` whose clones share the same atomic storage. Move a clone to
each worker. Each owner releases its reference when it is dropped.

The methods support the same operations and value types as
`stdatomic.AtomicVal[T]`. Ownership checking validates the type of the stored
value at thread boundaries.

## Scope-owned ConcurrentMap

With `-ownership`, use `owner := sync.new_owned_concurrent_map[string, string]()`
and borrow the map with `owner.get()`. Join all users before the owner leaves scope.
It releases the shards, mutexes, map storage and keys. Values may be shared with
callers and remain their responsibility. `new_concurrent_map` still returns a raw pointer.
