module sync

// TaskOutcome carries one finished task back to the group owner.
//
// Outcomes travel through a channel, so the waiting side observes every
// result without additional synchronization. wait reorders them by `idx`,
// giving submission order regardless of completion order.
struct TaskOutcome[T] {
	idx   int
	value T
	err   IError = none
}

// TaskState holds the cancellation flag shared by a group and its contexts.
@[heap]
struct TaskState {
mut:
	mu        &Mutex
	cancelled bool
}

// TaskContext is a lightweight handle for cooperative cancellation.
//
// A context is bound to the TaskGroup it comes from. Tasks observe
// cancellation by calling check_cancelled at suitable points and propagating
// the error with `!`. Cancellation is cooperative: work that never checks is
// never interrupted.
pub struct TaskContext {
	state &TaskState
}

// is_cancelled reports whether the group has been cancelled.
pub fn (c &TaskContext) is_cancelled() bool {
	c.state.mu.lock()
	defer {
		c.state.mu.unlock()
	}
	return c.state.cancelled
}

// check_cancelled returns an error when the group has been cancelled.
pub fn (c &TaskContext) check_cancelled() ! {
	if c.is_cancelled() {
		return error('sync: task cancelled')
	}
}

// TaskGroup runs a set of closures concurrently and joins them all.
//
// A group is single-use: spawn children, then wait once for their ordered
// results. The first child error cancels the group; siblings that observe
// cancellation should return early. wait returns the first error after every
// child has finished.
//
// A TaskGroup must be used through the reference returned by new_task_group.
// Spawning accepts a closure, matching `spawn` and `WaitGroup.go` usage.
// Use with_task_group to join children on every normal or error return from a scope.
@[heap]
pub struct TaskGroup[T] {
mut:
	wg              &WaitGroup
	mu              &Mutex
	outcomes        chan TaskOutcome[T]
	state           &TaskState
	count           int
	closed          bool
	scoped          bool
	first_error_idx int = -1
}

// new_task_group creates an empty TaskGroup for tasks producing T.
pub fn new_task_group[T]() &TaskGroup[T] {
	return &TaskGroup[T]{
		wg:       new_waitgroup()
		mu:       new_mutex()
		outcomes: chan TaskOutcome[T]{cap: 1}
		state:    &TaskState{
			mu: new_mutex()
		}
	}
}

// with_task_group runs body with a new group and joins every child before returning.
// A normal return from body waits for the ordered results. If body returns an error,
// the group is cancelled and joined before that error is returned, even if a child
// also failed. Otherwise the first child error is returned after all children finish.
// The callback may spawn tasks, get their context, or cancel the group; the helper
// owns waiting, so calling wait on this group returns an error.
// Cancellation is cooperative: a child that does not finish still prevents return.
pub fn with_task_group[T](body fn (mut TaskGroup[T]) !) ![]T {
	if body == nil {
		return error('sync: TaskGroup nil body')
	}
	mut group := new_task_group[T]()
	group.scoped = true
	body(mut group) or {
		body_err := err
		group.cancel()
		group.join() or {}
		return body_err
	}
	return group.join()
}

// context returns the cooperative-cancellation context for this group.
pub fn (g &TaskGroup[T]) context() TaskContext {
	return TaskContext{
		state: g.state
	}
}

// spawn runs f concurrently as part of the group.
//
// Each spawn takes the next submission index; wait reports results in that
// order. Spawning after wait has started is an error.
pub fn (mut g TaskGroup[T]) spawn(f fn () !T) ! {
	if f == nil {
		return error('sync: TaskGroup nil job')
	}
	g.mu.lock()
	if g.closed {
		g.mu.unlock()
		return error('sync: TaskGroup spawn after wait')
	}
	idx := g.count
	g.count++
	g.wg.add(1)
	g.mu.unlock()
	spawn fn [T](group &TaskGroup[T], idx int, f fn () !T) {
		mut gg := group
		defer {
			// An owner can destroy the wait group as soon as wait returns.
			// Serialize teardown with the last semaphore post in done.
			$if ownership ? {
				gg.mu.lock()
				gg.wg.done()
				gg.mu.unlock()
			} $else {
				gg.wg.done()
			}
		}
		value := f() or {
			// Record the error and cancel before the (possibly blocking)
			// channel send, so siblings observing cancellation are woken
			// even when the outcomes channel is already full.
			gg.note_error(idx)
			gg.outcomes <- TaskOutcome[T]{
				idx: idx
				err: err
			}
			return
		}
		gg.outcomes <- TaskOutcome[T]{
			idx:   idx
			value: value
		}
	}(mut g, idx, f)
}

// cancel cooperatively cancels the group.
//
// Tasks observe cancellation through TaskContext.check_cancelled. The first
// task error cancels the group automatically; cancel also allows user-driven
// early cancellation.
pub fn (mut g TaskGroup[T]) cancel() {
	g.state.mu.lock()
	defer {
		g.state.mu.unlock()
	}
	g.state.cancelled = true
}

// wait joins every spawned task and returns their results in submission order.
//
// wait may be called once; a second call is an error. When any task failed,
// wait returns the first observed error after all tasks have finished.
// Waiting on a group with no tasks returns an empty list.
// Groups managed by with_task_group cannot be waited on explicitly.
pub fn (mut g TaskGroup[T]) wait() ![]T {
	if g.scoped {
		return error('sync: TaskGroup wait is managed by with_task_group')
	}
	return g.join()
}

fn (mut g TaskGroup[T]) join() ![]T {
	g.mu.lock()
	if g.closed {
		g.mu.unlock()
		return error('sync: TaskGroup wait called twice')
	}
	g.closed = true
	count := g.count
	g.mu.unlock()
	mut values := []T{len: count}
	mut first_err := ?IError(none)
	mut failed_slots := []bool{}
	for _ in 0 .. count {
		outcome := <-g.outcomes
		if outcome.err !is none {
			// Every failing worker goes through note_error before sending.
			// The first index is fixed by then, regardless of send order.
			if outcome.idx == g.first_error_idx {
				first_err = outcome.err
			} else {
				$if ownership ? {
					drop_owned(outcome.err)
				}
			}
			$if ownership ? {
				if failed_slots.len == 0 {
					failed_slots = []bool{len: count}
				}
				failed_slots[outcome.idx] = true
			}
		} else {
			values[outcome.idx] = outcome.value
		}
	}
	g.wg.wait()
	g.cancel()
	if first := first_err {
		$if ownership ? {
			// Failed tasks never initialized their result slots.
			for i in 0 .. count {
				if !failed_slots[i] {
					drop_owned(values[i])
				}
			}
			// Clear the length so array cleanup cannot drop any slot again.
			values.clear()
			drop_owned(values)
			drop_owned(failed_slots)
		}
		return first
	}
	return values
}

// note_error records the first task error and cancels the group.
fn (mut g TaskGroup[T]) note_error(idx int) {
	mut should_cancel := false
	g.mu.lock()
	if g.first_error_idx == -1 {
		g.first_error_idx = idx
		should_cancel = true
	}
	g.mu.unlock()
	if should_cancel {
		g.cancel()
	}
}
