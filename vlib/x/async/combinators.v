module async

import context

// RaceResult carries one finished task's outcome back to the combinator.
struct RaceResult[T] {
	index int
	value T
	err   IError = none
}

// run_combinator_task runs one task and publishes its single result.
//
// The channel is buffered for every spawned task, so a task never blocks on
// publishing even when the combinator already returned from the race.
fn run_combinator_task[T](ctx context.Context, index int, f TaskFn[T], results chan RaceResult[T]) {
	mut job_ctx := ctx
	value := f(mut job_ctx) or {
		results <- RaceResult[T]{
			index: index
			err:   err
		}
		return
	}
	results <- RaceResult[T]{
		index: index
		value: value
	}
}

// race_with_context runs every task concurrently under a context derived from
// parent and returns the first completed result.
//
// Every task is joined before race_with_context returns: siblings are canceled
// as soon as the first result arrives and their results are drained. Tasks must
// observe `ctx.done()` for cancellation to take effect; a task that ignores it
// still delays the return, because joining is not optional.
//
// An empty task list is an error. The first result may itself be an error;
// use race_ok to wait for the first success instead.
pub fn race_with_context[T](parent context.Context, tasks []TaskFn[T]) !T {
	if tasks.len == 0 {
		return error(err_no_tasks)
	}
	for t in tasks {
		if t == nil {
			return error(err_nil_job)
		}
	}
	derived, cancel := new_cancel_context(parent)
	ctx := context.Context(derived)
	mut results := chan RaceResult[T]{cap: tasks.len}
	for i, t in tasks {
		spawn run_combinator_task[T](ctx, i, t, results)
	}
	first := <-results
	cancel()
	for _ in 1 .. tasks.len {
		_ := <-results
	}
	if first.err !is none {
		return first.err
	}
	return first.value
}

// race runs race_with_context under a background context.
pub fn race[T](tasks []TaskFn[T]) !T {
	res := race_with_context[T](context.background(), tasks.clone())!
	return res
}

// race_ok_with_context returns the first successful result of the tasks.
//
// When every task fails it returns the first error observed, which is the
// error that triggered cancellation of the rest. All tasks are joined before
// returning, even after a success was found.
pub fn race_ok_with_context[T](parent context.Context, tasks []TaskFn[T]) !T {
	if tasks.len == 0 {
		return error(err_no_tasks)
	}
	for t in tasks {
		if t == nil {
			return error(err_nil_job)
		}
	}
	derived, cancel := new_cancel_context(parent)
	ctx := context.Context(derived)
	mut results := chan RaceResult[T]{cap: tasks.len}
	for i, t in tasks {
		spawn run_combinator_task[T](ctx, i, t, results)
	}
	mut received := []RaceResult[T]{cap: tasks.len}
	mut first_err := IError(none)
	for _ in 0 .. tasks.len {
		res := <-results
		received << res
		if res.err is none {
			// Stop the siblings as soon as a success exists; cancel is
			// idempotent, so repeating it is harmless.
			cancel()
		} else if first_err is none {
			first_err = res.err
		}
	}
	cancel()
	for res in received {
		if res.err is none {
			return res.value
		}
	}
	if first_err !is none {
		return first_err
	}
	// Unreachable: every task publishes either a value or an error.
	return error(err_no_tasks)
}

// race_ok runs race_ok_with_context under a background context.
pub fn race_ok[T](tasks []TaskFn[T]) !T {
	return race_ok_with_context[T](context.background(), tasks)
}

// all_with_context runs every task and returns their values in submission order.
//
// The first error cancels the shared context and is returned after every task
// is joined. Because cancellation happens only after the error is published,
// the returned error is the root failure, not a later cancellation error.
// Values of tasks that failed are not returned.
pub fn all_with_context[T](parent context.Context, tasks []TaskFn[T]) ![]T {
	if tasks.len == 0 {
		return []T{}
	}
	for t in tasks {
		if t == nil {
			return error(err_nil_job)
		}
	}
	derived, cancel := new_cancel_context(parent)
	ctx := context.Context(derived)
	mut results := chan RaceResult[T]{cap: tasks.len}
	for i, t in tasks {
		spawn run_combinator_task[T](ctx, i, t, results)
	}
	mut out := []T{len: tasks.len}
	mut first_err := IError(none)
	for _ in 0 .. tasks.len {
		res := <-results
		if res.err is none {
			out[res.index] = res.value
		} else if first_err is none {
			first_err = res.err
			cancel()
		}
	}
	cancel()
	if first_err !is none {
		return first_err
	}
	return out
}

// all runs all_with_context under a background context.
pub fn all[T](tasks []TaskFn[T]) ![]T {
	return all_with_context[T](context.background(), tasks)
}

// ChunkResult carries one mapped chunk back to par_map_with_context.
struct ChunkResult[R] {
	start    int
	values   []R
	err      IError = none
	canceled bool
}

// run_map_chunk maps f over one contiguous chunk and publishes the results.
fn run_map_chunk[T, R](ctx context.Context, items []T, start int, f fn (mut context.Context, item T) !R, results chan ChunkResult[R]) {
	mut job_ctx := ctx
	mut values := []R{cap: items.len}
	for item in items {
		if job_ctx.err() !is none {
			// Mark cancellation aborts so the caller never reports a
			// cancellation error in place of the root failure.
			results <- ChunkResult[R]{
				start:    start
				canceled: true
			}
			return
		}
		value := f(mut job_ctx, item) or {
			results <- ChunkResult[R]{
				start: start
				err:   err
			}
			return
		}
		values << value
	}
	results <- ChunkResult[R]{
		start:  start
		values: values
	}
}

// par_map_with_context maps f over items with at most workers concurrent calls.
//
// Results keep the order of items. The first error cancels the remaining work
// and is returned after every worker is joined. A parent that is already
// canceled makes par_map return the parent's error without calling f.
pub fn par_map_with_context[T, R](parent context.Context, items []T, workers int, f fn (mut context.Context, item T) !R) ![]R {
	if workers <= 0 {
		return error(err_workers_invalid)
	}
	if f == nil {
		return error(err_nil_job)
	}
	if items.len == 0 {
		return []R{}
	}
	derived, cancel := new_cancel_context(parent)
	ctx := context.Context(derived)
	defer {
		cancel()
	}
	n := if workers < items.len { workers } else { items.len }
	mut results := chan ChunkResult[R]{cap: n}
	base := items.len / n
	extra := items.len % n
	for w in 0 .. n {
		size := base + if w < extra { 1 } else { 0 }
		start := w * base + if w < extra { w } else { extra }
		spawn run_map_chunk[T, R](ctx, items[start..start + size], start, f, results)
	}
	mut out := []R{len: items.len}
	mut first_err := IError(none)
	mut canceled := false
	for _ in 0 .. n {
		res := <-results
		if res.err !is none {
			if first_err is none {
				first_err = res.err
				cancel()
			}
		} else if res.canceled {
			canceled = true
		} else {
			for i, v in res.values {
				out[res.start + i] = v
			}
		}
	}
	if first_err !is none {
		return first_err
	}
	if canceled {
		mut err_ctx := ctx
		err := err_ctx.err()
		if err !is none {
			return err
		}
	}
	return out
}

// par_map maps f over items under a background context.
pub fn par_map[T, R](items []T, workers int, f fn (mut context.Context, item T) !R) ![]R {
	return par_map_with_context[T, R](context.background(), items, workers, f)
}

// MutChunkResult carries one mutated chunk's outcome back to
// par_for_chunks_mut.
struct MutChunkResult {
	start    int
	err      IError = none
	canceled bool
}

// run_mut_chunk applies f to one disjoint chunk of the shared data.
fn run_mut_chunk[T](ctx context.Context, chunk []T, start int, f fn (mut context.Context, mut chunk []T) !, results chan MutChunkResult) {
	mut job_ctx := ctx
	mut c := chunk
	if job_ctx.err() !is none {
		results <- MutChunkResult{
			start:    start
			canceled: true
		}
		return
	}
	f(mut job_ctx, mut c) or {
		results <- MutChunkResult{
			start: start
			err:   err
		}
		return
	}
	results <- MutChunkResult{
		start: start
	}
}

// par_for_chunks_mut applies f to at most chunks disjoint contiguous slices of data.
//
// Chunks never overlap, so every element is mutated by exactly one call. The
// first error cancels the remaining chunks and is returned after every worker
// is joined. It returns immediately for empty data, and a parent that is
// already canceled makes it return the parent's error without calling f.
pub fn par_for_chunks_mut[T](parent context.Context, data []T, chunks int, f fn (mut context.Context, mut chunk []T) !) ! {
	if chunks <= 0 {
		return error(err_workers_invalid)
	}
	if f == nil {
		return error(err_nil_job)
	}
	if data.len == 0 {
		return
	}
	derived, cancel := new_cancel_context(parent)
	ctx := context.Context(derived)
	defer {
		cancel()
	}
	n := if chunks < data.len { chunks } else { data.len }
	mut results := chan MutChunkResult{cap: n}
	base := data.len / n
	extra := data.len % n
	for w in 0 .. n {
		size := base + if w < extra { 1 } else { 0 }
		start := w * base + if w < extra { w } else { extra }
		spawn run_mut_chunk[T](ctx, data[start..start + size], start, f, results)
	}
	mut first_err := IError(none)
	mut canceled := false
	for _ in 0 .. n {
		res := <-results
		if res.err !is none {
			if first_err is none {
				first_err = res.err
				cancel()
			}
		} else if res.canceled {
			canceled = true
		}
	}
	if first_err !is none {
		return first_err
	}
	if canceled {
		mut err_ctx := ctx
		err := err_ctx.err()
		if err !is none {
			return err
		}
	}
}
