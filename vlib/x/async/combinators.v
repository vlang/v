module async

import context
import sync

// Task lists use the underlying function type instead of the TaskFn[T] alias:
// an array of a generic type alias is miscompiled when read inside a generic
// function, while an array of the underlying function type works.

// IndexedTaskResult pairs one task result with its submission index.
//
// all() uses it to restore submission order even though tasks publish their
// results in completion order.
struct IndexedTaskResult[T] {
	index int
	value T
	err   IError = none
}

// race runs tasks concurrently and returns the first completed result.
//
// The first task that publishes either a value or an error wins. race returns
// that result, cancels the shared context so cooperative siblings can stop
// early, and waits for every started task to return before returning itself.
// A sibling that ignores cancellation delays the return, matching the
// cooperative model used by Group and Pool.
//
// At least one task must be given, and no task function may be nil.
pub fn race[T](tasks ...fn (mut context.Context) !T) !T {
	return race_with_context[T](context.background(), ...tasks)
}

// race_with_context runs tasks concurrently under a context derived from parent.
//
// It behaves like race(). When parent is already canceled, it returns the
// parent context error without starting any task.
pub fn race_with_context[T](parent context.Context, tasks ...fn (mut context.Context) !T) !T {
	return race_tasks[T](parent, tasks)
}

// race_ok runs tasks concurrently and returns the first successful result.
//
// A task error does not cancel its siblings, because another task may still
// succeed. The first observed error is remembered: if every task fails,
// race_ok returns that error after joining all children. The first success
// cancels the shared context and race_ok joins all children before returning
// the value.
//
// At least one task must be given, and no task function may be nil.
pub fn race_ok[T](tasks ...fn (mut context.Context) !T) !T {
	return race_ok_with_context[T](context.background(), ...tasks)
}

// race_ok_with_context runs tasks concurrently under a context derived from parent.
//
// It behaves like race_ok(). When parent is already canceled, it returns the
// parent context error without starting any task.
pub fn race_ok_with_context[T](parent context.Context, tasks ...fn (mut context.Context) !T) !T {
	return race_ok_tasks[T](parent, tasks)
}

// all runs every task and returns their results in submission order.
//
// The first observed error cancels the shared context so cooperative siblings
// can stop early, and all waits for every started task to return before
// returning that error. An empty task list succeeds with an empty result.
// Nil task functions are rejected.
pub fn all[T](tasks ...fn (mut context.Context) !T) ![]T {
	return all_with_context[T](context.background(), ...tasks)
}

// all_with_context runs every task under a context derived from parent.
//
// It behaves like all(). When parent is already canceled, it returns the
// parent context error without starting any task.
pub fn all_with_context[T](parent context.Context, tasks ...fn (mut context.Context) !T) ![]T {
	return all_tasks[T](parent, tasks)
}

fn race_tasks[T](parent context.Context, tasks []fn (mut context.Context) !T) !T {
	validate_tasks[T](tasks)!
	ctx, cancel := new_cancel_context(parent)
	mut race_ctx := context.Context(ctx)
	defer {
		cancel()
	}
	initial_err := race_ctx.err()
	if initial_err !is none {
		return initial_err
	}
	results := chan TaskResult[T]{cap: tasks.len}
	mut wg := sync.new_waitgroup()
	for f in tasks {
		start_task[T](wg, race_ctx, f, results)
	}
	result := <-results
	// The race is decided: cancel cooperating siblings, then join every
	// child so no task outlives the call.
	cancel()
	wg.wait()
	if result.err !is none {
		return result.err
	}
	return result.value
}

fn race_ok_tasks[T](parent context.Context, tasks []fn (mut context.Context) !T) !T {
	validate_tasks[T](tasks)!
	ctx, cancel := new_cancel_context(parent)
	mut race_ctx := context.Context(ctx)
	defer {
		cancel()
	}
	initial_err := race_ctx.err()
	if initial_err !is none {
		return initial_err
	}
	results := chan TaskResult[T]{cap: tasks.len}
	mut wg := sync.new_waitgroup()
	for f in tasks {
		start_task[T](wg, race_ctx, f, results)
	}
	mut first_err := IError(none)
	for _ in 0 .. tasks.len {
		result := <-results
		if result.err is none {
			cancel()
			wg.wait()
			return result.value
		}
		if first_err is none {
			first_err = result.err
		}
	}
	wg.wait()
	return first_err
}

fn all_tasks[T](parent context.Context, tasks []fn (mut context.Context) !T) ![]T {
	if tasks.len == 0 {
		mut empty_ctx := parent
		empty_err := empty_ctx.err()
		if empty_err !is none {
			return empty_err
		}
		return []T{}
	}
	for f in tasks {
		if f == nil {
			return error(err_nil_job)
		}
	}
	ctx, cancel := new_cancel_context(parent)
	mut all_ctx := context.Context(ctx)
	defer {
		cancel()
	}
	initial_err := all_ctx.err()
	if initial_err !is none {
		return initial_err
	}
	results := chan IndexedTaskResult[T]{cap: tasks.len}
	mut wg := sync.new_waitgroup()
	for index, f in tasks {
		start_indexed_task[T](wg, all_ctx, f, results, index)
	}
	mut values := []T{len: tasks.len}
	for _ in 0 .. tasks.len {
		result := <-results
		if result.err !is none {
			cancel()
			wg.wait()
			return result.err
		}
		values[result.index] = result.value
	}
	wg.wait()
	return values
}

fn validate_tasks[T](tasks []fn (mut context.Context) !T) ! {
	if tasks.len == 0 {
		return error(err_tasks_empty)
	}
	for f in tasks {
		if f == nil {
			return error(err_nil_job)
		}
	}
}

// start_task registers and spawns one task that publishes its result to results.
//
// The WaitGroup add() happens on the caller thread before the spawn, so wait()
// can never observe a partially registered task.
fn start_task[T](wg &sync.WaitGroup, job_ctx context.Context, f fn (mut context.Context) !T, results chan TaskResult[T]) {
	wg.add(1)
	spawn fn [T](job_ctx context.Context, f fn (mut context.Context) !T, results chan TaskResult[T], wg &sync.WaitGroup) {
		defer {
			wg.done()
		}
		// Each task gets its own local mutable interface value. The underlying
		// context is shared and synchronized by the context module.
		mut task_ctx := job_ctx
		value := f(mut task_ctx) or {
			results <- TaskResult[T]{
				err: err
			}
			return
		}
		results <- TaskResult[T]{
			value: value
		}
	}(job_ctx, f, results, wg)
}

fn start_indexed_task[T](wg &sync.WaitGroup, job_ctx context.Context, f fn (mut context.Context) !T, results chan IndexedTaskResult[T], index int) {
	wg.add(1)
	spawn fn [T](job_ctx context.Context, f fn (mut context.Context) !T, results chan IndexedTaskResult[T], wg &sync.WaitGroup, index int) {
		defer {
			wg.done()
		}
		mut task_ctx := job_ctx
		value := f(mut task_ctx) or {
			results <- IndexedTaskResult[T]{
				index: index
				err:   err
			}
			return
		}
		results <- IndexedTaskResult[T]{
			index: index
			value: value
		}
	}(job_ctx, f, results, wg, index)
}
