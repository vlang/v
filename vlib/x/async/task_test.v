module async

import context
import time

fn test_task_publishes_value_before_wait() {
	started := chan chan int{cap: 1}
	mut task := run[int](fn [started] (mut ctx context.Context) !int {
		started <- ctx.done()
		return 42
	})!
	select {
		done := <-started {
			// The task cancels its context after it publishes the result.
			select {
				_ := <-done {
				}
				1 * time.second {
					assert false, 'task could not publish its result before wait()'
					return
				}
			}
		}
		1 * time.second {
			assert false, 'task did not start'
			return
		}
	}
	assert task.wait()! == 42
}

fn test_task_returns_error() {
	mut task := run[int](fn (mut ctx context.Context) !int {
		_ = ctx
		return error('task failed')
	})!
	task.wait() or {
		assert err.msg() == 'task failed'
		return
	}
	assert false
}

fn test_task_wait_is_one_shot() {
	mut task := run[string](fn (mut ctx context.Context) !string {
		_ = ctx
		return 'ok'
	})!
	assert task.wait()! == 'ok'
	task.wait() or {
		assert err.msg() == 'async: task wait was already called'
		return
	}
	assert false
}

fn test_task_concurrent_wait_is_one_shot_without_deadlock() {
	release := chan bool{cap: 1}
	results := chan string{cap: 2}
	mut task := run[int](fn [release] (mut ctx context.Context) !int {
		_ = ctx
		_ := <-release
		return 7
	})!

	first_waiter := spawn fn [mut task, results] () {
		value := task.wait() or {
			results <- 'error:${err.msg()}'
			return
		}
		results <- 'value:${value}'
	}()
	second_waiter := spawn fn [mut task, results] () {
		value := task.wait() or {
			results <- 'error:${err.msg()}'
			return
		}
		results <- 'value:${value}'
	}()
	release <- true

	mut saw_value := false
	mut saw_second_wait_error := false
	for _ in 0 .. 2 {
		select {
			result := <-results {
				match result {
					'value:7' {
						saw_value = true
					}
					'error:async: task wait was already called' {
						saw_second_wait_error = true
					}
					else {
						assert false, 'unexpected concurrent wait result: ${result}'
					}
				}
			}
			1 * time.second {
				assert false, 'concurrent task waiters did not both finish'
			}
		}
	}
	first_waiter.wait()
	second_waiter.wait()

	assert saw_value
	assert saw_second_wait_error
}

fn test_task_parent_cancellation_is_observed() {
	parent_ctx, cancel := with_cancel()
	mut task := run_with_context[int](parent_ctx, fn (mut ctx context.Context) !int {
		done := ctx.done()
		select {
			_ := <-done {
				return ctx.err()
			}
			1 * time.second {
				return error('task did not observe parent cancellation')
			}
		}
		return error('unreachable')
	})!
	cancel()
	task.wait() or {
		assert err.msg() == 'context canceled'
		return
	}
	assert false
}

fn test_task_parent_already_canceled_is_observed() {
	parent_ctx, cancel := with_cancel()
	cancel()
	mut task := run_with_context[int](parent_ctx, fn (mut ctx context.Context) !int {
		done := ctx.done()
		select {
			_ := <-done {
				return ctx.err()
			}
			1 * time.second {
				return error('task did not observe already canceled parent')
			}
		}
		return error('unreachable')
	})!
	task.wait() or {
		assert err.msg() == 'context canceled'
		return
	}
	assert false
}

fn test_task_observes_context_done() {
	parent_ctx, cancel := with_cancel()
	observed := chan bool{cap: 1}
	mut task := run_with_context[int](parent_ctx, fn [observed] (mut ctx context.Context) !int {
		done := ctx.done()
		select {
			_ := <-done {
				observed <- true
				return ctx.err()
			}
			1 * time.second {
				observed <- false
				return error('task did not observe ctx.done()')
			}
		}
		return error('unreachable')
	})!
	cancel()
	task.wait() or { assert err.msg() == 'context canceled' }
	select {
		did_observe := <-observed {
			assert did_observe
		}
		1 * time.second {
			assert false, 'task did not report cancellation observation'
		}
	}
}

fn test_task_returns_value_after_parent_cancellation() {
	parent_ctx, cancel := with_cancel()
	release := chan bool{cap: 1}
	mut task := run_with_context[int](parent_ctx, fn [release] (mut ctx context.Context) !int {
		_ = ctx
		_ = <-release
		return 9
	})!
	cancel()
	release <- true
	assert task.wait()! == 9
}

fn test_task_refuses_nil_function() {
	nil_task_fn := unsafe { TaskFn[int](nil) }
	run[int](nil_task_fn) or {
		assert err.msg() == 'async: job function is nil'
		return
	}
	assert false
}

fn test_async_context_cancel_closes_done_and_sets_error() {
	mut ctx, cancel := new_cancel_context(context.background())
	cancel()
	done := ctx.done()
	select {
		_ := <-done {
			assert ctx.err().msg() == context_canceled
		}
		1 * time.second {
			assert false, 'cancel did not close AsyncContext.done()'
		}
	}
	cancel()
	assert ctx.err().msg() == context_canceled
}

fn test_async_context_timeout_closes_done_and_sets_deadline_error() {
	mut ctx, cancel := new_timeout_context(context.background(), 20 * time.millisecond)
	defer {
		cancel()
	}
	done := ctx.done()
	select {
		_ := <-done {
			assert ctx.err().msg() == context_deadline_exceeded
		}
		1 * time.second {
			assert false, 'timeout did not close AsyncContext.done()'
		}
	}
}

fn test_timeout_result_detects_only_owned_deadline_miss() {
	mut ctx, cancel := new_timeout_context(context.background(), 1 * time.second)
	defer {
		cancel()
	}
	assert !TimeoutResult{
		finished_at: ctx.deadline_at.add(-1 * time.nanosecond)
	}.finished_after_owned_timeout(ctx)
	assert TimeoutResult{
		finished_at: ctx.deadline_at.add(1 * time.nanosecond)
	}.finished_after_owned_timeout(ctx)

	mut background := context.background()
	parent, parent_cancel := context.with_timeout(mut background, 1 * time.second)
	defer {
		parent_cancel()
	}
	mut child, child_cancel := new_timeout_context(parent, 2 * time.second)
	defer {
		child_cancel()
	}
	assert !TimeoutResult{
		finished_at: child.deadline_at.add(1 * time.nanosecond)
	}.finished_after_owned_timeout(child)
}

fn test_async_context_parent_cancel_propagates_to_child() {
	parent, parent_cancel := new_cancel_context(context.background())
	mut child, child_cancel := new_cancel_context(context.Context(parent))
	defer {
		child_cancel()
	}
	parent_cancel()
	done := child.done()
	select {
		_ := <-done {
			assert child.err().msg() == context_canceled
		}
		1 * time.second {
			assert false, 'parent cancellation did not reach child AsyncContext'
		}
	}
}
