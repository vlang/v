module async

import context
import time

fn test_with_cancel_sets_error_and_closes_done() {
	mut ctx, cancel := with_cancel()
	cancel()
	done := ctx.done()
	select {
		_ := <-done {
			assert ctx.err().msg() == 'context canceled'
		}
		1 * time.second {
			assert false, 'cancel did not close the context done channel'
		}
	}
}

fn test_group_success() {
	parent := context.background()
	mut group := new_group(parent)
	done := chan int{cap: 2}
	group.go(fn [done] (mut ctx context.Context) ! {
		_ = ctx
		done <- 1
	})!
	group.go(fn [done] (mut ctx context.Context) ! {
		_ = ctx
		done <- 2
	})!
	group.wait()!
	assert (<-done) + (<-done) == 3
}

fn test_group_error_returns_first_error() {
	parent := context.background()
	mut group := new_group(parent)
	group.go(fn (mut ctx context.Context) ! {
		_ = ctx
		return error('group failed')
	})!
	group.wait() or {
		assert err.msg() == 'group failed'
		return
	}
	assert false
}

fn test_group_default_does_not_collect_errors() {
	mut group := new_group(context.background())
	group.go(fn (mut ctx context.Context) ! {
		_ = ctx
		return error('group failed')
	})!
	group.wait() or {
		assert err.msg() == 'group failed'
		assert group.errors().len == 0
		return
	}
	assert false
}

fn test_group_rejects_invalid_error_collection_config() {
	new_group_with_config(context.background(), collect_errors: true, max_errors: 0) or {
		assert err.msg() == 'async: group max_errors must be positive'
		return
	}
	assert false
}

fn test_group_wait_without_tasks() {
	parent := context.background()
	mut group := new_group(parent)
	group.wait()!
}

fn test_group_refuses_go_after_wait() {
	parent := context.background()
	mut group := new_group(parent)
	group.wait()!
	group.go(fn (mut ctx context.Context) ! {
		_ = ctx
	}) or {
		assert err.msg() == 'async: group does not accept new tasks after wait starts'
		return
	}
	assert false
}

fn test_group_refuses_second_wait() {
	parent := context.background()
	mut group := new_group(parent)
	group.wait()!
	group.wait() or {
		assert err.msg() == 'async: group wait was already called'
		return
	}
	assert false
}

fn test_group_refuses_nil_job() {
	parent := context.background()
	mut group := new_group(parent)
	nil_job := unsafe { JobFn(nil) }
	group.go(nil_job) or {
		assert err.msg() == 'async: job function is nil'
		return
	}
	assert false
}

fn test_group_cancels_siblings_cooperatively() {
	parent := context.background()
	mut group := new_group(parent)
	cancelled := chan bool{cap: 1}
	group.go(fn (mut ctx context.Context) ! {
		_ = ctx
		return error('stop siblings')
	})!
	group.go(fn [cancelled] (mut ctx context.Context) ! {
		done := ctx.done()
		select {
			_ := <-done {
				cancelled <- true
			}
			1 * time.second {
				cancelled <- false
			}
		}
	})!
	group.wait() or { assert err.msg() == 'stop siblings' }
	assert <-cancelled
}

fn test_group_first_error_remains_stable_with_concurrent_secondary_errors() {
	parent := context.background()
	mut group := new_group(parent)
	secondary_ready := chan bool{cap: 8}
	for _ in 0 .. 8 {
		group.go(fn [secondary_ready] (mut ctx context.Context) ! {
			secondary_ready <- true
			done := ctx.done()
			select {
				_ := <-done {
					return error('secondary error after cancellation')
				}
				1 * time.second {
					return error('secondary error timeout')
				}
			}
		})!
	}
	for _ in 0 .. 8 {
		assert <-secondary_ready
	}
	group.go(fn (mut ctx context.Context) ! {
		_ = ctx
		return error('primary error')
	})!
	group.wait() or {
		assert err.msg() == 'primary error'
		return
	}
	assert false
}

fn test_group_collects_errors_without_changing_wait_error() {
	mut group := new_group_with_config(context.background(),
		collect_errors: true
		max_errors:     4
	)!
	secondary_ready := chan bool{cap: 3}
	for i in 0 .. 3 {
		group.go(fn [secondary_ready, i] (mut ctx context.Context) ! {
			secondary_ready <- true
			done := ctx.done()
			select {
				_ := <-done {
					return error('secondary collected error ${i}')
				}
				1 * time.second {
					return error('secondary timeout ${i}')
				}
			}
		})!
	}
	for _ in 0 .. 3 {
		assert <-secondary_ready
	}
	group.go(fn (mut ctx context.Context) ! {
		_ = ctx
		return error('primary collected error')
	})!
	group.wait() or {
		assert err.msg() == 'primary collected error'
		errs := group.errors()
		assert errs.len == 4
		assert error_messages_contain(errs, 'primary collected error')
		return
	}
	assert false
}

fn test_group_error_collection_is_bounded_and_includes_first_error() {
	mut group := new_group_with_config(context.background(),
		collect_errors: true
		max_errors:     2
	)!
	secondary_ready := chan bool{cap: 4}
	for i in 0 .. 4 {
		group.go(fn [secondary_ready, i] (mut ctx context.Context) ! {
			secondary_ready <- true
			done := ctx.done()
			select {
				_ := <-done {
					return error('bounded secondary error ${i}')
				}
				1 * time.second {
					return error('bounded secondary timeout ${i}')
				}
			}
		})!
	}
	for _ in 0 .. 4 {
		assert <-secondary_ready
	}
	group.go(fn (mut ctx context.Context) ! {
		_ = ctx
		return error('bounded primary error')
	})!
	group.wait() or {
		assert err.msg() == 'bounded primary error'
		errs := group.errors()
		assert errs.len == 2
		assert error_messages_contain(errs, 'bounded primary error')
		return
	}
	assert false
}

fn test_group_errors_returns_snapshot_copy() {
	mut group := new_group_with_config(context.background(),
		collect_errors: true
		max_errors:     1
	)!
	group.go(fn (mut ctx context.Context) ! {
		_ = ctx
		return error('snapshot source error')
	})!
	group.wait() or {
		assert err.msg() == 'snapshot source error'
		mut snapshot := group.errors()
		assert snapshot.len == 1
		snapshot[0] = error('mutated snapshot error')
		second_snapshot := group.errors()
		assert second_snapshot.len == 1
		assert second_snapshot[0].msg() == 'snapshot source error'
		return
	}
	assert false
}

fn test_group_many_short_jobs_return_first_error() {
	jobs := 64
	mut group := new_group(context.background())
	done := chan int{cap: jobs}
	for i in 0 .. jobs {
		group.go(fn [done, i] (mut ctx context.Context) ! {
			_ = ctx
			done <- i
		})!
	}
	group.go(fn (mut ctx context.Context) ! {
		_ = ctx
		return error('group stress failure')
	})!
	group.wait() or {
		assert err.msg() == 'group stress failure'
		mut seen := []bool{len: jobs}
		for _ in 0 .. jobs {
			select {
				i := <-done {
					assert i >= 0
					assert i < jobs
					assert !seen[i]
					seen[i] = true
				}
				1 * time.second {
					assert false, 'group short job did not finish'
				}
			}
		}
		for was_seen in seen {
			assert was_seen
		}
		return
	}
	assert false
}

fn test_group_parent_cancellation_is_observed_by_cooperative_job() {
	parent_ctx, cancel := with_cancel()
	mut group := new_group(parent_ctx)
	observed := chan string{cap: 1}
	group.go(fn [observed] (mut ctx context.Context) ! {
		done := ctx.done()
		select {
			_ := <-done {
				err := ctx.err()
				observed <- err.msg()
				return err
			}
			1 * time.second {
				observed <- 'not canceled'
				return error('parent cancellation was not observed')
			}
		}
	})!
	cancel()
	group.wait() or { assert err.msg() == 'context canceled' }
	select {
		msg := <-observed {
			assert msg == 'context canceled'
		}
		2 * time.second {
			assert false, 'cooperative group job did not observe parent cancellation'
		}
	}
}

fn error_messages_contain(errs []IError, msg string) bool {
	for err in errs {
		if err.msg() == msg {
			return true
		}
	}
	return false
}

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
