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

fn test_pool_rejects_invalid_config() {
	new_pool(workers: 0, queue_size: 1) or {
		assert err.msg() == 'async: pool worker count must be positive'
		return
	}
	assert false
}

fn test_pool_rejects_invalid_queue_size() {
	new_pool(workers: 1, queue_size: 0) or {
		assert err.msg() == 'async: pool queue size must be positive'
		return
	}
	assert false
}

fn test_pool_respects_worker_count() {
	mut pool := new_pool(workers: 2, queue_size: 4)!
	active := chan bool{cap: 4}
	started := chan int{cap: 4}
	release := chan bool{cap: 4}
	for _ in 0 .. 4 {
		pool.try_submit(fn [active, started, release] (mut ctx context.Context) ! {
			_ = ctx
			active <- true
			started <- active.len
			_ := <-release
			_ := <-active
		})!
	}

	// Keep one worker occupied while each released worker takes the next job.
	for i in 0 .. 4 {
		running := wait_for_int_signal(started, 'pool job did not start')
		assert running >= 1 && running <= 2, 'expected at most two active jobs, got ${running}'
		if i > 0 {
			release <- true
		}
	}
	release <- true
	pool.close()!
}

fn test_pool_queue_full_returns_backpressure_error() {
	mut pool := new_pool(workers: 1, queue_size: 1)!
	started := chan bool{cap: 1}
	release := chan bool{cap: 2}
	blocking_job := fn [started, release] (mut ctx context.Context) ! {
		_ = ctx
		started <- true
		_ := <-release
	}

	pool.try_submit(blocking_job)!
	wait_for_bool_signal(started, 'blocking pool job did not start')
	pool.try_submit(blocking_job)!
	pool.try_submit(blocking_job) or {
		assert err.msg() == 'async: pool queue is full'
		release <- true
		release <- true
		pool.close()!
		return
	}
	assert false
}

fn test_pool_submit_with_context_waits_until_capacity_is_available() {
	mut pool := new_pool(workers: 1, queue_size: 1)!
	started := chan bool{cap: 2}
	release := chan bool{cap: 2}
	checking := chan bool{cap: 1}
	accepted := chan bool{cap: 1}
	ran := chan bool{cap: 1}
	blocking_job := fn [started, release] (mut ctx context.Context) ! {
		_ = ctx
		started <- true
		_ := <-release
	}

	pool.try_submit(blocking_job)!
	wait_for_bool_signal(started, 'first blocking pool job did not start')
	pool.try_submit(blocking_job)!

	submit_thread := spawn fn [mut pool, checking, accepted, ran] () {
		probe := PoolSubmitProbe{ parent: context.background(), checking: checking }
		pool.submit_with_context(context.Context(probe), fn [ran] (mut ctx context.Context) ! {
			_ = ctx
			ran <- true
		}) or {
			accepted <- false
			return
		}
		accepted <- true
	}()
	wait_for_blocked_submitter(mut pool, checking)
	assert accepted.len == 0, 'bounded submit returned while pool was full'

	release <- true
	wait_for_bool_signal(accepted, 'bounded submit did not accept after capacity opened')
	release <- true
	wait_for_bool_signal(ran, 'accepted bounded submit job did not run')
	pool.close()!
	submit_thread.wait()
}

fn test_pool_submit_with_timeout_returns_timeout_without_leaking_acceptance() {
	mut pool := new_pool(workers: 1, queue_size: 1)!
	first_started := chan bool{cap: 1}
	first_release := chan bool{cap: 1}
	first_finished := chan bool{cap: 1}
	queued_started := chan bool{cap: 1}
	queued_release := chan bool{cap: 1}
	queued_finished := chan bool{cap: 1}
	first_blocking_job := fn [first_started, first_release, first_finished] (mut ctx context.Context) ! {
		_ = ctx
		first_started <- true
		_ := <-first_release
		first_finished <- true
	}
	queued_blocking_job := fn [queued_started, queued_release, queued_finished] (mut ctx context.Context) ! {
		_ = ctx
		queued_started <- true
		_ := <-queued_release
		queued_finished <- true
	}

	pool.try_submit(first_blocking_job)!
	wait_for_bool_signal(first_started, 'first blocking pool job did not start')
	pool.try_submit(queued_blocking_job)!

	pool.submit_with_timeout(20 * time.millisecond, fn (mut ctx context.Context) ! {
		_ = ctx
	}) or {
		assert err.msg() == 'async: timeout'
		first_release <- true
		wait_for_bool_signal(first_finished, 'first blocking pool job did not finish')
		wait_for_bool_signal(queued_started,
			'queued blocking pool job did not start after capacity opened')
		pool.submit_with_timeout(pool_test_signal_timeout(), fn (mut ctx context.Context) ! {
			_ = ctx
		})!
		queued_release <- true
		wait_for_bool_signal(queued_finished, 'queued blocking pool job did not finish')
		pool.close()!
		return
	}
	assert false
}

fn test_pool_submit_with_context_parent_cancel_does_not_accept_job() {
	mut pool := new_pool(workers: 1, queue_size: 1)!
	started := chan bool{cap: 1}
	release := chan bool{cap: 2}
	checking := chan bool{cap: 1}
	would_run := chan bool{cap: 1}
	result := chan string{cap: 1}
	parent_ctx, cancel := with_cancel()
	blocking_job := fn [started, release] (mut ctx context.Context) ! {
		_ = ctx
		started <- true
		_ := <-release
	}

	pool.try_submit(blocking_job)!
	wait_for_bool_signal(started, 'blocking pool job did not start')
	pool.try_submit(blocking_job)!

	submit_thread := spawn fn [mut pool, checking, parent_ctx, would_run, result] () {
		probe := PoolSubmitProbe{ parent: parent_ctx, checking: checking }
		pool.submit_with_context(context.Context(probe), fn [would_run] (mut ctx context.Context) ! {
			_ = ctx
			would_run <- true
		}) or {
			result <- err.msg()
			return
		}
		result <- 'accepted'
	}()
	wait_for_blocked_submitter(mut pool, checking)
	assert result.len == 0, 'bounded submit returned while pool was full'

	cancel()
	select {
		msg := <-result {
			assert msg == 'context canceled'
		}
		1 * time.second {
			assert false, 'bounded submit did not return after parent cancellation'
		}
	}
	release <- true
	release <- true
	pool.close()!
	assert_no_bool_signal(would_run, 'job was accepted after parent cancellation')
	submit_thread.wait()
}

fn test_pool_close_wakes_waiting_submitter_without_accepting_job() {
	mut pool := new_pool(workers: 1, queue_size: 1)!
	started := chan bool{cap: 1}
	release := chan bool{cap: 2}
	checking := chan bool{cap: 1}
	would_run := chan bool{cap: 1}
	result := chan string{cap: 1}
	closed := chan bool{cap: 1}
	blocking_job := fn [started, release] (mut ctx context.Context) ! {
		_ = ctx
		started <- true
		_ := <-release
	}

	pool.try_submit(blocking_job)!
	wait_for_bool_signal(started, 'blocking pool job did not start')
	pool.try_submit(blocking_job)!

	submit_thread := spawn fn [mut pool, checking, would_run, result] () {
		probe := PoolSubmitProbe{ parent: context.background(), checking: checking }
		pool.submit_with_context(context.Context(probe), fn [would_run] (mut ctx context.Context) ! {
			_ = ctx
			would_run <- true
		}) or {
			result <- err.msg()
			return
		}
		result <- 'accepted'
	}()
	wait_for_blocked_submitter(mut pool, checking)
	assert result.len == 0, 'bounded submit returned while pool was full'

	close_thread := spawn fn [mut pool, closed] () {
		pool.close() or {
			closed <- false
			return
		}
		closed <- true
	}()
	select {
		msg := <-result {
			assert msg == 'async: pool is closed'
		}
		1 * time.second {
			assert false, 'bounded submit did not return after pool close started'
		}
	}
	release <- true
	release <- true
	wait_for_bool_signal(closed, 'pool close did not finish after accepted jobs were released')
	assert_no_bool_signal(would_run, 'job was accepted after pool close started')
	submit_thread.wait()
	close_thread.wait()
}

fn test_pool_bounded_submit_rejects_nil_job() {
	mut pool := new_pool(workers: 1, queue_size: 1)!
	nil_job := unsafe { JobFn(nil) }
	pool.submit_with_context(context.background(), nil_job) or {
		assert err.msg() == 'async: job function is nil'
		pool.submit_with_timeout(20 * time.millisecond, nil_job) or {
			assert err.msg() == 'async: job function is nil'
			pool.close()!
			return
		}
		assert false
	}
	assert false
}

fn test_pool_submit_after_close_is_refused() {
	mut pool := new_pool(workers: 1, queue_size: 1)!
	pool.close()!
	pool.try_submit(fn (mut ctx context.Context) ! {
		_ = ctx
	}) or {
		assert err.msg() == 'async: pool is closed'
		return
	}
	assert false
}

fn test_pool_wait_is_one_shot() {
	mut pool := new_pool(workers: 1, queue_size: 1)!
	pool.wait()!
	pool.wait() or {
		assert err.msg() == 'async: pool wait was already called'
		return
	}
	assert false
}

fn test_pool_refuses_nil_job() {
	mut pool := new_pool(workers: 1, queue_size: 1)!
	nil_job := unsafe { JobFn(nil) }
	pool.try_submit(nil_job) or {
		assert err.msg() == 'async: job function is nil'
		pool.close()!
		return
	}
	assert false
}

fn test_pool_close_waits_for_accepted_jobs() {
	mut pool := new_pool(workers: 1, queue_size: 1)!
	release := chan bool{cap: 1}
	finished := chan bool{cap: 1}
	closed := chan bool{cap: 1}
	pool.try_submit(fn [release, finished] (mut ctx context.Context) ! {
		_ = ctx
		_ := <-release
		finished <- true
	})!

	submit_ready := pool.submit_ready
	close_thread := spawn fn [mut pool, closed, finished] () {
		pool.close() or {
			closed <- false
			return
		}
		closed <- finished.len == 1
	}()
	// Closing admission wakes submitters before waiting for accepted jobs.
	select {
		_ := <-submit_ready {
		}
		pool_test_signal_timeout() {
			assert false, 'pool did not close admission'
		}
	}
	assert submit_ready.closed
	assert closed.len == 0, 'pool close returned before accepted job completed'
	release <- true
	select {
		ok := <-closed {
			assert ok
		}
		1 * time.second {
			assert false, 'pool close did not return after accepted job completed'
		}
	}
	close_thread.wait()
}

fn test_pool_first_error_is_propagated() {
	mut pool := new_pool(workers: 1, queue_size: 2)!
	started := chan bool{cap: 1}
	release := chan bool{cap: 1}
	pool.try_submit(fn [started, release] (mut ctx context.Context) ! {
		_ = ctx
		started <- true
		_ := <-release
		return error('first pool failure')
	})!
	wait_for_bool_signal(started, 'first pool failure job did not start')
	pool.try_submit(fn (mut ctx context.Context) ! {
		_ = ctx
		return error('second pool failure')
	})!
	release <- true
	pool.close() or {
		assert err.msg() == 'first pool failure'
		return
	}
	assert false
}

fn test_pool_error_does_not_drop_accepted_jobs() {
	mut pool := new_pool(workers: 1, queue_size: 1)!
	accepted_job_ran := chan bool{cap: 1}
	pool.try_submit(fn (mut ctx context.Context) ! {
		_ = ctx
		return error('first pool failure')
	})!
	pool.try_submit(fn [accepted_job_ran] (mut ctx context.Context) ! {
		_ = ctx
		accepted_job_ran <- true
	})!
	pool.close() or {
		assert err.msg() == 'first pool failure'
		select {
			did_run := <-accepted_job_ran {
				assert did_run
			}
			1 * time.second {
				assert false, 'accepted pool job did not run after earlier error'
			}
		}
		return
	}
	assert false
}

fn test_pool_concurrent_errors_return_one_error_and_drain_accepted_jobs() {
	error_jobs := 4
	ok_jobs := 8
	mut pool := new_pool(workers: error_jobs, queue_size: ok_jobs)!
	started := chan bool{cap: error_jobs}
	release := chan bool{cap: error_jobs}
	completed_ok := chan bool{cap: ok_jobs}
	for i in 0 .. error_jobs {
		pool.try_submit(fn [started, release, i] (mut ctx context.Context) ! {
			_ = ctx
			started <- true
			_ := <-release
			return error('pool concurrent failure ${i}')
		})!
	}
	for _ in 0 .. ok_jobs {
		pool.try_submit(fn [completed_ok] (mut ctx context.Context) ! {
			_ = ctx
			completed_ok <- true
		})!
	}
	for _ in 0 .. error_jobs {
		wait_for_bool_signal(started, 'pool error job did not start')
	}
	for _ in 0 .. error_jobs {
		release <- true
	}
	pool.close() or {
		assert err.msg().starts_with('pool concurrent failure ')
		for _ in 0 .. ok_jobs {
			wait_for_bool_signal(completed_ok, 'accepted ok pool job did not complete')
		}
		return
	}
	assert false
}

fn test_pool_close_drains_many_accepted_jobs_while_finishing() {
	mut jobs := 12
	mut workers := 3
	$if windows && (tinyc || gcc) {
		jobs = 6
		workers = 2
	}
	mut pool := new_pool(workers: workers, queue_size: jobs - workers)!
	started := chan int{cap: jobs}
	finished := chan int{cap: jobs}
	mut releases := []chan bool{cap: jobs}
	for _ in 0 .. jobs {
		releases << chan bool{cap: 1}
	}
	closed := chan bool{cap: 1}
	for i in 0 .. jobs {
		release := releases[i]
		pool.try_submit(fn [started, release, finished, i] (mut ctx context.Context) ! {
			_ = ctx
			started <- i
			_ := <-release
			finished <- i
		})!
	}
	mut active_jobs := []int{cap: workers}
	for _ in 0 .. workers {
		active_jobs << wait_for_int_signal(started, 'initial pool job did not start')
	}
	close_thread := spawn fn [mut pool, closed] () {
		pool.close() or {
			closed <- false
			return
		}
		closed <- true
	}()
	wait_until_pool_rejects_as_closed(mut pool)
	assert_no_bool_signal(closed, 'pool close returned while accepted jobs were still blocked')

	// Drain full worker waves deterministically. Each release opens exactly one
	// worker slot, so wait for the replacement job to start before the next wave.
	for _ in 0 .. (jobs / workers) - 1 {
		for job_id in active_jobs {
			releases[job_id] <- true
		}
		for _ in 0 .. workers {
			wait_for_int_signal(finished, 'accepted pool job did not finish')
		}
		active_jobs = []int{cap: workers}
		for _ in 0 .. workers {
			active_jobs << wait_for_int_signal(started, 'next pool worker wave did not start')
		}
	}
	assert_no_bool_signal(closed, 'pool close returned before the last accepted job finished')

	for job_id in active_jobs {
		releases[job_id] <- true
	}
	for _ in 0 .. workers {
		wait_for_int_signal(finished, 'last accepted pool job did not finish')
	}
	wait_for_bool_signal(closed, 'pool close did not drain accepted jobs')
	close_thread.wait()
}

fn test_pool_parent_cancellation_is_observed_by_cooperative_job() {
	parent_ctx, cancel := with_cancel()
	mut pool := new_pool_with_context(parent_ctx, workers: 1, queue_size: 1)!
	started := chan bool{cap: 1}
	pool.try_submit(fn [started] (mut ctx context.Context) ! {
		started <- true
		done := ctx.done()
		select {
			_ := <-done {
				return ctx.err()
			}
			1 * time.second {
				return error('pool job did not observe parent cancellation')
			}
		}
		return error('unreachable')
	})!
	wait_for_bool_signal(started, 'pool job did not start before parent cancellation')
	cancel()
	pool.close() or {
		assert err.msg() == 'context canceled'
		return
	}
	assert false
}

fn test_pool_non_cooperative_job_finishes_naturally_after_parent_cancel() {
	parent_ctx, cancel := with_cancel()
	mut pool := new_pool_with_context(parent_ctx, workers: 1, queue_size: 1)!
	started := chan bool{cap: 1}
	release := chan bool{cap: 1}
	finished := chan bool{cap: 1}
	pool.try_submit(fn [started, release, finished] (mut ctx context.Context) ! {
		_ = ctx
		started <- true
		_ = <-release
		finished <- true
	})!
	wait_for_bool_signal(started, 'pool job did not start before parent cancellation')
	cancel()
	release <- true
	pool.close()!
	assert <-finished
}

fn test_pool_short_stress_many_jobs() {
	jobs := 100
	mut pool := new_pool(workers: 4, queue_size: jobs)!
	done := chan int{cap: jobs}
	for i in 0 .. jobs {
		pool.try_submit(fn [done, i] (mut ctx context.Context) ! {
			_ = ctx
			done <- i
		})!
	}
	pool.close()!

	mut seen := []bool{len: jobs}
	for _ in 0 .. jobs {
		i := <-done
		assert i >= 0
		assert i < jobs
		assert !seen[i]
		seen[i] = true
	}
	for was_seen in seen {
		assert was_seen
	}
}

fn test_pool_bounded_submit_stress_waiting_submitters_are_released() {
	workers := 2
	queue_size := 2
	initial_jobs := workers + queue_size
	mut submitters := 8
	$if windows {
		submitters = initial_jobs
	}
	mut pool := new_pool(workers: workers, queue_size: queue_size)!
	started := chan bool{cap: initial_jobs}
	release := chan bool{cap: initial_jobs}
	attempting := chan bool{cap: submitters}
	accepted := chan int{cap: submitters}
	ran := chan int{cap: submitters}
	blocking_job := fn [started, release] (mut ctx context.Context) ! {
		_ = ctx
		started <- true
		_ := <-release
	}

	for _ in 0 .. initial_jobs {
		pool.try_submit(blocking_job)!
	}
	for _ in 0 .. workers {
		wait_for_bool_signal(started, 'initial pool worker did not start')
	}

	mut submit_threads := []thread{cap: submitters}
	for i in 0 .. submitters {
		submit_threads << spawn fn [mut pool, attempting, accepted, ran, i] () {
			attempting <- true
			pool.submit_with_context(context.background(), fn [ran, i] (mut ctx context.Context) ! {
				_ = ctx
				ran <- i
			}) or {
				failed_index := -1 - i
				accepted <- failed_index
				return
			}
			accepted <- i
		}()
	}
	for _ in 0 .. submitters {
		wait_for_bool_signal(attempting, 'bounded submitter did not start')
	}

	for _ in 0 .. initial_jobs {
		release <- true
	}

	mut seen_accepted := []bool{len: submitters}
	for _ in 0 .. submitters {
		i := wait_for_int_signal(accepted, 'bounded submitter was not accepted')
		assert i >= 0
		assert i < submitters
		assert !seen_accepted[i]
		seen_accepted[i] = true
	}
	mut seen_ran := []bool{len: submitters}
	for _ in 0 .. submitters {
		i := wait_for_int_signal(ran, 'accepted bounded submitter job did not run')
		assert i >= 0
		assert i < submitters
		assert !seen_ran[i]
		seen_ran[i] = true
	}

	pool.close()!
	for t in submit_threads {
		t.wait()
	}
}

fn test_pool_bounded_submit_stress_waiting_submitters_rejected_on_close() {
	workers := 2
	queue_size := 2
	initial_jobs := workers + queue_size
	mut submitters := 8
	$if windows {
		submitters = initial_jobs
	}
	mut pool := new_pool(workers: workers, queue_size: queue_size)!
	started := chan bool{cap: initial_jobs}
	release := chan bool{cap: initial_jobs}
	attempting := chan bool{cap: submitters}
	result := chan string{cap: submitters}
	ran := chan bool{cap: submitters}
	closed := chan bool{cap: 1}
	blocking_job := fn [started, release] (mut ctx context.Context) ! {
		_ = ctx
		started <- true
		_ := <-release
	}

	for _ in 0 .. initial_jobs {
		pool.try_submit(blocking_job)!
	}
	for _ in 0 .. workers {
		wait_for_bool_signal(started, 'initial pool worker did not start')
	}

	mut submit_threads := []thread{cap: submitters}
	for i in 0 .. submitters {
		submit_threads << spawn fn [mut pool, attempting, result, ran, i] () {
			attempting <- true
			pool.submit_with_context(context.background(), fn [ran] (mut ctx context.Context) ! {
				_ = ctx
				ran <- true
			}) or {
				result <- err.msg()
				return
			}
			result <- 'accepted ${i}'
		}()
	}
	for _ in 0 .. submitters {
		wait_for_bool_signal(attempting, 'bounded submitter did not start')
	}

	close_thread := spawn fn [mut pool, closed] () {
		pool.close() or {
			closed <- false
			return
		}
		closed <- true
	}()
	for _ in 0 .. submitters {
		msg := wait_for_string_signal(result, 'bounded submitter did not return after close')
		assert msg == 'async: pool is closed'
	}
	assert_no_bool_signal(ran, 'bounded submitter job ran after close started')

	for _ in 0 .. initial_jobs {
		release <- true
	}
	wait_for_bool_signal(closed, 'pool close did not finish after releasing accepted jobs')
	for t in submit_threads {
		t.wait()
	}
	close_thread.wait()
}

// Only the submitter accesses the probe. The first err check after done
// runs under the pool lock, immediately before checking capacity.
struct PoolSubmitProbe {
mut:
	parent         context.Context
	checking       chan bool
	done_requested bool
}

fn (p &PoolSubmitProbe) deadline() ?time.Time {
	return p.parent.deadline()
}

fn (p &PoolSubmitProbe) value(key context.Key) ?context.Any {
	return p.parent.value(key)
}

fn (mut p PoolSubmitProbe) done() chan int {
	p.done_requested = true
	return p.parent.done()
}

fn (mut p PoolSubmitProbe) err() IError {
	err := p.parent.err()
	if p.done_requested {
		p.done_requested = false
		p.checking <- true
	}
	return err
}

fn wait_for_blocked_submitter(mut pool Pool, checking chan bool) {
	wait_for_bool_signal(checking, 'submitter did not check capacity')
	pool.mutex.lock()
	full := pool.accepted == pool.max_jobs
	pool.mutex.unlock()
	assert full
}

fn wait_for_bool_signal(signal chan bool, message string) {
	select {
		ok := <-signal {
			assert ok
		}
		pool_test_signal_timeout() {
			assert false, message
		}
	}
}

fn wait_for_int_signal(signal chan int, message string) int {
	select {
		value := <-signal {
			return value
		}
		pool_test_signal_timeout() {
			assert false, message
		}
	}
	return 0
}

fn wait_for_string_signal(signal chan string, message string) string {
	select {
		value := <-signal {
			return value
		}
		pool_test_signal_timeout() {
			assert false, message
		}
	}
	return ''
}

fn pool_test_signal_timeout() time.Duration {
	$if windows {
		return 5 * time.second
	}
	return 1 * time.second
}

fn assert_no_bool_signal(signal chan bool, message string) {
	select {
		_ := <-signal {
			assert false, message
		}
		else {
		}
	}
}

fn wait_until_pool_rejects_as_closed(mut pool Pool) {
	probe := fn (mut ctx context.Context) ! {
		_ = ctx
	}
	for _ in 0 .. 100 {
		pool.try_submit(probe) or {
			if err.msg() == 'async: pool is closed' {
				return
			}
			assert err.msg() == 'async: pool queue is full'
			time.sleep(1 * time.millisecond)
			continue
		}
		assert false, 'pool accepted probe while backlog should be full'
	}
	assert false, 'pool close did not start'
}

fn test_every_runs_at_least_one_iteration() {
	parent_ctx, cancel := with_cancel()
	ran := chan bool{cap: 1}
	result := chan string{cap: 1}
	worker := spawn fn [parent_ctx, ran, result] () {
		every(parent_ctx, time.millisecond, fn [ran] (mut ctx context.Context) ! {
			_ = ctx
			// Extra ticks must not block the worker before it observes cancellation.
			select {
				ran <- true {
				}
				else {
				}
			}
		}) or {
			result <- err.msg()
			return
		}
		result <- 'ok'
	}()

	select {
		did_run := <-ran {
			assert did_run
		}
		1 * time.second {
			assert false, 'periodic job did not run'
		}
	}
	cancel()
	select {
		msg := <-result {
			assert msg == 'context canceled'
		}
		1 * time.second {
			assert false, 'every did not stop after cancellation'
		}
	}
	worker.wait()
}

fn test_every_stops_on_cancellation() {
	parent_ctx, cancel := with_cancel()
	entered := chan bool{cap: 1}
	result := chan string{cap: 1}
	worker := spawn fn [parent_ctx, entered, result] () {
		entered <- true
		every(parent_ctx, 1 * time.second, fn (mut ctx context.Context) ! {
			_ = ctx
		}) or {
			result <- err.msg()
			return
		}
		result <- 'ok'
	}()

	select {
		did_enter := <-entered {
			assert did_enter
		}
		1 * time.second {
			assert false, 'every worker did not start'
		}
	}
	cancel()
	select {
		msg := <-result {
			assert msg == 'context canceled'
		}
		1 * time.second {
			assert false, 'every did not stop on context cancellation'
		}
	}
	worker.wait()
}

fn test_every_returns_immediately_when_parent_is_already_canceled() {
	parent_ctx, cancel := with_cancel()
	cancel()
	every(parent_ctx, 1 * time.second, fn (mut ctx context.Context) ! {
		_ = ctx
	}) or {
		assert err.msg() == 'context canceled'
		return
	}
	assert false
}

fn test_every_returns_iteration_error() {
	parent_ctx, cancel := with_cancel()
	result := chan string{cap: 1}
	worker := spawn fn [parent_ctx, result] () {
		every(parent_ctx, time.millisecond, fn (mut ctx context.Context) ! {
			_ = ctx
			return error('periodic failed')
		}) or {
			result <- err.msg()
			return
		}
		result <- 'ok'
	}()

	select {
		msg := <-result {
			assert msg == 'periodic failed'
		}
		1 * time.second {
			assert false, 'every did not return the periodic job error'
		}
	}
	cancel()
	worker.wait()
}

fn test_every_rejects_zero_interval() {
	every(context.background(), 0 * time.millisecond, fn (mut ctx context.Context) ! {
		_ = ctx
	}) or {
		assert err.msg() == 'async: interval must be positive'
		return
	}
	assert false
}

fn test_every_rejects_negative_interval() {
	every(context.background(), -1 * time.millisecond, fn (mut ctx context.Context) ! {
		_ = ctx
	}) or {
		assert err.msg() == 'async: interval must be positive'
		return
	}
	assert false
}

fn test_every_rejects_nil_job() {
	nil_job := unsafe { JobFn(nil) }
	every(context.background(), 1 * time.second, nil_job) or {
		assert err.msg() == 'async: job function is nil'
		return
	}
	assert false
}

fn test_every_does_not_overlap_iterations() {
	parent_ctx, cancel := with_cancel()
	active := chan bool{cap: 1}
	active <- true
	entered := chan bool{cap: 2}
	release := chan bool{cap: 2}
	overlap := chan bool{cap: 1}
	result := chan string{cap: 1}
	worker := spawn fn [parent_ctx, active, entered, release, overlap, result] () {
		every(parent_ctx, time.millisecond, fn [active, entered, release, overlap] (mut ctx context.Context) ! {
			select {
				_ := <-active {
				}
				else {
					overlap <- true
					return error('periodic overlap')
				}
			}
			entered <- true
			done := ctx.done()
			select {
				_ := <-release {
				}
				_ := <-done {
					active <- true
					return ctx.err()
				}
			}
			active <- true
		}) or {
			result <- err.msg()
			return
		}
		result <- 'ok'
	}()

	wait_for_periodic_entry(entered)
	assert_no_periodic_signal(entered, 'periodic iterations overlapped while first job was still running')
	assert overlap.len == 0

	release <- true
	wait_for_periodic_entry(entered)
	cancel()
	release <- true
	select {
		msg := <-result {
			assert msg == 'context canceled'
		}
		1 * time.second {
			assert false, 'every did not stop after non-overlap test cancellation'
		}
	}
	worker.wait()
}

fn test_start_every_rejects_invalid_interval() {
	start_every(context.background(), 0 * time.millisecond, fn (mut ctx context.Context) ! {
		_ = ctx
	}) or {
		assert err.msg() == 'async: interval must be positive'
		return
	}
	assert false
}

fn test_start_every_rejects_negative_interval() {
	start_every(context.background(), -1 * time.millisecond, fn (mut ctx context.Context) ! {
		_ = ctx
	}) or {
		assert err.msg() == 'async: interval must be positive'
		return
	}
	assert false
}

fn test_start_every_rejects_nil_job() {
	nil_job := unsafe { JobFn(nil) }
	start_every(context.background(), 1 * time.second, nil_job) or {
		assert err.msg() == 'async: job function is nil'
		return
	}
	assert false
}

fn test_start_every_returns_immediately_when_parent_is_already_canceled() {
	parent_ctx, cancel := with_cancel()
	cancel()
	start_every(parent_ctx, 1 * time.second, fn (mut ctx context.Context) ! {
		_ = ctx
	}) or {
		assert err.msg() == 'context canceled'
		return
	}
	assert false
}

fn test_periodic_handle_stop_before_first_iteration() {
	ran := chan bool{cap: 1}
	mut handle := start_every(context.background(), 1 * time.second, fn [ran] (mut ctx context.Context) ! {
		_ = ctx
		ran <- true
	})!
	handle.stop()
	handle.wait()!
	select {
		_ := <-ran {
			assert false, 'periodic handle ran before first interval after stop'
		}
		else {
		}
	}
}

fn test_periodic_handle_stop_between_ticks() {
	ticks := chan bool{cap: 1}
	mut handle := start_every(context.background(), time.millisecond, fn [ticks] (mut ctx context.Context) ! {
		_ = ctx
		// A blocking send would stall the loop, and so wait(), once ticks queue up.
		select {
			ticks <- true {
			}
			else {
			}
		}
	})!
	wait_for_periodic_entry(ticks)
	handle.stop()
	handle.wait()!
	// A tick may land between reading the first one and stop(); only later ones count.
	select {
		_ := <-ticks {
		}
		else {
		}
	}
	assert_no_periodic_signal(ticks, 'periodic handle ticked again after stop and wait')
}

fn test_periodic_handle_stop_during_long_job_waits_for_job_to_return() {
	entered := chan bool{cap: 1}
	release := chan bool{cap: 1}
	finished := chan bool{cap: 1}
	waited := chan bool{cap: 1}
	mut handle := start_every(context.background(), time.millisecond, fn [entered, release, finished] (mut ctx context.Context) ! {
		_ = ctx
		entered <- true
		_ := <-release
		finished <- true
	})!
	wait_for_periodic_entry(entered)
	handle.stop()

	wait_thread := spawn fn [mut handle, waited, finished] () {
		handle.wait() or {
			waited <- false
			return
		}
		waited <- finished.len == 1
	}()
	assert_no_periodic_signal(waited, 'periodic handle wait returned before long job completed')
	release <- true
	wait_for_periodic_entry(waited)
	wait_thread.wait()
}

fn test_periodic_handle_wait_returns_job_error() {
	mut handle := start_every(context.background(), time.millisecond, fn (mut ctx context.Context) ! {
		_ = ctx
		return error('periodic handle failed')
	})!
	handle.wait() or {
		assert err.msg() == 'periodic handle failed'
		return
	}
	assert false
}

fn test_periodic_handle_wait_returns_job_context_canceled_error_after_stop() {
	entered := chan bool{cap: 1}
	release := chan bool{cap: 1}
	mut handle := start_every(context.background(), time.millisecond, fn [entered, release] (mut ctx context.Context) ! {
		_ = ctx
		entered <- true
		_ := <-release
		return error('context canceled')
	})!
	wait_for_periodic_entry(entered)
	handle.stop()
	release <- true
	handle.wait() or {
		assert err.msg() == 'context canceled'
		return
	}
	assert false, 'job-returned context canceled error was treated as normal stop'
}

fn test_periodic_handle_wait_returns_parent_cancellation() {
	parent_ctx, cancel := with_cancel()
	mut handle := start_every(parent_ctx, 1 * time.second, fn (mut ctx context.Context) ! {
		_ = ctx
	})!
	cancel()
	handle.wait() or {
		assert err.msg() == 'context canceled'
		return
	}
	assert false
}

fn test_periodic_handle_stop_after_parent_cancel_keeps_parent_error() {
	parent_ctx, cancel := with_cancel()
	mut handle := start_every(parent_ctx, 1 * time.second, fn (mut ctx context.Context) ! {
		_ = ctx
	})!
	cancel()
	handle.stop()
	handle.wait() or {
		assert err.msg() == 'context canceled'
		return
	}
	assert false
}

fn test_periodic_handle_does_not_overlap_iterations() {
	active := chan bool{cap: 1}
	active <- true
	entered := chan bool{cap: 2}
	release := chan bool{cap: 2}
	overlap := chan bool{cap: 1}
	mut handle := start_every(context.background(), time.millisecond, fn [active, entered, release, overlap] (mut ctx context.Context) ! {
		select {
			_ := <-active {
			}
			else {
				overlap <- true
				return error('periodic handle overlap')
			}
		}
		entered <- true
		_ = ctx
		_ := <-release
		active <- true
	})!

	wait_for_periodic_entry(entered)
	assert_no_periodic_signal(entered,
		'periodic handle iterations overlapped while first job was still running')
	assert overlap.len == 0

	release <- true
	wait_for_periodic_entry(entered)
	handle.stop()
	release <- true
	handle.wait()!
	assert entered.len == 0, 'periodic handle started another iteration after stop'
}

fn test_periodic_handle_double_stop_and_wait() {
	mut handle := start_every(context.background(), 1 * time.second, fn (mut ctx context.Context) ! {
		_ = ctx
	})!
	handle.stop()
	handle.stop()
	handle.wait()!
	handle.wait() or {
		assert err.msg() == 'async: periodic wait was already called'
		return
	}
	assert false
}

fn wait_for_periodic_entry(entered chan bool) {
	select {
		did_enter := <-entered {
			assert did_enter
		}
		1 * time.second {
			assert false, 'periodic job did not enter'
		}
	}
}

// Observe ten intervals of the 1 ms periodic jobs before releasing them or ending the test.
fn assert_no_periodic_signal(signal chan bool, message string) {
	select {
		_ := <-signal {
			assert false, message
		}
		10 * time.millisecond {
		}
	}
}
