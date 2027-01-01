module async

import context
import sync
import time

fn combinator_signal_timeout() time.Duration {
	$if windows {
		return 5 * time.second
	}
	return 1 * time.second
}

fn wait_for_combinator_bool(signal chan bool, message string) {
	select {
		ok := <-signal {
			assert ok
		}
		combinator_signal_timeout() {
			assert false, message
		}
	}
}

fn test_race_returns_first_completed_result() {
	loser_observed := chan bool{cap: 1}
	value := race[int](fn (mut ctx context.Context) !int {
		_ = ctx
		return 7
	}, fn [loser_observed] (mut ctx context.Context) !int {
		done := ctx.done()
		mut observed := false
		select {
			_ := <-done {
				observed = true
			}
			combinator_signal_timeout() {
			}
		}
		loser_observed <- observed
		return ctx.err()
	})!
	assert value == 7
	wait_for_combinator_bool(loser_observed, 'race did not cancel the losing sibling')
}

fn test_race_returns_first_completed_error() {
	loser_observed := chan bool{cap: 1}
	race[int](fn (mut ctx context.Context) !int {
		_ = ctx
		return error('race winner failed')
	}, fn [loser_observed] (mut ctx context.Context) !int {
		done := ctx.done()
		mut observed := false
		select {
			_ := <-done {
				observed = true
			}
			combinator_signal_timeout() {
			}
		}
		loser_observed <- observed
		return ctx.err()
	}) or {
		assert err.msg() == 'race winner failed'
		wait_for_combinator_bool(loser_observed, 'race did not cancel the losing sibling')
		return
	}
	assert false
}

fn test_race_joins_every_child_before_returning() {
	loser_started := chan bool{cap: 1}
	loser_release := chan bool{cap: 1}
	result := chan int{cap: 1}
	runner := spawn fn [loser_started, loser_release, result] () {
		value := race[int](fn (mut ctx context.Context) !int {
			_ = ctx
			return 5
		}, fn [loser_started, loser_release] (mut ctx context.Context) !int {
			_ = ctx
			loser_started <- true
			_ := <-loser_release
			return 0
		}) or {
			result <- -1
			return
		}
		result <- value
	}()
	wait_for_combinator_bool(loser_started, 'losing task did not start')
	// The winner already finished, but race must still be joining the loser.
	assert result.len == 0
	loser_release <- true
	select {
		value := <-result {
			assert value == 5
		}
		combinator_signal_timeout() {
			assert false, 'race did not return after all children finished'
		}
	}
	runner.wait()
}

fn test_race_single_task() {
	value := race[int](fn (mut ctx context.Context) !int {
		_ = ctx
		return 3
	})!
	assert value == 3
}

fn test_race_rejects_no_tasks() {
	race[int]() or {
		assert err.msg() == 'async: task list is empty'
		return
	}
	assert false
}

fn test_race_rejects_nil_task() {
	nil_task := unsafe { TaskFn[int](nil) }
	race[int](nil_task) or {
		assert err.msg() == 'async: job function is nil'
		return
	}
	assert false
}

fn test_race_with_context_returns_parent_error_without_running_tasks() {
	parent_ctx, cancel := with_cancel()
	cancel()
	ran := chan bool{cap: 1}
	race_with_context[int](parent_ctx, fn [ran] (mut ctx context.Context) !int {
		_ = ctx
		ran <- true
		return 1
	}) or {
		assert err.msg() == 'context canceled'
		select {
			_ := <-ran {
				assert false, 'race ran a task with an already canceled parent'
			}
			else {
			}
		}
		return
	}
	assert false
}

fn test_race_ok_skips_error_and_returns_first_success() {
	first_failed := chan bool{cap: 1}
	value := race_ok[int](fn [first_failed] (mut ctx context.Context) !int {
		_ = ctx
		first_failed <- true
		return error('first attempt failed')
	}, fn [first_failed] (mut ctx context.Context) !int {
		_ = ctx
		_ := <-first_failed
		return 8
	})!
	assert value == 8
}

fn test_race_ok_all_failed_returns_first_error() {
	first_failed := chan bool{cap: 1}
	race_ok[int](fn [first_failed] (mut ctx context.Context) !int {
		_ = ctx
		first_failed <- true
		return error('first race_ok failure')
	}, fn [first_failed] (mut ctx context.Context) !int {
		_ = ctx
		_ := <-first_failed
		return error('second race_ok failure')
	}) or {
		assert err.msg() == 'first race_ok failure'
		return
	}
	assert false
}

fn test_race_ok_cancels_siblings_on_success() {
	loser_observed := chan bool{cap: 1}
	value := race_ok[int](fn (mut ctx context.Context) !int {
		_ = ctx
		return 11
	}, fn [loser_observed] (mut ctx context.Context) !int {
		done := ctx.done()
		mut observed := false
		select {
			_ := <-done {
				observed = true
			}
			combinator_signal_timeout() {
			}
		}
		loser_observed <- observed
		return ctx.err()
	})!
	assert value == 11
	wait_for_combinator_bool(loser_observed, 'race_ok did not cancel siblings after success')
}

fn test_race_ok_rejects_no_tasks() {
	race_ok[int]() or {
		assert err.msg() == 'async: task list is empty'
		return
	}
	assert false
}

fn test_all_returns_results_in_submission_order() {
	finished1 := chan bool{cap: 1}
	finished2 := chan bool{cap: 1}
	finished3 := chan bool{cap: 1}
	// Each task finishes only after the next one, so completion order is
	// 3, 2, 1, 0 while all() must return submission order 0, 1, 2, 3.
	values := all[int](fn [finished1] (mut ctx context.Context) !int {
		_ = ctx
		_ := <-finished1
		return 0
	}, fn [finished2, finished1] (mut ctx context.Context) !int {
		_ = ctx
		_ := <-finished2
		finished1 <- true
		return 10
	}, fn [finished3, finished2] (mut ctx context.Context) !int {
		_ = ctx
		_ := <-finished3
		finished2 <- true
		return 20
	}, fn [finished3] (mut ctx context.Context) !int {
		_ = ctx
		finished3 <- true
		return 30
	})!
	assert values == [0, 10, 20, 30]
}

fn test_all_first_error_cancels_siblings_and_joins() {
	sibling_observed := chan bool{cap: 1}
	sibling_release := chan bool{cap: 1}
	result := chan string{cap: 1}
	runner := spawn fn [sibling_observed, sibling_release, result] () {
		all[int](fn (mut ctx context.Context) !int {
			_ = ctx
			return error('all failure')
		}, fn [sibling_observed, sibling_release] (mut ctx context.Context) !int {
			done := ctx.done()
			mut observed := false
			select {
				_ := <-done {
					observed = true
				}
				combinator_signal_timeout() {
				}
			}
			sibling_observed <- observed
			_ := <-sibling_release
			return 0
		}) or {
			result <- err.msg()
			return
		}
		result <- 'ok'
	}()
	wait_for_combinator_bool(sibling_observed, 'all did not cancel siblings after an error')
	// The sibling is still blocked, so all() must still be joining it.
	assert result.len == 0
	sibling_release <- true
	select {
		msg := <-result {
			assert msg == 'all failure'
		}
		combinator_signal_timeout() {
			assert false, 'all did not return after joining every child'
		}
	}
	runner.wait()
}

fn test_all_empty_returns_empty() {
	values := all[int]()!
	assert values.len == 0
}

fn test_all_rejects_nil_task() {
	nil_task := unsafe { TaskFn[int](nil) }
	all[int](nil_task) or {
		assert err.msg() == 'async: job function is nil'
		return
	}
	assert false
}

fn test_all_with_context_returns_parent_error_without_running_tasks() {
	parent_ctx, cancel := with_cancel()
	cancel()
	ran := chan bool{cap: 1}
	all_with_context[int](parent_ctx, fn [ran] (mut ctx context.Context) !int {
		_ = ctx
		ran <- true
		return 1
	}) or {
		assert err.msg() == 'context canceled'
		select {
			_ := <-ran {
				assert false, 'all ran a task with an already canceled parent'
			}
			else {
			}
		}
		return
	}
	assert false
}

fn test_all_with_context_empty_and_canceled_parent_returns_parent_error() {
	parent_ctx, cancel := with_cancel()
	cancel()
	all_with_context[int](parent_ctx) or {
		assert err.msg() == 'context canceled'
		return
	}
	assert false
}

fn test_par_map_preserves_order() {
	items := [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
	values := par_map[int, int](items, 3, fn (mut ctx context.Context, item int) !int {
		_ = ctx
		return item * 2
	})!
	assert values == [0, 2, 4, 6, 8, 10, 12, 14, 16, 18]
}

@[heap]
struct ParallelismProbe {
mut:
	mutex  &sync.Mutex = sync.new_mutex()
	active int
	peak   int
}

fn (mut p ParallelismProbe) enter() {
	p.mutex.lock()
	p.active++
	if p.active > p.peak {
		p.peak = p.active
	}
	p.mutex.unlock()
}

fn (mut p ParallelismProbe) leave() {
	p.mutex.lock()
	p.active--
	p.mutex.unlock()
}

fn (mut p ParallelismProbe) peak_count() int {
	p.mutex.lock()
	peak := p.peak
	p.mutex.unlock()
	return peak
}

fn test_par_map_bounds_parallelism() {
	workers := 2
	items := [0, 1, 2, 3, 4, 5, 6, 7]
	started := chan bool{cap: items.len}
	release := chan bool{cap: items.len}
	mut probe := &ParallelismProbe{}
	helper := spawn fn [started, release, items] () {
		for _ in 0 .. 2 {
			select {
				_ := <-started {
				}
				combinator_signal_timeout() {
					return
				}
			}
		}
		for _ in 0 .. items.len {
			release <- true
		}
	}()
	values := par_map[int, int](items, workers, fn [started, release, mut probe] (mut ctx context.Context, item int) !int {
		_ = ctx
		probe.enter()
		started <- true
		_ := <-release
		probe.leave()
		return item
	})!
	helper.wait()
	assert values == items
	assert probe.peak_count() == workers
}

fn test_par_map_first_error_cancels_and_joins() {
	started := chan bool{cap: 1}
	observed := chan bool{cap: 2}
	items := [0, 1, 2]
	par_map[int, int](items, 2, fn [started, observed] (mut ctx context.Context, item int) !int {
		if item == 0 {
			wait_for_combinator_bool(started, 'par_map sibling never started')
			return error('par_map item failed')
		}
		if item == 2 {
			observed <- false
			return error('queued work started after cancellation')
		}
		started <- true
		done := ctx.done()
		select {
			_ := <-done {
				observed <- true
				return ctx.err()
			}
			combinator_signal_timeout() {
			}
		}
		return error('par_map sibling was not canceled')
	}) or {
		assert err.msg() == 'par_map item failed'
		assert observed.len == 1
		assert <-observed
		return
	}
	assert false, 'par_map returned values after a failing item'
}

fn test_par_map_does_not_start_another_item_after_parent_cancellation() {
	parent, cancel := with_cancel()
	ran := chan int{cap: 2}
	par_map_with_context[int, int](parent, [0, 1], 1, fn [cancel, ran] (mut ctx context.Context, item int) !int {
		_ = ctx
		ran <- item
		cancel()
		return item
	}) or {
		assert err.msg() == 'context canceled'
		assert ran.len == 1
		assert <-ran == 0
		return
	}
	assert false, 'par_map ignored cancellation'
}

fn test_chunk_boundary_large_input() {
	assert chunk_boundary(20 * 1024 * 1024, 128, 127) == 20_807_680
	assert chunk_boundary(max_int, 128, 128) == max_int
	assert chunk_boundary(17, 4, 3) == 12
}

fn test_par_map_rejects_invalid_workers() {
	par_map[int, int]([1], 0, fn (mut ctx context.Context, item int) !int {
		_ = ctx
		return item
	}) or {
		assert err.msg() == 'async: worker count must be positive'
		return
	}
	assert false
}

fn test_par_map_rejects_nil_function() {
	mut f := fn (mut ctx context.Context, item int) !int {
		_ = ctx
		return item
	}
	f = unsafe { nil }
	par_map[int, int]([1], 1, f) or {
		assert err.msg() == 'async: job function is nil'
		return
	}
	assert false
}

fn test_par_map_empty_items() {
	values := par_map[int, int]([]int{}, 2, fn (mut ctx context.Context, item int) !int {
		_ = ctx
		return item
	})!
	assert values.len == 0
}

fn test_par_map_with_context_returns_parent_error_without_running_workers() {
	parent_ctx, cancel := with_cancel()
	cancel()
	ran := chan bool{cap: 1}
	par_map_with_context[int, int](parent_ctx, [1], 1, fn [ran] (mut ctx context.Context, item int) !int {
		_ = ctx
		ran <- true
		return item
	}) or {
		assert err.msg() == 'context canceled'
		select {
			_ := <-ran {
				assert false, 'par_map ran a worker with an already canceled parent'
			}
			else {
			}
		}
		return
	}
	assert false
}

fn test_par_for_chunks_mut_visits_every_element_once() {
	mut items := []int{len: 100, init: index}
	sizes := chan int{cap: 4}
	par_for_chunks_mut[int](mut items, 4, fn [sizes] (mut chunk []int, start int) ! {
		sizes <- chunk.len
		for i in 0 .. chunk.len {
			chunk[i] = chunk[i] + 1_000_000
		}
		_ = start
	})!
	for i, item in items {
		assert item == i + 1_000_000
	}
	mut total := 0
	mut smallest := 1000
	mut largest := 0
	for _ in 0 .. 4 {
		size := <-sizes
		total += size
		if size < smallest {
			smallest = size
		}
		if size > largest {
			largest = size
		}
	}
	assert total == items.len
	assert largest - smallest <= 1
}

fn test_par_for_chunks_mut_more_workers_than_items() {
	mut items := [1, 2, 3]
	par_for_chunks_mut[int](mut items, 16, fn (mut chunk []int, start int) ! {
		for i in 0 .. chunk.len {
			chunk[i] = chunk[i] * 10
		}
		_ = start
	})!
	assert items == [10, 20, 30]
}

fn test_par_for_chunks_mut_empty_items() {
	mut items := []int{}
	par_for_chunks_mut[int](mut items, 4, fn (mut chunk []int, start int) ! {
		_ = chunk
		_ = start
	})!
	assert items.len == 0
}

fn test_par_for_chunks_mut_rejects_invalid_workers() {
	mut items := [1]
	par_for_chunks_mut[int](mut items, 0, fn (mut chunk []int, start int) ! {
		_ = chunk
		_ = start
	}) or {
		assert err.msg() == 'async: worker count must be positive'
		return
	}
	assert false
}

fn test_par_for_chunks_mut_returns_first_error_after_visiting_all_chunks() {
	mut items := []int{len: 100, init: index}
	par_for_chunks_mut[int](mut items, 4, fn (mut chunk []int, start int) ! {
		if start == 0 {
			return error('chunk failed')
		}
		for i in 0 .. chunk.len {
			chunk[i] = -1
		}
	}) or {
		assert err.msg() == 'chunk failed'
		// Chunk 0 is [0, 25); it failed without mutating.
		for i in 0 .. 25 {
			assert items[i] == i
		}
		for i in 25 .. items.len {
			assert items[i] == -1
		}
		return
	}
	assert false
}
