module async

import context

// The tests below rely on combinators joining every child before returning:
// after a call returns, a buffered channel written by a canceled sibling can
// be read without a timeout.

fn test_race_returns_first_result_and_joins_siblings() {
	observed := chan bool{cap: 1}
	tasks := [
		TaskFn[string](fn [observed] (mut ctx context.Context) !string {
			_ := <-ctx.done()
			observed <- true
			return error('canceled sibling')
		})
		TaskFn[string](fn [observed] (mut ctx context.Context) !string {
			_ = ctx
			return 'fast'
		})
	]
	got := race(tasks)!
	assert got == 'fast'
	seen := <-observed
	assert seen
}

fn test_race_returns_first_error() {
	observed := chan bool{cap: 1}
	tasks := [
		TaskFn[int](fn [observed] (mut ctx context.Context) !int {
			_ = ctx
			return error('boom')
		})
		TaskFn[int](fn [observed] (mut ctx context.Context) !int {
			_ := <-ctx.done()
			observed <- true
			return error('canceled sibling')
		})
	]
	race(tasks) or {
		assert err.msg() == 'boom'
		seen := <-observed
		assert seen
		return
	}
	assert false
}

fn test_race_rejects_empty_and_nil() {
	race([]TaskFn[int]{}) or {
		assert err.msg() == 'async: no tasks to run'
		return
	}
	assert false
	nil_task := unsafe { TaskFn[int](nil) }
	race([nil_task]) or {
		assert err.msg() == 'async: job function is nil'
		return
	}
	assert false
}

fn test_race_ok_returns_first_success_and_joins_siblings() {
	observed := chan bool{cap: 1}
	tasks := [
		TaskFn[int](fn [observed] (mut ctx context.Context) !int {
			_ := <-ctx.done()
			observed <- true
			return error('canceled sibling')
		})
		TaskFn[int](fn (mut ctx context.Context) !int {
			_ = ctx
			return 7
		})
	]
	assert race_ok(tasks)! == 7
	seen := <-observed
	assert seen
}

fn test_race_ok_all_fail_returns_error() {
	tasks := [
		TaskFn[int](fn (mut ctx context.Context) !int {
			_ = ctx
			return error('only error')
		}),
	]
	race_ok(tasks) or {
		assert err.msg() == 'only error'
		return
	}
	assert false
}

fn test_all_preserves_submission_order() {
	tasks := [
		TaskFn[int](fn (mut ctx context.Context) !int {
			_ = ctx
			return 10
		})
		TaskFn[int](fn (mut ctx context.Context) !int {
			_ = ctx
			return 20
		})
		TaskFn[int](fn (mut ctx context.Context) !int {
			_ = ctx
			return 30
		})
	]
	assert all(tasks)! == [10, 20, 30]
}

fn test_all_empty_is_empty() {
	tasks := []TaskFn[int]{}
	values := all(tasks)!
	assert values.len == 0
}

fn test_all_cancels_siblings_and_returns_root_error() {
	observed := chan bool{cap: 1}
	tasks := [
		TaskFn[int](fn [observed] (mut ctx context.Context) !int {
			_ = ctx
			return error('root cause')
		})
		TaskFn[int](fn [observed] (mut ctx context.Context) !int {
			_ := <-ctx.done()
			observed <- true
			return error('canceled sibling')
		})
	]
	all(tasks) or {
		assert err.msg() == 'root cause'
		seen := <-observed
		assert seen
		return
	}
	assert false
}

fn test_par_map_preserves_order() {
	items := [1, 2, 3, 4, 5, 6, 7]
	values := par_map(items, 3, fn (mut ctx context.Context, x int) !int {
		_ = ctx
		return x * 2
	})!
	assert values == [2, 4, 6, 8, 10, 12, 14]
}

fn test_par_map_empty() {
	values := par_map([]int{}, 4, fn (mut ctx context.Context, x int) !int {
		_ = ctx
		return x
	})!
	assert values.len == 0
}

fn test_par_map_rejects_invalid_arguments() {
	par_map([1], 0, fn (mut ctx context.Context, x int) !int {
		_ = ctx
		return x
	}) or {
		assert err.msg() == 'async: worker count must be positive'
		return
	}
	assert false
}

fn test_par_map_bounded_parallelism() {
	workers := 3
	slots := chan int{cap: workers}
	over := chan bool{cap: 100}
	items := []int{len: 30, init: index}
	values := par_map(items, workers, fn [slots, over] (mut ctx context.Context, x int) !int {
		_ = ctx
		select {
			slots <- x {
			}
			else {
				over <- true
			}
		}
		defer {
			_ := <-slots
		}
		return x
	})!
	assert values == items
	select {
		_ := <-over {
			assert false, 'more than ${workers} concurrent calls'
		}
		else {
		}
	}
}

fn test_par_map_returns_error() {
	par_map([1, 2, 3, 4], 2, fn (mut ctx context.Context, x int) !int {
		_ = ctx
		if x == 2 {
			return error('bad item ${x}')
		}
		return x
	}) or {
		assert err.msg() == 'bad item 2'
		return
	}
	assert false
}

fn test_par_map_parent_already_canceled() {
	mut ctx, cancel := with_cancel()
	cancel()
	called := chan bool{cap: 1}
	par_map_with_context(ctx, [1, 2], 2, fn [called] (mut ctx context.Context, x int) !int {
		_ = ctx
		called <- true
		return x
	}) or {
		assert err.msg() == 'context canceled'
		select {
			_ := <-called {
				assert false, 'f must not be called when the parent is already canceled'
			}
			else {
			}
		}
		return
	}
	assert false
}

fn test_par_for_chunks_mut_mutates_every_element_once() {
	mut data := []int{len: 100, init: index}
	lens := chan int{cap: 100}
	par_for_chunks_mut(context.background(), data, 4, fn [lens] (mut ctx context.Context, mut chunk []int) ! {
		_ = ctx
		lens <- chunk.len
		for i in 0 .. chunk.len {
			chunk[i] = chunk[i] * 2
		}
	})!
	for i in 0 .. data.len {
		assert data[i] == i * 2, 'element ${i} mutated ${data[i]}'
	}
	mut total := 0
	for _ in 0 .. 4 {
		total += <-lens
	}
	assert total == data.len
}

fn test_par_for_chunks_mut_empty() {
	called := chan bool{cap: 1}
	par_for_chunks_mut(context.background(), []int{}, 4, fn [called] (mut ctx context.Context, mut chunk []int) ! {
		_ = ctx
		called <- true
	})!
	select {
		_ := <-called {
			assert false, 'f must not be called for empty data'
		}
		else {
		}
	}
}

fn test_par_for_chunks_mut_rejects_invalid_arguments() {
	par_for_chunks_mut(context.background(), [1], 0, fn (mut ctx context.Context, mut chunk []int) ! {
		_ = ctx
	}) or {
		assert err.msg() == 'async: worker count must be positive'
		return
	}
	assert false
}

fn test_par_for_chunks_mut_returns_error() {
	mut data := []int{len: 8, init: 1}
	par_for_chunks_mut(context.background(), data, 2, fn (mut ctx context.Context, mut chunk []int) ! {
		_ = ctx
		return error('chunk failed')
	}) or {
		assert err.msg() == 'chunk failed'
		return
	}
	assert false
}
