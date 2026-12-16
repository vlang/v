module sync

import time

fn start_phaser_waiter(mut p Phaser) !chan u64 {
	ready := chan bool{cap: 1}
	done := chan u64{cap: 1}
	spawn fn [mut p, ready, done] () {
		ready <- true
		done <- p.arrive_and_wait()
	}()
	sw := time.new_stopwatch()
	select {
		_ := <-ready {
		}
		5 * time.second {
			return error('phaser waiter did not start')
		}
	}
	// The worker may still be acquiring the phaser mutex after signalling readiness.
	for {
		p.mutex.lock()
		arrived := p.arrived
		phase := p.phase
		p.mutex.unlock()
		assert phase == 0, 'phase advanced before every remaining party arrived'
		if arrived == 1 {
			return done
		}
		assert sw.elapsed() < 5 * time.second, 'arrival did not reach the barrier'
		time.sleep(time.millisecond)
	}
}

fn test_phaser_deregister_does_not_double_count_arrival() {
	mut p := new_phaser()
	for _ in 0 .. 3 {
		p.register()
	}
	assert p.arrive_and_deregister() == 0
	assert p.phase_number() == 0
	done := start_phaser_waiter(mut p)!
	assert p.arrive_and_wait() == 0
	assert <-done == 0
	assert p.phase_number() == 1
	// Both remaining parties leave the next phase; an empty deregistration is a no-op.
	assert p.arrive_and_deregister() == 1
	assert p.phase_number() == 1
	assert p.arrive_and_deregister() == 1
	assert p.phase_number() == 2
	assert p.arrive_and_deregister() == 2
	assert p.phase_number() == 2
}

fn test_phaser_deregister_releases_already_arrived_party() {
	mut p := new_phaser()
	for _ in 0 .. 3 {
		p.register()
	}
	done := start_phaser_waiter(mut p)!
	assert p.arrive_and_deregister() == 0
	assert p.phase_number() == 0
	assert p.arrive_and_deregister() == 0
	assert <-done == 0
	assert p.phase_number() == 1
}

fn test_taskgroup_normal_completion() {
	mut group := new_task_group[int]()
	for i in 0 .. 5 {
		id := i
		group.spawn(fn [id] () !int {
			return id * 2
		}) or { panic('spawn failed: ${err}') }
	}
	results := group.wait() or { panic('wait failed: ${err}') }
	assert results == [0, 2, 4, 6, 8]
}

// Wait for a queued result without draining it as group.wait() would.
fn wait_for_task_outcome(group &TaskGroup[int]) {
	watch := time.new_stopwatch()
	for group.outcomes.len == 0 {
		if watch.elapsed() >= time.second {
			panic('task did not queue its result')
		}
		time.sleep(time.millisecond)
	}
}

fn wait_for_task_cancellation(ctx TaskContext) {
	watch := time.new_stopwatch()
	for !ctx.is_cancelled() && watch.elapsed() < time.second {
		time.sleep(time.millisecond)
	}
}

fn test_taskgroup_result_order() {
	n := 5
	release := chan bool{}
	mut group := new_task_group[int]()
	for i in 0 .. n {
		id := i
		// Only the last task can queue a result before release.
		group.spawn(fn [id, n, release] () !int {
			if id != n - 1 {
				_ := <-release or { false }
			}
			return id * 10
		}) or { panic('spawn failed: ${err}') }
	}
	wait_for_task_outcome(group)
	release.close()
	results := group.wait() or { panic('wait failed: ${err}') }
	assert results == [0, 10, 20, 30, 40]
}

fn test_taskgroup_early_failure() {
	mut group := new_task_group[int]()
	shared_ctx := group.context()
	for i in 0 .. 4 {
		id := i
		group.spawn(fn [id, shared_ctx] () !int {
			if id == 0 {
				return error('boom')
			}
			wait_for_task_cancellation(shared_ctx)
			shared_ctx.check_cancelled()!
			return id
		}) or { panic('spawn failed: ${err}') }
	}
	group.wait() or {
		assert err.msg() == 'boom'
		return
	}
	assert false, 'wait must return the first task error'
}

fn test_taskgroup_cancellation() {
	mut group := new_task_group[int]()
	ctx := group.context()
	started := chan bool{cap: 3}
	for i in 0 .. 3 {
		id := i
		group.spawn(fn [id, ctx, started] () !int {
			started <- true
			wait_for_task_cancellation(ctx)
			ctx.check_cancelled()!
			return id
		}) or { panic('spawn failed: ${err}') }
	}
	for _ in 0 .. 3 {
		select {
			_ := <-started {
			}
			time.second {
				panic('task did not start')
			}
		}
	}
	group.cancel()
	assert ctx.is_cancelled()
	group.wait() or {
		assert err.msg() == 'sync: task cancelled'
		return
	}
	assert false, 'wait must fail after cancel'
}

fn test_taskgroup_repeated_use() {
	for round in 0 .. 3 {
		base := round * 10
		mut group := new_task_group[int]()
		for i in 0 .. 2 {
			id := base + i
			group.spawn(fn [id] () !int {
				return id
			}) or { panic('spawn failed: ${err}') }
		}
		results := group.wait() or { panic('wait failed: ${err}') }
		assert results == [base, base + 1]
	}
}

fn test_taskgroup_spawn_after_wait() {
	mut group := new_task_group[int]()
	results := group.wait() or { panic('empty wait failed: ${err}') }
	assert results.len == 0
	group.spawn(fn () !int {
		return 1
	}) or {
		assert err.msg() == 'sync: TaskGroup spawn after wait'
		return
	}
	assert false, 'spawn after wait must fail'
}

fn test_taskgroup_double_wait() {
	mut group := new_task_group[int]()
	group.spawn(fn () !int {
		return 1
	}) or { panic('spawn failed: ${err}') }
	first := group.wait() or { panic('first wait failed: ${err}') }
	assert first == [1]
	group.wait() or {
		assert err.msg() == 'sync: TaskGroup wait called twice'
		return
	}
	assert false, 'second wait must fail'
}

fn test_taskgroup_nil_job() {
	mut group := new_task_group[int]()
	group.spawn(unsafe { nil }) or {
		assert err.msg() == 'sync: TaskGroup nil job'
		return
	}
	assert false, 'spawning a nil job must fail'
}

fn test_taskgroup_failure_cancels_before_wait_when_channel_full() {
	mut group := new_task_group[int]()
	ctx := group.context()
	group.spawn(fn () !int {
		return 1
	}) or { panic('spawn failed: ${err}') }
	// Let the success fill the capacity-one outcomes channel.
	wait_for_task_outcome(group)
	group.spawn(fn () !int {
		return error('boom')
	}) or { panic('spawn failed: ${err}') }
	// A send before note_error would block on the full channel here.
	wait_for_task_cancellation(ctx)
	assert ctx.is_cancelled(), 'first error must cancel before wait drains outcomes'
	group.wait() or {
		assert err.msg() == 'boom'
		return
	}
	assert false, 'wait must return the first task error'
}

fn test_with_task_group_returns_ordered_results_after_early_body_return() {
	finished := chan int{cap: 4}
	results := with_task_group[int](fn [finished] (mut group TaskGroup[int]) ! {
		for i in 0 .. 4 {
			id := i
			group.spawn(fn [finished, id] () !int {
				defer { finished <- id }
				return id * 10
			})!
		}
		return
	}) or { panic(err) }
	assert results == [0, 10, 20, 30]
	mut completed := []int{cap: 4}
	for _ in 0 .. 4 {
		select {
			id := <-finished {
				completed << id
			}
			else {
				assert false, 'the scope returned before every child finished'
			}
		}
	}
	completed.sort()
	assert completed == [0, 1, 2, 3]
}

fn test_with_task_group_body_error_cancels_and_joins_all_children() {
	started := chan bool{cap: 4}
	finished := chan bool{cap: 4}
	with_task_group[int](fn [started, finished] (mut group TaskGroup[int]) ! {
		ctx := group.context()
		for _ in 0 .. 4 {
			group.spawn(fn [ctx, started, finished] () !int {
				started <- true
				// Bound this wait so a cancellation regression fails instead of hanging.
				wait_for_task_cancellation(ctx)
				finished <- ctx.is_cancelled()
				ctx.check_cancelled()!
				return 1
			})!
		}
		for _ in 0 .. 4 {
			_ := <-started
		}
		return error('body failed')
	}) or {
		assert err.msg() == 'body failed'
		for _ in 0 .. 4 {
			select {
				cancelled := <-finished {
					assert cancelled
				}
				else {
					assert false, 'the failed scope returned before every child finished'
				}
			}
		}
		return
	}
	assert false, 'the body error must be returned after joining the children'
}

fn test_with_task_group_child_error_cancels_siblings_and_joins() {
	finished := chan int{cap: 4}
	with_task_group[int](fn [finished] (mut group TaskGroup[int]) ! {
		ctx := group.context()
		group.spawn(fn [finished] () !int {
			defer { finished <- 0 }
			return error('child failed')
		})!
		for i in 1 .. 4 {
			id := i
			group.spawn(fn [ctx, finished, id] () !int {
				defer { finished <- id }
				wait_for_task_cancellation(ctx)
				ctx.check_cancelled()!
				return error('cancellation timed out')
			})!
		}
	}) or {
		assert err.msg() == 'child failed'
		mut completed := []int{cap: 4}
		for _ in 0 .. 4 {
			select {
				id := <-finished {
					completed << id
				}
				else {
					assert false, 'a child error returned before all children finished'
				}
			}
		}
		completed.sort()
		assert completed == [0, 1, 2, 3]
		return
	}
	assert false, 'the first child error must be returned'
}

fn test_with_task_group_rejects_explicit_wait_and_still_joins() {
	finished := chan bool{cap: 3}
	with_task_group[int](fn [finished] (mut group TaskGroup[int]) ! {
		for _ in 0 .. 3 {
			group.spawn(fn [finished] () !int {
				finished <- true
				return 1
			})!
		}
		group.wait()!
	}) or {
		assert err.msg() == 'sync: TaskGroup wait is managed by with_task_group'
		for _ in 0 .. 3 {
			select {
				done := <-finished {
					assert done
				}
				else {
					assert false, 'an explicit wait error must still join all children'
				}
			}
		}
		return
	}
	assert false, 'the helper must own the join'
}

fn test_with_task_group_empty_body() {
	results := with_task_group[int](fn (mut group TaskGroup[int]) ! {}) or {
		panic(err)
	}
	assert results.len == 0
}

fn test_with_task_group_string_results_survive_the_callback() {
	results := with_task_group[string](fn (mut group TaskGroup[string]) ! {
		for i in 0 .. 3 {
			id := i
			group.spawn(fn [id] () !string {
				return 'task ${id}'
			})!
		}
	}) or { panic(err) }
	assert results == ['task 0', 'task 1', 'task 2']
}

fn test_with_task_group_nil_body() {
	with_task_group[int](unsafe { nil }) or {
		assert err.msg() == 'sync: TaskGroup nil body'
		return
	}
	assert false, 'a nil body must return an error'
}

fn test_waitgroup_go_threads_survive_collections() {
	workers := 16
	values_per_worker := 16
	mut ready := new_barrier(workers)
	mut wg := new_waitgroup()
	results := chan bool{cap: workers}
	for worker in 0 .. workers {
		wg.go(fn [mut ready, results, worker, values_per_worker] () {
			values := []string{len: values_per_worker, init: 'worker ${worker} value ${index}'}
			// Keep heap data live in every worker when collection starts.
			ready.wait()
			// Boehm aborts if the worker that calls gc_collect is unregistered.
			gc_collect()
			mut matches := values.len == values_per_worker
			for i, value in values {
				matches = matches && value == 'worker ${worker} value ${i}'
			}
			results <- matches
		})
	}
	wg.wait()
	for _ in 0 .. workers {
		assert <-results
	}
}

fn test_sync_map_basic() {
	mut m := new_map[string, int]()
	m.store('a', 1)
	m.store('b', 2)
	v, ok := m.load('a')
	assert ok
	assert v == 1
	_, ok2 := m.load('zzz')
	assert !ok2
	assert m.has('b')
	assert m.len() == 2
}

fn test_sync_map_delete() {
	mut m := new_map[string, int]()
	m.store('a', 1)
	m.delete('a')
	assert !m.has('a')
	assert m.len() == 0
}

fn test_sync_map_clear() {
	mut m := new_map[int, int]()
	m.store(1, 10)
	m.store(2, 20)
	m.clear()
	assert m.len() == 0
}

fn test_sync_map_keys_values() {
	mut m := new_map[string, int]()
	m.store('a', 1)
	m.store('b', 2)
	ks := m.keys()
	vs := m.values()
	assert ks.len == 2
	assert vs.len == 2
}

struct MapTestValue {
	name  string
	count int
}

fn test_sync_map_missing_pointer_is_nil() {
	mut m := new_map[string, &MapTestValue]()
	missing, found := m.load('missing')
	assert !found
	assert isnil(missing)
	value := &MapTestValue{'present', 7}
	m.store('present', value)
	loaded, present := m.load('present')
	assert present
	assert loaded == value
	assert loaded.count == 7
	m.store('nil', unsafe { nil })
	nil_value, nil_present := m.load('nil')
	assert nil_present
	assert isnil(nil_value)
}

fn test_sync_map_default_and_struct_values() {
	mut m := Map[int, MapTestValue]{}
	missing, found := m.load(7)
	assert !found
	assert missing == MapTestValue{}
	m.store(7, MapTestValue{'seven', 7})
	value, present := m.load(7)
	assert present
	assert value == MapTestValue{'seven', 7}
	m.store(7, MapTestValue{'replacement', 8})
	assert m.len() == 1
	m.delete(999)
	assert m.has(7)
}

fn test_sync_map_snapshots_survive_changes() {
	mut m := new_map[int, string]()
	m.store(1, 'one')
	m.store(2, 'two')
	mut keys := m.keys()
	mut values := m.values()
	m.store(1, 'changed')
	m.delete(2)
	m.clear()
	keys.sort()
	values.sort()
	assert keys == [1, 2]
	assert values == ['one', 'two']
	assert m.keys() == []int{}
	assert m.values() == []string{}
}

fn test_sync_map_shared_between_workers() {
	m := &Map[int, int]{}
	done := chan bool{cap: 4}
	for worker in 0 .. 4 {
		spawn fn (m &Map[int, int], worker int, done chan bool) {
			for i in 0 .. 200 {
				key := worker * 200 + i
				m.store(key, key * 3)
				value, found := m.load(key)
				assert found
				assert value == key * 3
				assert m.has(key)
				if i % 2 == 0 {
					m.delete(key)
				}
				_ = m.keys()
				_ = m.values()
			}
			done <- true
		}(m, worker, done)
	}
	for _ in 0 .. 4 {
		select {
			_ := <-done {
			}
			5 * time.second {
				panic('concurrent map worker did not finish')
			}
		}
	}
	assert m.len() == 400
	for key in 0 .. 800 {
		value, found := m.load(key)
		assert found == (key % 2 == 1)
		if found {
			assert value == key * 3
		}
	}
}

fn test_sync_map_clear_during_access() {
	m := &Map[int, int]{}
	done := chan bool{cap: 2}
	spawn fn (m &Map[int, int], done chan bool) {
		for i in 0 .. 200 {
			m.store(i, i)
			value, found := m.load(i)
			if found {
				assert value == i
			}
			_ = m.keys()
			_ = m.values()
		}
		done <- true
	}(m, done)
	spawn fn (m &Map[int, int], done chan bool) {
		for _ in 0 .. 200 {
			m.clear()
			_ = m.len()
		}
		done <- true
	}(m, done)
	for _ in 0 .. 2 {
		select {
			_ := <-done {
			}
			5 * time.second {
				panic('map clear worker did not finish')
			}
		}
	}
	m.clear()
	assert m.len() == 0
	m.store(42, 9)
	value, found := m.load(42)
	assert found && value == 9
}
