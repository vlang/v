// vtest ownership
// vtest vflags: -ownership
module main

import sync
import time

fn test_owned_task_group_scope() {
	owner := sync.new_owned_task_group[int]()
	mut group := owner.get()
	group.spawn(fn () !int { return 42 }) or { panic(err) }
	results := group.wait() or { panic(err) }
	assert results == [42]
}

fn test_owned_task_group_drains_pending_children() {
	done := chan bool{cap: 3}
	{
		owner := sync.new_owned_task_group[int]()
		mut group := owner.get()
		for _ in 0 .. 3 {
			group.spawn(fn [done] () !int {
				done <- true
				return 1
			}) or { panic(err) }
		}
	}
	assert done.len == 3
}

fn test_owned_task_group_early_drop() {
	mut owner := sync.new_owned_task_group[int]()
	owner.drop()
	owner.drop()
}

struct TaskPayload implements Drop {
	drops chan bool
}

fn (mut payload TaskPayload) drop() {
	payload.drops <- true
}

fn test_owned_task_group_drops_successes_on_child_error() {
	first := chan bool{cap: 4}
	last := chan bool{cap: 4}
	{
		owner := sync.new_owned_task_group[TaskPayload]()
		mut group := owner.get()
		ctx := group.context()
		group.spawn(fn [first] () !TaskPayload {
			return TaskPayload{ drops: first }
		}) or { panic(err) }
		group.spawn(fn () !TaskPayload {
			return error('child failed')
		}) or { panic(err) }
		group.spawn(fn [last] () !TaskPayload {
			return TaskPayload{ drops: last }
		}) or { panic(err) }
		if _ := group.wait() {
			assert false, 'expected child failure'
		} else {
			assert err.msg() == 'child failed'
			assert ctx.is_cancelled()
		}
	}
	assert first.len == 1
	assert last.len == 1
}

struct TaskFailure implements Drop {
	id    int
	drops chan int
}

fn (e &TaskFailure) msg() string { return 'failure' }

fn (e &TaskFailure) code() int {
	return e.id
}

fn (mut e TaskFailure) drop() {
	e.drops <- e.id
}

fn run_failing_group(drops chan int, wait bool) ![]int {
	owner := sync.new_owned_task_group[int]()
	mut group := owner.get()
	ctx := group.context()
	for id in 1 .. 4 {
		group.spawn(fn () !int { return 42 })!
		group.spawn(fn [id, drops] () !int {
			return TaskFailure{ id: id, drops: drops }
		})!
		if id == 1 && wait {
			// Make the first failure deterministic even if its channel send blocks.
			watch := time.new_stopwatch()
			for !ctx.is_cancelled() && watch.elapsed() < time.second {
				time.sleep(time.millisecond)
			}
			assert ctx.is_cancelled()
		}
	}
	if wait {
		return group.wait()
	}
	return []int{}
}

fn test_owned_task_group_transfers_first_error() {
	drops := chan int{cap: 8}
	if _ := run_failing_group(drops, true) {
		assert false, 'expected child failure'
	} else {
		assert drops.len == 2
		assert err.code() == 1
		drop_owned(err)
	}
	assert drops.len == 3
	mut ids := [<-drops, <-drops, <-drops]
	assert ids[2] == 1
	ids.sort()
	assert ids == [1, 2, 3]
}

fn test_owned_task_group_drops_all_errors_without_wait() {
	drops := chan int{cap: 8}
	run_failing_group(drops, false) or { panic(err) }
	assert drops.len == 3
	mut ids := [<-drops, <-drops, <-drops]
	ids.sort()
	assert ids == [1, 2, 3]
}
