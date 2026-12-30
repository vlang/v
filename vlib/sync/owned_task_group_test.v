// vtest ownership
// vtest vflags: -ownership
module main

import sync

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
