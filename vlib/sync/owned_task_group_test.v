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
