module types

import v.flat

fn prealloc_test_state(stack []int, retired []int, dead []int, alloc map[string]int, counter int) PreallocScopeState {
	mut dead_epochs := map[int]string{}
	for epoch in dead {
		dead_epochs[epoch] = 'arena.Arena.reset'
	}
	return PreallocScopeState{
		alloc_locals:   alloc
		epoch_stack:    stack
		retired_epochs: retired
		dead_epochs:    dead_epochs
		epoch_counter:  counter
	}
}

fn test_merge_prealloc_scope_paths_is_conservative() {
	base := prealloc_test_state([1], [], [], {
		'p': 1
	}, 1)
	// One path popped and reset p's epoch, then opened a new one.
	reset_path := prealloc_test_state([], [1], [1], {
		'p': 1
	}, 3)
	// The other path kept the first epoch open and allocated q in a second one.
	live_path := prealloc_test_state([1, 2], [], [], {
		'p': 1
		'q': 2
	}, 2)
	merged := merge_prealloc_scope_paths(base, [reset_path, live_path])
	// An epoch dead on any path is dead after the join.
	assert 1 in merged.dead_epochs
	assert merged.dead_epochs[1] == 'arena.Arena.reset'
	// A name tracked on any path stays tracked, so its read is still checked.
	assert merged.alloc_locals['p'] == 1
	assert 'q' in merged.alloc_locals
	// The counter is at least the maximum, so a later epoch cannot reuse a
	// dead number.
	assert merged.epoch_counter >= 3
	// The paths disagree on both open slots (the reset path has none), so both
	// become fresh live epochs and the stack keeps the deepest path's depth.
	assert merged.epoch_stack.len == 2
	assert merged.retired_epochs.len == 0
	for epoch in merged.epoch_stack {
		assert epoch > 3
		assert epoch !in merged.dead_epochs
	}
	// q moved with its top slot, so the next reset invalidates it.
	assert merged.alloc_locals['q'] == merged.epoch_stack.last()
}

fn test_merge_prealloc_scope_paths_prefers_dead_epoch() {
	base := PreallocScopeState{}
	dead_path := prealloc_test_state([], [], [1], {
		'p': 1
	}, 1)
	live_path := prealloc_test_state([], [], [], {
		'p': 2
	}, 2)
	merged := merge_prealloc_scope_paths(base, [live_path, dead_path])
	// p is tracked on both paths: the dead record wins so its read is reported.
	assert merged.alloc_locals['p'] == 1
}

fn test_merge_prealloc_scope_paths_keeps_shared_stack() {
	base := prealloc_test_state([1], [], [], map[string]int{}, 1)
	path_a := prealloc_test_state([1], [2], [2], map[string]int{}, 2)
	path_b := prealloc_test_state([1], [], [], map[string]int{}, 2)
	merged := merge_prealloc_scope_paths(base, [path_a, path_b])
	assert merged.epoch_stack == [1]
	assert 2 in merged.dead_epochs
	// A retired epoch the path already reset is not open on any path.
	assert merged.retired_epochs.len == 0
}

fn test_merge_prealloc_scope_paths_inactive_joins() {
	inactive := PreallocScopeState{}
	assert merge_prealloc_scope_paths(inactive, []) == inactive
	assert merge_prealloc_scope_paths(inactive, [inactive, inactive]) == inactive
}

fn test_merge_prealloc_scope_paths_reassigned_name_stays_live() {
	base := prealloc_test_state([1], [], [], {
		'p': 1
	}, 1)
	// One path reset p's epoch, then reassigned p in a new live epoch.
	reset_path := prealloc_test_state([2], [1], [1], {
		'p': 2
	}, 2)
	// The other path kept p in the first epoch, which is live there.
	live_path := prealloc_test_state([1], [], [], {
		'p': 1
	}, 1)
	merged := merge_prealloc_scope_paths(base, [reset_path, live_path])
	assert 1 in merged.dead_epochs
	// p is live on every path, so it must not point to the dead epoch. The
	// open slot differs between the paths ([2] and [1]), so it becomes one
	// fresh epoch that p moves to.
	assert merged.epoch_stack == [3]
	assert merged.alloc_locals['p'] == 3
	assert 3 !in merged.dead_epochs
	assert merged.epoch_counter == 3
}

fn test_merge_prealloc_scope_paths_reassign_is_branch_order_independent() {
	base := prealloc_test_state([1], [], [], {
		'p': 1
	}, 1)
	live_path := prealloc_test_state([1], [], [], {
		'p': 1
	}, 1)
	reset_path := prealloc_test_state([2], [], [1], {
		'p': 2
	}, 2)
	for paths in [[live_path, reset_path], [reset_path, live_path]] {
		merged := merge_prealloc_scope_paths(base, paths)
		// The kept record and the kept stack name the same epoch, so a later
		// pop and reset invalidate p whichever branch came first.
		assert merged.epoch_stack.len == 1
		assert merged.alloc_locals['p'] == merged.epoch_stack[0]
		assert merged.epoch_stack[0] !in merged.dead_epochs
	}
}

fn test_merge_prealloc_scope_paths_drops_names_every_path_dropped() {
	base := prealloc_test_state([1], [], [], {
		'p': 1
	}, 1)
	path_a := prealloc_test_state([1], [], [], map[string]int{}, 1)
	path_b := prealloc_test_state([1], [], [], map[string]int{}, 1)
	merged := merge_prealloc_scope_paths(base, [path_a, path_b])
	assert 'p' !in merged.alloc_locals
}

fn test_merge_prealloc_scope_paths_uneven_stacks_share_the_top_slot() {
	base := prealloc_test_state([1, 2], [], [], {
		'p': 1
	}, 2)
	// One path reset epoch 2; the other pushed and popped epoch 3.
	reset_path := prealloc_test_state([1], [], [2], {
		'p': 1
	}, 2)
	pushed_path := prealloc_test_state([1, 2], [3], [], {
		'p': 1
	}, 3)
	for paths in [[reset_path, pushed_path], [pushed_path, reset_path]] {
		merged := merge_prealloc_scope_paths(base, paths)
		// The next reset kills epoch 1 on the reset path, so p must sit in the
		// merged top slot whichever branch came first.
		assert merged.epoch_stack.len == 2
		assert merged.retired_epochs.len == 1
		assert merged.alloc_locals['p'] == merged.epoch_stack.last()
		for epoch in merged.epoch_stack {
			assert epoch !in merged.dead_epochs
		}
	}
}

fn test_merge_prealloc_scope_paths_never_keeps_a_dead_open_slot() {
	base := prealloc_test_state([1], [], [], {
		'p': 1
	}, 1)
	live_path := prealloc_test_state([1], [], [], {
		'p': 1
	}, 1)
	reset_path := prealloc_test_state([], [], [1], {
		'p': 1
	}, 1)
	merged := merge_prealloc_scope_paths(base, [live_path, reset_path])
	assert 1 in merged.dead_epochs
	// A later malloc is recorded under the top slot, which must be live.
	assert merged.epoch_stack.len == 1
	assert merged.epoch_stack[0] !in merged.dead_epochs
	// p is dead on the reset path, so its read is still reported.
	assert merged.alloc_locals['p'] == 1
}

fn test_merge_prealloc_scope_paths_skips_paths_that_left_the_loop() {
	base := prealloc_test_state([1], [], [], {
		'p': 1
	}, 1)
	mut break_path := prealloc_test_state([], [], [1], {
		'p': 1
	}, 1)
	break_path.path_ended = true
	merged := merge_prealloc_scope_paths(base, [break_path, base])
	assert merged == base
	// No path reaches the join, so the joined path ended as well.
	ended := merge_prealloc_scope_paths(base, [break_path])
	assert ended.path_ended
	assert ended.alloc_locals == base.alloc_locals
	assert ended.dead_epochs.len == 0
}

fn test_inactive_prealloc_scope_paths_only_follow_loop_exits() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.begin_prealloc_scope_loop()
	mut paths := tc.begin_prealloc_scope_paths()
	assert isnil(paths.base)
	// One branch leaves the loop, the other reaches the join.
	tc.record_prealloc_scope_loop_exit(true, 0)
	assert tc.fn_context.scope_path_ended
	tc.add_prealloc_scope_path(mut paths)
	tc.rewind_prealloc_scope_paths(paths)
	assert !tc.fn_context.scope_path_ended
	tc.add_prealloc_scope_path(mut paths)
	tc.end_prealloc_scope_paths(paths)
	assert !tc.fn_context.scope_path_ended
	assert paths.states.len == 0
	// Both branches leave the loop, so the joined path ended as well.
	mut ended := tc.begin_prealloc_scope_paths()
	for is_break in [true, false] {
		tc.record_prealloc_scope_loop_exit(is_break, 0)
		tc.add_prealloc_scope_path(mut ended)
		tc.rewind_prealloc_scope_paths(ended)
	}
	tc.end_prealloc_scope_paths(ended)
	assert tc.fn_context.scope_path_ended
	assert tc.fn_context.scope_loops[0].inactive_break
	assert tc.fn_context.scope_loops[0].inactive_continue
	assert tc.fn_context.scope_loops[0].break_states.len == 0
}

fn test_prealloc_scope_paths_opened_before_the_first_epoch() {
	a := flat.FlatAst.new()
	for first_ended in [false, true] {
		mut tc := TypeChecker.new(&a)
		tc.begin_prealloc_scope_loop()
		mut paths := tc.begin_prealloc_scope_paths()
		if first_ended {
			tc.record_prealloc_scope_loop_exit(true, 0)
		}
		tc.add_prealloc_scope_path(mut paths)
		tc.rewind_prealloc_scope_paths(paths)
		// The second branch opens the first epoch and invalidates it.
		tc.fn_context.scope_epoch_counter = 1
		tc.fn_context.scope_alloc_locals['p'] = 1
		tc.fn_context.scope_dead_epochs[1] = 'arena.Arena.reset'
		tc.add_prealloc_scope_path(mut paths)
		tc.rewind_prealloc_scope_paths(paths)
		assert tc.fn_context.scope_alloc_locals.len == 0
		assert tc.fn_context.scope_dead_epochs.len == 0
		tc.end_prealloc_scope_paths(paths)
		assert !tc.fn_context.scope_path_ended
		assert tc.fn_context.scope_alloc_locals['p'] == 1
		assert 1 in tc.fn_context.scope_dead_epochs
		// A later break of the same loop is recorded with its epochs.
		tc.record_prealloc_scope_loop_exit(true, 0)
		assert tc.fn_context.scope_loops[0].inactive_break == first_ended
		assert tc.fn_context.scope_loops[0].break_states.len == 1
	}
}
