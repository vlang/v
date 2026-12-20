module types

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
	// The counter is the maximum, so a later epoch cannot reuse a dead number.
	assert merged.epoch_counter == 3
	// The paths disagree on the stack, so the longest one is kept and retired
	// epochs are unioned.
	assert merged.epoch_stack == [1, 2]
	assert merged.retired_epochs == [1]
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
	assert merged.retired_epochs == [2]
}

fn test_merge_prealloc_scope_paths_inactive_joins() {
	inactive := PreallocScopeState{}
	assert merge_prealloc_scope_paths(inactive, []) == inactive
	assert merge_prealloc_scope_paths(inactive, [inactive, inactive]) == inactive
}
