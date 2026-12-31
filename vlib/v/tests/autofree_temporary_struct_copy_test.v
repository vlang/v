// vtest vflags: -autofree -gc none
@[has_globals]
module main

__global (
	conditional_clone_calls    int
	conditional_original_frees int
	conditional_copy_frees     int
)

struct ConditionalName {
	s      string
	copied bool
}

struct ConditionalInsert {
	name ConditionalName
}

fn (name &ConditionalName) clone() ConditionalName {
	// Observe implicit copies without sharing their string allocation.
	unsafe {
		conditional_clone_calls++
	}
	return ConditionalName{
		s:      name.s.clone()
		copied: true
	}
}

fn (name &ConditionalName) free() {
	// Each instance owns its string and records its own destruction.
	unsafe {
		if name.copied {
			conditional_copy_frees++
		} else {
			conditional_original_frees++
		}
		name.s.free()
	}
}

fn (insert ConditionalInsert) run() int {
	return insert.name.s.len
}

fn make_conditional_name(n int) ConditionalName {
	return ConditionalName{
		s: 'x'.repeat(n + 1)
	}
}

fn reset_conditional_counts() {
	// Tests reset the observation counters between calls.
	unsafe {
		conditional_clone_calls = 0
		conditional_original_frees = 0
		conditional_copy_frees = 0
	}
}

fn create_conditional_name(n int, with_data bool) int {
	name := make_conditional_name(n)
	mut total := name.s.len
	if with_data {
		total += ConditionalInsert{
			name: name
		}.run()
	}
	return total
}

fn test_temporary_struct_copy_keeps_cleanup_on_both_branches() {
	for with_data in [false, true] {
		for n in 0 .. 3 {
			reset_conditional_counts()
			// The temporary receiver borrows `name`, like the same literal as an argument.
			expected_copies := 0
			factor := if with_data { 2 } else { 1 }
			assert create_conditional_name(n, with_data) == (n + 1) * factor
			assert unsafe { conditional_original_frees } == 1
			assert unsafe { conditional_clone_calls } == expected_copies
			assert unsafe { conditional_copy_frees } == expected_copies
		}
	}
}

fn read_conditional_source_after_temporary(with_data bool) int {
	name := make_conditional_name(2)
	mut total := 0
	if with_data {
		total += ConditionalInsert{
			name: name
		}.run()
	}
	assert name.s == 'xxx'
	assert unsafe { conditional_original_frees } == 0
	return total + name.s.len
}

fn test_source_remains_live_after_conditional_temporary_is_destroyed() {
	for with_data in [false, true] {
		reset_conditional_counts()
		// The temporary receiver borrows `name`, like the same literal as an argument.
		expected_copies := 0
		factor := if with_data { 2 } else { 1 }
		assert read_conditional_source_after_temporary(with_data) == 3 * factor
		assert unsafe { conditional_original_frees } == 1
		assert unsafe { conditional_clone_calls } == expected_copies
		assert unsafe { conditional_copy_frees } == expected_copies
	}
}
