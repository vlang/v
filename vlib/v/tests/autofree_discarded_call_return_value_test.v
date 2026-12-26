// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

__global (
	freed_sum   int
	shared_text string
)

struct Test {
mut:
	a int
}

fn (t &Test) free() {
	unsafe {
		freed_sum += t.a
	}
}

fn make_test(a int) Test {
	return Test{a}
}

fn run_autofree_discarded_return_case() {
	a := make_test(1)
	make_test(2)
	_ = a
}

fn test_autofree_frees_discarded_call_return_value() {
	unsafe {
		freed_sum = 0
	}
	run_autofree_discarded_return_case()
	assert unsafe { freed_sum } == 3
}

fn make_local_test(a int) Test {
	value := Test{a}
	return value
}

fn test_discarded_struct_returned_through_local_is_freed_once() {
	unsafe {
		freed_sum = 0
	}
	make_local_test(4)
	assert unsafe { freed_sum } == 4
}

fn make_checked_local_test(a int) Test {
	value := Test{a}
	assert value.a == a
	return value
}

fn test_discarded_struct_after_reading_local_is_freed_once() {
	unsafe {
		freed_sum = 0
	}
	make_checked_local_test(8)
	assert unsafe { freed_sum } == 8
}

fn make_updated_local_test(a int) Test {
	mut value := Test{a}
	value.a += 1
	return value
}

fn test_discarded_local_after_scalar_field_update_is_freed_once() {
	unsafe {
		freed_sum = 0
	}
	make_updated_local_test(8)
	assert unsafe { freed_sum } == 9
}

fn make_forwarded_local_test(a int) Test {
	value := make_test(a)
	return value
}

fn make_branched_local_test(a int) Test {
	value := Test{a}
	if a < 0 {
		return value
	}
	return value
}

fn test_discarded_forwarded_and_branched_local_results_are_freed_once() {
	unsafe {
		freed_sum = 0
	}
	make_forwarded_local_test(8)
	make_branched_local_test(16)
	assert unsafe { freed_sum } == 24
}

struct Mixed {
	owned Test
mut:
	text string
}

fn make_mixed() Mixed {
	value := Mixed{Test{8}, shared_text}
	return value
}

fn make_changed_mixed() Mixed {
	mut value := Mixed{Test{16}, 'initial'}
	value.text = shared_text
	return value
}

fn test_discarded_local_with_global_string_keeps_the_global() {
	unsafe {
		freed_sum = 0
		shared_text = 'borrowed'
	}
	// The returned value has its own copy of the global string, so it is dropped as a whole.
	make_mixed()
	assert unsafe { freed_sum } == 8
	make_changed_mixed()
	assert unsafe { shared_text } == 'borrowed'
}

fn return_input(text string) string {
	return text
}

fn test_discarded_returned_argument_keeps_its_owner() {
	text := 'borrowed'.clone()
	return_input(text)
	assert text == 'borrowed'
}

@[manualfree]
fn discard_manually() {
	make_test(4)
}

fn test_manualfree_disables_discarded_result_cleanup() {
	unsafe {
		freed_sum = 0
	}
	discard_manually()
	assert unsafe { freed_sum } == 0
}
