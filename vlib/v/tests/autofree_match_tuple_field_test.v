// vtest ownership
// vtest vflags: -autofree -gc none -enable-globals

@[has_globals]
module main

__global (
	tuple_next_id     int
	tuple_clone_calls int
	tuple_dropped     [128]bool
)

struct TupleValue {
	id      int
	payload int
}

fn new_tuple_value(payload int) TupleValue {
	// These counters are shared only by this single-threaded test.
	unsafe { tuple_next_id++ }
	id := unsafe { tuple_next_id }
	assert id < 128
	return TupleValue{id, payload}
}

fn (value TupleValue) clone() TupleValue {
	assert value.id > 0
	assert value.id <= unsafe { tuple_next_id }
	assert unsafe { tuple_dropped[value.id] } == false
	unsafe { tuple_clone_calls++ }
	return new_tuple_value(value.payload)
}

fn (mut value TupleValue) free() {
	// Default-initialized temporaries do not own a logical resource.
	if value.id == 0 {
		return
	}
	// Record destruction without freeing aliased memory if a clone is missing.
	assert value.id > 0
	assert value.id <= unsafe { tuple_next_id }
	assert unsafe { tuple_dropped[value.id] } == false
	unsafe { tuple_dropped[value.id] = true }
}

struct TupleStart {
	start TupleValue
}

struct TupleMin {
	min ?TupleValue
}

type TupleOption = TupleMin | TupleStart

fn check_tuple_fields(options []TupleOption) {
	for i, option in options {
		expected_clones := if i < 2 { 1 } else { 0 }
		expected_name := if i == 0 { 'START' } else { 'MIN' }
		expected_payload := if i == 0 { 5 } else { 1 }

		before := unsafe { tuple_clone_calls }
		mut name, mut value := match option {
			TupleStart { 'START', ?TupleValue(option.start) }
			TupleMin { 'MIN', option.min }
		}
		assert unsafe { tuple_clone_calls } == before + expected_clones
		assert name == expected_name

		mut first_id := 0
		if v := value {
			assert i < 2
			assert v.payload == expected_payload
			assert unsafe { tuple_dropped[v.id] } == false
			first_id = v.id
		} else {
			assert i == 2
		}
		if first_id > 0 {
			assert unsafe { tuple_dropped[first_id] } == false
		}

		// Reassignment must copy the retained source and release the previous value.
		before_reassign := unsafe { tuple_clone_calls }
		name, value = match option {
			TupleStart { 'START', ?TupleValue((option.start)) }
			TupleMin { 'MIN', (option.min) }
		}
		assert unsafe { tuple_clone_calls } == before_reassign + expected_clones
		assert name == expected_name
		if first_id > 0 {
			assert unsafe { tuple_dropped[first_id] }
		}
		if v := value {
			assert i < 2
			assert v.payload == expected_payload
			assert unsafe { tuple_dropped[v.id] } == false
			assert v.id != first_id
		} else {
			assert i == 2
		}
	}
}

fn exercise_tuple_field_scope() {
	options := [TupleOption(TupleStart{new_tuple_value(5)}),
		TupleOption(TupleMin{new_tuple_value(1)}), TupleOption(TupleMin{})]
	check_tuple_fields(options)
	check_tuple_fields(options)
}

fn test_match_tuple_fields_have_independent_owners() {
	exercise_tuple_field_scope()
	created := unsafe { tuple_next_id }
	cloned := unsafe { tuple_clone_calls }
	assert cloned > 0
	assert created == cloned + 2
	for id in 1 .. created + 1 {
		assert unsafe { tuple_dropped[id] }
	}
}
