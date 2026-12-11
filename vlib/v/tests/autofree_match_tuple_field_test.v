// vtest ownership
// vtest vflags: -autofree -gc none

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
	tuple_next_id++
	id := tuple_next_id
	assert id < 128
	return TupleValue{id, payload}
}

fn (value TupleValue) clone() TupleValue {
	assert value.id > 0
	assert value.id <= tuple_next_id
	assert !tuple_dropped[value.id]
	tuple_clone_calls++
	return new_tuple_value(value.payload)
}

fn (mut value TupleValue) free() {
	// Default-initialized temporaries do not own a logical resource.
	if value.id == 0 {
		return
	}
	// Record destruction without freeing aliased memory if a clone is missing.
	assert value.id > 0
	assert value.id <= tuple_next_id
	assert !tuple_dropped[value.id]
	tuple_dropped[value.id] = true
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

		before := tuple_clone_calls
		mut name, mut value := match option {
			TupleStart { 'START', ?TupleValue(option.start) }
			TupleMin { 'MIN', option.min }
		}
		assert tuple_clone_calls == before + expected_clones
		assert name == expected_name

		mut first_id := 0
		if v := value {
			assert i < 2
			assert v.payload == expected_payload
			assert !tuple_dropped[v.id]
			first_id = v.id
		} else {
			assert i == 2
		}
		if first_id > 0 {
			assert !tuple_dropped[first_id]
		}

		// Reassignment must copy the retained source and release the previous value.
		before_reassign := tuple_clone_calls
		name, value = match option {
			TupleStart { 'START', ?TupleValue((option.start)) }
			TupleMin { 'MIN', (option.min) }
		}
		assert tuple_clone_calls == before_reassign + expected_clones
		assert name == expected_name
		if first_id > 0 {
			assert tuple_dropped[first_id]
		}
		if v := value {
			assert i < 2
			assert v.payload == expected_payload
			assert !tuple_dropped[v.id]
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
	created := tuple_next_id
	cloned := tuple_clone_calls
	assert cloned > 0
	assert created == cloned + 2
	for id in 1 .. created + 1 {
		assert tuple_dropped[id]
	}
}
