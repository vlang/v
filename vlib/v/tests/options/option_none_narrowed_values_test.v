type NarrowedValue = int | string

struct NarrowedNode {
	minimum int
}

fn narrowed_maximum(values []i64) ?i64 {
	mut best := ?i64(none)
	for value in values {
		if best == none || value > best {
			best = value
		}
	}
	return best
}

fn narrowed_field(node ?&NarrowedNode) int {
	if node == none || node.minimum > 3 {
		return -1
	}
	return 0
}

fn narrowed_else(value ?int) int {
	result := if value == none { 0 } else { value }
	return result
}

fn narrowed_else_string(value ?string) string {
	return if value == none { 'missing' } else { value }
}

fn narrowed_dereference(value ?&NarrowedValue) bool {
	return value == none || *value == NarrowedValue(1)
}

fn narrowed_disjunction(first ?int, second ?int) bool {
	return first == none || second == none || first + second > 3
}

fn narrowed_disjunction_else(first ?int, second ?int) int {
	return if first == none || second == none { 0 } else { first + second }
}

fn narrowed_find(value &NarrowedValue) ?&NarrowedValue {
	return value
}

fn narrowed_map_local(value &NarrowedValue) []NarrowedValue {
	pointer := narrowed_find(value)
	if pointer != none {
		result := [1, 2].map(*pointer)
		return result
	}
	return []
}

fn narrowed_map_parameter(pointer ?&NarrowedValue) string {
	if pointer != none {
		return '${[1, 2].map(*pointer)}'
	}
	return 'missing'
}

fn test_none_checks_unwrap_short_circuit_operands_and_else_values() {
	assert narrowed_maximum([]) == none
	assert narrowed_maximum([i64(3), 5, 1]) == ?i64(5)
	assert narrowed_maximum([i64(-3), -5, -1]) == ?i64(-1)
	assert narrowed_field(none) == -1
	assert narrowed_field(&NarrowedNode{ minimum: 5 }) == -1
	assert narrowed_field(&NarrowedNode{ minimum: 2 }) == 0
	assert narrowed_else(none) == 0
	assert narrowed_else(3) == 3
	assert narrowed_else_string(none) == 'missing'
	assert narrowed_else_string('present') == 'present'
	assert narrowed_dereference(none)
	assert narrowed_dereference(&NarrowedValue(1))
	assert !narrowed_dereference(&NarrowedValue(2))
	assert !narrowed_dereference(&NarrowedValue('one'))
	assert narrowed_disjunction(none, 1)
	assert narrowed_disjunction(1, none)
	assert narrowed_disjunction(1, 3)
	assert !narrowed_disjunction(1, 1)
	assert narrowed_disjunction_else(none, 1) == 0
	assert narrowed_disjunction_else(1, none) == 0
	assert narrowed_disjunction_else(1, 3) == 4
}

fn test_narrowed_optional_pointers_keep_dereferences_in_array_map() {
	assert narrowed_map_local(&NarrowedValue(1)) == [NarrowedValue(1), NarrowedValue(1)]
	assert narrowed_map_local(&NarrowedValue('v')) == [NarrowedValue('v'), NarrowedValue('v')]
	assert narrowed_map_parameter(none) == 'missing'
	assert narrowed_map_parameter(&NarrowedValue(1)) == '[NarrowedValue(1), NarrowedValue(1)]'
	assert narrowed_map_parameter(&NarrowedValue('v')) == "[NarrowedValue('v'), NarrowedValue('v')]"
}

fn narrowed_cleared(input ?int) ?int {
	mut x := input
	result := if x == none {
		return none
	} else {
		x = none
		x
	}
	return result
}

fn test_else_narrowing_expires_after_assignment() {
	assert narrowed_cleared(1) == none
	assert narrowed_cleared(none) == none
}

fn narrowed_with_intermediate(value ?int) int {
	result := if value == none {
		0
	} else {
		assert true
		value
	}
	return result
}

fn test_nonmutating_else() {
	assert narrowed_with_intermediate(2) == 2
	assert narrowed_with_intermediate(none) == 0
}
