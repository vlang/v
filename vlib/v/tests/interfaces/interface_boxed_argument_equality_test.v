interface Value {}

struct Box[T] {
	val T
}

struct Holder {
	value Value
}

fn equal(a Value, b Value) bool {
	return a == b
}

fn text(value Value) string {
	return '${value}'
}

fn all_text(values ...Value) string {
	return values.map('${it}').join('|')
}

fn boxed_fixed() Value {
	return [3, 4]!
}

fn maybe_boxed_fixed() ?Value {
	return [5, 6]!
}

fn test_maps_passed_as_interface_arguments_compare_by_value() {
	assert equal({
		'a': 1
	}, {
		'a': 1
	})
	assert !equal({
		'a': 1
	}, {
		'a': 2
	})
}

fn test_generic_structs_passed_as_interface_arguments_compare_by_value() {
	assert equal(Box[int]{1}, Box[int]{1})
	assert !equal(Box[int]{1}, Box[int]{2})
	assert equal(Box[string]{'x'}, Box[string]{'x'})
	assert !equal(Box[string]{'x'}, Box[int]{1})
}

fn test_fixed_array_literals_are_boxed_where_an_interface_is_expected() {
	assert text(['a', 'b']!) == "Value(['a', 'b'])"
	assert all_text([1, 2]!, 'x') == "Value([1, 2])|Value('x')"
	holder := Holder{
		value: [7, 8]!
	}
	assert text(holder.value) == 'Value([7, 8])'
	assert text(boxed_fixed()) == 'Value([3, 4])'
	value := maybe_boxed_fixed() or { panic('expected a value') }
	assert text(value) == 'Value([5, 6])'
	values := [Value([1]!), [2]!]
	assert text(values[1]) == 'Value([2])'
	mut assigned := Value(1)
	assigned = [9]!
	assert text(assigned) == 'Value([9])'
}

fn test_fixed_array_literals_in_interfaces_compare_by_value() {
	assert equal([1, 2]!, [1, 2]!)
	assert !equal([1, 2]!, [1, 3]!)
	assert !equal([1, 2]!, [1, 2])
}
