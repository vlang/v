interface ArrayBox {}

type ArrayNumber = int

fn make_alias_numbers() []ArrayNumber {
	return [ArrayNumber(3)]
}

fn alias_array_matches(value ArrayBox) bool {
	return value is []ArrayNumber
}

fn box_mut_alias_numbers(mut numbers []ArrayNumber) ArrayBox {
	return ArrayBox(numbers)
}

fn box_mut_alias_numbers_address(mut numbers []ArrayNumber) ArrayBox {
	return ArrayBox(&numbers)
}

fn alias_array_sum(value ArrayBox) int {
	return match value {
		[]ArrayNumber {
			mut total := 0
			for number in value {
				total += number
			}
			total
		}
		else { -1 }
	}
}

fn test_interface_alias_array_tags_preserve_element_type() {
	// Do not box []int here: registering its dispatch entry used to hide the bug.
	assert alias_array_matches(ArrayBox([ArrayNumber(3)]))
	assert alias_array_sum(ArrayBox([ArrayNumber(3)])) == 3
	numbers := [ArrayNumber(4), ArrayNumber(5)]
	assert alias_array_matches(ArrayBox(numbers))
	assert alias_array_sum(ArrayBox(numbers)) == 9
	assert alias_array_matches(ArrayBox([]ArrayNumber{}))
	assert alias_array_sum(ArrayBox([]ArrayNumber{})) == 0
	assert alias_array_matches(ArrayBox(make_alias_numbers()))
	assert alias_array_sum(ArrayBox(make_alias_numbers())) == 3
	assert alias_array_matches(ArrayBox(&numbers))
	mut mutable := numbers.clone()
	assert alias_array_matches(box_mut_alias_numbers(mut mutable))
	assert alias_array_matches(box_mut_alias_numbers_address(mut mutable))
}

fn nested_alias_array_matches(value ArrayBox) bool {
	return value is [][]ArrayNumber
}

fn fixed_alias_array_matches(value ArrayBox) bool {
	return value is [2]ArrayNumber
}

fn test_interface_nested_and_fixed_alias_array_tags() {
	assert nested_alias_array_matches(ArrayBox([[ArrayNumber(3)]]))
	assert fixed_alias_array_matches(ArrayBox([ArrayNumber(3), ArrayNumber(4)]!))
}
