@[has_globals]
module main

const names = ['zero', 'one', 'two', 'three']
const numbers = [10, 20, 30]

__global inferred_names = names
__global inferred_numbers = numbers
__global explicit_names []string = names

fn test_global_inferred_from_const_array() {
	assert inferred_names.len == 4
	assert inferred_names[0] == 'zero'
	assert inferred_names[2] == 'two'
	assert inferred_numbers.len == 3
	assert inferred_numbers[2] == 30
	assert explicit_names.len == 4
	assert explicit_names[3] == 'three'
}
