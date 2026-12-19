@[has_globals]
module main

__global global_values = []int{len: 2, init: index + 10}

fn test_global_array_initializer_uses_its_index() {
	assert global_values == [10, 11]
}
