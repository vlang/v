type InitializedPair = [2]int

fn test_fixed_array_alias_initializer_field() {
	pair := InitializedPair{ init: 3 }
	assert pair[0] == 3
	assert pair[1] == 3
}
