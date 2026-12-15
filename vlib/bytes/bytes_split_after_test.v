module bytes

fn test_split_after() {
	parts := split_after('a,b,'.bytes(), ','.bytes())
	assert parts.len == 2
}

fn test_split_after_adjacent_separators_and_final_fragment() {
	assert split_after('::::ab'.bytes(), '::'.bytes()) == ['::'.bytes(), '::'.bytes(), 'ab'.bytes()]
	assert split_after('ab'.bytes(), []u8{}) == ['ab'.bytes()]
	assert split_after([]u8{}, ','.bytes()).len == 0
}
