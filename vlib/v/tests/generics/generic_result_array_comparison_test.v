struct ResultArrayBox[T] {
	val T
}

fn (b ResultArrayBox[T]) get() ![]T {
	return [b.val]
}

fn test_generic_result_array_literal_comparison() {
	b := ResultArrayBox[string]{'lonely'}
	assert b.get()! == ['lonely']
	assert ['lonely'] == b.get()!
	assert b.get()! != ['other']
	assert ['other'] != b.get()!
	assert b.get()! != []string{}
}

fn test_generic_result_numeric_array_literal_comparison() {
	b := ResultArrayBox[u16]{u16(300)}
	assert b.get()! == [u16(300)]
	assert [u16(300)] == b.get()!
	assert b.get()! != [u16(301)]
}

fn test_generic_result_nested_array_literal_comparison() {
	b := ResultArrayBox[[]string]{['a', 'b']}
	assert b.get()! == [['a', 'b']]
	assert [['a', 'b']] == b.get()!
	assert b.get()! != [['a', 'c']]
}
