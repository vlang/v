fn increment[T](a T) T {
	$if T is string {
		return a + missing
	} $else {
		return a + 1
	}
}

fn mapped[T](values []T) []T {
	return values.map(it + 1)
}

fn test_generic_return_operand_scopes() {
	assert increment(1) == 2
	assert mapped([1, 2]) == [2, 3]
}
