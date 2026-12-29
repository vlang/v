import m

// https://github.com/vlang/v/issues/37831
// An optional pointer to an imported struct in a multi-return must keep its
// pointer payload instead of being dereferenced in the return expression.
fn test_optional_pointer_multi_return_with_imported_type() {
	items := [m.Item{7}]
	a, status := m.find(items)
	assert status == 200
	if x := a {
		assert x.n == 7
	} else {
		assert false
	}
}
