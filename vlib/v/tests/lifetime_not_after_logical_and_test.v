fn test_lifetime_not_after_logical_and() {
	p := ['a b', 'c d']
	ok := 'a b' in p && 'c d' in p
	assert ok
}
