fn list() []string {
	mut l := []string{}
	l << 'a'.repeat(3)
	l.reverse_in_place()
	return l
}

fn test_returned_local_reverse() {
	assert list().len == 1
}
