fn parse(n int) string {
	parts := ['a'.repeat(n), 'b'.repeat(n)]
	name := parts[1]
	return name
}

fn test_returned_local_array_elem() {
	assert parse(3).len == 3
}
