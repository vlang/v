struct Costs {
mut:
	names []string
}

fn costs() Costs {
	mut c := Costs{}
	c.names << 'a'.repeat(3)
	return c
}

fn test_returned_local_field_append() {
	assert costs().names.len == 1
}
