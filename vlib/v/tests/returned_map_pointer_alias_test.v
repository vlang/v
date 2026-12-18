type EscapedTableRef = &map[string]int

@[noinline]
fn make_escaped_table() EscapedTableRef {
	mut table := {
		'first': 3
	}
	return EscapedTableRef(&table)
}

fn test_returned_map_pointer_alias_keeps_the_header_live() {
	ref := make_escaped_table()
	(*ref)['first'] += 2
	assert unsafe { ref['first'] } == 5
}
