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

@[heap]
struct EscapedTableOwner {
mut:
	table map[string]int
}

@[noinline]
fn borrowed_table_field(mut owner EscapedTableOwner) EscapedTableRef {
	return EscapedTableRef(&owner.table)
}

fn test_returned_map_pointer_alias_keeps_existing_storage() {
	mut owner := &EscapedTableOwner{
		table: {
			'first': 7
		}
	}
	ref := borrowed_table_field(mut owner)
	(*ref)['first'] += 2
	assert owner.table['first'] == 9
	assert voidptr(ref) == voidptr(&owner.table)
}
