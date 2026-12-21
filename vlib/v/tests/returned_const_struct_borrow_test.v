struct StaticBorrowTable {
	values []int
}

const static_borrow_table = StaticBorrowTable{ values: [3, 5, 7] }

fn borrow_static_table(value &StaticBorrowTable) &StaticBorrowTable {
	return value
}

@[noinline]
fn returned_const_table() &StaticBorrowTable {
	return borrow_static_table(static_borrow_table)
}

fn test_returned_implicit_const_borrow_uses_constant_storage() {
	result := returned_const_table()
	assert voidptr(result) == voidptr(&static_borrow_table)
	assert result.values[1] == 5
}
