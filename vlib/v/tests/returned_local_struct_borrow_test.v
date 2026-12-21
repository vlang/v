struct LocalBorrowTable {
	value int
}

fn borrow_local_table(value &LocalBorrowTable) &LocalBorrowTable {
	return value
}

@[noinline]
fn returned_local_table(value int) &LocalBorrowTable {
	local := LocalBorrowTable{ value: value }
	return borrow_local_table(local)
}

fn test_returned_implicit_local_borrow_outlives_the_caller() {
	first := returned_local_table(5)
	second := returned_local_table(42)
	assert voidptr(first) != voidptr(second)
	assert first.value == 5
	assert second.value == 42
}
