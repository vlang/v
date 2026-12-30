module transform

fn work_items(fn_idxs []int) []FnWorkItem {
	return fn_idxs.map(FnWorkItem{
		fn_idx: it
	})
}

// test_handed_back_items_are_lowered_in_source_order verifies that the functions the
// chunks of a shared transform had no room for are lowered after the join in source
// order, as a one-job build lowers them. The chunks are not contiguous ranges of the
// source, so their concatenation is not in source order.
fn test_handed_back_items_are_lowered_in_source_order() {
	chunks := [work_items([0, 4, 8]), work_items([2, 6, 10]), work_items([1, 3])]
	items := handed_back_items_in_source_order(chunks, [1, 0, 2])
	assert items.map(it.fn_idx) == [2, 4, 6, 8, 10]
}

// test_no_item_is_handed_back_when_every_chunk_lowered_all_of_its_items verifies that
// chunks that lowered every function hand nothing back.
fn test_no_item_is_handed_back_when_every_chunk_lowered_all_of_its_items() {
	chunks := [work_items([0, 2]), work_items([1])]
	assert handed_back_items_in_source_order(chunks, [2, 1]).len == 0
}
