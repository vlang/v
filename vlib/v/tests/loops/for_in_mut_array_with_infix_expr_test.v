import v.tests.testdata.reference_value

fn test_for_in_mut_array_with_infix_expr() {
	ignored := reference_value.Entry{ id: 1 }
	mut entries := [&reference_value.Entry{ id: 1 }, &reference_value.Entry{ id: 2 }]
	mut different_ids := []int{}

	for mut entry in entries {
		if ignored != entry {
			different_ids << entry.id
		}
	}
	assert different_ids == [2]
}
