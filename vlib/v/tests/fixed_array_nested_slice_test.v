fn fill_nested_row(mut row []int) {
	for i in 0 .. row.len {
		row[i] = 9
	}
}

fn test_nested_fixed_array_row_slice() {
	mut rows := [[1, 2, 3]!, [4, 5, 6]!]!
	fill_nested_row(mut rows[1][..2])
	assert rows[1][0] == 9
	assert rows[1][1] == 9
	assert rows[1][2] == 6
	assert rows[0][0] == 1
	for mut value in rows[0][1..] {
		value = 7
	}
	assert rows[0][1] == 7
	assert rows[0][2] == 7
	rows[1][1..][0] = 8
	assert rows[1][1] == 8
	snapshot := rows[1][..2]
	rows[1][0] = 3
	assert snapshot == [9, 8]
}
