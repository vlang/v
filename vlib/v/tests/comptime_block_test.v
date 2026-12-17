fn block_get_int(i i32) i32 {
	return i
}

fn block_get_str(i i32) string {
	return i.str()
}

const block_answer = $comptime {
	n := 20
	n * 2 + 2
}

fn test_comptime_block() {
	text := $comptime {
		num := block_get_int(10)
		block_get_str(num)
	}
	num := 12
	assert num == 12
	assert text == '10'
	assert text == $comptime(block_get_str(block_get_int(10)))
	assert block_answer == 42
	assert $comptime { 6 * 7 } == 42
}
