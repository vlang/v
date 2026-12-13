fn foo() !int {
	return 5
}

fn test_for_c_stmt_with_result_call() {
	mut pos := 0

	for ; pos > 10; pos = foo()! {
		println(pos)
	}

	for pos = foo()!; pos > 10; {
		println(pos)
	}

	assert true
}

fn next_index(index int, len int) !int {
	next := index + 1
	if next >= len {
		return error('no more indices')
	}
	return next
}

fn test_for_c_stmt_with_option_call() {
	mut visited := []bool{len: 3}
	mut indices := []int{cap: visited.len}
	mut fallbacks := 0
	for index := 0; !visited[index]; index = next_index(index, visited.len) or {
		fallbacks++
		0
	} {
		visited[index] = true
		indices << index
	}
	assert indices == [0, 1, 2]
	assert fallbacks == 1
}
