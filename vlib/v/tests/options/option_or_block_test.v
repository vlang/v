fn foo(val ?int) {
	if val == none {
		a := val or { return }

		assert false
		println(a)
	}
	assert false
}

fn test_return_from_or_block() {
	foo(none)
	assert true
}

fn option() ![]int {
	return []
}

fn func() {}

fn test_or_block_in_for_loop() {
	for _ in option() or {
		func()
		return
	} {
	}
	assert true
}

fn f() ? {
	println('hello')
	return none
}

fn test_dump_none_in_or_block() {
	f() or { dump(none) }
}
