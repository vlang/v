// vtest vflags: -ownership -gc none
struct GenericBox {}

fn (b &GenericBox) get(n int) !int {
	return n
}

fn check_plain_block[T](b T) {
	list := [1, 2, 3].clone()
	b.get(1) or { panic(err) }
	{
		println('block')
	}
	assert list == [1, 2, 3]
}

fn check_if_block[T](b T) {
	list := [1, 2, 3].clone()
	b.get(1) or { panic(err) }
	if true {
		println('if block')
	}
	assert list == [1, 2, 3]
}

fn test_generic_assert_does_not_free_local_at_inner_block_end() {
	check_plain_block(GenericBox{})
	check_if_block(GenericBox{})
}
