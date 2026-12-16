import v.tests.generics.comptime_zero_collision as callee

// Doc is larger than callee.Doc. No other type of the program is specialized with callee.Doc,
// because a short name that fits several types is not resolved to one of them.
struct Doc {
	title string = 'untitled'
	first int    = 1
	last  int    = 2
}

fn test_new_allocates_the_size_of_the_callers_type() {
	wrap := callee.new_wrap[Doc]()
	assert wrap.value.title == 'untitled'
	assert wrap.value.first == 1
	assert wrap.value.last == 2
	own := callee.new_wrap[callee.Doc]()
	assert own.value.root == 7
}
