import appender

const append_seven = append_7
const append_eight = fn (mut list []int) {
	list << 8
}

fn append_7(mut list []int) {
	list << 7
}

fn append_both[T](mut list []T) {
	append_seven(mut list)
	append_eight(mut list)
}

fn test_call_constant_that_holds_a_function_with_a_mut_param() {
	mut list := [1]
	append_seven(mut list)
	append_eight(mut list)
	assert list == [1, 7, 8]
	append_both(mut list)
	assert list == [1, 7, 8, 7, 8]
}

fn test_call_constant_of_a_module_that_holds_a_function_with_a_mut_param() {
	assert appender.appended() == [1, 9]
	mut list := [2]
	appender.append_nine(mut list)
	assert list == [2, 9]
}
