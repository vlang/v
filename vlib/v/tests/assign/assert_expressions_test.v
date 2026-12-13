fn foo(fail bool) !string {
	return if fail { error('failure') } else { 'success' }
}

fn test_assert_fn_call_with_parentheses() {
	assert (foo(true) or { '' }) == ''
}

fn find_token_by_id() ?int {
	return none
}

fn test_assert_optional_return_is_none() {
	assert find_token_by_id() == none
	println('done')
}

fn test_assert_with_newlines_in_the_labels() {
	println('start')
	s := '123
456'
	assert s == '123
456'
	println('done')
}

struct Moon {}

struct Mars {}

type World = Mars | Moon

interface Val {}

const expected_val = 'cool'

fn get_val() Val {
	return expected_val
}

fn test_assert_sumtype() {
	w := World(Moon{})
	assert w is Moon
}

fn test_consecutive_assert_smartcast() {
	v := get_val()
	assert v is string
	assert v == expected_val
}
