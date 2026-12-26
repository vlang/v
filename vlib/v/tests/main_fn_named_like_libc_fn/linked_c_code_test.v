import clocks

// No libc header is included here, and no `fn C.time` is declared. So nothing but the names of the
// functions tells the compiler that they are functions of libc too.
#flag @VMODROOT/libc_user.o

fn C.libc_user_clock() i64

fn C.libc_user_remove() i32

fn time(_ i64) i64 {
	return 7
}

fn remove(path string) int {
	return path.len + 40
}

fn test_linked_c_code_calls_the_functions_of_libc() {
	assert C.libc_user_clock() > 1_700_000_000
	assert C.libc_user_remove() == -1
}

fn test_v_code_calls_the_functions_of_main() {
	assert time(1) == 7
	assert remove('ab') == 42
	callback := remove
	assert callback('abc') == 43
	assert ['a', 'ab'].map(remove) == [41, 42]
	assert spawn_remove('abcd') == 44
}

fn spawn_remove(path string) int {
	handle := spawn remove(path)
	return handle.wait()
}

fn test_another_module_can_have_the_same_function() {
	assert clocks.time(1) == 101
	assert clocks.twice(1) == 201
	assert time(1) == 7
}
