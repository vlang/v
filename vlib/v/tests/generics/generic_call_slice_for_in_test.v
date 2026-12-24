// Regression test for https://github.com/vlang/v/issues/35689: slicing the
// result of a generic call in a for-in header must iterate the concrete slice,
// not the still-generic placeholder type.
module main

fn same[T](list []T) []T {
	return list.clone()
}

fn same_result[T](list []T) ![]T {
	return list.clone()
}

fn test_for_in_slice_of_generic_call() {
	mut got := []string{}
	for i, x in same([1, 2, 3])[..2] {
		got << '${i} ${x}'
	}
	assert got == ['0 1', '1 2']
}

fn test_for_in_slice_of_generic_result_call() {
	mut got := []string{}
	for i, x in same_result([4, 5, 6])![..2] {
		got << '${i} ${x}'
	}
	assert got == ['0 4', '1 5']
}

// The parameters below are deliberately not named T: the fix must not depend on
// the letter of the type parameter.
fn conv[B](list []B) []B {
	return list.clone()
}

fn conv_result[B](list []B) ![]B {
	return list.clone()
}

fn pair[A, B](_ []A, b B) []B {
	return [b, b]
}

fn mapped[A, B](list []A, f fn (A) B) []B {
	mut out := []B{}
	for x in list {
		out << f(x)
	}
	return out
}

fn tail_strings[A](list []A) []string {
	mut out := []string{}
	for x in conv(list)[1..] {
		out << '${x}'
	}
	return out
}

fn test_for_in_slice_of_generic_call_with_other_parameter_name() {
	mut got := []string{}
	for x in conv(['z', 'y'])[1..] {
		got << x
	}
	for i, x in conv([1, 2, 3])[1..] {
		got << '${i} ${x}'
	}
	for x in conv([7, 8, 9])[1..][1..] {
		got << '${x}'
	}
	for x in conv_result([4, 5])![1..] {
		got << '${x}'
	}
	for x in (conv_result([4, 6]) or { [] })[1..] {
		got << '${x}'
	}
	assert got == ['y', '0 2', '1 3', '9', '5', '6']
}

fn test_for_in_slice_of_generic_call_with_two_parameters() {
	mut sum := 0
	for x in pair([1], 2)[1..] {
		sum += x
	}
	assert sum == 2
	mut got := []string{}
	for x in pair[int, string]([1], 'z')[1..] {
		got << x
	}
	assert got == ['z']
}

fn test_for_in_slice_of_generic_call_with_callback() {
	mut got := []string{}
	for x in mapped([1, 2], fn (a int) string {
		return 'n${a}'
	})[1..] {
		got << x
	}
	assert got == ['n2']
}

fn test_for_in_slice_of_generic_call_in_generic_function() {
	assert tail_strings(['a', 'b']) == ['b']
	assert tail_strings([1, 2]) == ['2']
}
