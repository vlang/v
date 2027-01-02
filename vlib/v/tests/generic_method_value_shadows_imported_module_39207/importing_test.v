module main

import shapes

fn before_and_after[T](x T) string {
	mut res := shapes.names[T](x)
	for shapes in [Wrapped[T]{x}] {
		f := shapes.names[T]
		res += '|' + shapes.names[T](x) + '|' + f(x)
	}
	g := shapes.names[T]
	return res + '|' + shapes.names[T](x) + '|' + g(x)
}

fn test_the_module_is_visible_outside_of_the_loop_whose_variable_hides_it() {
	a := u8(1)
	assert shapes.names[u8](a) == 'module 1'
	for shapes in [Wrapped[u8]{a}] {
		assert shapes.names[u8](a) == 'method 1 1'
		f := shapes.names[u8]
		assert f(a) == 'method 1 1'
	}
	assert shapes.names[u8](a) == 'module 1'
	f := shapes.names[u8]
	assert f(a) == 'module 1'
	assert before_and_after(5) == 'module 5|method 5 5|method 5 5|module 5|module 5'
}
