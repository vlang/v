// vtest vflags: -autofree
module main

import generics
import user

fn id[T](x T) T {
	return x
}

fn test_module_fn_named_like_a_generic_fn_of_main() {
	assert id(generics.Item{1}).n == 1
	assert user.run(5) == 205
}
