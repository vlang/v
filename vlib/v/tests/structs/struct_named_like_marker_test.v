@[generated]
module main

// `generic` is also the word that the compiler uses for a type that is still open. Generated code
// can declare a type with a lowercase name.
struct generic {
	n int
}

fn make(n int) generic {
	return generic{
		n: n
	}
}

fn id[T](x T) T {
	return x
}

fn test_struct_named_like_the_marker_of_an_open_type() {
	assert make(1).n == 1
	assert id(2) == 2
	assert '${make(3)}' == 'generic{\n    n: 3\n}'
}
