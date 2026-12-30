// `generic` marks an open type inside the compiler. It is an ordinary name in a program.
struct Box {
	n int
}

fn generic() int {
	return 3
}

fn (b Box) generic() int {
	return b.n
}

fn generic_name(generic int) int {
	return generic + 1
}

fn id[T](x T) T {
	return x
}

// The program has to call a generic function: only then are open declarations left out.
fn test_a_function_named_generic_is_generated() {
	assert id(1) == 1
	assert generic() == 3
	assert Box{4}.generic() == 4
	assert generic_name(5) == 6
}
