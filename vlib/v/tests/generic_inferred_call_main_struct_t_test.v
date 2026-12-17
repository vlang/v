struct T {
	x int
}

fn id[T](x T) T {
	return x
}

fn test_generic_inferred_call_with_main_struct_named_t() {
	a := id(T{
		x: 3
	})
	assert a.x == 3
}
