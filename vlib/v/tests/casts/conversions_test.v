fn test_conv_to_bool() {
	v := 0
	mut b := v != 0
	assert !b
	b = u64(&v) != 0
	assert b
	// check true -> 1
	assert int(b) == 1

	// branchless tests (can be important for manual optimization)
	arr := [7, 8]!
	e := arr[int(b)]
	assert e == 8
	b = e < 0
	assert arr[int(b)] == 7
}

fn test_cast_bool_to_int() {
	i := true
	x := int(i)
	nx := int(!i)
	dump(x)
	dump(nx)
	a := [1, 2, 3]

	println(a[int(!i)])
	assert a[int(!i)] == 1

	println(a[int(i)])
	assert a[int(i)] == 2
}

fn test_cast_in_comptime_if() {
	generic_bool(true)
}

fn generic_bool[T](val T) {
	$if T is bool {
		println(u8(val))
		assert u8(val) == 1

		println(i8(val))
		assert i8(val) == 1

		println(i16(val))
		assert i16(val) == 1
	} $else {
		assert false
	}
}
