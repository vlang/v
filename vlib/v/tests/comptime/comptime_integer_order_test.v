fn test_comptime_integer_order() {
	x := 42
	$if x >= 42 && x <= 42 {
		assert x == 42
	} $else {
		assert false
	}
	$if x > 42 || x < 42 {
		assert false
	}
	$if x > 9 && x < 100 {
		assert x == 42
	} $else {
		assert false
	}
}
