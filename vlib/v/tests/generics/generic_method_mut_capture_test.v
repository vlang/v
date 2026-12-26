struct CaptureBox {}

fn capture_type[T](_ T) string {
	return T.name
}

fn (b CaptureBox) value_type[T](_ T) string {
	return T.name
}

fn (b CaptureBox) value_if_int[T](value T) int {
	$if T is $int {
		return value
	}
	return -1
}

fn test_generic_method_mut_capture_uses_value_type() {
	mut n := 1
	b := CaptureBox{}
	mut p := &CaptureBox{}
	f := fn [mut n, b, mut p] () {
		n++
		assert capture_type(n) == 'int'
		assert b.value_type(n) == 'int'
		// vfmt off
		assert capture_type((n)) == 'int'
		assert b.value_type((n)) == 'int'
		// vfmt on
		assert b.value_if_int(n) == 2
		p = &CaptureBox{}
		assert b.value_type(p) == '&CaptureBox'
		assert b.value_type(&n) == '&int'
	}
	f()
}
