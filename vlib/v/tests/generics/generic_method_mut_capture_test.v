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

fn (b CaptureBox) elem_type[T](_ []T) string {
	return T.name
}

fn test_generic_method_mut_capture_in_array_literal_uses_value_type() {
	mut n := 1
	b := CaptureBox{}
	f := fn [mut n, b] () {
		assert b.elem_type([n]) == 'int'
		assert b.elem_type([[n]]) == '[]int'
		assert b.elem_type([&n]) == '&int'
	}
	f()
}

fn capture_describe[T](x T) string {
	return '${T.name} ${x}'
}

fn (b CaptureBox) describe[T](x T) string {
	return '${T.name} ${x}'
}

fn plain_string(x string) string {
	return x
}

fn plain_int(x int) int {
	return x
}

fn test_narrowed_mut_option_capture_reads_payload() {
	mut o := ?string('hi')
	mut n := ?int(3)
	b := CaptureBox{}
	f := fn [mut o, mut n, b] () bool {
		if o != none {
			assert plain_string(o) == 'hi'
			assert capture_describe(o) == 'string hi'
			assert b.describe(o) == 'string hi'
			// vfmt off
			assert b.describe((o)) == 'string hi'
			// vfmt on
			assert o.len == 2
			copy := o
			assert copy + '!' == 'hi!'
		}
		if n != none {
			assert plain_int(n) == 3
			assert capture_describe(n) == 'int 3'
			assert b.describe(n) == 'int 3'
			assert n + 1 == 4
			n = 7
			assert b.describe(n) == 'int 7'
			n++
			assert n == 8
			n = none
			assert n == none
		}
		if n == none {
			n = 9
			assert plain_int(n) == 9
			assert b.describe(n) == 'int 9'
		}
		assert b.value_type(o) == '?string'
		assert b.value_type(n) == '?int'
		return true
	}
	assert f()
}

fn test_mut_option_capture_narrowed_by_early_return() {
	mut o := ?string('hi')
	mut n := ?int(3)
	b := CaptureBox{}
	f := fn [mut o, mut n, b] () string {
		if o == none || n == none {
			return ''
		}
		return b.describe(o) + ' ' + capture_describe(n)
	}
	assert f() == 'string hi int 3'
}

fn option_or(x ?int) int {
	return x or { -1 }
}

fn (b CaptureBox) option_or[T](x T, fallback int) int {
	return x or { fallback }
}

fn test_mut_option_capture_passed_as_option() {
	mut n := ?int(3)
	mut empty := ?int(none)
	b := CaptureBox{}
	f := fn [mut n, mut empty, b] () {
		assert option_or(n) == 3
		assert option_or(empty) == -1
		assert b.option_or(n, 5) == 3
		assert b.option_or(empty, 5) == 5
		if n != none {
			assert option_or(n) == 3
		}
	}
	f()
}
