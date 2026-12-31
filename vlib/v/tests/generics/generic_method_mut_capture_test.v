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

fn (b CaptureBox) text[T](x T) string {
	return '${x}'
}

fn call_closure(f fn ()) {
	f()
}

fn option_pair() (?int, ?string) {
	return none, 'pair'
}

fn clear_option(mut x ?[]int) {
	x = none
}

fn test_write_in_a_branch_ends_the_narrowing_of_an_option_capture() {
	mut n := ?int(3)
	mut o := ?string('hi')
	small := u8(7)
	b := CaptureBox{}
	f := fn [mut n, mut o, small, b] () {
		if n != none {
			if small > 3 {
				n = none
			}
			assert b.describe(n) == '?int Option(none)'
		}
		if o != none {
			if small < 3 {
				assert false
			} else {
				o = none
			}
			assert b.describe(o) == '?string Option(none)'
		} else {
			assert false
		}
		n = 4
		if n == none {
			assert false
		} else {
			assert b.describe(n) == 'int 4'
			match small {
				7 { n = none }
				else {}
			}
			assert b.describe(n) == '?int Option(none)'
		}
	}
	f()
}

fn test_nested_closure_captures_a_narrowed_option_capture() {
	mut n := ?int(3)
	b := CaptureBox{}
	f := fn [mut n, b] () {
		if n != none {
			g := fn [mut n, b] () {
				if n != none {
					n = 8
					assert b.describe(n) == 'int 8'
				} else {
					assert false
				}
			}
			g()
			assert b.describe(n) == 'int 3'
			call_closure(fn [mut n, b] () {
				if n == none {
					return
				}
				n = none
				assert b.describe(n) == '?int Option(none)'
			})
			// The closures changed their own copies.
			assert b.describe(n) == 'int 3'
			if n != none {
				assert b.describe(n) == 'int 3'
			} else {
				assert false
			}
		} else {
			assert false
		}
	}
	f()
}

fn test_option_capture_takes_a_smaller_integer() {
	mut n := ?int(3)
	small := u8(7)
	b := CaptureBox{}
	f := fn [mut n, small, b] () string {
		if n == none {
			return ''
		}
		n = small
		return b.describe(n)
	}
	assert f() == '?int Option(7)'
	// The storage of the capture was written, not its address.
	assert f() == '?int Option(7)'
}

fn test_write_in_a_loop_ends_the_narrowing_of_an_option_capture() {
	mut n := ?int(3)
	b := CaptureBox{}
	f := fn [mut n, b] () []string {
		mut seen := []string{}
		if n != none {
			for _ in 0 .. 2 {
				seen << b.text(n)
				n = none
			}
		}
		n = 1
		if n != none {
			for i := 0; i < 2; i++ {
				seen << b.text(n)
				if i == 0 {
					n = none
				}
			}
		}
		for i in 0 .. 2 {
			if n == none {
				n = i
				continue
			}
			seen << b.describe(n).all_after(' ')
		}
		return seen
	}
	assert f() == ['Option(3)', 'Option(none)', 'Option(1)', 'Option(none)', 'Option(0)']
}

fn test_defer_reads_the_whole_option_capture() {
	mut n := ?int(3)
	b := CaptureBox{}
	f := fn [mut n, b] () string {
		mut text := ''
		if n != none {
			defer {
				assert b.text(n) == 'Option(none)'
			}
			text = b.text(n)
			n = none
		}
		return text
	}
	assert f() == '3'
}

fn test_other_writes_end_the_narrowing_of_an_option_capture() {
	mut n := ?int(3)
	mut o := ?string('hi')
	mut l := ?[]int([1])
	small := u8(7)
	b := CaptureBox{}
	f := fn [mut n, mut o, mut l, small, b] () {
		if n != none {
			n, o = none, 'z'
			assert b.text(n) == 'Option(none)'
		}
		n = 5
		if n != none {
			n, o = option_pair()
			assert b.text(n) == 'Option(none)'
			assert b.text(o) == "Option('pair')"
		}
		n = 6
		if n != none {
			n, o = if small > 3 { ?int(none), ?string('x') } else { ?int(1), ?string('y') }
			assert b.text(n) == 'Option(none)'
			assert b.text(o) == "Option('x')"
		}
		if l != none {
			clear_option(mut l)
			assert b.text(l) == 'Option(none)'
		}
	}
	f()
}

fn test_write_through_a_pointer_to_an_option_capture() {
	mut n := ?int(3)
	b := CaptureBox{}
	f := fn [mut n, b] () {
		p := &n
		if n != none {
			unsafe {
				*p = none
			}
			assert b.text(n) == 'Option(none)'
		}
	}
	f()
}

struct CaptureHolder[T] {
	value T
}

fn (h CaptureHolder[T]) describe_both[U](value U) string {
	return '${T.name},${U.name}:${value}'
}

fn test_option_capture_as_argument_of_a_generic_receiver() {
	mut n := ?int(3)
	h := CaptureHolder[string]{'a'}
	f := fn [mut n, h] () {
		assert h.describe_both(n) == 'string,?int:Option(3)'
		if n != none {
			assert h.describe_both(n) == 'string,int:3'
			n = none
			assert h.describe_both(n) == 'string,?int:Option(none)'
		}
	}
	f()
}
