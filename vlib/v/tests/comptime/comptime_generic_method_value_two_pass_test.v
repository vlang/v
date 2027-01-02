// A `comptime fn` makes the compiler check generic instances once more before it runs the
// function. That pass binds the generic method values of `$for` bodies, which are unrolled
// only after it.
struct TwoPassHolder[T] {
	value T
}

fn (h TwoPassHolder[T]) with_arg[U](arg U) string {
	return '${h.value}${arg}'
}

struct TwoPassFields {
	a int
	b string
}

comptime fn two_pass_double(value int) int {
	return value * 2
}

enum TwoPassDoubled {
	four = two_pass_double(2)
}

fn test_generic_method_value_in_comptime_loop_after_compile_time_execution() {
	h := TwoPassHolder[string]{'q'}
	mut values := []string{}
	$for field in TwoPassFields.fields {
		f := h.with_arg[int]
		values << field.name + f(3) + [1, 2].map(h.with_arg[int]).join('')
	}
	assert values == ['aq3q1q2', 'bq3q1q2']
	assert int(TwoPassDoubled.four) == 4
}
