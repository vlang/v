module types

import v.parser
import v.pref

fn generic_array_argument_shape_errors(source string) []TypeError {
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_text('generic_array_argument_shape.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	return tc.errors
}

fn test_inferred_array_parameter_rejects_non_array_arguments() {
	errors := generic_array_argument_shape_errors("module main
fn first[T](values []T) T { return values[0] }
fn main() {
 number := 5
 _ = first(number)
 _ = first(true)
 _ = first('text')
}
")
	assert errors.len == 3, errors.str()
	for error in errors {
		assert error.msg.starts_with('cannot use `'), error.msg
		assert error.msg.contains('as `[]T` in argument 1 to `first`'), error.msg
	}
}

fn test_inferred_array_parameter_rejects_scalar_after_a_valid_instantiation() {
	errors := generic_array_argument_shape_errors('module main
fn first[T](values []T) T { return values[0] }
fn main() {
 _ = first([true, false])
 value := true
 _ = first(value)
}
')
	assert errors.len == 1, errors.str()
	assert errors[0].msg.starts_with('cannot use `bool` as `[]'), errors.str()
}

fn test_inferred_array_parameter_accepts_arrays_aliases_and_forwarding() {
	errors := generic_array_argument_shape_errors('module main
type Numbers = []int
fn first[T](values []T) T { return values[0] }
fn forward[T](values []T) T { return first(values) }
fn fixed_forward[T](values [2]T) T { return first(values) }
fn main() {
 values := [1, 2]
 _ = first(values)
 _ = first(Numbers(values))
 _ = forward(values)
 fixed := [1, 2]!
 _ = first(fixed)
 _ = fixed_forward(fixed)
}
')
	assert errors.len == 0, errors.str()
}

fn test_inferred_mutable_array_parameter_rejects_scalar_arguments() {
	errors := generic_array_argument_shape_errors('module main
fn first[T](mut values []T) T { return values[0] }
fn main() {
 mut value := 5
 _ = first(mut value)
}
')
	assert errors.len == 1, errors.str()
	assert errors[0].msg.contains('as `&[]T` in argument 1 to `first`'), errors.str()
}

fn test_inferred_mutable_array_parameter_accepts_arrays() {
	errors := generic_array_argument_shape_errors('module main
fn first[T](mut values []T) T { return values[0] }
fn main() {
 mut values := [1, 2]
 _ = first(mut values)
}
')
	assert errors.len == 0, errors.str()
}
