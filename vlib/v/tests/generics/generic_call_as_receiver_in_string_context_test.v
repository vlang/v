struct Point {
	x int
}

fn (p Point) label() string {
	return 'x=${p.x}'
}

fn same[T](x T) T {
	return x
}

fn first[T](list []T) T {
	return list[0]
}

fn text(s string) string {
	return s
}

fn show[T](x T) string {
	return text(same(x).str())
}

fn show_explicit[T](x T) string {
	return text(same[T](x).str())
}

fn show_interpolated[T](x T) string {
	return text('${same(x)}')
}

fn show_nested[T](x T) string {
	return text(same(first([x])).str())
}

fn show_label[T](x T) string {
	return text(same(x).label())
}

enum Color {
	red
	green
}

interface Named {
	label() string
}

fn show_enum[T](x T) string {
	color := Color.green
	return text(same(color).str())
}

fn show_map[T](x T) string {
	pairs := {
		'k': 'v'
	}
	return text(same(pairs).str())
}

fn show_interface[T](x T) string {
	named := Named(Point{4})
	return text(same(named).label())
}

fn show_index[T](x T) string {
	words := ['a', 'b']
	return text(same(words)[1])
}

fn show_array_method[T](x T) string {
	words := ['a', 'b']
	return text(same(words).first())
}

fn show_sum[T](x T) string {
	n := 1
	return text('.' + same(n).str() + '.')
}

fn show_format[T](x T) string {
	number := 1.5
	return text('${same(number):.2f}')
}

fn test_the_operand_of_an_outer_string_expression_does_not_get_its_type() {
	assert same('s') == 's'
	assert show_enum(1.5) == 'green'
	assert show_map(1.5) == "{'k': 'v'}"
	assert show_interface(1.5) == 'x=4'
	assert show_index(1.5) == 'b'
	assert show_array_method(1.5) == 'a'
	assert show_sum(1.5) == '.1.'
	assert show_format(1.5) == '1.50'
}

fn test_the_receiver_does_not_get_the_type_that_the_result_has() {
	// The `string` instances have to exist: they were called for every `T`.
	assert show('s') == 's'
	assert show(1.5) == '1.5'
	assert show(7) == '7'
	assert show(true) == 'true'
	assert show_explicit('s') == 's'
	assert show_explicit(1.5) == '1.5'
	assert show_interpolated('s') == 's'
	assert show_interpolated(1.5) == '1.5'
	assert show_nested('s') == 's'
	assert show_nested(1.5) == '1.5'
	assert show_label(Point{3}) == 'x=3'
}

struct Vec[T] {
	x T
	y T
}

fn vec[T](x T, y T) Vec[T] {
	return Vec[T]{x, y}
}

fn returned[T]() Vec[T] {
	return vec(1.0, 1.0)
}

fn assigned_in_parentheses[T]() T {
	mut v := Vec[T]{}
	v = (vec(1.0, 1.0))
	return v.x
}

fn returned_from_unsafe[T]() Vec[T] {
	return unsafe { vec(1.0, 1.0) }
}

fn test_literal_arguments_follow_the_type_of_the_result() {
	// Both instances of `vec` exist, so the literals alone would choose the one for `f64`.
	assert vec(f64(3), f64(3)).x == 3
	assert vec(f32(2), f32(2)).x == 2
	assert returned[f32]().x == 1
	assert returned[f64]().x == 1
	assert assigned_in_parentheses[f32]() == 1
	assert returned_from_unsafe[f32]().x == 1
}
