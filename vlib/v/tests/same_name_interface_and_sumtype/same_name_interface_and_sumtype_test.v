module main

import calling_mod
import pkg.iface_mod
import selecting_mod
import struct_mod { Any, Box, Choice, Items, Level, Names }
import sum_mod

struct Own {
	n int = 5
}

struct Part {
	n int = 8
}

type Mixed = bool | string

type Code = bool | string

type Subject = bool | int | string

struct Pair {
	a int
	b int
}

struct Owner {
	value  Any    = Any{}
	choice Choice = Choice{}
}

struct GenericOwner[T] {
	item   T
	choice Choice = Choice{}
}

fn test_an_interface_keeps_its_own_module_when_another_module_has_a_sum_type_of_the_same_name() {
	holder := iface_mod.Holder{
		label: 'hi'
	}
	value := holder.get() or { panic('expected a value') }
	assert value is string
	assert sum_mod.describe(sum_mod.Any('hi')) == 'string'
	assert sum_mod.describe(sum_mod.Any(1)) == 'int'
}

fn new_any() Any {
	return Any{}
}

fn maybe_any() ?Any {
	return Any{}
}

fn any_n(value Any) int {
	return value.n
}

fn holds_int(choice Choice) bool {
	return choice is int
}

fn test_an_empty_literal_of_a_selected_struct_is_not_a_sum_type_of_the_same_name() {
	mut value := Any{}
	assert value.n == 7
	value = Any{
		n: 1
	}
	assert value.n == 1
	value = Any{}
	assert value == Any{}
	pointer := &Any{}
	assert pointer.n == 7
	assert [Any{}].map(it.n) == [7]
	assert []Any{len: 2, init: Any{}}[1].n == 7
	assert new_any().n == 7
	assert any_n(Any{}) == 7
	optional := maybe_any() or {
		Any{
			n: 2
		}
	}
	assert optional.n == 7
	assert Owner{}.value.n == 7
	assert selecting_mod.Holder{}.value.n == 7
	assert selecting_mod.GenericHolder[int]{}.value.n == 7
	assert []Any{len: 2}[1].n == 7
	assert $zero(Any).n == 7
}

fn test_an_empty_literal_of_a_selected_sum_type_keeps_its_own_first_variant() {
	assert Choice{} is int
	assert struct_mod.Choice{} is int
	assert sum_mod.Choice{} is string
	assert selecting_mod.new_mixed() is int
	mut choice := Choice('x')
	choice = Choice{}
	assert choice is int
	assert Owner{}.choice is int
	assert holds_int(GenericOwner[string]{}.choice)
	assert calling_mod.kept_types()
}

fn test_a_cast_to_a_selected_sum_type_in_a_branch_keeps_its_own_variants() {
	for n in 0 .. 2 {
		by_match := match n {
			0 { Choice('x') }
			else { Choice(1) }
		}
		by_if := if n == 0 { Choice('x') } else { Choice(1) }
		if n == 0 {
			assert by_match is string
			assert by_if is string
		} else {
			assert by_match is int
			assert by_if is int
		}
	}
}

fn test_an_empty_literal_of_a_selected_alias_or_generic_struct_is_not_a_sum_type() {
	items := Items{}
	assert items.len == 0
	assert []Items{len: 2}[1].len == 0
	assert Box[int]{}.size == 9
	assert Box[Any]{}.value.n == 7
}

fn test_an_empty_literal_of_a_main_type_is_not_a_sum_type_of_the_same_name() {
	assert Own{}.n == 5
	assert selecting_mod.zero[Own]().n == 5
	assert Part{}.n == 8
	assert selecting_mod.zero[Part]().n == 8
	assert selecting_mod.new_part().n == 3
	assert Mixed{} is bool
	assert selecting_mod.zero[Mixed]() is bool
	assert selecting_mod.zero[Any]().n == 7
	assert selecting_mod.zero[Choice]() is int
	assert selecting_mod.zero[sum_mod.Choice]() is string
}

fn default_in_a_branch(subject Subject) (int, bool) {
	match subject {
		int, string { return Any{}.n, Choice{} is int }
		bool { return 0, false }
	}
}

fn test_the_branch_of_several_types_has_the_same_empty_literal_for_each_one() {
	for subject in [Subject(1), Subject('a')] {
		n, first_variant := default_in_a_branch(subject)
		assert n == 7
		assert first_variant
	}
	assert calling_mod.empty_error_is_string(calling_mod.Input(1))
	assert calling_mod.empty_error_is_string(calling_mod.Input('a'))
}

fn sum_of_defaults[T]() int {
	mut sum := 0
	$for field in T.fields {
		if Choice{} is int {
			sum += Any{}.n
		}
	}
	return sum
}

fn test_an_empty_literal_in_the_body_of_a_comptime_loop() {
	mut sum := 0
	$for field in Pair.fields {
		if Choice{} is int {
			sum += Any{}.n
		}
	}
	assert sum == 14
	assert sum_of_defaults[Pair]() == 14
}

fn last_n[T](_ T) int {
	values := []Any{len: 2}
	by_name := map[string]Any{}
	mut choices := []Choice{}
	choices << Choice(3)
	if choices[0] !is int || []Choice{len: 1, init: Choice{}}[0] !is int { return 0 }
	return values[1].n + by_name['none'].n
}

fn test_the_missing_elements_of_a_container_of_a_selected_struct() {
	assert [1, 2].map([]Any{len: it})[1][1].n == 7
	assert [][]Any{len: 1, init: []Any{len: 2}}[0][1].n == 7
	assert [][2]Any{len: 1}[0][1].n == 7
	by_name := $zero(map[string]Any)
	assert by_name['none'].n == 7
	assert last_n(1) == 14
}

fn test_an_empty_literal_of_a_selected_alias_is_not_a_struct_of_the_same_name() {
	names := Names{}
	assert names.len == 0
}

fn test_a_map_of_a_selected_alias_keeps_the_alias() {
	mut levels := map[string]Level{}
	levels['a'] = 3
	assert levels['a'].str() == 'level 3'
}

struct DetailedError {
	Error
	detail string
}

fn (e DetailedError) msg() string {
	return e.detail
}

fn fail_with_detail() ! {
	return DetailedError{
		detail: 'detail'
	}
}

fn test_a_sum_type_named_like_a_builtin_struct_does_not_replace_it() {
	assert Error{}.msg() == ''
	assert DetailedError{}.code() == 0
	fail_with_detail() or { assert err.msg() == 'detail' }
	assert sum_mod.Error{} is string
	assert sum_mod.new_error() is string
}

fn test_the_missing_elements_keep_the_types_of_the_file_of_the_struct() {
	assert calling_mod.kept_types_of_rows()
}

fn test_a_default_inside_a_default_keeps_the_types_of_its_file() {
	assert calling_mod.kept_types_of_nested()
}

fn test_an_option_of_a_selected_sum_type_in_a_container_keeps_its_own_variants() {
	mut by_name := map[string]?Choice{}
	by_name['a'] = Choice(1)
	named := by_name['a'] or { Choice('none') }
	assert named is int
	mut values := []?Choice{len: 1}
	values[0] = Choice(2)
	value := values[0] or { Choice('none') }
	assert value is int
}

fn test_a_field_of_a_generic_struct_keeps_the_selected_type() {
	owner := GenericOwner[string]{}
	assert owner.choice is int
	given := GenericOwner[string]{
		choice: Choice('x')
	}
	assert given.choice is string
}

fn test_a_default_of_a_generic_struct_keeps_a_type_argument_of_main() {
	holder := selecting_mod.SlotHolder[Code]{}
	assert holder.slot.size == 6
	assert holder.slot.item is bool
	assert selecting_mod.code_is_int(struct_mod.Code(1))
}

const main_part = Part{
	n: 21
}

const wanted = 3

// Outer has a namesake sum type in `sum_mod`; Inner has none.
struct Outer {
	part Part = Part{}
}

struct Inner {
	part Part = Part{}
}

struct Nested {
	inner Inner
	part  Part = Part{}
}

struct Plain {
	part Part
}

struct NestedDefault {
	outer Outer = Outer{}
	inner Inner = Inner{}
}

fn test_a_default_of_a_main_struct_keeps_its_types_in_a_generic_function_of_another_module() {
	assert selecting_mod.zero[Outer]().part.n == 8
	assert selecting_mod.filled[Outer]()[1].part.n == 8
	assert selecting_mod.missing[Outer]()[1].part.n == 8
	assert selecting_mod.zero[Inner]().part.n == 8
	assert selecting_mod.filled[Inner]()[1].part.n == 8
	assert selecting_mod.missing[Inner]()[1].part.n == 8
}

fn test_a_default_of_a_nested_main_struct_keeps_its_types_in_another_module() {
	assert selecting_mod.zero[Nested]().inner.part.n == 8
	assert selecting_mod.zero[Nested]().part.n == 8
	assert selecting_mod.filled[Nested]()[1].inner.part.n == 8
	assert selecting_mod.missing[Nested]()[1].inner.part.n == 8
	assert selecting_mod.zero[Plain]().part.n == 8
	assert selecting_mod.filled[Plain]()[1].part.n == 8
	assert selecting_mod.missing[Plain]()[1].part.n == 8
	assert selecting_mod.zero[NestedDefault]().outer.part.n == 8
	assert selecting_mod.filled[NestedDefault]()[1].inner.part.n == 8
}

fn maybe_part() ?Part {
	return none
}

struct Lowered {
	by_match   Part = match wanted {
		3 { Part{} }
		else {
			Part{
				n: 1
			}
		}
	}
	by_if      Part = if wanted == 3 { Part{} } else { main_part }
	by_guard   Part = if part := maybe_part() { part } else { Part{} }
	by_or      Part = maybe_part() or { Part{} }
	by_update  Part = Part{
		...main_part
	}
	by_name    map[string]Part = {
		'a': Part{}
	}
	listed     []Part = [Part{}, main_part]
	filled     []Part = []Part{len: 2, init: Part{}}
	missing    []Part = []Part{len: 2}
	optional   ?Part  = Part{}
	code       Code   = Code('x')
	empty_code Code   = Code{}
}

fn check_lowered(value Lowered) {
	assert value.by_match.n == 8
	assert value.by_if.n == 8
	assert value.by_guard.n == 8
	assert value.by_or.n == 8
	assert value.by_update.n == 21
	assert value.by_name['a'].n == 8
	assert value.listed[0].n == 8
	assert value.listed[1].n == 21
	assert value.filled[1].n == 8
	assert value.missing[1].n == 8
	optional := value.optional or {
		Part{
			n: 0
		}
	}
	assert optional.n == 8
	assert value.code is string
	assert value.empty_code is bool
}

fn test_a_lowered_default_of_a_main_struct_keeps_its_types_in_another_module() {
	check_lowered(Lowered{})
	check_lowered(selecting_mod.zero[Lowered]())
	check_lowered(selecting_mod.filled[Lowered]()[1])
	check_lowered(selecting_mod.missing[Lowered]()[1])
}

interface Shape {
	name() string
}

type Number = f64

struct Square {
	side int = 3
}

fn (s Square) name() string {
	return 'square ${s.side}'
}

fn (s Square) area() int {
	return s.side * s.side
}

struct Circle {
	radius int = 4
}

fn (c Circle) name() string {
	return 'circle ${c.radius}'
}

fn same_shape(shape Shape) Shape {
	return shape
}

struct ShapeLeaf {
	shape Shape = Shape(Square{
		side: 8
	})
}

struct ShapeBranch {
	leaf ShapeLeaf
}

struct ShapeHolder {
	shape    Shape = Shape(Square{})
	boxed    Shape = Square{
		side: 5
	}
	list     []Shape          = [Shape(Square{}), Shape(Circle{})]
	by_name  map[string]Shape = {
		'a': Shape(Circle{})
	}
	optional ?Shape = Shape(Circle{})
	pointer  &Shape = &Shape(Circle{
		radius: 1
	})
	by_if    Shape = if wanted == 3 { Shape(Circle{}) } else { Shape(Square{}) }
	called   Shape = same_shape(Square{
		side: 6
	})
	checked  bool   = Shape(Square{}) is Square
	square   Square = Shape(Square{
		side: 7
	}) as Square
	numbers  []Number = [Number(1.5)]
	branch   ShapeBranch
}

fn check_shapes(holder ShapeHolder) {
	assert holder.shape is Square
	assert holder.shape.name() == 'square 3'
	assert holder.boxed.name() == 'square 5'
	assert holder.list[0] is Square
	assert holder.list[1] is Circle
	assert holder.list[1].name() == 'circle 4'
	by_name := holder.by_name['a'] or { Shape(Square{}) }
	assert by_name.name() == 'circle 4'
	optional := holder.optional or { Shape(Square{}) }
	assert optional is Circle
	assert holder.pointer.name() == 'circle 1'
	assert holder.by_if.name() == 'circle 4'
	assert holder.called.name() == 'square 6'
	assert holder.checked
	assert holder.square.side == 7
	assert holder.numbers == [Number(1.5)]
	assert holder.branch.leaf.shape.name() == 'square 8'
}

fn test_a_default_cast_to_an_interface_of_main_keeps_its_type() {
	assert int(selecting_mod.area_of(Square{})) == 9
	check_shapes(ShapeHolder{})
	check_shapes(selecting_mod.zero[ShapeHolder]())
	check_shapes(selecting_mod.filled[ShapeHolder]()[1])
	check_shapes(selecting_mod.missing[ShapeHolder]()[1])
	// The declaration still has its own types after the calls above.
	check_shapes(ShapeHolder{})
}

// Failed has a namesake sum type in `sum_mod`; Broken has none.
struct Failed {
	code int   = 3
	err  Error = Error{}
}

struct Broken {
	code   int   = 3
	err    Error = Error{}
	failed Failed
	list   []Error = [Error{}]
}

fn test_a_default_of_a_builtin_struct_keeps_its_type_in_another_module() {
	for failed in [Failed{}, calling_mod.zero[Failed](), calling_mod.filled[Failed]()[1],
		calling_mod.missing[Failed]()[1]] {
		assert failed.code == 3
		assert failed.err.msg() == ''
		assert failed.err.code() == 0
	}
	for broken in [Broken{}, calling_mod.zero[Broken](), calling_mod.filled[Broken]()[1],
		calling_mod.missing[Broken]()[1]] {
		assert broken.err.msg() == ''
		assert broken.failed.code == 3
		assert broken.failed.err.code() == 0
		assert broken.list[0].msg() == ''
	}
}
