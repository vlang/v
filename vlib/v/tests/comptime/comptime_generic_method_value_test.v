struct GenericMethodHolder[T] {
	value T
}

fn (h GenericMethodHolder[T]) names[U](_ U) string {
	return '${T.name},${U.name}'
}

struct GenericCallbackHolder[T] {
	value T
}

fn (h GenericCallbackHolder[T]) with_arg[U](arg U) string {
	return '${h.value}${arg}'
}

fn (h GenericCallbackHolder[T]) is_big[U](arg U) bool {
	return arg > 1
}

@[heap; minify]
struct ComptimeFieldsOwner {
	a int
	b string
}

fn (o ComptimeFieldsOwner) takes_params(_left int, _right string) {}

enum ComptimeEnum {
	red
	green
}

type ComptimeSum = int | string

// Its field has the name of a generic method, so `box.with_arg[key]` is a map lookup.
struct ComptimeBox {
	with_arg map[string]string
}

fn new_comptime_box(value string) ComptimeBox {
	return ComptimeBox{{
		'k': value
	}}
}

fn (b ComptimeBox) me() ComptimeBox {
	return b
}

fn find_comptime_box(name string) ?ComptimeBox {
	if name == 'a' { return new_comptime_box('found') }
	return none
}

fn new_comptime_box_pair(value string) (ComptimeBox, int) {
	return new_comptime_box(value), 1
}

fn new_comptime_box_with_key(value string) (ComptimeBox, string) {
	return new_comptime_box(value), 'k'
}

type ComptimeBoxSum = ComptimeBox | int

fn test_generic_method_value_in_comptime_fields_loop() {
	h := GenericMethodHolder[string]{'q'}
	mut names := []string{}
	$for field in ComptimeFieldsOwner.fields {
		f := h.names[int]
		names << '${field.name} ${f(1)}'
	}
	assert names == ['a string,int', 'b string,int']
}

fn test_generic_method_value_in_comptime_methods_loop() {
	h := GenericMethodHolder[string]{'q'}
	mut names := []string{}
	$for method in GenericMethodHolder[string].methods {
		f := h.names[int]
		names << '${method.name} ${f(1)}'
	}
	assert names == ['names string,int']
}

fn test_generic_method_value_as_array_callback_in_comptime_loop() {
	h := GenericCallbackHolder[string]{'q'}
	mut runs := 0
	$for field in ComptimeFieldsOwner.fields {
		assert [1, 2].map(h.with_arg[int]) == ['q1', 'q2'], field.name
		assert ['x'].map(h.with_arg[string]) == ['qx']
		assert [1, 2].any(h.is_big[int])
		assert ![0, 1].any(h.is_big[int])
		assert [2, 3].all(h.is_big[int])
		assert ![1, 2].all(h.is_big[int])
		assert [1, 2, 3].filter(h.is_big[int]) == [2, 3]
		assert [1, 2, 3].count(h.is_big[int]) == 2
		assert [1, 2, 3].filter(h.is_big[int]).map(h.with_arg[int]) == ['q2', 'q3']
		runs++
	}
	assert runs == 2
}

fn test_generic_method_value_in_comptime_values_loop() {
	h := GenericCallbackHolder[string]{'q'}
	mut names := []string{}
	$for item in ComptimeEnum.values {
		f := h.with_arg[int]
		names << '${item.name} ${f(1)} ${[2].map(h.with_arg[int])}'
	}
	assert names == ["red q1 ['q2']", "green q1 ['q2']"]
}

fn test_generic_method_value_in_comptime_variants_loop() {
	h := GenericCallbackHolder[string]{'q'}
	mut names := []string{}
	$for variant in ComptimeSum.variants {
		f := h.with_arg[int]
		names << '${typeof(variant.typ).name} ${f(1)} ${[2].map(h.with_arg[int])}'
	}
	assert names == ["int q1 ['q2']", "string q1 ['q2']"]
}

fn test_generic_method_value_in_comptime_attributes_loop() {
	h := GenericCallbackHolder[string]{'q'}
	mut names := []string{}
	$for attr in ComptimeFieldsOwner.attributes {
		f := h.with_arg[int]
		names << '${attr.name} ${f(1)} ${[2].map(h.with_arg[int])}'
	}
	assert names == ["heap q1 ['q2']", "minify q1 ['q2']"]
}

fn test_generic_method_value_in_comptime_params_loop() {
	h := GenericCallbackHolder[string]{'q'}
	mut names := []string{}
	$for method in ComptimeFieldsOwner.methods {
		$for param in method.params {
			f := h.with_arg[int]
			names << '${method.name} ${param.name} ${f(1)} ${[2].map(h.with_arg[int])}'
		}
	}
	assert names == ["takes_params _left q1 ['q2']", "takes_params _right q1 ['q2']"]
}

fn test_generic_method_value_in_nested_comptime_loops() {
	h := GenericCallbackHolder[string]{'q'}
	mut names := []string{}
	$for field in ComptimeFieldsOwner.fields {
		$for item in ComptimeEnum.values {
			f := h.with_arg[int]
			names << '${field.name} ${item.name} ${f(1)} ${[2].map(h.with_arg[int])}'
		}
	}
	assert names == ["a red q1 ['q2']", "a green q1 ['q2']", "b red q1 ['q2']", "b green q1 ['q2']"]
}

fn test_branch_locals_in_loop_dependent_expressions() {
	key := 'k'
	mut values := []string{}
	$for field in ComptimeFieldsOwner.fields {
		from_if := if field.name == 'a' {
			s := new_comptime_box('if')
			s.me().with_arg[key]
		} else {
			'-'
		}
		from_match := match field.name {
			'a' {
				s := new_comptime_box('match')
				s.me().with_arg[key]
			}
			else {
				'-'
			}
		}
		from_or := find_comptime_box(field.name) or {
			s := new_comptime_box('or')
			s.me()
		}
		from_guard := if box := find_comptime_box(field.name) {
			box.me().with_arg[key]
		} else {
			'-'
		}
		from_unsafe := unsafe {
			s := new_comptime_box(field.name)
			s.me().with_arg[key]
		}
		values << [from_if, from_match, from_or.with_arg[key], from_guard, from_unsafe].join(' ')
	}
	assert values == ['if match found found a', '- - or - b']
}

fn comptime_branch_locals[T](_ T) []string {
	key := 'k'
	mut values := []string{}
	$for field in T.fields {
		value := if field.name == 'a' {
			s := new_comptime_box('generic')
			s.me().with_arg[key]
		} else {
			field.name
		}
		values << value
	}
	return values
}

fn test_branch_locals_in_loop_dependent_expressions_of_generic_fn() {
	assert comptime_branch_locals(ComptimeFieldsOwner{}) == ['generic', 'b']
	assert comptime_branch_locals(ComptimeBox{}) == ['with_arg']
}

fn test_shadowed_generic_method_receiver_in_comptime_loop() {
	h := GenericCallbackHolder[string]{'q'}
	a := h
	it := h
	key := 'k'
	mut values := []string{}
	$for field in ComptimeFieldsOwner.fields {
		from_if := if field.name == 'a' {
			h := new_comptime_box('inner')
			h.with_arg[key]
		} else {
			'-'
		}
		boxes := [new_comptime_box('y'), new_comptime_box('x')]
		from_it := field.name + boxes.map(it.with_arg[key]).join('')
		from_sorted := field.name + boxes.sorted(a.with_arg[key] < b.with_arg[key])[0].with_arg[key]
		values << [from_if, from_it, from_sorted].join(' ')
	}
	assert values == ['inner ayx ax', '- byx bx']
	assert a.with_arg(1) + it.with_arg(2) == 'q1q2'
}

fn test_smartcast_operand_in_comptime_loop() {
	value := ComptimeBoxSum(new_comptime_box('cast'))
	key := 'k'
	mut results := []bool{}
	$for field in ComptimeFieldsOwner.fields {
		results << value is ComptimeBox && value.me().with_arg[key] != field.name
		results << value !is ComptimeBox || value.me().with_arg[key] == field.name
	}
	assert results == [true, false, true, false]
}

fn test_if_guard_receiver_in_comptime_loop() {
	key := 'k'
	mut values := []string{}
	$for field in ComptimeFieldsOwner.fields {
		if box := find_comptime_box('a') {
			values << field.name + box.me().with_arg[key]
		}
		if other := find_comptime_box(field.name) {
			values << field.name + other.me().with_arg[key] + [1].map('${it}').join('')
		}
	}
	assert values == ['afound', 'afound1', 'bfound']
}

fn test_multi_return_receiver_in_comptime_loop() {
	h := GenericCallbackHolder[string]{'q'}
	// A value with the name of a builtin struct is still no type argument.
	array := 'k'
	mut values := []string{}
	$for field in ComptimeFieldsOwner.fields {
		box, n := new_comptime_box_pair(field.name)
		values << field.name + box.me().with_arg[array] + n.str() + [2].map(h.with_arg[int])[0]
	}
	assert values == ['aa1q2', 'bb1q2']
}

fn test_index_named_as_a_type_in_comptime_loop() {
	mut values := []string{}
	$for field in ComptimeFieldsOwner.fields {
		// The locals of a loop-dependent multi-return are not declared before the unroll.
		box, rune := new_comptime_box_with_key(field.name)
		values << field.name + box.me().with_arg[rune]
	}
	assert values == ['aa', 'bb']
}
