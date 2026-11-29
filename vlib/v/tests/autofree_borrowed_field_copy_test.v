// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree -gc none
// A function doesn't own its by-value parameters under -autofree, so a local copied from a
// parameter's field gets its own copy instead of dropping the field the caller still uses.
struct Value {
	text string
}

struct Test {
	value ?Value
	names []string
}

struct Expr {
	factor Test
	label  string
}

fn has_value(e Expr) bool {
	test := e.factor
	return test.value != none
}

fn first_name(e Expr) string {
	names := e.factor.names
	if names.len == 0 {
		return ''
	}
	return names[0]
}

fn label_twice(e Expr) string {
	mut label := e.label
	label += '!'
	return label + e.label
}

fn ref_value(e &Expr) bool {
	test := e.factor
	return test.value != none
}

fn test_a_copy_of_a_param_field_keeps_the_callers_value() {
	n := 2
	e := Expr{
		factor: Test{
			value: Value{'hello'.repeat(n)}
			names: ['a'.repeat(n), 'b'.repeat(n)]
		}
		label:  'l'.repeat(n)
	}
	for _ in 0 .. 3 {
		assert has_value(e)
		assert ref_value(&e)
		assert first_name(e) == 'aa'
		assert label_twice(e) == 'll!ll'
	}
	v := e.factor.value or { Value{} }
	assert v.text == 'hellohello'
	assert e.factor.names == ['aa', 'bb']
	assert e.label == 'll'
}
