// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree -gc none
// A function doesn't own its by-value parameters under -autofree, so a local copied from a
// parameter's field, by declaration or by assignment, gets its own copy instead of dropping
// the field the caller still uses.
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

fn replaced_value(e Expr, n int) bool {
	mut test := Test{
		names: ['x'.repeat(n)]
	}
	test = e.factor
	return test.value != none
}

fn replaced_names(e Expr, n int) string {
	mut names := ['y'.repeat(n)]
	names = e.factor.names
	return names[1]
}

fn replaced_label(e Expr, n int) string {
	mut label := 'z'.repeat(n)
	label = e.label
	label += '?'
	return label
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
		assert replaced_value(e, n)
		assert replaced_names(e, n) == 'bb'
		assert replaced_label(e, n) == 'll?'
	}
	v := e.factor.value or { Value{} }
	assert v.text == 'hellohello'
	assert e.factor.names == ['aa', 'bb']
	assert e.label == 'll'
}
