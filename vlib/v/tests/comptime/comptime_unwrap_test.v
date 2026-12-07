struct Foo {
	a ?int
	b ?string
}

fn receives_int(a int) {}

fn receives_string(a string) {}

fn test_main() {
	t := Foo{
		a: 1
		b: 'foo'
	}
	mut c := 0
	$for f in t.fields {
		$if f.typ is ?int {
			assert t.$(f.name)?.str() == '1'
			w := t.$(f.name)?
			assert w == 1
			receives_int(w)
			receives_int(t.$(f.name)?)
			c++
		}
		$if f.typ is ?string {
			assert t.$(f.name)?.str() == 'foo'
			a := t.$(f.name)?
			assert a == 'foo'
			receives_string(a)
			receives_string(t.$(f.name)?)
			c++
		}
	}
	assert c == 2
}

struct OptionValueInitializer {
	a int
}

fn OptionValueInitializer.init[T](a T) {
	dump(a)
}

@[heap]
struct Bar {
	field int
}

fn t[T](a ?T) T {
	mut b := a
	if b != none {
		OptionValueInitializer.init(b)
		return b
	}
	assert false
	return T{}
}

fn test_comptime_unwrap_generic_option_local() {
	assert t(Bar{}) == Bar{}
}

fn generic_unwrap[T](value T) []int {
	mut out := []int{}
	$if T is $struct {
		$for field in T.fields {
			$if field.typ is ?int {
				out << value.$(field.name)?
			}
		}
	}
	return out
}

struct PostfixOptionField {
	a ?int
}

fn test_generic_comptime_selector_postfix_unwrap() {
	assert generic_unwrap(PostfixOptionField{
		a: 7
	}) == [7]
}

struct FixedStruct1 {
	a int
	b string
	c ?int
	d ?string
}

struct Encoder {}

fn test_comptime_propagates_reflected_option_fields() {
	fixed := FixedStruct1{123, '456', 789, '321'}
	assert fixed.a.str() == '123'
	assert fixed.b.int() == 456

	assert fixed.c?.str() == '789'
	assert fixed.d?.int() == 321

	e := Encoder{}
	e.encode_struct(fixed)
}

fn (e &Encoder) encode_struct[T](val T) {
	$for field in T.fields {
		$if !field.is_option {
			$if field.typ is int {
				assert val.$(field.name).str() == '123'
			} $else $if field.typ is string {
				assert val.$(field.name).int() == 456
			}
		} $else {
			$if field.typ is ?int {
				assert val.$(field.name)?.str() == '789'
			} $else $if field.typ is ?string {
				assert val.$(field.name)?.int() == 321
			}
		}
	}
}

struct Rows {
mut:
	ints   []int
	names  []string
	counts map[string]int
	text   string
}

struct OptionalRows {
	values ?[]int
}

// The loops below are in non-generic functions: their bindings are typed from
// the reflected field, not from a generic instance.
fn test_for_in_over_reflected_fields_types_the_loop_bindings() {
	mut rows := Rows{
		ints:   [1, 2]
		names:  ['x', 'yz']
		counts: {
			'k': 5
		}
		text:   'ab'
	}
	mut total := 0
	mut seen := []string{}
	$for field in Rows.fields {
		$if field.typ is []int {
			for value in rows.$(field.name) {
				total += value
			}
			for mut value in rows.$(field.name) {
				value *= 10
			}
		} $else $if field.typ is []string {
			for i, value in rows.$(field.name) {
				seen << '${i}=${value}'
			}
		} $else $if field.typ is map[string]int {
			for key, value in rows.$(field.name) {
				seen << key
				total += value
			}
		} $else $if field.typ is string {
			for b in rows.$(field.name) {
				total += b
			}
		}
	}
	assert total == 1 + 2 + 5 + `a` + `b`
	assert seen == ['0=x', '1=yz', 'k']
	assert rows.ints == [10, 20]
}

fn test_for_in_over_reflected_option_field_with_fallback() {
	rows := OptionalRows{}
	mut total := 0
	$for field in OptionalRows.fields {
		for value in rows.$(field.name) or { [4, 5] } {
			total += value
		}
	}
	assert total == 9
}

struct Test {
	a ?string
}

fn foo(a ?string) ? {
	println(a?)
	if a == none {
		assert false
	}
}

fn test_comptime_reflected_option_local_reassignment() {
	v := Test{}
	$for f in Test.fields {
		mut t := v.$(f.name)
		assert t == none
		z := t or { '' }
		assert z == ''
		foo(t)
		t = 'foo'
		assert t != none
		foo(t)
		assert t? == 'foo'
	}
}
