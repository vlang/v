type IntFn = fn (int) int

type NewIntFn = fn (int) IntFn

struct Holder {
	f fn (int) int = unsafe { nil }
}

struct Box[T] {
	value T
}

struct Caller {}

fn (c Caller) call(f fn (int) int, x int) int {
	return f(x)
}

fn (c Caller) same[T](value T) T {
	return value
}

fn inc(x int) int {
	return x + 1
}

fn twice(x int) int {
	return x * 2
}

fn new_inc(_ int) IntFn {
	return inc
}

fn same[T](value T) T {
	return value
}

fn wrap[T](value T) []T {
	return [value]
}

fn box[T](value T) Box[T] {
	return Box[T]{value}
}

fn optional[T](value T) ?T {
	return value
}

fn call_generic[T](f T, x int) int {
	return f(x)
}

fn type_name[T](_ T) string {
	return T.name
}

fn call(f fn (int) int, x int) int {
	return f(x)
}

fn call_alias(f IntFn, x int) int {
	return f(x)
}

fn call_optional(f ?IntFn, x int) int {
	g := f or { return -1 }
	return g(x)
}

fn call_first(list []IntFn, x int) int {
	f := list[0]
	return f(x)
}

fn test_for_mut_function_as_generic_argument() {
	c := Caller{}
	mut results := []int{}
	mut functions := [inc, twice]
	for mut f in functions {
		a := same(f)
		b := wrap(f)
		d := box(f).value
		e := optional(f) or { continue }
		g := c.same(f)
		results << [a(3), b[0](3), d(3), e(3), g(3), call_generic(f, 3)]
		assert type_name(f) == 'fn (int) int'
	}
	assert results == [4, 4, 4, 4, 4, 4, 6, 6, 6, 6, 6, 6]
}

fn test_for_mut_function_alias_as_generic_argument() {
	mut functions := [IntFn(inc), IntFn(fn (x int) int {
		return x - 1
	})]
	mut results := []int{}
	for mut f in functions {
		a := same(f)
		b := wrap(f)
		results << [a(3), b[0](3), call_generic(f, 3)]
		assert type_name(f) == 'IntFn'
	}
	assert results == [4, 4, 4, 2, 2, 2]
	mut makers := [NewIntFn(new_inc)]
	for mut f in makers {
		a := same(f)
		b := a(0)
		assert b(3) == 4
	}
	mut by_name := {
		'a': IntFn(inc)
	}
	for _, mut f in by_name {
		a := same(f)
		assert a(3) == 4
		assert call_generic(f, 3) == 4
	}
}

fn test_for_mut_function_as_argument_or_value() {
	c := Caller{}
	mut functions := [IntFn(inc)]
	for mut f in functions {
		assert call(f, 3) == 4
		assert call_alias(f, 3) == 4
		assert call_optional(f, 3) == 4
		assert call_first([f], 3) == 4
		assert c.call(f, 3) == 4
		assert call(if functions.len > 0 { f } else { twice }, 3) == 4
		a := f
		assert a(3) == 4
		mut b := IntFn(twice)
		b = f
		assert b(3) == 4
		h := Holder{
			f: f
		}
		assert h.f(3) == 4
		list := [f]
		assert list[0](3) == 4
		m := {
			'a': f
		}
		d := m['a'] or { continue }
		assert d(3) == 4
		o := ?IntFn(f)
		e := o or { continue }
		assert e(3) == 4
	}
}

fn test_captured_mutable_function() {
	mut f := IntFn(inc)
	k := fn [mut f] () {
		a := same(f)
		assert a(3) == 4
		assert call(f, 3) == 4
		assert call_generic(f, 3) == 4
		f = twice
		assert f(3) == 6
	}
	k()
	assert f(3) == 4
}

fn call_generic_optional[T](f ?T, x int) int {
	g := f or { return -1 }
	return g(x)
}

fn test_for_mut_optional_function() {
	c := Caller{}
	mut functions := []?IntFn{}
	functions << ?IntFn(inc)
	functions << none
	mut results := []int{}
	for mut f in functions {
		results << [call_optional(f, 3), call_optional(same(f), 3), call_optional(c.same(f), 3),
			call_generic_optional(f, 3)]
	}
	assert results == [4, 4, 4, 4, -1, -1, -1, -1]
	mut by_name := map[string]?IntFn{}
	by_name['a'] = inc
	for _, mut f in by_name {
		assert call_optional(f, 3) == 4
	}
	assert call_optional(functions[0], 3) == 4
}

fn call_first_optional[T](list []T, x int) int {
	f := list[0] or { return -1 }
	return f(x)
}

// Array literals of optional functions.
fn test_array_literal_of_optional_functions() {
	fixed := [?IntFn(inc), ?IntFn(twice)]!
	assert typeof(fixed).name == '[2]?IntFn'
	f := fixed[1] or { inc }
	assert f(5) == 10
	other := [?fn (int) int(inc), ?fn (int) int(twice)]!
	g := other[1] or { inc }
	assert g(5) == 10
	assert call_first_optional([?IntFn(inc)], 5) == 6
}
