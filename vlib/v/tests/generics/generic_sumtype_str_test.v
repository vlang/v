import pointee_sum

struct None {}

pub type Maybe[T] = None | T

struct MaybeContainer[T] {
	value Maybe[T]
}

struct MaybeOptionalContainer[T] {
	value ?Maybe[T]
}

pub fn (m Maybe[T]) str[T]() string {
	return if m is T {
		x := m as T
		'Some(${x})'
	} else {
		'Noth'
	}
}

pub fn some[T](v T) Maybe[T] {
	return Maybe[T](v)
}

pub fn noth[T]() Maybe[T] {
	return Maybe[T](None{})
}

pub fn (m &Maybe[T]) as_ref[T]() Maybe[&T] {
	return match m {
		None {
			noth[&T]()
		}
		T {
			mut ref := voidptr(unsafe { &m })
			some[&T](ref)
		}
	}
}

fn generic_match_has_value[T](m Maybe[T]) bool {
	return match m {
		T {
			true
		}
		else {
			false
		}
	}
}

fn test_generic_sumtype_str() {
	a := some(123)
	b := some('abc')

	println(a.str())
	println(a)
	println('${a}')
	assert '${a}' == 'Some(123)'

	println(b.str())
	println(b)
	println('${b}')
	assert '${b}' == 'Some(abc)'
}

fn test_generic_sumtype_str_with_ref_variant() {
	value := 123
	ptr := &value
	ref_sum := some[&int](ptr)
	assert typeof(ref_sum).name == 'Maybe[&int]'
	assert ref_sum.str() == 'Some(${ptr_str(ptr)})'
	assert '${ref_sum}' == 'Some(${ptr_str(ptr)})'

	sum := some(123)
	sum_ref := sum.as_ref()
	assert typeof(sum_ref).name == 'Maybe[&int]'
	sum_ref_str := sum_ref.str()
	assert '${sum_ref}' == sum_ref_str
	if sum_ref is &int {
		assert sum_ref_str == 'Some(${ptr_str(sum_ref)})'
	} else {
		assert false
	}
}

fn test_generic_sumtype_match_resolves_variant_type() {
	assert generic_match_has_value(some(123))
	assert !generic_match_has_value(noth[int]())
}

fn test_auto_str_struct_field_with_generic_sumtype_str() {
	c := MaybeContainer[int]{
		value: some(456)
	}
	assert '${c}'.contains('value: Some(456)')
}

fn test_auto_str_optional_field_with_generic_sumtype_str() {
	c := MaybeOptionalContainer[int]{
		value: some(789)
	}
	assert '${c}'.contains('Some(789)')
}

// `pointee_sum.Number` has an `int` variant: an `is` or a `match` arm that
// tests `Maybe[&int]` for its `&int` variant must take that variant, not the
// `int` of another sum type.
fn (m Maybe[T]) or_else[T](fallback T) T {
	return match m {
		T { m }
		None { fallback }
	}
}

fn test_pointer_variant_of_a_generic_sum_type() {
	value := 123
	ptr := &value
	some := Maybe[&int](ptr)
	assert some.str() == 'Some(${ptr_str(ptr)})'
	fallback := 0
	held := some.or_else(&fallback)
	assert *held == 123
	noth := Maybe[&int](None{})
	assert noth.str() == 'Noth'
	missing := noth.or_else(&fallback)
	assert *missing == 0
	five := Maybe[int](5)
	assert five.or_else(0) == 5
}

fn test_module_sum_type_with_the_pointee_variant() {
	number := pointee_sum.Number(7)
	assert number is int
	if number is int {
		assert number == 7
	}
}

// not named `Option` to avoid conflicts with the built-in type:
type MyOption[T] = Error | None | T

fn unwrap_if[T](o MyOption[T]) T {
	if o is T {
		return o
	}
	panic('no value')
}

fn unwrap_match[T](o MyOption[T]) string {
	match o {
		None {
			return 'none'
		}
		Error {
			return 'none'
		}
		T {
			return 'value'
		}
	}
}

fn test_generic_sumtype_unwrapping() {
	y := MyOption[bool](false)

	assert unwrap_if(y) == false
	assert unwrap_match(y) == 'value'
}

fn test_generic_sumtype_auto_str() {
	x := MyOption[string]('hi')
	y := MyOption[bool](None{})
	assert '${x}, ${y}' == "MyOption[string]('hi'), MyOption[bool](None{})"
}

struct Foo[T] {
	x T
}

struct Bar[T] {
	x T
}

type MyType[T] = Bar[T] | Foo[T]

fn test_generic_struct_members() {
	// TODO: this is currently needed to properly resolve that variant's type:
	_ = Bar[string]{''}

	f := Foo[string]{'hi'}
	t := MyType[string](f)
	assert t.type_name() == 'Foo[string]'
	// accessing a field common to all variants, just like with a normal sumtype:
	assert t.x == 'hi'
}

type MultiGeneric[X, Y, Z] = X | Y | Z

fn test_multi_generic_type() {
	mut m := MultiGeneric[bool, int, string](1234)
	m = 'hi'
	match m {
		bool {
			assert false
		}
		int {
			assert false
		}
		string {
			return
		}
	}

	assert false
}

type Name[T] = T | int | string

fn test_generic_sumtype_repeated_variant() {
	a := Name[int](123)
	assert dump(a) == Name[int](123)
	println(a)
}

pub type Result[S] = Ok[S] | string

pub fn (x Result[S]) unwrap[S]() !S {
	match x {
		Ok[S] {
			return x.value
		}
		string {
			return error(x)
		}
	}
}

struct Ok[S] {
	value S
}

pub fn ok[S](value S) Result[S] {
	return Ok[S]{value}
}

fn test_generic_symtype_init_in_generic_fn_call() {
	x := ok[int](42)
	ret := x.unwrap() or { 0 }

	println(ret)
	assert ret == 42
}
