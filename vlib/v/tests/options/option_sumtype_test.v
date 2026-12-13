pub type TType = []int | string

pub fn teste() ?TType {
	return TType([1, 2])
}

fn test_optional_sumtype_array_cast() {
	x := teste()
	if x != none {
		if x is []int {
			dump(x)
			y := x as []int
			assert y == [1, 2]
			return
		}
	}
	assert false
}

type SumType = u16 | u32

fn wrap[T](x T) ?T {
	return ?T(x)
}

fn test_sumtype_explicit_to_option_sumtype() {
	value := SumType(u16(0))
	a := ?SumType(value)
	assert a != none
	assert a? == SumType(u16(0))
}

fn test_sumtype_explicit_to_option_sumtype_generic() {
	value := SumType(u16(1))
	a := wrap[SumType](value)
	assert a != none
	assert a? == SumType(u16(1))
}

type Any = ?int | string | ?string

fn test_optional_and_plain_string_variants() {
	b := ?Any(?string('bar'))
	assert b?.str() == "Any(Option('bar'))"

	c := ?Any(string('baz'))
	assert c?.str() == "Any('baz')"

	d := ?Any('baz')
	assert d?.str() == "Any('baz')"
}

struct Bar {
	i int
}

struct Baz {}

type Foo = ?Bar | Baz

// `as`/`is` on an option-type sumtype variant must reference the correct
// union member (`_option_...`), not the plain one. See vlang/v#27478.
fn test_as_is_option_variant() {
	f := Foo(?Bar(Bar{
		i: 5
	}))
	assert f is ?Bar
	got := f as ?Bar
	assert got != none
	assert got?.i == 5

	n := Foo(?Bar(none))
	assert n is ?Bar
	got2 := n as ?Bar
	assert got2 == none

	b := Foo(Baz{})
	assert b is Baz
	assert b !is ?Bar
}
