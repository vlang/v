type MyType = int | string
type MyType2 = bool | int | string
type MyType3 = string | u64
type MyType4 = ?string | bool

struct Test {
	a MyType
	b MyType2
	c MyType3
	d MyType4
}

fn test_sumtype_struct_field_defaults() {
	t := Test{}
	assert dump(t.a) == MyType(0)
	assert dump(t.b) == MyType2(false)
	assert dump(t.c) == MyType3('')
	assert dump(t.d) == MyType4(?string(none))
}

fn test_sumtype_default_values() {
	x := MyType{}
	println(x)
	assert x == MyType(0)

	y := MyType2{}
	println(y)
	assert y == MyType2(false)

	w := MyType3{}
	println(w)
	assert w == MyType3('')

	z := MyType4{}
	println(z)
	assert z == MyType4(?string(none))
}

struct Foo {}

type Sum = int | string | Foo
type SumAlias = Sum

fn test_struct_literal_as_sumtype_alias() {
	a := SumAlias(Foo{})
	assert '${a}' == 'SumAlias(Sum(Foo{}))'
}

fn test_int() {
	a := SumAlias(0)
	assert '${a}' == 'SumAlias(Sum(0))'
}

fn test_string() {
	a := SumAlias('foo')
	assert '${a}' == "SumAlias(Sum('foo'))"
}
