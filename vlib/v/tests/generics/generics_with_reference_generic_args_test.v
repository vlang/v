fn foo[T](val T) ?T {
	return val
}

struct Bar {
	num int
}

fn test_generics_with_reference_generic_args() {
	ret := foo[&Bar](&Bar{ num: 123 }) or { panic('missing value') }
	println(ret)
	assert ret.num == 123
}

struct VoidptrNode {
	value int
}

fn voidptr_identity[T](x T) T {
	return x
}

fn voidptr_nil_ref[T]() &T {
	return unsafe { nil }
}

fn test_generic_reference_result_passes_its_value_to_voidptr_parameter() {
	nil_node := unsafe { &VoidptrNode(nil) }
	assert isnil(voidptr_identity[&VoidptrNode](unsafe { nil }))
	assert isnil(voidptr_identity(nil_node))
	assert isnil(voidptr_nil_ref[VoidptrNode]())
	node := &VoidptrNode{ value: 7 }
	assert !isnil(voidptr_identity(node))
	assert voidptr(voidptr_identity(node)) == voidptr(node)
}

struct Struct {}

type StructAlias = Struct

type SumType = Struct | int

type AliasInt = int

fn (d Struct) a[T]() T {
	return T{}
}

fn test_generic_default_reference_values() {
	s := Struct{}
	assert s.a[&int]() == 0
	assert s.a[&int]() == unsafe { nil }
	assert s.a[&Struct]() == Struct{}
	assert s.a[&SumType]() is Struct
	assert s.a[&StructAlias]() == StructAlias{}
	assert s.a[&AliasInt]() == AliasInt(0)
}

struct CustomText[T] {
	value T
}

fn (text &CustomText[T]) str() string {
	return 'custom:${text.value}'
}

struct PlainText {
	value int
}

fn (text &PlainText) str() string {
	return 'plain:${text.value}'
}

struct AutomaticText[T] {
	value T
}

fn custom_text_pointer() &CustomText[int] {
	return &CustomText[int]{ value: 7 }
}

fn test_generic_reference_custom_str_call_preserves_the_method_result() {
	integer := &CustomText[int]{ value: 1 }
	text := &CustomText[string]{ value: 'hello' }
	plain := &PlainText{ value: 2 }
	assert integer.str() == 'custom:1'
	assert text.str() == 'custom:hello'
	assert plain.str() == 'plain:2'
	assert custom_text_pointer().str() == 'custom:7'
}

fn test_generic_reference_interpolation_keeps_the_reference_prefix() {
	integer := &CustomText[int]{ value: 1 }
	assert '${integer}' == '&custom:1'
	automatic := &AutomaticText[int]{ value: 3 }
	assert automatic.str().starts_with('&AutomaticText[')
}

fn test_generic_reference_custom_str_call_keeps_the_nil_guard() {
	text := unsafe { &CustomText[int](nil) }
	assert text.str() == '&nil'
}
