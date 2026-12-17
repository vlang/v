module main

#include <stdio.h>
#include "@VMODROOT/cstruct.h"

fn test_c_environment_is_declared_with_system_headers() {
	$if !windows {
		assert unsafe { voidptr(C.environ) } != unsafe { nil }
	}
}

const the_string = 'the string'

pub struct C.Abc {
	field int
}

fn (a &C.Abc) str() string {
	return 'C.Abc{}'
}

fn test_cstruct() {
	x := unsafe { &C.Abc(1) }
	println(x)
	assert dump(x.str()) == 'C.Abc{}'
}

@[typedef]
struct C.Foo {
	a int = 100
}

type Foo = C.Foo

struct GameObject {
mut:
	map_a map[string]Foo
	map_b map[string]?Foo
	b     []Foo
	c     []?Foo
}

fn test_c_struct_alias_in_maps_and_arrays() {
	mut g := GameObject{}
	g.map_a['a'] = Foo{}
	g.map_b['a'] = ?Foo{
		a: 123
	}
	g.map_b['aa'] = ?Foo{}
	g.b << Foo{}
	g.c << ?Foo{
		a: 123
	}
	g.c << ?Foo{}
	println(g)
	dump(g)
	assert g.map_a.len == 1
	assert g.map_b.len == 2
	assert g.b.len == 1
	assert g.c.len == 2
	assert g.c[0] != none
	assert g.c[1] == none

	t := ?Foo{
		a: 123
	}
	dump(t)
	assert t?.a == 123
}

struct C.MyCStruct {
	data &u8
}

struct MyWrapper {
	C.MyCStruct
}

fn (it C.MyCStruct) wrap() MyWrapper {
	return MyWrapper{
		data: it.data
	}
}

fn test_c_struct_embedded_reference_field() {
	dump(C.MyCStruct{
		data: unsafe { &u8(123) }
	}.wrap())
	assert true
}

struct C.MyRefStruct {
mut:
	format       &char
	name         &char
	children     &voidptr
	release      fn (&C.MyRefStruct)
	private_data voidptr
}

fn test_c_struct_zero_init_with_ref_fields() {
	s := C.MyRefStruct{}
	assert s.format == unsafe { nil }
	assert s.name == unsafe { nil }
	assert s.children == unsafe { nil }
	assert s.private_data == unsafe { nil }
}

@[typedef]
struct C.Test2 {}

@[typedef]
struct C.Test1 {
	a C.Test2
}

fn (s C.Test2) str() string {
	return 'test2'
}

fn (s C.Test1) get() C.Test1 {
	return s
}

fn (s C.Test1) s() string {
	return '.${s.get()}.'
}

type TestAlias = C.Test2

fn (s TestAlias) str() string {
	return 'test_alias'
}

fn (s TestAlias) get() TestAlias {
	return s
}

fn test_c_struct_and_alias_string_conversion() {
	x := unsafe { &C.Test1(malloc(1024)) }
	println(x)
	assert dump('${x}') == '&C.Test1{
    a: test2
}'
	println('.${x.get()}.${x.s()}')

	y := unsafe { &TestAlias(malloc(1024)) }
	println(y)
	assert dump('${y}') == '&test_alias'
	println('.${y.get()}.')

	w := TestAlias(*y)
	assert dump(w.str()) == 'test_alias'

	assert true
}
