import datatypes
import os
import v.tests.testdata.reference_value

struct DefaultMapValue {
	s string
}

fn test_map_value_init() {
	m := map[string]DefaultMapValue{}
	empty := m['not-here']
	assert !isnil(empty.s.str)
}

type DiscardedMapValue = int | string

fn test_map_get_decl_assign_blank() {
	x := map[string]DiscardedMapValue{}
	_ := x['nonexisting'] or { DiscardedMapValue(0) }
	if y := x['nonexisting'] {
		println(y)
	}
	assert true
}

fn test_map_get_assign_blank() {
	x := map[string]DiscardedMapValue{}
	_ = x['nonexisting'] or { DiscardedMapValue(0) }
	if y := x['nonexisting'] {
		println(y)
	}
	assert true
}

fn get_value() int {
	mut m := map[string]int{}
	_ := m['a'] or { return 1 }
	println('a')
	return 0
}

fn test_map_get_assign_blank_with_or_expr() {
	ret := get_value()
	println(ret)
	assert ret == 1
}

struct AdbDevice {
	opts map[string]?string
}

fn test_map_value_with_option_result() {
	// avoid warnings
	_ := os.max_path_len
	assert true
}

fn lookup_optional_value(arg map[string]?string) ?string {
	return arg['akey']
}

struct OptionalMapValues {
	map2 map[string]?string
}

fn bar() {
	map1 := map[string]?string{}
	assert map1.len == 0
}

fn baz(arg map[string]?string) ?string {
	return arg['akey']
}

fn test_map_value_with_option_or_block() {
	m := map[string]?int{}
	value := m['missing'] or { none }
	assert value == none
	assert m['missing'] or { none } == none
}

fn test_map_value_with_option_or_block_value_fallback() {
	mut m := map[string]?string{}
	m['present'] = ?string('xyz')
	m['none'] = ?string(none)
	missing := m['missing'] or { 'abc' }
	present := m['present'] or { 'abc' }
	none_value := m['none'] or { 'abc' }
	assert missing == 'abc'
	assert present == 'xyz'
	assert none_value == 'abc'
}

struct Bar {}

fn test_map_get_anon_fn_value_with_mut_arg() {
	foo := {
		0: fn (mut bar Bar) int {
			return 22
		}
	}

	mut bar := Bar{}
	ret := unsafe { foo[0](mut bar) }

	println(ret)
	assert ret == 22
}

struct SelectorValue {
mut:
	data int
}

fn test_map_selector_assign() {
	mut m := map[int]SelectorValue{}
	m[0].data = 1
	println(m[0].data)
	assert m[0].data == 1
}

fn test_high_order_map_assign() {
	mut m := map[string]map[string]int{}
	m['hello']['hi'] = 1
	println(m)
	assert '${m}' == "{'hello': {'hi': 1}}"
}

struct CopiedMapValue {
mut:
	val int
}

fn test_map_assign_ref_to_value_uses_copy_for_value_map() {
	mut values := map[string]CopiedMapValue{}
	mut b := CopiedMapValue{
		val: 2
	}

	values['two'] = &b
	b.val = 3

	assert values['two'].val == 2
}

fn print_all(mut m map[string]string) {
	for k, v in m {
		println(k)
		println(v)
		m[k] = 'foo'
	}
	assert m['test'] == 'foo'
}

fn test_map_mutable_arg() {
	mut m := map[string]string{}
	m['test'] = 'test'

	for k, v in m {
		println(k)
		println(v)
	}

	print_all(mut m)
}

struct Foo {
	bar string
}

fn test_map_reference_value() {
	m1 := map[string]&Foo{}
	if e := m1['bar'] {
		println(e.bar)
	}
	println(m1)

	mut m2 := map[string]&Foo{}
	m2['bar'] = &Foo{}
	println(m2)

	assert true
}

fn test_map_reference_value2() {
	mut m := map[string]&datatypes.Queue[i64]{}
	println('${m}')
	assert '${m}' == '{}'
}

fn set_entry_id(mut entry reference_value.Entry, id int) {
	entry.id = id
}

fn test_nested_map_reference_value_for_in_mut_type() {
	mut entries := map[string]map[string]&reference_value.Entry{}
	original := &reference_value.Entry{}
	entries['outer'] = {
		'inner': original
	}

	// The outer key is present, so the inner map can be accessed directly.
	for _, mut entry in unsafe { entries['outer'] } {
		assert typeof(entry).name == '&reference_value.Entry'
		set_entry_id(mut entry, 42)
		assert voidptr(entry) == voidptr(original)
	}
	assert original.id == 42
}

struct MyObject {
mut:
	x int
	s string
}

struct Abc {
mut:
	mymap map[string]MyObject
}

struct ArrayDefaultObject {
mut:
	xs []u8 = []u8{len: 12, init: 0}
}

fn test_codegen_for_unsafe_pointers_to_map_values() {
	mut inst := Abc{}
	inst.mymap['abc'] = MyObject{123, 'abc'}
	inst.mymap['def'] = MyObject{456, 'def'}
	dump(inst)

	mut p1 := unsafe { &inst.mymap['abc'] or { nil } }
	p2 := unsafe { &inst.mymap['def'] or { nil } }
	p3 := unsafe { &inst.mymap['zzz_unknown'] or { nil } }
	assert typeof(p1).name == '&MyObject'
	assert typeof(p2).name == '&MyObject'
	assert typeof(p3).name == '&MyObject'
	dump(p1)
	dump(p2)
	dump(p3)
	assert p1 != unsafe { nil }
	assert p2 != unsafe { nil }
	assert p3 == unsafe { nil }
	assert p1.x == 123
	assert p1.s == 'abc'
	assert p2.x == 456
	assert p2.s == 'def'
	// check that `p1` points to the exact same instance that is stored in the map:
	assert inst.mymap['abc'].x == 123
	assert inst.mymap['abc'].s == 'abc'
	p1.x = 999
	p1.s = 'xyz'
	assert inst.mymap['abc'].x == 999
	assert inst.mymap['abc'].s == 'xyz'
}

fn test_codegen_for_unsafe_pointers_to_map_values_with_array_defaults() {
	mut values := map[string]ArrayDefaultObject{}
	mut missing := unsafe { &values['missing'] or { nil } }
	assert missing == unsafe { nil }
	values['abc'] = ArrayDefaultObject{}
	mut value := unsafe { &values['abc'] or { nil } }
	assert value != unsafe { nil }
	assert value.xs.len == 12
	value.xs[0] = 7
	assert values['abc'].xs[0] == 7
}

fn test_complex_map_op1() {
	mut test_map := map[string]Point_map{}

	test_map['test1'] = Point_map{
		points: {
			'point3': []Point{}
		}
	}
	test_map['test2'] = Point_map{
		points: {
			'point4': []Point{}
		}
	}
	test_map['test1'].points['point3'] << Point{10, 20}
	test_map['test2'].points['point4'] << Point{50, 60}

	println(test_map)

	assert test_map.len == 2
	assert Point{10, 20} in test_map['test1'].points['point3']
	assert Point{50, 60} in test_map['test2'].points['point4']
	assert Point{10, 20} !in test_map['test2'].points['point4']
	assert Point{1, 2} !in test_map['test1'].points['point3']
}

fn test_complex_map_op2() {
	mut test_map := map[string]map[string][]Point{}

	test_map['test1'] = {
		'point3': []Point{}
	}
	test_map['test2'] = {
		'point4': []Point{}
	}
	test_map['test1']['point3'] << Point{10, 20}
	test_map['test2']['point4'] << Point{50, 60}

	println(test_map)

	assert test_map.len == 2
	assert Point{10, 20} in test_map['test1']['point3']
	assert Point{50, 60} in test_map['test2']['point4']
	assert Point{10, 20} !in test_map['test2']['point4']
	assert Point{1, 2} !in test_map['test1']['point3']
}

struct Point {
mut:
	x int
	y int
}

struct Point_map {
mut:
	points map[string][]Point
}

struct Instr {
mut:
	a int
	b int
}

fn test_map_complex_array() {
	mut map1 := map[string][]&Instr{}
	instr := &Instr{
		a: 1
		b: 2
	}
	arr := [instr]
	map1['Hello'] = arr
	unsafe {
		map1['Hello'][0].a = 2
		println(map1['Hello'][0].a)
		assert map1['Hello'][0].a == 2
		assert map1['Hello'][0].b == 2
	}
}

fn foo(mut m map[string][1][2]map[string]int) {
	m['foo'] = [[{
		'bar': 1
	}, {
		'baz': 3
	}]!]!
}

fn test_complex_map_fixed_array() {
	mut m := map[string][1][2]map[string]int{}
	foo(mut m)
	println(m)
	assert '${m}' == "{'foo': [[{'bar': 1}, {'baz': 3}]]}"
}

fn test_innermost_value_of_map_fixed_array() {
	mut m := map[string][1][2]map[string]int{}
	m['foo'] = [[{
		'bar': 1
	}, {
		'baz': 3
	}]!]!
	println(m['foo'][0][0]['bar'])
	println(m['foo'][0][0]['bar'] == 1)
	assert m['foo'][0][0]['bar'] == 1
	assert '${m['foo'][0][0]['bar']}' == '1'
}

fn test_complex_map_high_order_fixed_array() {
	mut m := {
		'foo': [[{
			'a': 1
		}]!]!
		'bar': [[{
			'b': 2
		}]!]!
	}
	for _, mut j in m {
		j = [[{
			'c': 3
		}]!]!
	}
	println(m)
	assert '${m}' == "{'foo': [[{'c': 3}]], 'bar': [[{'c': 3}]]}"
}

struct Serials {
	a u8
	b u8
	c u8
pub mut:
	ids map[u8][3]u8
}

pub fn (mut s Serials) id(id u8) {
	if _ := s.ids[id] {
	} else {
		s3 := u8(s.c + s.ids.len)
		s.ids[id] = [s.a, s.a, s3]!
	}
}

fn test_map_fixed_array_if_guard() {
	mut s := Serials{
		a: 1
		b: 2
	}
	s.id(u8(3))
	println(s)
	assert s.ids[3] == [u8(1), 1, 0]!

	s.id(u8(4))
	println(s)
	assert s.ids[4] == [u8(1), 1, 1]!
}

fn test_fixed_array_string_keys() {
	mut m := map[[2]string]int{}
	key := ['foo', 'bar']!
	lookup := ['foo', 'bar']!
	m[key] = 5
	assert m[key] == 5
	assert m[lookup] == 5
	assert lookup in m
	assert m.len == 1
}

fn test_nested_fixed_array_string_keys() {
	mut m := map[[2][2]string]int{}
	key := [
		['alpha', 'beta']!,
		['gamma', 'delta']!,
	]!
	lookup := [
		['alpha', 'beta']!,
		['gamma', 'delta']!,
	]!
	m[key] = 9
	assert m[lookup] == 9
	assert key in m
}

fn test_interpolation_of_fixed_array_map_keys() {
	m := {
		['a', 'b']!: 1
	}
	mut rendered := []string{}
	for key, _ in m {
		rendered << '${key}'
		rendered << 'key=${key}'
	}
	assert rendered == ["['a', 'b']", "key=['a', 'b']"]
}

fn test_interpolation_of_nested_fixed_array_map_keys_and_values() {
	key := [['a', 'b']!, ['c', 'd']!]!
	m := {
		key: [1, 2]!
	}
	mut rendered := []string{}
	for nested_key, value in m {
		rendered << '${nested_key}: ${value}'
	}
	assert rendered == ["[['a', 'b'], ['c', 'd']]: [1, 2]"]
}
