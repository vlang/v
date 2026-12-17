struct Struct {
	a int
}

fn test_str() {
	mut data := map[string]?string{}
	data = {
		'name': ?string('andre')
		'age':  ?string('')
	}
	dump(data)
}

fn test_complex() {
	mut data := map[string]?Struct{}
	data = {
		'a': ?Struct{
			a: 1
		}
		'b': ?Struct{}
	}
	dump(data)
}

fn test_int() {
	mut data := map[string]?int{}
	data = {
		'a': ?int(0)
		'b': ?int(none)
	}
	dump(data)
}

fn test_f64() {
	mut data := map[string]?f64{}
	data = {
		'a': ?f64(0)
		'b': ?f64(none)
	}
	dump(data)
}

struct MyStruct {
	field int
}

fn empty() map[string]?MyStruct {
	return {
		'key1': ?MyStruct(none)
		'key2': ?MyStruct{
			field: 10
		}
	}
}

fn test_option_map_struct_literal() {
	a := dump(empty())

	b := dump(a['key2'])

	assert b? == MyStruct{
		field: 10
	}

	assert a['key1'] == none
	assert a['key2'] != none
}

fn test_option_map_assign_value() {
	mut a := {
		'foo': ?int(1)
		'bar': none
	}
	a['foo'] = 1
	assert dump(a) == a
}

fn test_option_map_assign_none() {
	mut a := {
		'foo': ?int(1)
		'bar': none
	}
	a['foo'] = none
	assert dump(a) == a
}

fn test_option_map_missing_key_guard() {
	mut m := map[int]?u32{}
	if c := m[0] {
		println('c:  ${c} not none!')
	}
}
