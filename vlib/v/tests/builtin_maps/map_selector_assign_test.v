struct Test {
mut:
	data int
}

fn test_map_selector_assign() {
	mut m := map[int]Test{}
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

struct Foo {
mut:
	val int
}

fn test_map_assign_ref_to_value_uses_copy_for_value_map() {
	mut values := map[string]Foo{}
	mut b := Foo{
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
