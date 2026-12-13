import v.tests.testdata.reference_value

fn test_for_in_mut_array_with_infix_expr() {
	ignored := reference_value.Entry{ id: 1 }
	mut entries := [&reference_value.Entry{ id: 1 }, &reference_value.Entry{ id: 2 }]
	mut different_ids := []int{}

	for mut entry in entries {
		if ignored != entry {
			different_ids << entry.id
		}
	}
	assert different_ids == [2]
}

fn test_for_in_mut_array_index() {
	mut arr := [1, 2, 3, 4, 5]
	mut rets := []int{}

	for mut val in arr {
		inx := arr.index(val)
		println(inx)
		rets << inx
	}

	assert rets == [0, 1, 2, 3, 4]
}

fn test_for_in_mut_val_with_if_val_in() {
	array := ['e']
	mut splited := ['h', 'f', 's', 'e']
	mut has_e := false

	for mut s in splited {
		if s in array {
			println('Hello')
			has_e = true
		}
	}
	assert has_e
}

fn test_for_in_mut_array_with_mul() {
	mut ints_a := [1, 2]
	for mut i in ints_a {
		i = i * i
	}
	print('${ints_a}')
	assert ints_a == [1, 4]
}

fn test_for_mut_var_assign_add_string() {
	mut arr := ['a', 'b', 'c']
	for mut c in arr {
		c += 'd'
	}
	assert arr == ['ad', 'bd', 'cd']
}

fn test_for_mut_var_assign_minus_int() {
	mut arr := [12, 13, 14]
	for mut c in arr {
		c -= 2
	}
	assert arr == [10, 11, 12]
}

const mutable_iteration_values = [1, 2, 3]

fn test_for_in_mut_val_of_const_array() {
	for mut value in mutable_iteration_values {
		value++
	}
	assert mutable_iteration_values == [2, 3, 4]
}

struct Counter {
mut:
	n int
}

fn (mut c Counter) bump() {
	c.n++
}

struct Single {
	Counter
}

struct Nested {
	Single
}

fn test_for_mut_calls_mut_methods_of_embedded_structs() {
	mut singles := [Single{Counter{1}}, Single{Counter{5}}]
	for mut item in singles {
		item.bump()
	}
	assert singles.map(it.n) == [2, 6]
	mut nested := [Nested{Single{Counter{10}}}]
	for mut item in nested {
		item.bump()
		item.bump()
	}
	assert nested[0].n == 12
}

fn foo1(mut arr []int) {
	for _, mut j in arr {
		j *= 2
	}
}

fn test_for_in_mut_val_of_array() {
	mut arr := [1, 2, 3]
	foo1(mut arr)
	println(arr)
	assert arr == [2, 4, 6]
}

fn foo2(mut arr [3]int) {
	for _, mut j in arr {
		j *= 2
	}
}

fn test_for_in_mut_val_of_fixed_array() {
	mut arr := [1, 2, 3]!
	foo2(mut arr)
	println(arr)
	assert arr == [2, 4, 6]!
}

fn foo3(mut m map[string][3]int) {
	for i in 0 .. m['hello'].len {
		m['hello'][i] *= 2
	}
}

fn test_fn_mut_val_of_map() {
	mut m := {
		'hello': [1, 2, 3]!
	}
	foo3(mut m)
	println(m)
	assert '${m}' == "{'hello': [2, 4, 6]}"
}

fn foo4(mut m map[string][3]int) {
	for _, mut j in m['hello'] {
		j *= 2
	}
}

fn test_for_in_mut_val_of_map() {
	mut m := {
		'hello': [1, 2, 3]!
	}
	foo4(mut m)
	println(m)
	assert '${m}' == "{'hello': [2, 4, 6]}"
}

fn test_for_in_mut_val_of_map_direct() {
	mut m := {
		'foo': 1
		'bar': 2
	}
	for _, mut j in m {
		j = 3
	}
	println(m)
	assert '${m}' == "{'foo': 3, 'bar': 3}"
}

fn test_for_in_mut_val_of_map_fixed_array() {
	mut m := {
		'foo': [{
			'a': 1
		}]!
		'bar': [{
			'b': 2
		}]!
	}
	for _, mut j in m {
		j = [{
			'c': 3
		}]!
	}
	println(m)
	assert '${m}' == "{'foo': [{'c': 3}], 'bar': [{'c': 3}]}"
}

fn test_for_in_mut_val_of_string() {
	b := 'c'
	mut c := ['a', 'b']
	mut ret := []string{}
	for mut a in c {
		a = a + b
		ret << a
	}
	println(ret)
	assert ret == ['ac', 'bc']
}

fn test_for_in_mut_val_of_float() {
	mut values := [1.0, 2, 3]
	println(values)

	for mut v in values {
		v = 1.0
		v = v + 1.0
	}
	println(values)
	assert values == [2.0, 2, 2]
}
