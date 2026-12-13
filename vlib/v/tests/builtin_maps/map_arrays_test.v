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
