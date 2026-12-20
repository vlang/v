struct Codes {
mut:
	list []string
}

fn contains(list &[]string, x string) bool {
	return x in list
}

fn test_in_on_mut_map_loop_value_array() {
	mut m := map[int][]string{}
	m[0] = ['a']
	for _, mut codes in m {
		if 'b' !in codes {
			codes << 'b'
		}
		assert 'a' in codes
	}
	assert m[0] == ['a', 'b']
}

fn test_in_on_mut_array_loop_value_array() {
	mut arrs := [['x'], ['y']]
	for mut a in arrs {
		if 'z' !in a {
			a << 'z'
		}
	}
	assert arrs == [['x', 'z'], ['y', 'z']]
}

fn test_in_on_mut_map_loop_value_field() {
	mut m := {
		'k': Codes{['1']}
	}
	for _, mut v in m {
		if '2' !in v.list {
			v.list << '2'
		}
	}
	assert m['k'].list == ['1', '2']
}

fn test_in_on_array_pointer_parameter() {
	list := ['q']
	assert contains(&list, 'q')
	assert !contains(&list, 'r')
}
