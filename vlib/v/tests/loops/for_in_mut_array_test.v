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
