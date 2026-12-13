fn test_for_c_multi_init_vars() {
	mut rets := []string{}
	for a, b := 0, 1; a < 5; a++ {
		if a == 3 {
			continue
		}
		b = a + 1
		println('${a}, ${b}')
		rets << '${a}, ${b}'
	}
	println(rets)
	assert rets[0] == '0, 1'
	assert rets[1] == '1, 2'
	assert rets[2] == '2, 3'
	assert rets[3] == '4, 5'
}

fn test_for_c_multi_inc_vars() {
	mut rets := []string{}
	mut b := 1
	for a := 0; a < 10; a, b = b, a + b {
		if a in [2, 3] {
			continue
		}
		println('${a}, ${b}')
		rets << '${a}, ${b}'
	}
	println(rets)
	assert rets[0] == '0, 1'
	assert rets[1] == '1, 1'
	assert rets[2] == '1, 2'
	assert rets[3] == '5, 8'
	assert rets[4] == '8, 13'
}

fn test_2_expressions_in_same_for_increment_part() {
	mut a := 0
	for i := 0; i < 10; i++, a++ {
		assert a == i
	}
}

fn test_for_c_init_with_var_assign() {
	mut v := 4
	mut r := 0
	for v >>= 1; v != 0; v >>= 1 {
		r++
	}
	println(r)
	assert r == 2
}

fn test_for_c_init_with_var_inc() {
	mut results := []int{}
	mut i := 0
	for i++; i < 10; i++ {
		println(i)
		results << i
	}
	assert results == [1, 2, 3, 4, 5, 6, 7, 8, 9]
}
