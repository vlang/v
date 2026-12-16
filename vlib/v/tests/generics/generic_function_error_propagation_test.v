type Condition = fn () bool

fn first_index(len int) !int {
	if len == 0 {
		return error('empty list')
	}
	return 0
}

fn first_value[T](list []T) !T {
	return list[first_index(list.len)!]
}

fn test_generic_function_error_propagation() {
	mut list := []Condition{}
	list = [fn () bool {
		return true
	}]
	condition := first_value[Condition](list) or { panic(err) }
	assert condition()
	_ := first_value[Condition]([]Condition{}) or {
		assert err.msg() == 'empty list'
		return
	}
	assert false, 'expected an error from the empty list'
}
