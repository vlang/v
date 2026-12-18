fn pointee_is_int[T](_ T) bool {
	$if T.pointee_type is int {
		return true
	} $else {
		return false
	}
}

fn choose_pointee[T](_ T) int {
	$match T.pointee_type {
		int { return 1 }
		&int { return 2 }
		$else { return 3 }
	}
}

fn test_comptime_type_conditions_use_the_immediate_pointee() {
	value := 1
	address := &value
	assert pointee_is_int(address)
	assert !pointee_is_int(&address)
	assert choose_pointee(address) == 1
	assert choose_pointee(&address) == 2
}
