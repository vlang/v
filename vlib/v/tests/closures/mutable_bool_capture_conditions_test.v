fn test_mutable_bool_capture_conditions() {
	mut flag := true
	check := fn [mut flag] () int {
		mut result := 0
		if flag {
			result += 1
		}
		if true && flag {
			result += 2
		}
		if flag && true {
			result += 4
		}
		if false || flag {
			result += 8
		}
		if flag || false {
			result += 64
		}
		result += if flag { 16 } else { 0 }
		for flag {
			result += 32
			flag = false
			break
		}
		return result
	}
	assert check() == 127
	assert check() == 0
}
