struct Cat {
	x int = 123
}

interface Adoptable {
}

fn test_casting_to_interface() {
	cat := Cat{}
	a := Adoptable(cat)
	if a is Cat {
		assert typeof(a).name == '&Cat'
		assert a.x == 123
		return
	}
	assert false
}

interface IExample {}

fn thing(a IExample) bool {
	return true
}

fn test_as_cast_with_literals() {
	assert thing(true)
	assert thing(123)
	assert thing(12.3)
	assert thing('abc')
}

interface Any {}

fn return_any(val Any) ?Any {
	return val
}

fn test_cast_int_to_interface() {
	code := 200
	if an := return_any(code) {
		if an is int {
			println('an is an int!')
		} else {
			println('an is not an int!')
		}
		assert '${an}' == 'Any(200)'
	} else {
		assert false
	}
}

interface Number2 {}

fn t(v Number2) {
	match v {
		int, i32, i64 {
			x := int(v)
			println(x)
			assert x == 42
		}
		else {}
	}

	match v {
		int {
			x := int(v)
			println(x)
			assert x == 42
		}
		else {}
	}
}

fn test_cast_interface_value_in_match() {
	t(int(42))
	t(i32(42))
	t(i64(42))
}
