import strconv

fn test_comptime_match_assign() {
	os := 'windows'
	x := $match os {
		'linux' { 'linux' }
		'windows' { 'windows' }
		$else { 'unknown' }
	}

	assert x == 'windows'

	i := 123
	y := $match i {
		1 { '1' }
		2 { '2' }
		123 { '123' }
		$else { 'unknown' }
	}

	assert y == '123'

	j := true
	z := $match j {
		true { 'T' }
		false { 'F' }
	}

	assert z == 'T'
}

fn test_comptime_match_assign_reverse() {
	os1 := 'windows'
	os2 := 'linux'
	os3 := 'macos'
	x := $match 'windows' {
		os1 { 'w' }
		os2 { 'l' }
		os3 { 'm' }
		$else { 'unknown' }
	}

	assert x == 'w'

	b1 := true
	b2 := false
	b3 := true
	y := $match false {
		b1 { 'b1' }
		b2 { 'b2' }
		b3 { 'b3' }
		$else { 'unknown' }
	}

	assert y == 'b2'

	i1 := 123
	i2 := 245
	i3 := 1023
	z := $match 1024 {
		i1 { '123' }
		i2 { '245' }
		i3 { '1023' }
		$else { 'unknown' }
	}

	assert z == 'unknown'
}

fn decode_number[T](str string) !T {
	val := $match T.unaliased_typ {
		i8 { strconv.atoi8(str)! }
		i16 { strconv.atoi16(str)! }
		i32 { strconv.atoi32(str)! }
		i64 { strconv.atoi64(str)! }
		u8 { strconv.atou8(str)! }
		u16 { strconv.atou16(str)! }
		u32 { strconv.atou32(str)! }
		u64 { strconv.atou64(str)! }
		int { strconv.atoi(str)! }
		$float { T(strconv.atof_quick(str)) }
		$else { return error('`decode_number` can not decode ${T.name} type') }
	}

	return val
}

fn test_comptime_match_assign_generic() {
	x := decode_number[f32]('1.0')!
	assert x == 1.0
}

const version = 123
const other = 456

fn test_comptime_match_value_check() {
	x := version
	mut result := ''

	$match x {
		1 {
			result += 'v1'
		}
		2 {
			result += 'v2'
		}
		3 {
			result += 'v3'
		}
		123 {
			result += 'v123'
		}
		$else {
			result += 'unknown'
		}
	}
	assert result == 'v123'

	result = ''
	y := true
	$match y {
		true {
			result += 'true'
		}
		false {
			result += 'false'
		}
	}
	assert result == 'true'

	result = ''
	z := 'abc'
	$match z {
		'123' {
			result += 'a'
		}
		'abc' {
			result += 'b'
		}
		$else {
			result += 'c'
		}
	}
	assert result == 'b'
}

fn test_comptime_match_value_check_reverse() {
	x := version
	y := 124
	z := 125

	mut result := ''
	$match 124 {
		x {
			result += 'x'
		}
		y {
			result += 'y'
		}
		z {
			result += 'z'
		}
	}

	assert result == 'y'

	result = ''
	a := true
	b := true
	c := false
	$match true {
		a {
			result += 'a'
		}
		b {
			result += 'b'
		}
		c {
			result += 'c'
		}
		$else {
			result += 'else'
		}
	}
	assert result == 'a'

	result = ''
	s1 := '123'
	s2 := 'abc'
	s3 := 'kml'
	$match 'abc' {
		s1 {
			result += 'a'
		}
		s2 {
			result += 'b'
		}
		s3 {
			result += 'c'
		}
		$else {
			result += 'else'
		}
	}
	assert result == 'b'
}

struct My {
	a int
	b string
	c f64
}

fn test_comptime_match_for_field_value() {
	x := My{}
	mut result := ''
	$for f in x.fields {
		$match f.name {
			'a' {
				result += 'a'
			}
			'b' {
				result += 'b'
			}
			'c' {
				result += 'c'
			}
			$else {
				result += '0'
			}
		}
	}
	assert result == 'abc'
}

fn func[T]() bool {
	$match T {
		u8, u16 {
			return true
		}
		$else {
			// return false
			$compile_error('fail')
		}
	}
}

fn test_comptime_match_eval_only_true_branch() {
	assert func[u8]()
}

fn test[T]() bool {
	return $match T {
		i8 { true }
		i16 { true }
		$else { $compile_error('unsupported type') }
	}
}

fn test_comptime_match_return_expression() {
	assert test[i8]() == true
	assert test[i16]() == true
}

fn strange[T](a T, b T) T {
	if a != 0 {
		$match T {
			u8 {
				return a
			}
			i8 {
				if a > 0 {
					return a
				} else {
					return b
				}
			}
			$else {
				$compile_error('unknown')
			}
		}
	} else {
		return b
	}
}

fn test_comptime_match_inside_runtime_if() {
	assert strange[u8](0, 1) == 1
	assert strange[i8](0, 1) == 1
}
