struct Test {
	a int
	b []int
	c map[int]string
	d []?int
}

fn test_runtime_match_on_reflected_field_types() {
	mut i := 1
	$for f in Test.fields {
		type_name := typeof(f.$(f.name)).name
		match f.typ {
			int {
				assert i == 1, '1. ${f.name} is ${type_name}'
			}
			[]int {
				assert i == 2, '2. ${f.name} is ${type_name}'
			}
			map[int]string {
				assert i == 3, '3. ${f.name} is ${type_name}'
			}
			[]?int {
				assert i == 4, '4. ${f.name} is ${type_name}'
			}
			else {}
		}

		i++
	}
}

fn test_comptime_match_on_reflected_field_types() {
	mut i := 1
	$for f in Test.fields {
		type_name := typeof(f.$(f.name)).name
		$match f.typ {
			int { assert i == 1, '1. ${f.name} is ${type_name}' }
			[]int { assert i == 2, '2. ${f.name} is ${type_name}' }
			map[int]string { assert i == 3, '3. ${f.name} is ${type_name}' }
			[]?int { assert i == 4, '4. ${f.name} is ${type_name}' }
			$else {}
		}
		i++
	}
}

fn test_comptime_match_type_check() {
	x := 100
	mut result := ''
	$match x {
		f64 {
			result += 'f64'
		}
		u32 {
			result += 'u32'
		}
		$int {
			result += '\$int'
		}
		int, i32 {
			result += 'int'
		}
		$else {
			result += 'unknown'
		}
	}

	assert result == '\$int'
}

fn test_comptime_match_type_check_reverse() {
	a := 100
	b := 200
	c := 300
	x := '123'
	y := u64(22)
	z := 1.2

	mut result := ''
	$match $int {
		a, b {
			result += 'a|b'
		}
		c {
			result += 'c'
		}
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

	assert result == 'a|b'
}

struct My {
	a int
	b f64
	c string
}

fn test_comptime_match_for_field_type() {
	x := My{}

	mut result := ''

	$for f in x.fields {
		f_name := f.name
		$match f.typ {
			int {
				result += '${f_name}=int,'
			}
			f64 {
				result += '${f_name}=f64,'
			}
			string {
				result += '${f_name}=string,'
			}
			$else {
				result += '${f_name}=unknown,'
			}
		}
	}
	assert result == 'a=int,b=f64,c=string,'
}

fn test_comptime_match_for_field_type_reverse() {
	x := My{}
	a := 100

	mut result := ''

	$for f in x.fields {
		f_name := f.name
		$match $int {
			f.typ {
				result += '${f_name}=int,'
			}
		}
	}
	assert result == 'a=int,'
}

fn func[T](val T) string {
	mut result := ''
	$match T {
		int {
			result += 'int'
		}
		f64 {
			result += 'f64'
		}
		string {
			result += 'string'
		}
		$else {
			result += 'unknown'
		}
	}

	$match val {
		int {
			result += ',int'
		}
		f64 {
			result += ',f64'
		}
		string {
			result += ',string'
		}
		$else {
			result += ',unknown'
		}
	}
	return result
}

fn test_comptime_match_generic_type() {
	assert func(100) == 'int,int'
	assert func(1.1) == 'f64,f64'
	assert func('1') == 'string,string'
	assert func(`a`) == 'unknown,unknown'
}

// https://github.com/vlang/v/issues/27789
struct Bar {}

struct Baz {}

struct Gen[T] {}

fn foo[T]() int {
	mut r := 0
	$match T {
		$int {
			r = 1
		}
		$float {
			r = 2
		}
		Bar {
			r = 3
		}
		$else {
			r = -1
		}
	}
	return r
}

fn test_comptime_match_mixing_comptime_and_normal_types() {
	assert foo[int]() == 1
	assert foo[f32]() == 2
	assert foo[Bar]() == 3
	assert foo[[]u8]() == -1
}

fn multi[T]() int {
	$match T {
		Bar, Baz {
			return 3
		}
		Gen[int] {
			return 4
		}
		$int {
			return 1
		}
		$else {
			return -1
		}
	}
	return 0
}

fn test_comptime_match_multi_type_branches() {
	assert multi[int]() == 1
	assert multi[Bar]() == 3
	assert multi[Baz]() == 3
	assert multi[Gen[int]]() == 4
	assert multi[string]() == -1
}

fn check_unaliased[T](t T) bool {
	$match T.unaliased_typ {
		int {
			return true
		}
		$else {
			return false
		}
	}
}

fn check_typ[T](t T) bool {
	$match T.typ {
		int {
			return true
		}
		$else {
			return false
		}
	}
}

type FooInt = int

fn test_comptime_match_unaliased_type() {
	assert check_unaliased(1)
	assert !check_unaliased('')
	assert !check_unaliased(1.2)
	assert check_unaliased(FooInt(0))

	assert check_typ(1)
	assert !check_typ('')
	assert !check_typ(1.2)
	assert !check_typ(FooInt(0))
}

type FN1 = fn (a int) int

type FN2 = fn (a int, b int) int

type FN3 = FN1 | FN2

fn invoke[T](cb T) int {
	$match T {
		FN1 {
			return cb(1)
		}
		FN2 {
			return cb(1, 2)
		}
		$else {
			return 0
		}
	}
}

fn test_comptime_match_function_type() {
	ret1 := invoke(fn (a int) int {
		return a
	})
	assert ret1 == 1

	ret2 := invoke(fn (a int, b int) int {
		return a + b
	})
	assert ret2 == 3
}
