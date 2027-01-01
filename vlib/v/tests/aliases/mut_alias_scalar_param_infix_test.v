type Name = string

type Num = int

fn grow(mut a Name, b Name) bool {
	a = a + b
	return a == b
}

fn add(mut a Num, b Num) Num {
	a = a + b
	return a
}

fn grow_generic[T](mut a T, b T) T {
	a = a + b
	return a
}

fn test_mut_string_alias_param_infix() {
	mut n := Name('a')
	assert grow(mut n, Name('b')) == false
	assert n == Name('ab')
	mut m := Name('ab')
	assert grow(mut m, Name('b')) == false
	assert m == Name('abb')
}

fn test_mut_int_alias_param_infix() {
	mut n := Num(1)
	assert add(mut n, Num(2)) == Num(3)
	assert n == Num(3)
}

fn test_mut_generic_scalar_param_infix() {
	mut n := 1
	assert grow_generic[int](mut n, 2) == 3
	assert n == 3

	mut s := 'a'
	assert grow_generic[string](mut s, 'b') == 'ab'
	assert s == 'ab'

	mut name := Name('a')
	assert grow_generic[Name](mut name, Name('b')) == Name('ab')
	assert name == Name('ab')
}
