struct S1 {
	s1 string = 'abc'
}

struct Empty {
}

type Sum = Empty | S1

fn test_as_cast_already_smartcast_sumtype() {
	a := Sum(S1{})
	if a is S1 {
		println('if expr: ${a.s1}')
		assert a.s1 == 'abc'
		v1 := a as S1
		println('if expr (as cast): ${v1.s1}')
		assert v1.s1 == 'abc'
	}

	match a {
		S1 {
			println('match expr: ${a.s1}')
			assert a.s1 == 'abc'
			v1 := a as S1
			println('match expr (as cast): ${v1.s1}')
			assert v1.s1 == 'abc'
		}
		else {}
	}
}

struct Chacabum {
	a int
}

type SumType = Chacabum | int | string

fn (a SumType) cast_to[T]() T {
	return a as T
}

fn test_cast_to_generics() {
	assert SumType(1).cast_to[int]() == 1
	assert SumType('la').cast_to[string]() == 'la'
	assert SumType(Chacabum{}).cast_to[Chacabum]() == Chacabum{}
}

struct Ipv4 {
	address [4]u8
}

struct Ipv6 {
	address [16]u8
}

type Address = Ipv4 | Ipv6

fn test_cast_sumtype_fixed_array() {
	address := Address(Ipv4{
		address: [u8(192), 168, 1, 1]!
	})

	assert address == Address(Ipv4{
		address: [u8(192), 168, 1, 1]!
	})
}
