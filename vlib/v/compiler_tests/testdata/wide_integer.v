fn main() {
	if arguments()[1] == 'unsigned' {
		a, b := u128(18446744073709551616), u128(340282366920938463463374607431768211455)
		assert a == b
	} else if arguments()[1] == 'signed' {
		a := i128(-170141183460469231731687303715884105728)
		b := i128(7)
		assert a == b
	} else if arguments()[1] == 'f32' {
		check()
	} else {
		panic('unknown numeric case')
	}
}

struct Sx {
	x f32
}

@[assert_continues]
fn check() {
	p := f32(1.2)
	assert p == 1.3
	s := Sx{-0.1}
	assert s.x == 1.3
	arr := [f32(2.2)]
	assert arr[0] == 1.3
	q := f32(1.2)
	assert p != q
}
