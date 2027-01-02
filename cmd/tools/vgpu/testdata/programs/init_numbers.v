const cc = 5

fn f_int(x int) int {
	return x
}

fn f_u32(x u32) u32 {
	return x
}

fn f_f64(x f64) f64 {
	return x
}

fn f_f32(x f32) f32 {
	return x
}

fn form_0() {
	x := u8(200)
	y := 3
	z := x + y
	println(z)
	println(x + 100)
	println(x + 300)
}

fn form_1() {
	x := 3
	y := u32(7)
	println(x < y)
	println(x & y)
	println(y | x)
}

fn form_2() {
	x := i8(-5)
	y := u64(3)
	println(x < y)
	println(y > x)
	println(x >= y)
}

fn form_3() {
	x := -1
	y := u64(0xffffffffffffffff)
	println(x == y)
	println(x < y)
	println(y > x)
}

fn form_4() {
	x := i8(-1)
	y := u8(255)
	println(x / y)
	println(x < y)
}

fn form_5() {
	x := i32(5)
	y := i64(1) << 40
	z := x + y
	println(z)
}

fn form_6() {
	x := u8(7)
	println(x << 6)
	println(x >> 1)
	println(1 << x)
}

fn form_7() {
	x := u16(300)
	mut y := u8(0)
	y = x
	println(y)
}

fn form_8() {
	x := u64(5)
	mut y := i32(0)
	y = x
	println(y)
}

fn form_9() {
	x := -1
	mut y := u32(0)
	y = x
	println(y)
}

fn form_10() {
	x := 3
	mut y := 0.5
	y = x
	println(y)
}

fn form_11() {
	x := f32(1.5)
	mut y := f64(0)
	y = x
	println(y)
}

fn form_12() {
	x := f32(2.5)
	y := 1.5 * x
	println(y)
}

fn form_13() {
	x := 5
	println(x * 1.5)
	println(2 * 1.5)
}

fn form_14() {
	x := [i64(1), 2, u8(3)]
	println(x[2])
}

fn form_15() {
	x := u8(3)
	println(x in [1, 2, 3])
	println(x !in [1, 2])
}

fn form_16() {
	x := u32(7)
	println(x + cc)
	println(cc - x)
	println(-x)
}

fn form_17() {
	x := u8(7)
	println(x + cc)
	println(cc * x)
	println((1 + 2) * x)
}

fn form_18() {
	x := i64(7)
	y := if x == 7 { x } else { 4 }
	println(y)
}

fn form_19() {
	i := 2
	x := 1 << (i + 1)
	println(x)
	println(x >> [1, 2][1])
}

fn form_20() {
	println(0b1011 + 0b1)
	println(u8(0b1111_0000))
}

fn form_21() {
	println(5e-324 > 0)
	println(1e-37 > 0)
	println(f32(0.1))
	println(-0.5)
}

fn form_22() {
	println(0.57721566490153286060651209008240243104215933593992)
	println(18446744073709551616.0 > 1)
}

fn form_23() {
	y := u8(5)
	println(f_int(y))
	println(f_int(cc))
	println(f_f64(y))
	println(f_f64(3))
}

fn main() {
	form_0()
	form_1()
	form_2()
	form_3()
	form_4()
	form_5()
	form_6()
	form_7()
	form_8()
	form_9()
	form_10()
	form_11()
	form_12()
	form_13()
	form_14()
	form_15()
	form_16()
	form_17()
	form_18()
	form_19()
	form_20()
	form_21()
	form_22()
	form_23()
}
