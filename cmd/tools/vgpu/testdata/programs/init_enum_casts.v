enum Color {
	red
	green
	blue
}

enum Num {
	a = 5
	b = -7
	c
}

enum Small as u8 {
	x = 250
	y
}

@[flag]
enum Fl {
	one
	two
	three
}

struct Box {
mut:
	c Color
	f Fl
	s Small
}

fn (c Color) n() int { return int(c) * 10 }

fn take(c Color) { println(int(c)) }

fn opt(n int) ?Color {
	if n == 1 { return unsafe { Color(n) } }
	return none
}

fn form_0() {
	c := unsafe { Color(7) }
	println(int(c))
}

fn form_1() {
	v := 250 + 256
	c := unsafe { Small(v) }
	println(int(c))
}

fn form_2() {
	v := 250 + 256
	c := unsafe { Small(v) }
	println(c == .x)
}

fn form_3() {
	v := u64(0x100000002)
	c := unsafe { Color(v) }
	println(c == .blue)
}

fn form_4() {
	v := i64(0x100000002)
	c := unsafe { Color(v) }
	println(int(c))
}

fn form_5() {
	v := i64(0xffffffff)
	c := unsafe { Color(v) }
	println(int(c))
}

fn form_6() {
	v := `a`
	c := unsafe { Color(v) }
	println(int(c))
}

fn form_7() {
	v := `a`
	c := unsafe { Small(v) }
	println(int(c))
}

fn form_8() {
	v := 1.0
	c := unsafe { Color(v) }
	println(int(c))
}

fn form_9() {
	c := unsafe { Color(1.5) }
	println(int(c))
}

fn form_10() {
	v := true
	c := unsafe { Color(v) }
	println(int(c))
}

fn form_11() {
	v := Color.blue
	c := unsafe { Color(v) }
	println(int(c))
}

fn form_12() {
	v := Color.blue
	c := Color(v)
	println(int(c))
}

fn form_13() {
	v := Small.x
	c := unsafe { Color(v) }
	println(int(c))
}

fn form_14() {
	v := Color.blue
	c := unsafe { Small(v) }
	println(int(c))
}

fn form_15() {
	c := Color(Color.red)
	println(int(c))
}

fn form_16() {
	f := unsafe { Fl(3) }
	println(f.has(.two))
}

fn form_17() {
	v := 5
	f := unsafe { Fl(v) }
	println(f.has(.three))
}

fn form_18() {
	f := unsafe { Fl(int(Fl.one) | int(Fl.two)) }
	println(f == .one | .two)
}

fn form_19() {
	println(unsafe { Color(1) }.n())
}

fn form_20() {
	println(unsafe { Color(1).n() })
}

fn form_21() {
	v := 2
	take(unsafe { Color(v) })
}

fn form_22() {
	v := 2
	unsafe { take(Color(v)) }
}

fn form_23() {
	v := 1
	println(unsafe { Color(v) } == .green)
}

fn form_24() {
	v := 1
	if unsafe { Color(v) } == .green { println('y') }
}

fn form_25() {
	v := 1
	b := Box{ c: unsafe { Color(v) }, s: unsafe { Small(u8(v)) } }
	println(int(b.c))
	println(int(b.s))
}

fn form_26() {
	v := 1
	a := [Color.red, unsafe { Color(v) }]
	println(int(a[1]))
}

fn form_27() {
	v := 1
	x := match unsafe { Color(v) } {
		.red { 1 }
		.green { 2 }
		.blue { 3 }
	}
	println(x)
}

fn form_28() {
	v := 2
	println(int(unsafe { Color(v) }) + 3)
}

fn form_29() {
	v := 2
	println(u8(unsafe { Color(v) }) + 3)
}

fn form_30() {
	c := unsafe { Small(300) }
	println(int(c))
}

fn form_31() {
	c := unsafe { Color(5000000000) }
	println(int(c))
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
	form_24()
	form_25()
	form_26()
	form_27()
	form_28()
	form_29()
	form_30()
	form_31()
}
