struct P_ {
mut:
	x int
	a []int
	q &int = unsafe { nil }
}

fn ip_(mut p &int) {
	unsafe {
		*p = 7
	}
}

fn ps_(mut p P_) {
	p.x = 9
}

fn pr_(mut p &P_) {
	p.x = 10
}

fn ar_(mut a []int) {
	a << 4
}

fn b_(mut p &u8) int {
	return unsafe { int(p[0]) + int(p[1]) }
}

fn thru_(mut p P_) {
	ps_(mut p)
	pr_(mut &p)
}

fn mk_() &P_ {
	return &P_{}
}

fn case0() {
	mut x := 1
	ip_(mut &x)
	println(x)
}

fn case1() {
	x := 1
	ip_(mut &x)
	println(x)
}

fn case2() {
	mut p := &P_{}
	ps_(mut *p)
	println(p.x)
}

fn case3() {
	mut p := &P_{}
	pr_(mut p)
	println(p.x)
}

fn case4() {
	mut p := P_{}
	pr_(mut &p)
	println(p.x)
}

fn case5() {
	p := &P_{}
	ps_(mut *p)
	println(p.x)
}

fn case6() {
	p := P_{}
	pr_(mut &p)
	println(p.x)
}

fn case7() {
	mut p := &P_{}
	ip_(mut &p.x)
	println(p.x)
}

fn case8() {
	mut b := [5]u8{init: u8(index + 3)}
	println(unsafe { b_(mut &b[0]) })
}

fn case9() {
	mut b := [u8(1), 2, 3]
	println(unsafe { b_(mut &b[1]) })
}

fn case10() {
	mut b := [3]u8{}
	println(b_(mut &b[1]))
}

fn case11() {
	mut ps := [&P_{}, &P_{ x: 3 }]
	ps_(mut *ps[1])
	println(ps[1].x)
	println(ps[0].x)
}

fn case12() {
	mut ps := [&P_{}, &P_{ x: 3 }]
	i := 0
	ps_(mut *ps[i + 1])
	println(ps[1].x)
}

fn case13() {
	mut p := P_{}
	thru_(mut p)
	println(p.x)
}

fn case14() {
	ps_(mut *mk_())
}

fn case15() {
	mut x := 1
	ip_(mut &x)
	println(x)
}

fn case16() {
	mut a := [1]
	mut q := unsafe { &a }
	unsafe { ar_(mut *q) }
	println(q.len)
}

fn case17() {
	mut p := &P_{}
	q := unsafe { &p.a }
	ar_(mut *q)
	println(p.a.len)
}

fn main() {
	case0()
	case1()
	case2()
	case3()
	case4()
	case5()
	case6()
	case7()
	case8()
	case9()
	case10()
	case11()
	case12()
	case13()
	case14()
	case15()
	case16()
	case17()
}
