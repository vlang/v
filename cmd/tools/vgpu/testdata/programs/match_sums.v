type Su0 = int | string | Pa0

struct Pa0 {
	a int
}

fn show_0(s &Su0) { if s is int { println(s) } else { println('other') } }

fn check_0() {
	mut t := Su0(1)
	t = Su0(2)
	show_0(&t)
	t = Su0('a')
	show_0(&t)
}

type Su1 = int | string | Pa1

struct Pa1 {
	a int
}

fn twice_1(s &Su1) Su1 { return if s is int { Su1(s * 2) } else { Su1('x') } }

fn check_1() {
	mut m := {
		'a': Su1(1)
		'b': Su1('q')
	}
	for _, mut v in m { v = twice_1(&v) }
	println(m)
}

type Su2 = int | string | Pa2

struct Pa2 {
	a int
}

fn twice_2(s &Su2) Su2 { return if s is int { Su2(s * 2) } else { Su2('x') } }

fn check_2() {
	mut t := Su2(3)
	for i in 0 .. 3 { t = twice_2(&t) }
	println(t)
}

type Su3 = int | Pa3 | Qa3

struct Pa3 {
	b &Su3
}

struct Qa3 {
	b &Su3
}

fn pick_3(t Su3) &Su3 {
	mut c := t
	if c is int { c = Su3(5) }
	r := match c {
		Pa3, Qa3 { c.b }
		else { &c }
	}
	return r
}

fn check_3() {
	a := Su3(7)
	b := Su3(Pa3{ b: &a })
	x := pick_3(b)
	y := pick_3(Su3(1))
	if x is int { println(x) }
	if y is int { println(y) }
}

type Su4 = int | La4 | Qa4

struct La4 {
	l []Su4
}

struct Qa4 {
	b &Su4
}

fn at_4(t &Su4, i int) bool {
	mut e := t
	if e is Qa4 { e = e.b }
	if e is La4 {
		if i >= e.l.len { return false }
		e = &e.l[i]
	} else {
		return false
	}
	return e is int
}

fn check_4() {
	a := Su4(La4{ l: [Su4(1), La4{}] })
	b := Su4(Qa4{ b: &a })
	println(at_4(&b, 0))
	println(at_4(&a, 1))
	println(at_4(&a, 2))
}

type Su5 = int | string

fn f_5(k int, u bool) Su5 {
	t := if u {
		Su5(1)
	} else if k == 1 {
		Su5('a')
	} else {
		Su5('b')
	}
	if k == 2 && t is int && k > 0 { return Su5('c') }
	return t
}

fn check_5() {
	println(f_5(1, false))
	println(f_5(2, true))
	println(f_5(0, false))
}

type Su6 = int | string

fn f_6(k int, t Su6) Su6 {
	if k == 2 && t is int && k > 0 { return Su6('c') }
	return t
}

fn check_6() { println(f_6(1, 1)) }

type Su7 = int | string

fn f_7(k int, t Su7) Su7 {
	if t is int && k > 0 { return Su7('c') }
	return t
}

fn check_7() { println(f_7(1, 1)) }

type Su8 = int | string

fn f_8(k int) int {
	t := Su8(4)
	if k == 2 && t is int && k > 0 { return t }
	return 0
}

fn check_8() { println(f_8(2)) }

type Su9 = int | string

fn f_9(k int) int {
	t := if k == 1 { Su9(1) } else { Su9(4) }
	if k == 2 && t is int { return t }
	return 0
}

fn check_9() { println(f_9(2)) }

type Su10 = int | string

fn f_10(k int) int {
	t := if k == 1 {
		Su10(1)
	} else if k == 2 {
		Su10(4)
	} else {
		Su10('a')
	}
	if t is int { return t }
	return 0
}

fn check_10() { println(f_10(2)) }

type Su11 = int | string

fn f_11(k int) int {
	t := if k == 1 { Su11(1) } else { Su11(4) }
	if t is int && k > 1 { return 3 }
	return 0
}

fn check_11() { println(f_11(2)) }

type Su12 = int | string

fn f_12(k int) Su12 {
	t := if k == 1 { Su12(1) } else { Su12(4) }
	if k == 2 { return Su12('a') }
	return t
}

fn check_12() { println(f_12(2)) }

type Su13 = int | string

fn f_13(k int) Su13 {
	t := if k == 1 { Su13(1) } else { Su13(4) }
	return t
}

fn check_13() { println(f_13(2)) }

type Su14 = int | string

fn f_14(k int) int {
	mut t := Su14(4)
	if k == 2 && t is int { return t }
	return 0
}

fn check_14() { println(f_14(2)) }

fn f_15(k int) int {
	t := if k == 1 {
		1
	} else if k == 2 {
		5
	} else {
		6
	}
	if t > 1 { return t }
	return 0
}

fn check_15() { println(f_15(2)) }

type Su16 = int | string

fn f_16(k int) int {
	t := if k == 1 {
		Su16(1)
	} else if k == 2 {
		Su16(4)
	} else {
		Su16('a')
	}
	println(t)
	return 0
}

fn check_16() { println(f_16(2)) }

type Su17 = int | string

fn f_17(k int) int {
	t := if k == 1 {
		Su17(1)
	} else if k == 2 {
		Su17(4)
	} else {
		Su17('a')
	}
	if k == 2 { return 3 }
	return 0
}

fn check_17() { println(f_17(2)) }

struct Pt18 {
	a int
}

fn f_18(k int) Pt18 {
	t := if k == 1 {
		Pt18{1}
	} else if k == 2 {
		Pt18{2}
	} else {
		Pt18{3}
	}
	return t
}

fn check_18() { println(f_18(2).a) }

type Su19 = int | string

fn g_19(k int) Su19 { return k }

fn f_19(k int) int {
	t := if k == 1 {
		g_19(1)
	} else if k == 2 {
		g_19(k)
	} else {
		g_19(3)
	}
	if k == 2 { return 3 }
	return 0
}

fn check_19() { println(f_19(2)) }

type Su20 = int | Aa20

struct Aa20 {
	e []Su20
}

fn el_20(s Su20) ?Su20 { return if s is Aa20 { s.e[0] } else { none } }

fn check_20() {
	x := el_20(Aa20{ e: [Su20(4)] }) or { return }
	println(x is int)
	el_20(3) or { println('none') }
}

type Su21 = int | Aa21

struct Aa21 {
	e &Su21
}

fn el_21(s Su21) ?Su21 { return if s is Aa21 { s.e } else { none } }

fn check_21() {
	a := Su21(4)
	x := el_21(Aa21{ e: &a }) or { return }
	println(x is int)
	el_21(3) or { println('none') }
}

type Su22 = int | Aa22

struct Aa22 {
	e &Su22
}

fn el_22(s &Su22) ?Su22 {
	r := s
	return if r is Aa22 { r.e } else { none }
}

fn check_22() {
	a := Su22(4)
	b := Su22(Aa22{ e: &a })
	x := el_22(&b) or { return }
	println(x is int)
	el_22(&a) or { println('none') }
}

fn main() {
	check_0()
	check_1()
	check_2()
	check_3()
	check_4()
	check_5()
	check_6()
	check_7()
	check_8()
	check_9()
	check_10()
	check_11()
	check_12()
	check_13()
	check_14()
	check_15()
	check_16()
	check_17()
	check_18()
	check_19()
	check_20()
	check_21()
	check_22()
}
