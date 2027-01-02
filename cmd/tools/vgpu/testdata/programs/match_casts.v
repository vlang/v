struct Foo {
mut:
	x int
	y string
}

struct Bar {
	z u8
	y string
	x int
}

type Any = Bar | Foo | int | string
type Small = Bar | Foo

struct W {
mut:
	a Any
	b int
}

fn say(s string) bool {
	println(s)
	return true
}

fn f0(a Any) { println(a is Foo) }

fn g0(a Foo) { println(a.x) }

fn check_0() {
	mut w := W{ a: Any(Foo{3, 'z'}), b: 1 }
	a := Any(Foo{1, 'q'})
	o := Any(Bar{5, 'p', 9})
	i := Any(4)
	s := Small(Bar{5, 'p', 9})
	t := Small(Foo{1, 'q'})
	if w.b == 9 {
		println(w.b)
		println(a is int)
		println(o is int)
		println(i is int)
		println(s is Foo)
		println(t is Foo)
	}
	println(a !is Foo || a.x == 1)
	println(i !is Foo || say('no'))
}

fn f1(a Any) { println(a is Foo) }

fn g1(a Foo) { println(a.x) }

fn check_1() {
	mut w := W{ a: Any(Foo{3, 'z'}), b: 1 }
	a := Any(Foo{1, 'q'})
	o := Any(Bar{5, 'p', 9})
	i := Any(4)
	s := Small(Bar{5, 'p', 9})
	t := Small(Foo{1, 'q'})
	if w.b == 9 {
		println(w.b)
		println(a is int)
		println(o is int)
		println(i is int)
		println(s is Foo)
		println(t is Foo)
	}
	if a !is Foo { println('n') } else { println(a.x) }
}

fn f2(a Any) { println(a is Foo) }

fn g2(a Foo) { println(a.x) }

fn check_2() {
	mut w := W{ a: Any(Foo{3, 'z'}), b: 1 }
	a := Any(Foo{1, 'q'})
	o := Any(Bar{5, 'p', 9})
	i := Any(4)
	s := Small(Bar{5, 'p', 9})
	t := Small(Foo{1, 'q'})
	if w.b == 9 {
		println(w.b)
		println(a is int)
		println(o is int)
		println(i is int)
		println(s is Foo)
		println(t is Foo)
	}
	if i !is Foo { println('n') } else { println(i.x) }
}

fn f3(a Any) { println(a is Foo) }

fn g3(a Foo) { println(a.x) }

fn check_3() {
	mut w := W{ a: Any(Foo{3, 'z'}), b: 1 }
	a := Any(Foo{1, 'q'})
	o := Any(Bar{5, 'p', 9})
	i := Any(4)
	s := Small(Bar{5, 'p', 9})
	t := Small(Foo{1, 'q'})
	if w.b == 9 {
		println(w.b)
		println(a is int)
		println(o is int)
		println(i is int)
		println(s is Foo)
		println(t is Foo)
	}
	if a !is Foo { return }
	println(a.x)
}

fn f4(a Any) { println(a is Foo) }

fn g4(a Foo) { println(a.x) }

fn check_4() {
	mut w := W{ a: Any(Foo{3, 'z'}), b: 1 }
	a := Any(Foo{1, 'q'})
	o := Any(Bar{5, 'p', 9})
	i := Any(4)
	s := Small(Bar{5, 'p', 9})
	t := Small(Foo{1, 'q'})
	if w.b == 9 {
		println(w.b)
		println(a is int)
		println(o is int)
		println(i is int)
		println(s is Foo)
		println(t is Foo)
	}
	println((a is Foo) && a.x == 1)
	println(true && (a is Foo && a.x == 1))
	println((a is Foo && a.x == 2) || (i is int && i == 3))
}

fn f5(a Any) { println(a is Foo) }

fn g5(a Foo) { println(a.x) }

fn check_5() {
	mut w := W{ a: Any(Foo{3, 'z'}), b: 1 }
	a := Any(Foo{1, 'q'})
	o := Any(Bar{5, 'p', 9})
	i := Any(4)
	s := Small(Bar{5, 'p', 9})
	t := Small(Foo{1, 'q'})
	if w.b == 9 {
		println(w.b)
		println(a is int)
		println(o is int)
		println(i is int)
		println(s is Foo)
		println(t is Foo)
	}
	if w.a is Foo {
		println(w.a.x)
		println(w.b)
	}
	c := w.a
	println(c is Foo)
	if w.b == 1 && w.a is Foo && w.a.y == 'z' { println('ok') }
	match w.a {
		Foo { println(w.a.y) }
		int { println(w.a + 1) }
		else {}
	}
}

fn f6(a Any) { println(a is Foo) }

fn g6(a Foo) { println(a.x) }

fn check_6() {
	mut w := W{ a: Any(Foo{3, 'z'}), b: 1 }
	a := Any(Foo{1, 'q'})
	o := Any(Bar{5, 'p', 9})
	i := Any(4)
	s := Small(Bar{5, 'p', 9})
	t := Small(Foo{1, 'q'})
	if w.b == 9 {
		println(w.b)
		println(a is int)
		println(o is int)
		println(i is int)
		println(s is Foo)
		println(t is Foo)
	}
	if w.a is Foo {
		w.a = Any(5)
		println(w.a is int)
	}
	if w.a is int {
		w.b = 3
		println(w.a + w.b)
	}
}

fn f7(a Any) { println(a is Foo) }

fn g7(a Foo) { println(a.x) }

fn check_7() {
	mut w := W{ a: Any(Foo{3, 'z'}), b: 1 }
	a := Any(Foo{1, 'q'})
	o := Any(Bar{5, 'p', 9})
	i := Any(4)
	s := Small(Bar{5, 'p', 9})
	t := Small(Foo{1, 'q'})
	if w.b == 9 {
		println(w.b)
		println(a is int)
		println(o is int)
		println(i is int)
		println(s is Foo)
		println(t is Foo)
	}
	mut n := 0
	mut m := Any(4)
	for m is int {
		n++
		if m > 5 { m = Any('s') } else { m = Any(m + 1) }
	}
	println(n)
	println(m as string)
}

fn f8(a Any) { println(a is Foo) }

fn g8(a Foo) { println(a.x) }

fn check_8() {
	mut w := W{ a: Any(Foo{3, 'z'}), b: 1 }
	a := Any(Foo{1, 'q'})
	o := Any(Bar{5, 'p', 9})
	i := Any(4)
	s := Small(Bar{5, 'p', 9})
	t := Small(Foo{1, 'q'})
	if w.b == 9 {
		println(w.b)
		println(a is int)
		println(o is int)
		println(i is int)
		println(s is Foo)
		println(t is Foo)
	}
	b := if i is int { i + 1 } else { 0 }
	println(b)
	println(if i is int && i > 3 { i * 2 } else { 1 })
	c := [i is int && i == 4, i is string]
	println(c.len)
	println(c[0])
}

fn f9(a Any) { println(a is Foo) }

fn g9(a Foo) { println(a.x) }

fn check_9() {
	mut w := W{ a: Any(Foo{3, 'z'}), b: 1 }
	a := Any(Foo{1, 'q'})
	o := Any(Bar{5, 'p', 9})
	i := Any(4)
	s := Small(Bar{5, 'p', 9})
	t := Small(Foo{1, 'q'})
	if w.b == 9 {
		println(w.b)
		println(a is int)
		println(o is int)
		println(i is int)
		println(s is Foo)
		println(t is Foo)
	}
	if i !is int {
		println('a')
	} else if a !is Foo {
		println(i)
	} else {
		println(i + a.x)
	}
}

fn f10(a Any) { println(a is Foo) }

fn g10(a Foo) { println(a.x) }

fn check_10() {
	mut w := W{ a: Any(Foo{3, 'z'}), b: 1 }
	a := Any(Foo{1, 'q'})
	o := Any(Bar{5, 'p', 9})
	i := Any(4)
	s := Small(Bar{5, 'p', 9})
	t := Small(Foo{1, 'q'})
	if w.b == 9 {
		println(w.b)
		println(a is int)
		println(o is int)
		println(i is int)
		println(s is Foo)
		println(t is Foo)
	}
	match a {
		Foo, Bar {
			println(a.x)
			println(a.y)
		}
		else { println('e') }
	}
	match o {
		Foo, Bar {
			println(o.x)
			println(o.y)
		}
		else { println('e') }
	}
}

fn f11(a Any) { println(a is Foo) }

fn g11(a Foo) { println(a.x) }

fn check_11() {
	mut w := W{ a: Any(Foo{3, 'z'}), b: 1 }
	a := Any(Foo{1, 'q'})
	o := Any(Bar{5, 'p', 9})
	i := Any(4)
	s := Small(Bar{5, 'p', 9})
	t := Small(Foo{1, 'q'})
	if w.b == 9 {
		println(w.b)
		println(a is int)
		println(o is int)
		println(i is int)
		println(s is Foo)
		println(t is Foo)
	}
	println(s.x)
	println(s.y)
	println(t.x)
	println(t.y)
}

fn f12(a Any) { println(a is Foo) }

fn g12(a Foo) { println(a.x) }

fn check_12() {
	mut w := W{ a: Any(Foo{3, 'z'}), b: 1 }
	a := Any(Foo{1, 'q'})
	o := Any(Bar{5, 'p', 9})
	i := Any(4)
	s := Small(Bar{5, 'p', 9})
	t := Small(Foo{1, 'q'})
	if w.b == 9 {
		println(w.b)
		println(a is int)
		println(o is int)
		println(i is int)
		println(s is Foo)
		println(t is Foo)
	}
	mut m := a
	match m {
		Foo {
			println(m.x)
			m = Any(7)
			println(m is int)
		}
		int { println(m) }
		else {}
	}
	match mut m {
		int { println(m + 1) }
		else {}
	}
}

fn f13(a Any) { println(a is Foo) }

fn g13(a Foo) { println(a.x) }

fn check_13() {
	mut w := W{ a: Any(Foo{3, 'z'}), b: 1 }
	a := Any(Foo{1, 'q'})
	o := Any(Bar{5, 'p', 9})
	i := Any(4)
	s := Small(Bar{5, 'p', 9})
	t := Small(Foo{1, 'q'})
	if w.b == 9 {
		println(w.b)
		println(a is int)
		println(o is int)
		println(i is int)
		println(s is Foo)
		println(t is Foo)
	}
	if a is Foo {
		z := a
		println(z.x)
		f13(a)
		g13(a)
	}
	if i is int { f13(i) }
}

fn f14(a Any) { println(a is Foo) }

fn g14(a Foo) { println(a.x) }

fn check_14() {
	mut w := W{ a: Any(Foo{3, 'z'}), b: 1 }
	a := Any(Foo{1, 'q'})
	o := Any(Bar{5, 'p', 9})
	i := Any(4)
	s := Small(Bar{5, 'p', 9})
	t := Small(Foo{1, 'q'})
	if w.b == 9 {
		println(w.b)
		println(a is int)
		println(o is int)
		println(i is int)
		println(s is Foo)
		println(t is Foo)
	}
	if i is int {
		if a is Foo { println(i + a.x) }
		println(i)
	}
	println(i is int)
}

fn f15(a Any) { println(a is Foo) }

fn g15(a Foo) { println(a.x) }

fn check_15() {
	mut w := W{ a: Any(Foo{3, 'z'}), b: 1 }
	a := Any(Foo{1, 'q'})
	o := Any(Bar{5, 'p', 9})
	i := Any(4)
	s := Small(Bar{5, 'p', 9})
	t := Small(Foo{1, 'q'})
	if w.b == 9 {
		println(w.b)
		println(a is int)
		println(o is int)
		println(i is int)
		println(s is Foo)
		println(t is Foo)
	}
	y := i is int && i > 2 && a is Foo && a.x == 1 && say('m')
	println(y)
	println(i is int || a is Foo)
	println(!(i is int))
	println((i is int) == (a is Foo))
}

fn check_16() {
	w := W{ a: 3, b: 1 }
	i := Any(4)
	if w.b == 7 { println(i is int) }
	c := [i is int, i is string]
	println(c[0])
}

fn check_17() {
	w := W{ a: 3, b: 1 }
	i := Any(4)
	if w.b == 7 { println(i is int) }
	c := [true, false]
	println(c.len)
}

fn check_18() {
	w := W{ a: 3, b: 1 }
	i := Any(4)
	if w.b == 7 { println(i is int) }
	c := [i is int && i == 4]
	println(c.len)
}

fn check_19() {
	w := W{ a: 3, b: 1 }
	i := Any(4)
	if w.b == 7 { println(i is int) }
	c := [i is int && i == 4, i is string]
	println(c.len)
}

fn check_20() {
	w := W{ a: 3, b: 1 }
	i := Any(4)
	if w.b == 7 { println(i is int) }
	c := ['a'.len == 0 && i is int, 1 == 1]
	println(c.len)
}

fn check_21() {
	w := W{ a: 3, b: 1 }
	i := Any(4)
	if w.b == 7 { println(i is int) }
	mut m := Any(3)
	if m is int {
		if w.b == 2 { m = Any('s') }
		println(m is string)
	}
}

fn check_22() {
	mut m := Any(3)
	if m is int {
		if m == 9 {
			m = Any('s')
		} else if m == 3 {
			println(m + 1)
			m = Any(5)
		} else {
			println(m + 2)
		}
		println(m is int)
	}
}

fn check_23() {
	mut m := Any(3)
	if m is int {
		if m == 1 {
			if m == 2 { m = Any(1) } else { println(m) }
			m = Any('e')
		} else {
			println(m + 1)
			if m == 3 { m = Any('e') } else { println(m) }
		}
	}
	println(m is string)
}

fn check_24() {
	mut m := Any(3)
	if m is int {
		if m == 1 { m = Any('s') }
		if m is int { println(m) } else { println('no') }
	}
}

fn check_25() {
	mut m := Any(3)
	if m is int {
		if m == 1 { m = Any('s') }
		if m is string { println(m) } else { println('no') }
	}
}

fn check_26() {
	mut w := W{ a: Any(3) }
	if w.a is int {
		w = W{ a: Any('s') }
		println(w.a is string)
	}
}

fn check_27() {
	a := 4
	b := true
	c := [a == 4, b]
	println(c.len)
}

fn check_28() {
	a := 4
	b := true
	c := [b && a == 4, b]
	println(c.len)
}

fn check_29() {
	a := 4
	b := true
	c := [b, b && a == 4, b]
	println(c.len)
}

fn check_30() {
	i := Any(4)
	c := [i is int && i == w30(), i is string]
	println(c.len)
}

fn w30() int { return 4 }

fn check_31() {
	i := Any(4)
	c := [i is int && true, i is string]
	println(c.len)
}

fn check_32() {
	i := Any(4)
	a := Any(Foo{1, 'q'})
	if i !is int {
		println(1)
	} else if a is Foo {
		println(i)
	}
	println(a is int)
	println(i is int)
}

fn check_33() {
	i := Any(4)
	if i !is int {
		println(1)
	} else {
		if i > 2 { println(i) }
	}
}

fn check_34() {
	a := Any(Foo{1, 'q'})
	b := a as Foo
	println(b.x)
}

fn g35(a &Any) int {
	b := a as Foo
	return b.x
}

fn check_35() {
	a := Any(Foo{1, 'q'})
	println(a is int)
	println(g35(a))
}

fn g36(a Any) int {
	if a !is Foo { return 1 }
	b := a as Foo
	return b.x
}

fn check_36() {
	a := Any(Foo{1, 'q'})
	println(a is int)
	println(g36(a))
}

fn g37(a Any) int {
	if a is Foo {
		b := a as Foo
		return b.x
	}
	return 2
}

fn check_37() {
	a := Any(Foo{1, 'q'})
	println(a is int)
	println(g37(a))
}

fn g38(a Any) int {
	if a is Foo {
		b := Any(a)
		return (b as Foo).x
	}
	return 2
}

fn check_38() {
	a := Any(Foo{1, 'q'})
	println(a is int)
	println(g38(a))
}

fn g39(a Any) int {
	if a is Foo {
		b := a is int
		println(b)
	}
	return 2
}

fn check_39() {
	a := Any(Foo{1, 'q'})
	println(a is int)
	println(g39(a))
}

fn g40(a Any) int {
	match a {
		Foo {
			b := a as Foo
			return b.x
		}
		else {}
	}
	return 2
}

fn check_40() {
	a := Any(Foo{1, 'q'})
	println(a is int)
	println(g40(a))
}

fn g41(a Any) int {
	if a is Foo {
		return match a {
			Foo { a.x }
			else { 0 }
		}
	}
	return 2
}

fn check_41() {
	a := Any(Foo{1, 'q'})
	println(a is int)
	println(g41(a))
}

type Tree42 = Tip42 | Pair42

struct Tip42 {
	v int
}

struct Pair42 {
	l &Tree42
	r &Tree42
}

fn sum42(n &Tree42) int {
	return match n {
		Tip42 { n.v }
		Pair42 { sum42(n.l) + sum42(n.r) }
	}
}

fn check_42() {
	a := Tree42(Tip42{1})
	b := Tree42(Tip42{2})
	println(sum42(Tree42(Pair42{ l: &a, r: &b })))
}

type Tree43 = Tip43 | Pair43

struct Tip43 {
	v int
}

struct Pair43 {
	l &Tree43
	r &Tree43
}

fn sum43(n Tree43) int {
	return match n {
		Tip43 { n.v }
		Pair43 {
			if n.l is Tip43 && n.r is Tip43 { n.l.v + n.r.v } else { 0 }
		}
	}
}

fn check_43() {
	a := Tree43(Tip43{1})
	b := Tree43(Tip43{2})
	println(sum43(Tree43(Pair43{ l: &a, r: &b })))
}

type Tree44 = Tip44 | Pair44

struct Tip44 {
	v int
}

struct Pair44 {
	l &Tree44
	r &Tree44
}

fn left44(n Tree44) Tree44 {
	mut x := n
	for x is Pair44 { x = *x.l }
	return x
}

fn check_44() {
	a := Tree44(Tip44{1})
	b := Tree44(Tip44{2})
	x := left44(Tree44(Pair44{ l: &a, r: &b }))
	if x is Tip44 { println(x.v) }
}

type Tree45 = Tip45 | Pair45

struct Tip45 {
	v int
}

struct Pair45 {
	l &Tree45
	r &Tree45
}

fn left45(n &Tree45) &Tree45 {
	mut x := n
	for x is Pair45 { x = x.l }
	return x
}

fn check_45() {
	a := Tree45(Tip45{1})
	b := Tree45(Tip45{2})
	x := left45(Tree45(Pair45{ l: &a, r: &b }))
	if x is Tip45 { println(x.v) }
}

type Tree46 = Tip46 | Pair46

struct Tip46 {
	v int
}

struct Pair46 {
	l &Tree46
	r &Tree46
}

fn (n Tree46) depth() int {
	if n is Pair46 { return 1 + n.l.depth() }
	return 0
}

fn (n Tree46) same() bool { return n is Tip46 && n.depth() == 0 }

fn check_46() {
	a := Tree46(Tip46{1})
	b := Tree46(Tip46{2})
	x := Tree46(Pair46{ l: &a, r: &b })
	println(x.depth())
	println(x.same())
	println(a.same())
}

fn two47(a Any, b bool) int { return if b && a is Foo { a.x } else { 0 } }

fn check_47() {
	a := Any(Foo{1, 'q'})
	println(a is int)
	println(two47(a, a is Foo && a.x == 1))
	println(two47(a, a !is Foo || a.x == 2))
}

fn check_48() {
	xs := [Any(1), Any(Foo{2, 'w'}), Any('s')]
	mut n := 0
	for x in xs {
		if x is int {
			n += x
		} else if x is Foo {
			n += x.x
		} else if x is string {
			n += x.len
		}
	}
	println(n)
}

fn pick49(a Any) int {
	if a !is Foo {
		if a is int { return a } else { return -1 }
	}
	return a.x
}

fn check_49() {
	println(pick49(Any(3)))
	println(pick49(Any('s')))
	println(pick49(Any(Foo{6, 'w'})))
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
	check_23()
	check_24()
	check_25()
	check_26()
	check_27()
	check_28()
	check_29()
	check_30()
	check_31()
	check_32()
	check_33()
	check_34()
	check_35()
	check_36()
	check_37()
	check_38()
	check_39()
	check_40()
	check_41()
	check_42()
	check_43()
	check_44()
	check_45()
	check_46()
	check_47()
	check_48()
	check_49()
}
