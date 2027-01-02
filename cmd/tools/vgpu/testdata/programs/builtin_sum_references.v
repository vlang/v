type Typ = A | B

struct A {
	base &Typ
}

struct B {
	n int
}

struct H {
mut:
	t Typ
	r &Typ
}

fn walk(t Typ) int {
	return match t {
		A { 1 + walk(t.base) }
		B { t.n }
	}
}

fn walk2(t &Typ) int {
	return match t {
		A { 10 + walk2(t.base) }
		B { t.n }
	}
}

fn mk() &Typ { return &Typ(B{ n: 5 }) }

fn mkv() Typ { return B{ n: 6 } }

fn ret(a A) Typ { return *a.base }

fn retd(a A) Typ { return *a.base }

fn opt(a A) ?Typ { return *a.base }

fn two(n int, t Typ, m int) int { return n + walk(t) + m }

fn vars(ts ...Typ) int { return ts.len }

fn (t Typ) depth() int { return walk(t) }

fn (t &Typ) rdepth() int { return walk(t) }

fn case0() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	println(walk(a.base))
}

fn case1() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	println(walk(mk()))
}

fn case2() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	println(walk(Typ(a)))
}

fn case3() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	println(walk(*a.base))
}

fn case4() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	println(walk2(a.base))
}

fn case5() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	println(walk2(mkv()))
}

fn case6() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	println(walk(a))
}

fn case7() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	x := a.base
	println(walk(x))
}

fn case8() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	println(walk(ret(a)))
}

fn case9() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	println(walk(retd(a)))
}

fn case10() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	h.t = a.base
	println(walk(h.t))
}

fn case11() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	h.t = *a.base
	println(walk(h.t))
}

fn case12() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	mut v := mkv()
	v = a.base
	println(walk(v))
}

fn case13() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	println(two(1, a.base, 2))
}

fn case14() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	println(vars(a.base, a.base))
}

fn case15() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	println(a.base.depth())
}

fn case16() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	println(mk().depth())
}

fn case17() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	println(mkv().depth())
}

fn case18() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	println(mkv().rdepth())
}

fn case19() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	println(a.base.rdepth())
}

fn case20() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	println(h.t.rdepth())
}

fn case21() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	t := mkv()
	println(walk2(&t))
}

fn case22() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	mut ts := []Typ{}
	ts << a.base
	println(ts.len)
}

fn case23() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	mut ts := []Typ{}
	ts << *a.base
	println(ts.len)
}

fn case24() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	ts := [*a.base]
	println(walk(ts[0]))
}

fn case25() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	g := H{ t: a.base, r: mk() }
	println(walk(g.t))
}

fn case26() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	g := H{ t: *a.base, r: a.base }
	println(walk(g.r))
}

fn case27() {
	a := A{ base: mk() }
	mut h := H{ t: B{ n: 8 }, r: mk() }
	x := opt(a) or { B{ n: 1 } }
	println(walk(x))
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
	case18()
	case19()
	case20()
	case21()
	case22()
	case23()
	case24()
	case25()
	case26()
	case27()
}
