struct Foo {
mut:
	x int
	y string
}

struct Zone {
	a i64
	b i64
}

type Any = Foo | int | string

fn find(n int) ?int {
	if n > 2 { return none }
	return n
}

fn risky(n int) !int {
	if n > 2 { return error('big') }
	return n
}

fn say(s string) bool {
	println(s)
	return true
}

fn f0(n int) ?Zone {
	mut r := ?Zone(none)
	if n > 1 { r = Zone{1, n} }
	return r
}

fn check_0() {
	println(f0(1) == none)
	z := f0(3) or { Zone{} }
	println(z.b)
}

fn f1(n int) ?int {
	mut r := ?int(none)
	if n > 1 { r = n }
	return r
}

fn check_1() {
	println(f1(1) == none)
	println(f1(3) or { -1 })
	println(f1(0) or { -1 })
}

fn f2(n int) ?string {
	r := if n > 1 { ?string('a') } else { ?string(none) }
	return r
}

fn check_2() {
	println(f2(1) or { 'none' })
	println(f2(3) or { 'none' })
}

fn f3(n int) ?int {
	r := find(n)
	return r
}

fn check_3() {
	println(f3(1) or { -1 })
	println(f3(3) or { -1 })
}

fn f4(n int, d ?int) ?int { return if n > 1 { d } else { none } }

fn check_4() {
	println(f4(1, 7) or { -1 })
	println(f4(3, 7) or { -1 })
	println(f4(3, none) or { -1 })
}

fn f5(n int) &Foo {
	a := &Foo{ x: n, y: 'h' }
	b := if n > 1 { a } else { unsafe { nil } }
	return b
}

fn check_5() {
	println(isnil(f5(1)))
	println(f5(2).x)
}

fn f6(n int) &Foo {
	a := &Foo{ x: n, y: 'h' }
	b := if n > 1 { unsafe { nil } } else { a }
	return b
}

fn check_6() { println(isnil(f6(1))) }

fn f7(n int) &Foo {
	a := &Foo{ x: n, y: 'h' }
	return if n > 1 { a } else { unsafe { nil } }
}

fn check_7() {
	println(isnil(f7(1)))
	println(f7(2).x)
}

fn f8(n int) !int {
	a := risky(n) or { return error('changed ${err}') }
	return a
}

fn check_8() {
	println(f8(1) or { -1 })
	f8(4) or { println(err) }
}

fn f9(n int) !int { return risky(n) or { risky(n - 2)! } }

fn check_9() {
	println(f9(1) or { -1 })
	println(f9(4) or { -2 })
	f9(5) or { println(err) }
}

fn check_10() {
	a := 3
	println(int(a > 2))
	println(u8(a < 2))
	println(u64(a == 3) << 8)
	println(i64(true))
}

fn check_11() {
	a := Any(3)
	b := Any('x')
	println(a == b)
	println(a == Any(3))
	println(b == Any('x'))
	println(a != Any(4))
	println(Any(Foo{1, 'a'}) == Any(Foo{1, 'a'}))
	println(Any(Foo{1, 'a'}) == Any(Foo{1, 'b'}))
}

struct P12 {
	a []int
	b string
}

struct Q12 {
	p P12
	c Any
}

fn check_12() {
	println(P12{[1], 'a'} == P12{[1], 'a'})
	println(P12{[1], 'a'} == P12{[2], 'a'})
	println(Q12{P12{[1], 'a'}, 3} == Q12{P12{[1], 'a'}, 3})
	println(Q12{P12{[1], 'a'}, 3} == Q12{P12{[1], 'a'}, 4})
	println([1, 2] == [1, 2])
	println([1, 2] != [1, 3])
	println(['a'] == ['a'])
}

fn two13(n int) (int, string) { return n, 'two' }

fn check_13() {
	a, b := unsafe { two13(4) }
	println(a)
	println(b)
	_, c := unsafe { two13(5) }
	println(c)
}

fn two14(n int) (int, string) { return n, 'two' }

fn f14(n int) (int, string) {
	a, b := if n > 1 { two14(n) } else { 0, 'zero' }
	return a, b
}

fn check_14() {
	a, b := f14(4)
	println(a)
	println(b)
	c, d := f14(1)
	println(c)
	println(d)
}

fn two15(n int) (int, string) { return n, 'two' }

fn f15(n int) (int, string) { return if n > 1 { two15(n) } else { 0, 'zero' } }

fn check_15() {
	a, b := f15(4)
	println(a)
	println(b)
	c, d := f15(1)
	println(c)
	println(d)
}

fn f16(n int) int {
	return match n {
		1 { 5 }
		else {
			if say('x') { 6 } else { 7 }
		}
	}
}

fn check_16() {
	println(f16(1))
	println(f16(2))
}

fn check_17() {
	n := 3
	a, b := if n > 2 {
		println('x')
		1, 'one'
	} else {
		2, 'two'
	}
	println(a)
	println(b)
	mut c, mut d := match n {
		1 { 5, true }
		3 {
			m := n * 2
			m, false
		}
		else { 0, true }
	}
	c++
	println(c)
	println(d)
	d = true
	println(d)
}

fn check_18() {
	mut a := 1
	mut b := 'x'
	a, b = if a > 2 { 1, 'one' } else { a + 5, 'two' }
	println(a)
	println(b)
	b, a = match a {
		6 { b + '!', 9 }
		else { 'e', 0 }
	}
	println(a)
	println(b)
}

fn two19(n int) (int, string, bool) { return n, 'two', n > 3 }

fn check_19() {
	for i in 2 .. 5 {
		a, _, c := if i == 2 {
			continue
		} else if i == 3 {
			two19(i)
		} else {
			i * 2, 'z', say('q')
		}
		println(a)
		println(c)
	}
}

fn f20(n int) (int, int) {
	lo, hi := if n < 0 { return 0, 0 } else { n, n + 1 }
	return hi, lo
}

fn check_20() {
	a, b := f20(4)
	println(a)
	println(b)
	c, d := f20(-1)
	println(c)
	println(d)
}

fn f21(n int) int {
	a, b := if n > 1 { find(n) or { return -1 }, 2 } else { 7, 8 }
	return a + b
}

fn check_21() {
	println(f21(1))
	println(f21(2))
	println(f21(3))
}

fn check_22() {
	a := f32(1)
	x, y := if a > 0.5 { 1.5, `c` } else { 2.5, `d` }
	println(x)
	println(y)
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
