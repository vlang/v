module main

enum Kind {
	a
	b
	c
	d
}

type Any = int | string | Foo

struct Foo {
	x int
	y string
}

fn say(s string) int {
	println(s)
	return s.len
}

fn opt(n int) ?int {
	if n > 2 { return none }
	return n * 2
}

fn res(n int) !int {
	if n > 2 { return error('big ${n}') }
	return n * 3
}

fn add(a int, b int) int { return a * 100 + b }

fn t0(n int) string {
	match n {
		1 { return 'one' }
		2, 3 { return 'few' }
		10...20 { return 'teen' }
		else { return 'many' }
	}
}

fn check_0() {
	for i in [0, 1, 2, 3, 4, 9, 10, 15, 20, 21] { println(t0(i)) }
}

fn t1(n int) string {
	return match n {
		1 { 'one' }
		2, 3 { 'few' }
		-5...-1 { 'neg' }
		else { 'many' }
	}
}

fn check_1() {
	for i in [0, 1, 2, 3, -1, -5, -6] { println(t1(i)) }
}

fn t2(c u8) int {
	return match c {
		`0`...`9` { int(c - `0`) }
		`a`...`f` { int(c - `a`) + 10 }
		`x`, `y` { 77 }
		else { -1 }
	}
}

fn check_2() {
	for c in '05afgxyz/' { println(t2(c)) }
}

fn t3(c rune) int {
	return match c {
		`0` { 1 }
		`é` { 2 }
		else { -1 }
	}
}

fn check_3() {
	println(t3(`é`))
	println(t3(`0`))
	println(t3(`1`))
}

fn t4(c bool) int {
	return match c {
		true { 1 }
		false { 2 }
	}
}

fn check_4() {
	println(t4(true))
	println(t4(false))
}

fn t5(c int) int {
	return match true {
		c > 5 { say('x') }
		c > 3 && c != 4 { 2 }
		else { 3 }
	}
}

fn check_5() {
	println(t5(6))
	println(t5(5))
	println(t5(4))
	println(t5(1))
}

fn t6(k Kind) int {
	return match k {
		Kind.a { 1 }
		.b, .c { 2 }
		.d { 3 }
	}
}

fn check_6() {
	println(t6(.a))
	println(t6(.b))
	println(t6(.c))
	println(t6(.d))
}

fn t7(k Kind) int {
	x := add(say('one'), match k {
		.a { say('aa') }
		.b {
			println('stmt')
			y := 5
			y + 1
		}
		else { return 9 }
	})
	return x + 1
}

fn check_7() {
	println(t7(.a))
	println(t7(.b))
	println(t7(.c))
	println(t7(.d))
}

fn t8(k Kind) int {
	mut sum := 0
	for i in 0 .. 6 {
		sum += add(i, match k {
			.a {
				if i == 2 { continue }
				3
			}
			.b {
				if i == 3 { break }
				i
			}
			.c {
				for j in 0 .. 5 {
					if j == 2 { break }
					sum += j
				}
				sum
			}
			else { return sum }
		})
	}
	return sum
}

fn check_8() {
	println(t8(.a))
	println(t8(.b))
	println(t8(.c))
	println(t8(.d))
}

fn check_9() {
	f := Foo{
		x: if say('q') == 1 {
			println('in')
			5
		} else {
			6
		}
		y: match true {
			say('z') > 3 { 'no' }
			else { 'yes' }
		}
	}
	println(f.x)
	println(f.y)
}

fn t10(n int) ?int {
	return match n {
		1 { none }
		2 { opt(n) }
		3 { opt(n)? }
		else { 7 }
	}
}

fn check_10() {
	for i in 1 .. 5 { if x := t10(i) { println(x) } else { println('none') } }
}

fn t11(n int) !int {
	return if n == 1 {
		error('one')
	} else if n == 2 {
		res(5)!
	} else if n == 3 {
		a := res(1)!
		a + 1
	} else {
		4
	}
}

fn check_11() {
	for i in 1 .. 5 {
		x := t11(i) or {
			println(err)
			continue
		}
		println(x)
	}
}

fn t12(a Any) int {
	return match a {
		int { a + 1 }
		string { a.len }
		Foo { a.x + a.y.len }
	}
}

fn check_12() {
	println(t12(Any(3)))
	println(t12(Any('abcd')))
	println(t12(Any(Foo{3, 'ab'})))
}

fn check_13() {
	mut r := []int{}
	for i in 0 .. 5 {
		r << if i == 2 {
			j := i * 2
			j + 1
		} else if i == 3 {
			30
		} else {
			i
		}
	}
	println(r.len)
	for x in r { println(x) }
}

fn check_14() {
	x := 5
	y := if x > 3 {
		match x {
			5 {
				if x > 4 {
					z := x
					z * 2
				} else {
					1
				}
			}
			else { 2 }
		}
	} else {
		3
	}
	println(y)
}

fn t15(x int) int {
	if x == 1 {
		return 5
	} else if x == 2 {
		return 6
	} else {
		return 8
	}
}

fn check_15() {
	println(t15(1))
	println(t15(2))
	println(t15(3))
}

const lim16 = 7

fn t16(x int) int {
	return match x {
		lim16 { 1 }
		lim16 + 1 { 2 }
		else { 3 }
	}
}

fn check_16() {
	println(t16(7))
	println(t16(8))
	println(t16(3))
}

fn t17(s string) int {
	return match s {
		'a', 'b' { 1 }
		'x${s.len}' { 2 }
		else { 3 }
	}
}

fn check_17() {
	println(t17('a'))
	println(t17('x2'))
	println(t17('c'))
}

fn check_18() {
	mut s := ''
	for i in 0 .. 3 {
		s += match i {
			0 { 'a' }
			1 {
				t := s
				t + 'b'
			}
			else { s }
		}
	}
	println(s)
}

fn check_19() {
	mut m := map[string]int{}
	m['a'] = if m.len == 0 {
		println('e')
		1
	} else {
		2
	}
	println(m['a'])
}

fn check_20() {
	a := [1, 2, 3]
	for x in a[if a.len == 3 {
		println('s')
		1
	} else {
		0
	}..] {
		println(x)
	}
}

fn check_21() {
	a := [1, 2, 3]
	if x := opt(if a.len == 3 {
		println('s')
		1
	} else {
		0
	}) {
		println(x)
	} else if a.len == match a.len {
		3 {
			println('t')
			3
		}
		else { 1 }
	} {
		println('w')
	}
}

fn check_22() {
	a := [1, 2, 3]
	if a.len == 4 {
		println(0)
	} else if a.len == match a.len {
		3 {
			println('t')
			3
		}
		else { 1 }
	} {
		println('w')
	} else {
		println('v')
	}
}

fn check_23() {
	x := 3
	match x {
		1 { println(1) }
		3 { println(3) }
	}
	match x {
		1 { println(1) }
	}
	println('e')
}

fn check_24() {
	x := 'a'
	match x {
		'a' { println(1) }
	}
	println('e')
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
}
