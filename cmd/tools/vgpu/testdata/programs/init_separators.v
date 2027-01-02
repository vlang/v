type Id = u32

const size = 4

const big = size * 2

const total = big + 1

struct V {
mut:
	by_fn map[int][]Id
	buf   [size]u8
	wide  [big]u64
}

struct P {
	x int = 3
}

enum Color {
	red
	green
}

fn show(a []int) {
	println(a.len)
	for x in a {
		println(x)
	}
}

fn sum(a [4]int) int {
	return a[0] + a[3]
}

fn opt(n int) ?int {
	if n > 2 {
		return none
	}
	return n
}

fn side(n int) int {
	println(n)
	return n
}

fn form_0() {
	x := 5
	y := x +
		3
	println(y)
}

fn form_1() {
	x := 5
	y := x -
		3 -
		1
	println(y)
}

fn form_2() {
	x := 5
	y := x +
		3
	println(y)
}

fn form_3() {
	x := 5
	y := size - x -
		3
	println(y)
}

fn form_4() {
	y := opt(7) or {
		println('a')
		-1
	}
	println(y)
}

fn form_5() {
	y := opt(7) or {
		side(3)
		-1
	}
	println(y)
}

fn form_6() {
	y := if size > 2 {
		side(3)
		-1
	} else {
		-2
	}
	println(y)
}

fn form_7() {
	y := match size {
		4 {
			side(3)
			-1
		}
		else { -2 }
	}
	println(y)
}

fn form_8() {
	x := [1, -2]
	println(x.len)
}

fn form_9() {
	x := [1 - 2]
	println(x.len)
}

fn form_10() {
	x := [1 - 2]
	println(x.len)
}

fn form_11() {
	x := [1 - 2]
	println(x.len)
}

fn form_12() {
	x := [1, -2, -3]
	println(x.len)
}

fn form_13() {
	x := [1, -2, -3]
	println(x.len)
}

fn form_14() {
	x := [1, 2, 3]
	println(x.len)
}

fn form_15() {
	x := [1, 2, 3]
	println(x[1])
}

fn form_16() {
	x := ['a', 'b']
	println(x[1])
}

fn form_17() {
	x := [1.5, 2.5]
	println(x[1])
}

fn form_18() {
	x := [[1], [2, 3]]
	println(x[1].len)
}

fn form_19() {
	a := 3
	x := [a, -a]
	println(x.len)
}

fn form_20() {
	a := [3, 4]
	x := [a[0], a[1]]
	println(x.len)
}

fn form_21() {
	a := [3, 4]
	x := [a[1]]
	println(x.len)
}

fn form_22() {
	a := 3
	x := [a * a]
	println(x.len)
}

fn form_23() {
	a := true
	b := a
		&& false
	println(b)
}

fn form_24() {
	a := true
	b := a
		|| false
	println(b)
}

fn form_25() {
	a := 3
	b := a /
		a
	println(b)
}

fn form_26() {
	a := 3
	b := a |
		4
	println(b)
}

fn form_27() {
	a := 3
	b := a <<
		2
	println(b)
}

fn form_28() {
	a := 3
	b := a ==
		2
	println(b)
}

fn form_29() {
	m := {
		'a': 1
		'b': -2
	}
	println(m['b'])
}

fn form_30() {
	m := {
		1:  1
		-2: -2
	}
	println(m[-2])
}

fn form_31() {
	println(side(4 -
		2))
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
