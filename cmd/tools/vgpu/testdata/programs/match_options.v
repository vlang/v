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

fn check_0() {
	if opt(1) != none { println('a') }
	if opt(5) == none { println('b') }
	println(opt(3) == none && opt(2) != none)
}

fn check_1() {
	x := opt(2)
	if x != none { println('some') }
	y := opt(4)
	if y == none { println('none') }
	if z := x { println(z) }
}

fn o2(s string) ?string {
	if s == '' { return none }
	return s
}

fn check_2() {
	x := o2('')
	println(x == none)
	y := o2('q')
	println(y == none)
	println(y or { 'z' })
	println(x or { 'z' })
}

fn check_3() {
	x := add(1, res(9) or {
		println(err)
		y := 5
		y * 2
	})
	println(x)
}

fn check_4() {
	x := add(say('a'), res(9) or {
		println(err)
		if say('b') == 1 { 7 } else { 8 }
	}) + add(1, opt(9) or {
		z := 1
		z
	})
	println(x)
}

fn check_5() {
	for i in 0 .. 5 {
		x := add(1, opt(i) or {
			q := i * 2
			println(q)
			continue
		})
		println(x)
	}
}

fn check_6() {
	for i in 0 .. 5 {
		x := add(1, opt(i) or {
			q := i * 2
			println(q)
			break
		})
		println(x)
	}
	println('end')
}

fn f7(i int) !int {
	x := add(1, res(i) or {
		q := i * 2
		println(q)
		return err
	})
	return x
}

fn check_7() {
	println(f7(1) or { 0 })
	println(f7(4) or { -1 })
}

fn f8(k Kind) int {
	x := opt(3) or {
		match k {
			.a { 5 }
			.b { return 9 }
			else { 7 }
		}
	}
	return x + 1
}

fn check_8() {
	println(f8(.a))
	println(f8(.b))
	println(f8(.c))
}

fn check_9() {
	x := unsafe {
		y := 5
		y + 1
	}
	println(add(unsafe {
		z := x
		z * 2
	}, 3))
}

fn o10(s string) ?string {
	if s == '' { return none }
	return s
}

fn check_10() {
	x := o10('') or {
		mut t := 'a'
		t += 'b'
		t
	}
	println(x)
}

fn check_11() {
	mut x := 1
	x = res(6) or {
		if x == 1 { x = 5 }
		x + 1
	}
	println(x)
	x += res(7) or {
		x++
		x
	}
	println(x)
}

fn f12() ?Foo { return none }

fn g12() ?Foo { return Foo{1, 'a'} }

fn check_12() {
	a := f12()
	b := g12()
	println(a == none)
	println(b == none)
	if c := b { println(c.y) }
}

fn f13(x ?int) int { return x or { -1 } }

fn check_13() {
	println(f13(opt(1)))
	println(f13(opt(7)))
	println(f13(none))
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
}
