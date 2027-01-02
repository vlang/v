enum Color {
	red
	green
	blue
}

enum Num as u8 {
	a = 3
	b = 10
	c
}

@[flag]
enum Perm {
	read
	write
	exec
}

struct S {
	k Color
	p Perm
mut:
	m Color
}

fn (c Color) next() Color { return unsafe { Color((int(c) + 1) % 3) } }

fn allow(p Perm) bool { return p.has(.exec) }

fn case0() {
	c := Color.green
	n := 2
	mut s := S{ k: .blue, p: .read | .exec }
	println(int(c.next()))
}

fn case1() {
	c := Color.green
	n := 2
	mut s := S{ k: .blue, p: .read | .exec }
	println(c.next().next() == .red)
}

fn case2() {
	c := Color.green
	n := 2
	mut s := S{ k: .blue, p: .read | .exec }
	println(int(Perm.zero()))
}

fn case3() {
	c := Color.green
	n := 2
	mut s := S{ k: .blue, p: .read | .exec }
	println(Perm.zero().is_empty())
}

fn case4() {
	c := Color.green
	n := 2
	mut s := S{ k: .blue, p: .read | .exec }
	println(allow(Perm.zero() | .exec))
}

fn case5() {
	c := Color.green
	n := 2
	mut s := S{ k: .blue, p: .read | .exec }
	println(int(~s.p))
}

fn case6() {
	c := Color.green
	n := 2
	mut s := S{ k: .blue, p: .read | .exec }
	println(allow(~s.p))
}

fn case7() {
	c := Color.green
	n := 2
	mut s := S{ k: .blue, p: .read | .exec }
	e := unsafe { Perm(100) }
	println(int(e))
}

fn case8() {
	c := Color.green
	n := 2
	mut s := S{ k: .blue, p: .read | .exec }
	println(int(unsafe { Num(300) }))
}

fn case9() {
	c := Color.green
	n := 2
	mut s := S{ k: .blue, p: .read | .exec }
	println(unsafe { Color(n) } == .blue)
}

fn case10() {
	c := Color.green
	n := 2
	mut s := S{ k: .blue, p: .read | .exec }
	x := unsafe { Color(u8(1)) }
	println(int(x))
}

fn case11() {
	c := Color.green
	n := 2
	mut s := S{ k: .blue, p: .read | .exec }
	s.m = unsafe { Color(n) }
	println(int(s.m))
}

fn case12() {
	c := Color.green
	n := 2
	mut s := S{ k: .blue, p: .read | .exec }
	println(int(unsafe { Color(c) }))
}

fn case13() {
	c := Color.green
	n := 2
	mut s := S{ k: .blue, p: .read | .exec }
	println(Perm(s.p) == s.p)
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
}
