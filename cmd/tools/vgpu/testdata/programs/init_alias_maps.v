type Block = int
type Size = u32

struct Rec {
	a int
}

enum En {
	a
	b
}

type Sum = Rec | int

struct Box {
	ty Block = 7
}

fn block(n int) Block { return Block(n) }

fn size(n u32) Size { return Size(n) }

fn form_0() {
	b := Box{}
	for n, t in {
		1: b.ty
		2: b.ty
	} {
		println(n)
		println(int(t))
	}
}

fn form_1() {
	x := block(3)
	y := block(4)
	for n, t in {
		x: 'a'
		y: 'b'
	} {
		println(t)
		println(int(n))
	}
}

fn form_2() {
	b := Box{}
	m := {
		'a': b.ty
		'b': b.ty
	}
	println(int(m['b']))
}

fn form_3() {
	m := {
		u32(5): size(4)
	}
	println(u32(m[u32(5)]))
}

fn form_4() {
	m := {
		size(5): 'q'
	}
	println(m[size(5)])
}

fn form_5() {
	m := {
		block(5): block(6)
	}
	println(int(m[block(5)]))
}

fn form_6() {
	mut m := map[Block][]Block{}
	m[block(3)] << block(4)
	m[block(3)] << block(5)
	println(int(m[block(3)][1]))
}

fn form_7() {
	mut m := map[Block][]Size{}
	m[block(3)] = [size(4)]
	println(u32(m[block(3)][0]))
}

fn form_8() {
	mut m := map[Block][]Rec{}
	m[block(3)] << Rec{ a: 4 }
	println(m[block(3)][0].a)
}

fn form_9() {
	mut m := map[Block][]En{}
	m[block(3)] << .b
	println(int(m[block(3)][0]))
}

fn form_10() {
	mut m := map[Block][]Sum{}
	m[block(3)] << Rec{ a: 4 }
	x := m[block(3)][0]
	if x is Rec { println(x.a) }
}

fn form_11() {
	mut m := map[Size][]Block{}
	m[size(3)] << block(4)
	println(m.len)
	for k, v in m {
		println(u32(k))
		println(v.len)
	}
}

fn form_12() {
	mut m := map[Block][]Block{}
	println(m[block(1)].len)
}

fn form_13() {
	mut m := map[Block][]Block{}
	if x := m[block(1)] { println(x.len) } else { println('none') }
}

fn form_14() {
	m := {
		block(5): [1, 2]
	}
	println(m[block(5)].len)
}

fn form_15() {
	m := {
		block(5): 2
	}
	println(m[block(5)])
}

fn form_16() {
	m := {
		block(5): i64(2)
	}
	println(m[block(5)])
}

fn form_17() {
	m := {
		block(5): true
	}
	println(m[block(5)])
}

fn form_18() {
	mut m := map[Block]&Rec{}
	m[block(3)] = &Rec{ a: 4 }
	if x := m[block(3)] { println(x.a) }
}

fn form_19() {
	mut m := map[Block]Sum{}
	m[block(3)] = Rec{ a: 4 }
	if x := m[block(3)] {
		if x is Rec { println(x.a) }
	}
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
}
