struct Node {
mut:
	id   int
	name string
	tags []string
}

struct Flat {
	a int
	b int
}

struct Keyed {
	key int
	ign int
}

fn (a Keyed) == (b Keyed) bool {
	return a.key == b.key
}

fn same(a &Node, b &Node) bool {
	return a == b
}

fn (a &Node) is(b &Node) bool {
	return a == b
}

fn check_0() {
	a := &Node{ id: 7, name: 'n' }
	b := &Node{ id: 7, name: 'n' }
	c := &Node{ id: 8 }
	println(a == b)
	println(a != b)
	println(a == c)
	println(a == a)
}

fn check_1() {
	a := &Flat{1, 2}
	b := &Flat{1, 2}
	c := &Flat{1, 3}
	println(a == b)
	println(a != b)
	println(a == c)
	println(a != c)
}

fn check_2() {
	a := &Node{ id: 7 }
	b := &Node{ id: 7 }
	println(same(a, b))
	println(same(a, a))
	println(a.is(b))
	println(a.is(a))
}

fn f_3(a &Node, l []&Node) int {
	mut n := 0
	for x in l { if x == a { n++ } }
	return n
}

fn check_3() {
	a := &Node{ id: 7 }
	b := &Node{ id: 7 }
	println(f_3(a, [a, b, a]))
}

fn check_4() {
	a := &Node{ id: 7 }
	n := unsafe { &Node(nil) }
	println(a == n)
	println(n == a)
	println(n == n)
	println(n != a)
}

fn check_5() {
	a := &Keyed{7, 1}
	b := &Keyed{7, 2}
	println(a == b)
	println(a != b)
	println([a][0] == b)
}

fn f_6(a &Keyed, b &Keyed) {
	println(a == b)
	println(a != b)
}

fn check_6() { f_6(&Keyed{7, 1}, &Keyed{7, 2}) }

fn check_7() {
	a := Node{ id: 7 }
	b := Node{ id: 7 }
	println(&a == &b)
	println(&a == &a)
	println(a == b)
}

fn check_8() {
	a := &Node{ id: 7 }
	b := Node{ id: 7 }
	println(a == b)
	println(b == a)
	println(*a == b)
	println(b != a)
	n := unsafe { &Node(nil) }
	println(n == b)
	println(b == n)
	println(b != n)
}

fn check_9() {
	l := [&Node{ id: 7 }, &Node{ id: 7 }, &Node{ id: 8 }]
	println(l[0] == l[1])
	println(l[0] == l[2])
	for x in l { println(x == l[0]) }
}

fn check_10() {
	l := [Flat{1, 2}, Flat{1, 2}]
	println(&l[0] == &l[1])
	println(&l[0] == &l[0])
}

struct H11 {
	n &Node
}

fn check_11() {
	a := H11{ n: &Node{ id: 1 } }
	b := H11{ n: &Node{ id: 1 } }
	println(a.n == b.n)
	println(a == b)
	println(&a == &b)
}

fn (a &Node) f(l []&Node) {
	println(l[0] == a)
	println(a == l[1])
}

fn check_12() {
	a := &Node{ id: 1 }
	a.f([a, &Node{ id: 1 }])
	a.f([&Node{ id: 1 }, a])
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
}
