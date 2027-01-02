struct Foo {
	x int
	y string
}

struct R {
	r &Foo
}

struct E {
	Foo
	z int
}

struct G {
	f f64
	g f32
}

struct A {
	a [3]int
	b []Foo
	c [][]int
}

struct H {
	h int
}

fn (a H) == (b H) bool {
	println('call')
	return a.h % 2 == b.h % 2
}

struct K {
	h  H
	hs []H
}

type Any = Foo | H | R | []int | int | string
type Id = int

struct L {
	i Id
	a Any
	p &int
	f bool
	u u8
}

fn check_0() {
	a := &Foo{1, 'a'}
	b := &Foo{1, 'a'}
	println(R{a} == R{b})
	println(R{a} == R{a})
	println(R{a} != R{b})
	println([a] == [b])
	println([a, b] == [a, b])
	println([a, b] != [b, a])
}

fn check_1() {
	a := E{ Foo: Foo{1, 'a'}, z: 2 }
	println(a == E{ Foo: Foo{1, 'a'}, z: 2 })
	println(a == E{ Foo: Foo{1, 'b'}, z: 2 })
	println(a != E{ Foo: Foo{1, 'a'}, z: 3 })
}

fn check_2() {
	zero := 0.0
	nan := zero / zero
	println(G{nan, 1} == G{nan, 1})
	println(G{0.0, 1} == G{-0.0, 1})
	println(G{0.5, 1} == G{0.5, 2})
	println([1.0, 2.0] == [1.0, 2.0])
	println([f32(1)] == [f32(2)])
}

fn a3(n int, s string) A { return A{ b: [Foo{1, s}, Foo{2, 'z'}], c: [[1], [2, n]] } }

fn check_3() {
	println(a3(1, 'a') == a3(1, 'a'))
	println(a3(1, 'a') == a3(2, 'a'))
	println(a3(1, 'a') == a3(1, 'b'))
	println(a3(1, 'a') != a3(1, 'b'))
}

fn check_4() {
	println(K{H{1}, [H{2}, H{3}]} == K{H{3}, [H{4}, H{5}]})
	println(K{H{1}, [H{2}, H{3}]} == K{H{3}, [H{5}, H{5}]})
	println(K{H{1}, [H{2}, H{3}]} != K{H{3}, [H{4}]})
	println(H{1} == H{3})
	println(H{1} != H{3})
}

fn check_5() {
	f := &Foo{1, 'a'}
	g := &Foo{1, 'a'}
	println(Any(H{1}) == Any(H{3}))
	println(Any(R{f}) == Any(R{g}))
	println(Any([1, 2]) == Any([1, 2]))
	println(Any([1, 2]) == Any([1, 3]))
	println(Any('a') == Any('a'))
	println(Any('a') != Any('b'))
	println(Any(1) == Any('b'))
	println(Any(1) == Any(2))
	println([Any(1), Any('x')] == [Any(1), Any('x')])
	println([Any(1), Any('x')] == [Any(1), Any('y')])
}

fn check_6() {
	println(H{1} in [H{2}, H{3}])
	println(H{1} !in [H{2}, H{4}])
	println(Foo{1, 'a'} in [Foo{2, 'a'}, Foo{1, 'a'}])
	println(Foo{1, 'a'} in []Foo{})
	println(true in [false, true])
	println(true in [false, false])
	println(Any('x') in [Any(1), Any('x')])
	println([1] in [[2], [1]])
	println(`a` in [`b`, `a`])
}

fn check_7() {
	a := [1, 2, 3]!
	b := [1, 2, 3]!
	println(a == b)
	println(a != [1, 2, 4]!)
	println(2 in a)
	x := [Foo{1, 'a'}]!
	println(x == [Foo{1, 'a'}]!)
	println([`a`, `b`]! == [`a`, `b`]!)
	println(['a']! == ['b']!)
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
}
