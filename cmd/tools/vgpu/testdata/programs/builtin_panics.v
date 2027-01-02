struct S {
mut:
	n int
}

fn f(n int) int { return n }

fn g(c bool) int {
	if c { return 4 }
	panic('g')
}

fn case0() {
	mut a := 3
	mut s := S{}
	mut xs := [1, 2]
	b := if a == 3 { 1 } else { panic('q') }
	println(b)
}

fn case1() {
	mut a := 3
	mut s := S{}
	mut xs := [1, 2]
	b := if a == 3 { 1 } else { panic('q') }
	c := f(b)
	println(c)
}

fn case2() {
	mut a := 3
	mut s := S{}
	mut xs := [1, 2]
	if a == 4 { panic('q') }
	c := f(2)
	println(c)
}

fn case3() {
	mut a := 3
	mut s := S{}
	mut xs := [1, 2]
	for i := 0; i < 2; i++ { if i == 5 { panic('w') } }
	c := f(2)
	println(c)
}

fn case4() {
	mut a := 3
	mut s := S{}
	mut xs := [1, 2]
	b := match a {
		3 { 5 }
		else { panic('q') }
	}
	c := f(b)
	println(c)
}

fn main() {
	case0()
	case1()
	case2()
	case3()
	case4()
}
