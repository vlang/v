type Num = int | f64 | string

type Prim = int | string | []Prim

struct Any {
mut:
	v Num
}

fn prims() []Prim {
	return [Prim(1), 2]
}

fn one(n int) Num {
	return n
}

fn check_0() {
	mut a := []Prim{}
	a << [Prim(1), Prim(2)]
	println(a.len)
	n := [Prim(1), Prim(2)]
	a << n
	println(a.len)
	a << prims()
	println(a.len)
	a << 5
	a << 'x'
	println(a.len)
	println(a[0] is []Prim)
	println(a[2] is int)
}

fn f_1(k int) Num {
	return match k {
		0 { 1 }
		1 { 's' }
		else { 2.5 }
	}
}

fn check_1() {
	println(f_1(0) is f64)
	println(f_1(1) is f64)
	println(f_1(2) is f64)
}

fn check_2() {
	for k in 0 .. 2 {
		mut a := []Num{}
		a << match k {
			0 { 1 }
			else { 2 }
		}
		a << match k {
			0 { 's' }
			else { 2.5 }
		}
		println(a[0] is int)
		println(a[1] is f64)
	}
}

fn main() {
	check_0()
	check_1()
	check_2()
}
