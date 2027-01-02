struct S {
mut:
	v int
}

struct Node {
mut:
	v    int
	next &Node = unsafe { nil }
}

fn a(mut n S) fn () int { return fn [n] () int { return n.v } }

fn b(mut n &S) fn () int { return fn [n] () int { return n.v } }

fn c(mut n map[string]int) fn () int { return fn [n] () int { return n['a'] } }

fn d(mut n []int) fn () int { return fn [n] () int { return n[0] } }

fn e(mut n []string) fn () int { return fn [n] () int { return n.len } }

fn g(n &S) fn () int { return fn [n] () int { return n.v } }

fn (mut n S) m() fn () int { return fn [n] () int { return n.v } }

fn (mut n S) m2() int {
	f := fn [n] () int { return n.v }
	n.v = 50
	return f()
}

fn main() {
	mut s := S{1}
	f1 := a(mut s)
	s.v = 2
	println(f1())
	f1b := s.m()
	s.v = 3
	println(f1b())
	println(s.m2())
	mut h := S{1}
	s = h
	println(f1())
	println(f1b())
	mut r := &S{1}
	f2 := b(mut r)
	r.v = 5
	println(f2())
	r = &S{9}
	println(f2())
	mut m := {
		'a': 1
	}
	f3 := c(mut m)
	m['a'] = 2
	println(f3())
	m = {
		'a': 7
	}
	println(f3())
	mut ar := [1]
	f4 := d(mut ar)
	ar[0] = 3
	println(f4())
	ar = [8]
	println(f4())
	mut st := ['a']
	f5 := e(mut st)
	st << 'b'
	println(f5())
	mut q := S{1}
	f6 := g(&q)
	q.v = 8
	println(f6())
}
