struct Box {
mut:
	a []int
	m map[string]int
	v []Box
	f [3]int
}

fn set(a &[]int) {
	unsafe {
		*a = [9, 9, 9]
	}
}

fn total(a &[]int) int {
	mut t := 0
	for x in *a {
		t += x
	}
	return t
}

fn read(m &map[string]int) int {
	return m['a']
}

fn first(p &u8) int {
	return int(unsafe { *p })
}

fn show(s &string) string {
	return '<' + *s + '>'
}

fn via(s &string) string {
	return show(s)
}

struct P {
	s &string = unsafe { nil }
}

type Num = int | string

struct H {
mut:
	n Num
	t string
}

fn main() {
	mut a := [1, 2]
	println(a)
	set(a)
	println(a)
	mut b := Box{
		a: [3]
		m: {
			'a': 4
		}
	}
	set(b.a)
	println(b.a)
	println(total(b.a))
	println(read(b.m))
	c := u8(77)
	println(first(c))
	x := [u8(5), 6]
	println(first(x[1]))
	s := 'abc'
	println(via(s))
	p := P{
		s: &s
	}
	println(show(p.s))
	h := H{
		n: Num('sum')
		t: 'tt'
	}
	if h.n is string {
		println(show(h.n))
	}
	n := Num('two')
	if n is string {
		println(show(n))
	}
	println(show(h.t))
	for i, w in ['u', 'v'] {
		println(show(w) + '${i}')
	}
	println(b.f.len)
}
