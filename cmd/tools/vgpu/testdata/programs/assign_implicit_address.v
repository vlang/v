struct S {
mut:
	s string
	n int
}

fn put(s &string, t string) {
	unsafe {
		*s = t
	}
}

fn add(n &int) {
	unsafe {
		*n = *n + 1
	}
}

fn (s S) show() string {
	return '${s.s} ${s.n}'
}

fn inner(mut t S, mut l []string) {
	put(t.s, 'in')
	add(t.n)
	put(l[0], 'el')
}

fn main() {
	mut s := S{'a', 1}
	put(s.s, 'f')
	add(s.n)
	println(s.show())
	mut l := ['x', 'y']
	put(l[1], 'e')
	println(l)
	inner(mut s, mut l)
	println('${s.show()} ${l}')
	mut n := 5
	add(n)
	println(n)
	t := 'k'
	put(t, 'im')
	println(t)
	mut u := 'p'
	p := u
	put(u, 'q')
	println('${u} ${p}')
}
