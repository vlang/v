struct S {
mut:
	t string
	n int
	a []string
	w u32
}

fn rep(s &string, tail string) {
	n := (*s) + tail
	unsafe {
		*s = n
	}
}

fn inc(n &int) int {
	unsafe {
		*n += 5
	}
	return *n
}

fn inc32(n &u32) {
	unsafe {
		*n += 5
	}
}

fn par(x string, n int) string {
	rep(x, 'p')
	inc(n)
	return '${x}${n}'
}

fn main() {
	f := 'a'
	rep(f, 'x')
	println(f)
	mut s := S{'t', 1, ['k'], 7}
	rep(s.t, 'q')
	rep(s.a[0], 'r')
	println(s)
	inc(s.n)
	println(s)
	mut n := 4
	println(inc(n) + n)
	println(n)
	println(par('z', 2))
	mut w := u32(9)
	inc32(w)
	inc32(s.w)
	println('${w} ${s.w}')
	p := &s
	inc(p.n)
	rep(p.t, '!')
	println(s)
	mut a := [1, 2]
	inc(a[1])
	println(a)
}
