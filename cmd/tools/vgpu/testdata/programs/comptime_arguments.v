struct TNamedargs {
	a int
	b string = 'z'
	c bool
}

fn mk_namedargs(t TNamedargs) TNamedargs { return TNamedargs{ ...t, a: t.a + 1 } }

fn two_namedargs(n int, t TNamedargs) int { return n + t.a }

fn (t TNamedargs) me(u TNamedargs) int { return t.a * u.a }

fn namedargs_case() {
	x := mk_namedargs(
		a: 3
		b: 'q'
	)
	println('${x.a} ${x.b} ${x.c}')
	println(two_namedargs(4, a: 5))
	println(x.me(a: 6, c: true))
}

fn chaneq_case() {
	a := chan bool{}
	b := chan bool{}
	mut w := [a, b]
	println(w[1] == b)
	println(w[0] == b)
	println(a != b)
	for i := w.len - 1; i >= 0; i-- { if w[i] == a { w.delete(i) } }
	println(w.len)
}

struct SNilcmp {
	nxt &SNilcmp = unsafe { nil }
	n   int
}

fn nilcmp_case() {
	s := SNilcmp{}
	mut b := []u8{len: 2}
	if b.data != 0 { println('d') }
	if s.nxt != 0 { println('n') } else { println('z') }
}

fn f_temparr(mut a []u8, n int) int {
	a[0] = u8(n)
	return a.len + a[0]
}

fn g_temparr(n int) int { return f_temparr(mut []u8{len: 32 * 4}, n) }

fn temparr_case() { println(g_temparr(3)) }

fn f_temparr2(mut a []int, n int) ! {
	a << n
	println(a.len)
	if n > 2 { return error('b') }
}

fn temparr2_case() {
	f_temparr2(mut []int{}, 2) or { println(err) }
	f_temparr2(mut [1, 2], 3) or { println(err) }
}

struct TUnsafechain {
	n int
}

fn (t TUnsafechain) up() TUnsafechain { return TUnsafechain{t.n + 1} }

@[unsafe]
fn (t TUnsafechain) wr(d int) ! {
	if t.n > 3 { return error('x') }
	if d > 0 {
		t.up().wr(d - 1)!
		return
	}
	println(t.n)
}

fn unsafechain_case() {
	unsafe { TUnsafechain{1}.wr(1) or { println(err) } }
	unsafe { TUnsafechain{3}.wr(4) or { println(err) } }
}

const data = [
	0x001936d2,
	5,
]

fn f_constarr(a int, d []int, s string) !int {
	if a > d.len { return error(s) }
	return d[a]
}

fn g_constarr(a int) !int { return f_constarr(a, data, 'x') }

fn constarr_case() {
	println(g_constarr(0) or { -1 })
	println(g_constarr(5) or { -1 })
}

fn store_case() {
	mut b := []u8{len: 4}
	p := unsafe { &b[0] }
	for i in 0 .. 4 {
		unsafe {
			*(p + i) = u8(i % 10) + `0`
		}
	}
	println(b.bytestr())
}

fn main() {
	store_case()
	namedargs_case()
	chaneq_case()
	nilcmp_case()
	temparr_case()
	temparr2_case()
	unsafechain_case()
	constarr_case()
}
