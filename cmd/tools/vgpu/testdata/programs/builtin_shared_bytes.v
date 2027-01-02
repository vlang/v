fn main() {
	mut a := [u8(1), 2, 3, 4]
	p := a.data
	mut b := unsafe { p.vbytes(3) }
	b[0] = 9
	println(a)
	println('${b.len} ${b.cap}')
	b << 7
	println(a)
	println(b)
	b[1] = 8
	println(a)
	q := unsafe { &a[2] }
	mut c := unsafe { q.vbytes(2) }
	c[1] = 50
	println(a)
	println(c)
	d := c.clone()
	c[0] = 1
	println(d)
	println(a)
	println(unsafe { q.vbytes(0) }.len)
	s := 'hello'
	t := unsafe { s.str.vbytes(s.len) }
	println(t.bytestr())
	println(t[1..3])
	mut e := c
	e[0] = 77
	println('${a} ${c} ${e}')
}
