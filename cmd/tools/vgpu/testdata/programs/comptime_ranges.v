struct BSlicearg {
mut:
	buf []u8
	fix [8]u8
	n   int
}

fn put_slicearg(mut b []u8, v u32) {
	b[0] = u8(v)
	b[1] = u8(v >> 8)
}

fn rd_slicearg(mut b []u8) !int {
	for i in 0 .. b.len { b[i] = u8(i + 1) }
	if b.len > 4 { return error('long') }
	return b.len
}

fn two_slicearg(mut a []int, mut b []string) (int, string) {
	a[0]++
	b[0] += 'x'
	return a[0], b[0]
}

fn (mut b BSlicearg) fill() !int {
	n := rd_slicearg(mut b.buf[b.n..b.n + 2])!
	rd_slicearg(mut b.fix[..3])!
	rd_slicearg(mut b.fix[5..])!
	return n
}

fn app_slicearg(mut b []int) {
	b[0] = 9
	b << 7
	b[1] = 8
}

fn nest_slicearg(mut a []int, n int) int {
	a[0] += n
	return a[0] * 2
}

fn slicearg_case() {
	mut b := []u8{len: 6}
	put_slicearg(mut b[2..4], 0x1234)
	for x in b { print('${x} ') }
	println(rd_slicearg(mut b[1..]) or { -1 })
	for x in b { print('${x} ') }
	println(rd_slicearg(mut b[..2]) or { -1 })
	for x in b { print('${x} ') }
	mut i := [1, 2, 3]
	mut s := ['a', 'b']
	x, y := two_slicearg(mut i[1..], mut s[1..2])
	println('${x} ${y} ${i[1]} ${s[1]} ${s[0]}')
	mut c := BSlicearg{ buf: []u8{len: 4}, n: 1 }
	println(c.fill() or { -7 })
	for v in c.buf { print('${v} ') }
	for v in c.fix { print('${v} ') }
	app_slicearg(mut i[..2])
	for v in i { print('${v} ') }
	println('')
	println(nest_slicearg(mut i[1..], nest_slicearg(mut i[2..], 5)))
	for v in i { print('${v} ') }
	mut e := [1.5, 2.5]
	set_slicearg(mut e[1..])
	println(e[1])
}

fn set_slicearg(mut a []f64) { a[0] = 9.25 }

fn g_sliceimm(mut a []int) { a[0] = 1 }

fn sliceimm_case() {
	a := [1, 2]
	g_sliceimm(mut a[1..])
}

fn g_slicefix(mut a []int) { a[0] = 1 }

fn slicefix_case() {
	mut a := [3]int{}
	g_slicefix(mut a[1..])
	b := a
	g_slicefix(mut a[2..])
	println(b[2])
	println(a[1] + a[2])
}

fn g_sliceshare(mut a []int) { a[0] = 1 }

struct SSliceshare {
mut:
	a [3]int
	d []int
}

fn sliceshare_case() {
	mut s := SSliceshare{ d: [0, 0] }
	mut t := s
	g_sliceshare(mut t.a[1..])
	g_sliceshare(mut t.d[1..])
	println(s.a[1])
	println(s.d[1])
	println(t.a[1] + t.d[1])
	c := s.d
	g_sliceshare(mut s.d[..1])
	println(c[0])
}

fn dotfive_case() {
	mut d := 2.0
	d -= .5 * 3
	println(d)
	if d < .75 { println(.5) }
	x := [.5, 1.5]
	println(x[0] + .25)
}

fn f_lentloop(mut x []u8, n int) !int {
	x[0] = u8(n)
	if n == 3 { return error('three') }
	return n
}

fn lentloop_case() {
	mut b := []u8{len: 5}
	for i in 0 .. 5 {
		n := f_lentloop(mut b[i..], i + 1) or {
			println(err)
			continue
		}
		println(n)
	}
	mut t := 0
	for x in b { t = t * 10 + int(x) }
	println(t)
}

fn main() {
	slicearg_case()
	sliceimm_case()
	slicefix_case()
	sliceshare_case()
	dotfive_case()
	lentloop_case()
}
