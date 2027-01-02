fn a_case() {
	mut a := [1, 2, 3]
	b := [7, 8]
	n := copy(mut a, b)
	println('${n} ${a}')
}

fn b_case() {
	mut a := [u32(1), 2, 3]!
	b := [u32(7), 8]!
	n := copy(mut a[..], b[..])
	println('${n} ${a}')
}

struct SC {
mut:
	h []u32
}

fn (mut s SC) f(o &SC) { copy(mut s.h, o.h) }

fn c_case() {
	mut a := SC{[u32(1), 2, 3]}
	a.f(SC{[u32(7), 8]})
	println('${a}')
}

fn d_case() {
	mut a := ['a', 'b']
	b := ['7', '8', '9']
	n := copy(mut a, b)
	println('${n} ${a}')
}

fn e_case() {
	mut a := [u8(1), 2]
	b := [u8(4), 5, 6]
	mut c := a
	n := copy(mut a, b[1..])
	println('${n} ${a} ${c}')
	copy(mut c, c[1..])
	println(c)
}

fn cp[T](mut dst []T, src []T) int {
	for i in 0 .. src.len { dst[i] = src[i] }
	return 3
}

fn u_case() {
	mut a := [1, 2, 3]
	println(cp(mut a, [3]))
	println(a)
}

struct SU2 {
mut:
	a []string
}

fn put[T](mut dst []T, v T) { dst << v }

fn u2_case() {
	mut a := [1, 2, 3]
	put(mut a, 4)
	mut s := SU2{}
	put(mut s.a, 'x')
	println('${a} ${s.a}')
}

fn over_case() {
	mut a := [1, 2, 3, 4, 5]
	copy(mut a[1..], [8, 9])
	println(a)
	copy(mut a, a[2..])
	println(a)
	mut f := [f64(1.5), 2.5]
	println(copy(mut f, [0.5, 3.5, 4.5]))
	println(f)
	mut g := [[1], [2]]
	h := [[3]]
	copy(mut g, h)
	println(g)
	mut r := [`a`, `b`]
	copy(mut r, 'xyz'.runes())
	println(r)
	mut w := [i16(-1), 4]
	copy(mut w, [i16(-3)])
	println(w)
}

fn add_mp(mut m map[u32]bool, k int) (int, int) {
	m[u32(k)] = true
	return k, m.len
}

struct AMp {
	m &map[u32]bool = unsafe { nil }
mut:
	x int
	y int
}

fn mp_case() {
	mut z := map[u32]bool{}
	mut a := AMp{ m: &z }
	mut p := unsafe { a.m }
	a.x, a.y = add_mp(mut *p, 4)
	a.x, a.y = add_mp(mut *p, 5)
	println('${a.x} ${a.y} ${z.len}')
}

struct RMpmeth {
mut:
	n int
}

fn (mut r RMpmeth) add(a []int, mut m map[u32]bool) {
	m[u32(a[0])] = true
	m.delete(u32(3))
	r.n++
}

fn mpmeth_case() {
	mut z := {
		u32(3): true
	}
	mut p := unsafe { &z }
	mut r := RMpmeth{}
	r.add([1], mut *p)
	println(z)
	println(p.len)
}

fn main() {
	a_case()
	b_case()
	c_case()
	d_case()
	e_case()
	u_case()
	u2_case()
	over_case()
	mp_case()
	mpmeth_case()
}
