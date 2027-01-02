struct P_ {
	x int
	y string
}

type Sum_ = int | string

struct H_ {
	l []P_
	s []string
	t []Sum_
}

fn same_(a voidptr, b voidptr) bool {
	return a == b
}

fn case0() {
	h := H_{ l: [P_{1, 'a'}], s: ['a', 'b'], t: [Sum_(1)] }
	g := H_{ l: [P_{1, 'a'}], s: ['a', 'b'], t: [Sum_(1)] }
	println(same_(h.l.data, h.l.data))
	println(same_(h.l.data, g.l.data))
	println(same_(h.s.data, g.s.data))
	println(same_(h.t.data, h.t.data))
}

fn case1() {
	a := ['a']
	p := voidptr(a.data)
	println(voidptr(a.data) == p)
	println(voidptr(a.data) != unsafe { nil })
}

fn case2() {
	a := []string{}
	println(voidptr(a.data) == unsafe { nil })
	println(u64(voidptr(a.data)) | (u64(a.len) << 48))
}

fn case3() {
	a := [1, 2, 3]
	println(a.offset)
	println(a.flags.has(.is_slice))
}

fn case4() {
	println([1].flags.has(.is_slice))
}

fn case5() {
	h := H_{ s: ['a', 'b'] }
	mut r := ['x']
	unsafe { r.push_many(h.s.data, h.s.len) }
	println(r)
}

fn case6() {
	mut r := ['x']
	unsafe { r.push_many(r.data, r.len) }
	println(r)
}

fn case7() {
	h := H_{ t: [Sum_('q'), Sum_(2)] }
	mut r := [Sum_(1)]
	unsafe { r.push_many(h.t.data, h.t.len) }
	println(r.len)
	println(r[1] is string)
	println(r[2] is int)
}

fn main() {
	case0()
	case1()
	case2()
	case3()
	case4()
	case5()
	case6()
	case7()
}
