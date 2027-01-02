@[has_globals]
module main

__global g_p &voidptr
__global g_u &u64
__global g_v voidptr

struct C_ {
mut:
	n i64
	p &u8 = unsafe { nil }
	q &C_ = unsafe { nil }
}

fn load_(p voidptr) voidptr {
	return unsafe { (&voidptr(p))[0] }
}

fn store_(p voidptr, v voidptr) {
	unsafe {
		(&voidptr(p))[0] = v
	}
}

fn null_(n int) &u8 {
	return if n > 0 { unsafe { malloc(n) } } else { &u8(unsafe { nil }) }
}

fn case0() {
	mut x := u64(5)
	store_(voidptr(&g_v), voidptr(x))
	println(u64(g_v))
	println(u64(load_(voidptr(&g_v))))
}

fn case1() {
	store_(voidptr(&g_p), voidptr(u64(9)))
	println(u64(voidptr(g_p)))
	println(u64(load_(voidptr(&g_p))))
}

fn case2() {
	mut c := &C_{}
	x := u8(3)
	store_(voidptr(&c.p), voidptr(&x))
	println(unsafe { c.p[0] })
	store_(voidptr(&c.q), voidptr(c))
	println(c.q == c)
}

fn case3() {
	println(isnil(null_(0)))
	println(isnil(null_(3)))
}

fn case4() {
	mut b := [u64(1), 2, 3]
	base := unsafe { voidptr(&b[0]) }
	unsafe { (&u64(base))[1] = 9 }
	println(b[1])
}

fn case5() {
	mut b := [u8(1), 2, 3]
	base := unsafe { voidptr(&b[0]) }
	n := 1
	unsafe { (&u8(base))[n + 1] = 9 }
	println(b[2])
}

fn case6() {
	mut s := [voidptr(1), voidptr(2)]
	base := unsafe { voidptr(&s[0]) }
	unsafe { (&voidptr(base))[1] = voidptr(u64(6)) }
	println(u64(s[1]))
	q := unsafe { voidptr(&(&voidptr(base))[1]) }
	println(u64(load_(q)))
}

fn case7() {
	mut s := [i8(1), 2, 3]
	base := unsafe { voidptr(&s[0]) }
	unsafe { (&i8(base))[1] = -5 }
	println(s)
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
