fn C.memset(p voidptr, c i32, n uint) voidptr
fn C.memcpy(p voidptr, q voidptr, n uint) voidptr

struct Box_ {
mut:
	a []u8
	n []int
	s []string
}

fn same_(a voidptr, b voidptr) bool {
	return a == b
}

fn show_[T](a []T) {
	println(a.len)
	for x in a {
		println(x)
	}
}

fn case0() {
	mut a := []u8{len: 4}
	unsafe { C.memset(a.data, 65, 3) }
	println(a[0])
	println(a[3])
}

fn case1() {
	mut a := []i32{len: 4}
	b := [i32(5), -6, 7, 8]
	unsafe { vmemcpy(a.data, b.data, 3 * int(sizeof(i32))) }
	println(a[1])
	println(a[3])
}

fn case2() {
	mut a := []int{len: 4}
	b := [5, -6, 7, 8]
	unsafe { vmemcpy(a.data, b.data, b.len * int(sizeof(int))) }
	println(a[1])
	println(a[3])
}

fn case3() {
	mut x := Box_{}
	println(x.a.data == unsafe { nil })
	x.a = [u8(1), 2]
	println(x.a.data == unsafe { nil })
	println(x.a.data != unsafe { nil })
	unsafe { C.memset(x.a.data, 7, 1) }
	println(x.a[0])
}

fn case4() {
	a := [u8(72), 105]
	println(unsafe { tos(a.data, 2) })
}

fn case5() {
	a := [u8(72), 105, 106]
	println(unsafe { tos(&u8(a.data) + 1, 2) })
}

fn case6() {
	a := [u16(72), 105, 106]
	println(a.element_size)
	println([1].element_size)
	println([u8(1)].element_size)
}

fn case7() {
	a := [f32(1.5), 2.5]
	p := unsafe { &f32(a.data) }
	println(unsafe { p[1] })
}

fn case8() {
	a := [1, 2]
	p := unsafe { &int(a.data) }
	println(unsafe { p[1] })
	println(same_(a.data, a.data))
}

fn case9() {
	a := ['a', 'b']
	println(a.data == unsafe { nil })
}

fn case10() {
	a := ['a', 'b']
	b := ['c']
	println(a.data == b.data)
}

fn case11() {
	mut a := [u8(1), 2]
	p := a.data
	println(p == a.data)
}

fn case12() {
	a := [u8(1), 2, 3, 4, 5, 6, 7, 8]
	println(unsafe { *(&u64(a.data)) })
	println(unsafe { *(&u64(&u8(a.data))) })
}

fn case13() {
	a := [true, false]
	println(unsafe { (&u8(a.data))[0] })
}

fn case14() {
	a := [u8(72), 0]
	println(unsafe { cstring_to_vstring(&char(a.data)) })
}

fn case15() {
	mut a := [u8(1)]
	b := [u8(2), 3]
	unsafe { a.push_many(b.data, b.len) }
	unsafe { a.push_many(&b[1], 1) }
	xy := 'xy'
	unsafe { a.push_many(xy.str, 2) }
	for z in a { println(z) }
}

fn case16() {
	mut a := [i16(1)]
	b := [i16(2), -3]
	unsafe { a.push_many(b.data, b.len) }
	unsafe { a.push_many(&b[1], 1) }
	unsafe { a.push_many(b.data, 0) }
	for z in a { println(z) }
}

fn case17() {
	mut a := [1]
	b := [2, 3]
	unsafe { a.push_many(b.data, b.len) }
	unsafe { a.push_many(&b[1], 1) }
	for z in a { println(z) }
}

fn case18() {
	mut a := ['a']
	b := ['b', 'c']
	unsafe { a.push_many(b.data, b.len) }
	for z in a { println(z) }
}

fn case19() {
	hello := 'hello'
	p := hello.str
	b := unsafe { p.vbytes(3) }
	for z in b { println(z) }
	show_(unsafe { voidptr(p).vbytes(0) })
}

fn case20() {
	x := [u8(1), 2]
	show_(unsafe { x.data.vbytes(2) })
}

fn case21() {
	mut x := Box_{}
	abc := 'abc'
	unsafe { x.a.push_many(abc.str, 3) }
	for z in x.a { println(z) }
	y := x.a
	unsafe { x.a.push_many(y.data, y.len) }
	for z in x.a { println(z) }
}

fn case22() {
	mut a := [u8(1), 2, 3]
	println(a.pop_left())
	for z in a { println(z) }
	println(a.pop())
	for z in a { println(z) }
}

fn case23() {
	mut a := [i16(1), 2, 3]
	println(a.pop_left())
	for z in a { println(z) }
	a.prepend(9)
	for z in a { println(z) }
	a.delete_last()
	for z in a { println(z) }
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
	case8()
	case9()
	case10()
	case11()
	case12()
	case13()
	case14()
	case15()
	case16()
	case17()
	case18()
	case19()
	case20()
	case21()
	case22()
	case23()
}
