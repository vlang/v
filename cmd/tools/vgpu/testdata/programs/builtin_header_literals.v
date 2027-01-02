struct E_ {
	bytes &u8 = unsafe { nil }
	len   int
	id    u32
}

fn join_(a []u32) string {
	return a.map(it.str()).join(',')
}

fn (e &E_) text() string {
	return unsafe { string{ str: e.bytes, len: e.len } }
}

fn one_(v &u32) []u32 {
	return unsafe {
		array{
			data:         voidptr(v)
			len:          1
			cap:          1
			element_size: sizeof(u32)
			flags:        .nogrow | .nofree
		}
	}
}

fn part_(p &u8, offset int, len int) []bool {
	return unsafe {
		array{
			data:         if len == 0 {
				nil
			} else {
				voidptr(&u8(p) + offset)
			}
			len:          int(len)
			cap:          int(len)
			element_size: sizeof(bool)
			flags:        .nogrow | .nofree
		}
	}
}

fn empty_() []u32 {
	return unsafe { array{ element_size: sizeof(u32), flags: .managed } }
}

fn case0() {
	parts := [u32(3), 5]!
	println(join_(unsafe {
		array{ data: &parts[0], len: parts.len, cap: parts.len, element_size: sizeof(u32), flags: .nogrow | .nofree }
	}))
}

fn case1() {
	x := u32(7)
	println(join_(one_(&x)))
	e := &E_{ id: 9 }
	println(join_(one_(&e.id)))
}

fn case2() {
	b := [u8(1), 0, 1, 1]
	r := part_(unsafe { &b[0] }, 1, 3)
	println(r.len)
	println(r[0])
	println(r[2])
	println(part_(unsafe { &b[0] }, 1, 0).len)
}

fn case3() {
	mut a := empty_()
	println(a.len)
	a << 5
	println(a[0])
}

fn case4() {
	mut buf := [16]u32{}
	count := 3
	mut parts := if count <= buf.len {
		unsafe { []u32(array{ data: &buf[0], len: count, cap: buf.len, element_size: sizeof(u32), flags: .nogrow | .nofree }) }
	} else {
		[]u32{len: count}
	}
	parts[1] = 5
	println(join_(parts))
}

fn case5() {
	s := 'hello'
	e := E_{ bytes: s.str, len: 3 }
	println(e.text())
	println(e.text().len)
}

fn case6() {
	s := 'hello'
	t := unsafe { string{ str: s.str, len: 2 } }
	println(t)
}

fn case7() {
	println(unsafe { string{ str: nil, len: 0 } }.len)
}

fn case8() {
	s := 'a'
	t := string{ str: s.str, len: 1 }
	println(t)
}

fn case9() {
	a := [u32(1), 2]
	println(join_([]u32(a)))
}

fn case10() {
	a := [1, 2]
	b := []int(a)
	println(b[1] + []int(a)[0])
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
}
