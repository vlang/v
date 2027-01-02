@[heap]
struct Ids_ {
mut:
	ids map[string]int
}

fn wide_(a []u16) string {
	return unsafe { string_from_wide(&a[0]) }
}

fn case0() {
	s := 'hello'
	println(unsafe { s.str.vstring() })
	println(unsafe { s.str.vstring_with_len(2) })
	println(unsafe { (&char(s.str)).vstring() })
	println(unsafe { (&char(s.str)).vstring_with_len(3) })
}

fn case1() {
	s := 'hello'
	println(unsafe { s.str.vstring_literal() })
	println(unsafe { s.str.vstring_literal_with_len(2) })
	println(unsafe { (&char(s.str)).vstring_literal() })
}

fn case2() {
	b := [u8(72), 105, 0]
	println(unsafe { (&u8(b.data)).vstring_with_len(b.len - 1) })
	println(unsafe { (&u8(b.data) + 1).vstring() })
}

fn case3() {
	mut b := [u8(0), 0, 0, 0, 0]
	for c in [u32(65), 0xe9, 0x20ac, 0x1f600, 0xd800, 0x110000, 0xffffffff] {
		s := unsafe { utf32_to_str_no_malloc(c, mut &b[0]) }
		println(s)
		println(s.len)
		println(b[0])
	}
}

fn case4() {
	mut b := [5]u8{}
	s := unsafe { utf32_to_str_no_malloc(u32(`x`), mut &b[0]) }
	println(s)
}

fn case5() {
	println(arguments().len)
}

fn case6() {
	println(vcurrent_hash().len > 3)
}

fn case7() {
	println(v_gettid() == v_gettid())
	println(v_gettid() != 0)
}

fn case8() {
	println(wide_([u16(72), 0xe9, 0x20ac, 0xd83d, 0xde00, 0]))
	println(wide_([u16(72), 0xd83d, 65, 0]).len)
	println(wide_([u16(72), 0xd83d, 0]).bytes().hex())
	println(wide_([u16(0)]).len)
}

fn case9() {
	mut a := Ids_{
		ids: {
			'a': 1
			'b': 2
		}
	}
	mut b := Ids_{}
	unsafe { map_clone_sharing_keys(&b.ids, &a.ids) }
	a.ids['a'] = 5
	a.ids['c'] = 7
	println(b.ids['a'])
	println(b.ids.len)
	println('c' in b.ids)
	b.ids['d'] = 1
	println(a.ids.len)
}

fn case10() {
	mut a := Ids_{
		ids: {
			'a': 1
			'b': 2
		}
	}
	unsafe { map_clone_sharing_keys(&a.ids, &a.ids) }
	a.ids['b'] = 9
	println(a.ids['a'])
	println(a.ids['b'])
	println(a.ids.len)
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
