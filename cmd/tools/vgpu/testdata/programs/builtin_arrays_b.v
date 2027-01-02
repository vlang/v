fn C.memset(p voidptr, c i32, n uint) voidptr

fn case0() {
	s := 'hello'
	mut b := s.bytes()
	b[0] = `j`
	println(b.bytestr())
	println(b.hex())
	println(b.len)
}

fn case1() {
	mut b := []u8{}
	b << 'abc'.bytes()
	b << `d`
	println(b.bytestr())
}

fn case2() {
	b := 'abc'.bytes()
	println(b == [u8(97), 98, 99])
	println(b[1..].bytestr())
}

fn case3() {
	mut b := [8]u8{}
	b[0] = `x`
	b[1] = `y`
	println(b[..2].bytestr())
	println(unsafe { tos(&b[0], 2) })
}

fn case4() {
	mut b := []u8{len: 6}
	unsafe { C.memset(&b[0], 66, 4) }
	println(b.bytestr().len)
	println(b[..4].bytestr())
}

fn case5() {
	mut b := []bool{len: 4}
	b[2] = true
	println(b[2])
	println(b[3])
	println(!b[1])
}

fn case6() {
	mut b := [4]bool{}
	b[2] = true
	println(b[2])
	println(b[3])
}

fn case7() {
	r := 'héy'.runes()
	println(r.len)
	println(r.string())
}

fn case8() {
	mut f := [f32(1.5), 2.5]
	f << 3.5
	println(f[2])
	println(f.len)
}

fn case9() {
	mut b := []u8{len: 3, init: 65}
	println(b.bytestr())
}

fn case10() {
	a := [u8(1), 2, 3]
	println(a.bytestr().len)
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
