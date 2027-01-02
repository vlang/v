import strings

type Bytes_ = []u8

struct W_ {
mut:
	sb strings.Builder
}

fn (b &Bytes_) at_(n int) u8 {
	return unsafe { (&[]u8(b))[n] }
}

fn (mut b Bytes_) plain_() []u8 {
	return *b
}

fn (mut b Bytes_) take_(mut o Bytes_) {
	if o.len > 0 {
		b << *o
	}
	o = new_(3)
}

fn (mut b Bytes_) len_() int {
	mut a := unsafe { &[]u8(b) }
	return a.len
}

fn (mut b Bytes_) grow_() {
	b << 7
}

fn new_(n int) Bytes_ {
	mut r := Bytes_([]u8{cap: n})
	return r
}

fn case0() {
	mut b := new_(3)
	b << 5
	b << 6
	println(b.len)
	println(b.at_(1))
	p := b.plain_()
	println(p.len)
	println(p[0])
}

fn case1() {
	mut b := new_(3)
	b << 5
	mut c := new_(0)
	c << 9
	b.take_(mut c)
	println(b.len)
	println(c.len)
	println(b.at_(1))
}

fn case2() {
	mut b := new_(3)
	b << 5
	println(b.len_())
	b.grow_()
	println(b.len)
	println(b.at_(1))
}

fn case3() {
	b := Bytes_([u8(1), 2])
	println(b.len)
}

fn case4() {
	mut b := strings.new_builder(10)
	b.write_string('abc')
	println(b.byte_at(1))
	println(b.str())
	println(b.len)
}

fn case5() {
	mut b := strings.new_builder(10)
	b.write_string('abc')
	println(unsafe { b.reuse_as_plain_u8_array() })
}

fn case6() {
	mut w := W_{ sb: strings.new_builder(4) }
	w.sb.write_string('hi')
	w.sb.go_back(1)
	println(w.sb.str())
}

fn case7() {
	mut b := strings.new_builder(10)
	b.write_runes([`a`, `b`])
	b.writeln('x')
	b.write_decimal(-12)
	unsafe { b.write_ptr(c'zz', 2) }
	println(b.after(2))
	println(b.cut_last(2))
	println(b.cut_to(3))
	println(b.spart(0, 2))
	println(b.last_n(1))
	println(b.str())
}

fn case8() {
	mut b := strings.new_builder(10)
	n := b.write([u8(65), 66]) or { 0 }
	println(n)
	println(b.str())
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
}
