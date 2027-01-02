fn show(s string, base int, size int) {
	x := s.parse_uint(base, size) or {
		println(err)
		u64(7)
	}
	y := s.parse_int(base, size) or {
		println(err)
		i64(8)
	}
	println('${s} ${base} ${size}: ${x} ${y}')
}

fn main() {
	for s in ['12', '0x1F', '-5', '+7', '0b101', '017', '1_000', '_1', '', 'zz', '300',
		'18446744073709551615', '18446744073709551616', '9223372036854775808', '-9223372036854775808',
		'0x_f', '12a'] {
		show(s, 10, 64)
		show(s, 0, 64)
		show(s, 16, 8)
		show(s, 0, 0)
	}
	show('5', 10, 65)
	for s in ['1.5', '0.1', '-2.25e3', '1e22', '1e23', '123456789012345678901234567890', '4.9e-324',
		'2e-324', '2.4703282292062328e-324', '1.7976931348623157e308', '1.7976931348623159e308',
		'1e400', '-1e-400', 'inf', '-inf', 'nan', '12abc', 'abc', '.5', '5.', '1e', '1_0.5',
		'9007199254740993', '9007199254740993.0000001', '0.3', '2.2250738585072011e-308', '8.5',
		'-0', '+3.5'] {
		println('${s}: ${s.f64()} ${s.f32()}')
	}
	a := 'hello'
	println(unsafe { a.str.vbytes(3) }.bytestr())
	mut b := []u8{}
	unsafe { b.push_many(a.str, 4) }
	c := b.clone()
	unsafe { b.push_many(c.data, c.len) }
	println(b.bytestr())
	println(b.len == b.cap)
}
