struct S {
mut:
	b []u8
}

fn (mut s S) put(x u8) {
	if s.b.len < s.b.cap && !s.b.flags.has(.is_slice) {
		unsafe {
			(&u8(s.b.data))[s.b.len] = x
			s.b.len++
		}
		return
	}
	s.b << x
}

fn main() {
	mut s := S{}
	for i in 0 .. 10 { s.put(u8(i)) }
	println('${s.b} ${s.b.cap}')
	p := s.b.data
	unsafe {
		(&u8(p))[1] += 7
		(&u16(p))[1] = 0x0101
	}
	println(s.b)
	mut w := [u64(1), 2, 3]
	q := w.data
	unsafe {
		(&u64(q))[2] <<= 3
		(&u64(q))[0] = 5 + (&u64(q))[1]
		(&u64(q))[1]++
	}
	println('${w}')
}
