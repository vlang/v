struct B {
mut:
	a     []int
	names []string
}

fn edit(mut b B) {
	b.a.trim(3)
	b.names.drop(1)
	b.a.delete_many(0, 2)
}

type Id = int

fn main() {
	println(u8(5).hex() + ' ' + i8(-3).hex() + ' ' + u16(500).hex() + ' ' + i16(-2).hex() + ' ' + u32(70000).hex())
	n := 255
	m := -2
	println(n.hex() + ' ' + m.hex() + ' ' + n.hex2() + ' ' + n.hex_full() + ' ' + u64(1234567890123).hex() + ' ' + i64(-1).hex())
	println(i64(5).hex_full() + `é`.hex() + u8(66).ascii_str() + 'abc'.reverse() + Id(77).hex())
	println((n + 1).hex())
	mut b := B{[1, 2, 3, 4, 5], ['a', 'b', 'c']}
	edit(mut b)
	println(b.a.map(it.str()).join(',') + b.names.join(','))
	mut xs := [1, 2, 3, 4, 5, 6]
	xs.trim(10)
	println(xs.len)
	println(xs.pop_left())
	xs.drop(-1)
	xs.drop(1)
	println(xs.map(it.str()).join(','))
	xs.delete_many(1, 2)
	unsafe { xs.grow_len(3) }
	println(xs.map(it.str()).join(','))
	xs.drop(100)
	println(xs.len)
	mut ss := ['x', 'y']
	unsafe { ss.grow_len(2) }
	println(ss.join('-'))
	println(b.names.pop_left() + b.names.len.str())
	xs.trim(0)
}
