struct H {
mut:
	b [5]u8
	w [3]u16
}

const table = [u8(4), 5, 6, 7, 250]!

fn sum(b [5]u8) int {
	mut t := 0
	for x in b { t += int(x) }
	return t
}

fn read(p &u8, n int) int {
	mut t := 0
	unsafe {
		for i in 0 .. n { t = t * 10 + int(p[i]) }
	}
	return t
}

fn fill(p &u8, n int) {
	unsafe {
		for i in 0 .. n { p[i] = u8(i + 65) }
	}
}

fn make() [5]u8 { return [u8(9), 8, 7, 6, 5]! }

fn change(mut b [5]u8) { b[0] = 77 }

fn pointers() {
	mut b := make()
	println(read(&b[0], 5))
	println(read(&b[1], 3))
	println(read(&table[0], 5))
	fill(&b[0], 3)
	println(sum(b))
	mut h := H{ b: b }
	fill(&h.b[1], 3)
	println(sum(h.b))
	println(sum(b))
	change(mut b)
	change(mut h.b)
	println(b[0] + h.b[0])
	p := unsafe { &b[0] }
	b[0] = 31
	println(*p)
	mut words := [3]u16{}
	mut ints := [3]i32{}
	mut floats := [3]f32{}
	mut flags := [3]bool{}
	mut shorts := [3]i16{}
	unsafe {
		mut q := &words[0]
		q[2] = 65535
		mut r := &ints[0]
		r[1] = -31
		mut s := &floats[0]
		s[1] = 2.25
		mut t := &flags[0]
		t[2] = true
		mut u := &shorts[0]
		u[1] = -7
		println(*(&u16(&b[1])))
		println(*(&u32(&b[0])))
	}
	for x in words { println(x) }
	for x in ints { println(x) }
	for x in floats { println(x) }
	for x in flags { println(x) }
	for x in shorts { println(x) }
	mut rows := [3][4]u8{}
	rows[1][2] = 88
	old := rows
	rows[1][1] = 1
	println(read(&rows[1][0], 3) + read(&old[1][0], 3))
}

fn values() {
	mut b := [5]u8{}
	mut i := 1
	b[i] = 254
	b[i]++
	b[i]++
	b[i]--
	println(b[i])
	mut small := [3]i8{}
	small[i] = -128
	small[i]--
	println(small[i])
	mut words := [3]u16{init: u16(index * 300)}
	println(words == [u16(0), 300, 600]!)
	words[i] = 65535
	words[i]++
	println(words[i])
	println(words == [u16(0), 300, 600]!)
	mut wide := [3]u32{}
	wide[i] = 0xffffffff
	println(wide[i])
	wide[i]++
	println(wide[i])
	mut runes := [`é`, `x`, `y`]!
	runes[1] = `ü`
	runes[2]++
	println(runes[..].string())
	c := b
	b[0] = 9
	println(c[0])
	b = make()
	println(b == make())
	println(u8(7) in b)
	println(u8(70) in b)
	println(u16(600) in words)
	println(b.first() + b.last())
	for x in b[1..4] { println(x) }
	for x in [u8(1), ...b, 2] { println(x) }
	for x in b.map(int(it) + 300) { println(x) }
	println(b.filter(it > 6).len)
	println(b.any(it == 5))
	println(small.all(it < 0))
	println(b[9 * i] or { 3 })
	println(b[..].hex())
	mut list := [b, table]
	list[0][1] = 88
	println(sum(list[0]) + sum(b))
	b[0], b[1] = b[1], b[0]
	println(read(&b[0], 2))
}

fn main() {
	pointers()
	values()
}
