struct Point {
	x int
	s string
}

enum Color {
	red
	green
	blue
}

type Shape = Point | int

type Id = int

struct Tables {
mut:
	counts map[u16]int
	names  map[Color]string
}

fn bigrams(s string) map[u16]int {
	mut pairs := map[u16]int{}
	for i in 0 .. s.len - 1 {
		pairs[(u16(s[i]) << 8) | u16(s[i + 1])]++
	}
	return pairs
}

fn main() {
	pairs := bigrams('abcabd')
	println(pairs.len)
	println(pairs[(u16(`a`) << 8) | u16(`b`)])
	println(pairs.keys())
	p := &Point{
		x: 1
		s: 'a'
	}
	q := &Point{
		x: 2
		s: 'b'
	}
	mut owners := map[voidptr]&Point{}
	owners[voidptr(p)] = p
	owners[q] = q
	r := owners[voidptr(q)] or { p }
	println(r.s)
	println(voidptr(p) in owners)
	println(voidptr(0) in owners)
	println(q in [voidptr(p), voidptr(q)])
	mut t := Tables{}
	t.counts[3] = 4
	t.names[.green] = 'g'
	t.names[Color.red] = 'r'
	println(t.counts[3] + t.names.len)
	println(t.names[.green])
	println(t.names[.blue] or { 'none' })
	t.names.delete(.green)
	for k, v in t.names {
		println('${k} ${v}')
	}
	mut runes := map[rune][]int{}
	runes[`é`] << 1
	runes[`é`] << 2
	println(runes[`é`].len)
	mut shapes := map[u8]Shape{}
	shapes[3] = Point{
		x: 4
	}
	shapes[4] = 9
	x := shapes[3] or { Shape(1) }
	if x is Point {
		println(x.x)
	}
	mut lists := map[i64][]Point{}
	lists[7] << Point{
		x: 5
	}
	println(lists[7][0].x)
	mut halves := map[f64]bool{}
	halves[1.5] = true
	println(halves[1.5])
	println(halves[2])
	mut flags := map[bool]Id{}
	flags[true] = Id(2)
	println(flags[true])
	mut small := map[i8]i8{}
	small[-3] = -4
	println(small[i8(-3)] + small[3])
	text := 'hello'
	mut parts := []&u8{}
	parts << text.str
	parts << unsafe { parts[0] + 1 }
	last := 'end'
	for i, part in [...parts, last.str] {
		println(i)
		println(unsafe { *part })
	}
	println(text.str in parts)
	println(last.str in parts)
}
