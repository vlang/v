type Num = int

struct Point {
	x int
}

fn (p Point) str() string {
	return 'P${p.x}'
}

fn fail() !int {
	return error('bad')
}

fn row(name string, value f64, width int, digits int) string {
	return '${name:-(width)}|${value:(width).(digits)f}|'
}

fn main() {
	w := 8
	n := -8
	z := 0
	s := 'añb'
	println('${s:(w)}|${s:(n)}|${s:-(w)}|${s:-(n)}|${s:(z)}|')
	println('${42:(w)}|${-42:(n)}|${u64(18446744073709551615):(w)}|${u8(9):-(w)}|')
	println('${1.5:(w)}|${-0.25:(n)}|${`é`:(w)}|${true:-(w)}|${Num(3):(w)}|')
	println('${[1, 2]:(w)}|${Point{5}:(w)}|')
	println(row('a', 3.14159, 9, 2) + row('bc', -2.5, 6, 0))
	println('${42:.0}|${42:8.2}|${-42:-8.0}|${u8(3):.3}|${42:+.1}|')
	println('${voidptr(0)} ${voidptr(255)}')
	println(voidptr(0))
	println(voidptr(0xabcdef))
	println(utf8_str_visible_length(s) + utf8_str_visible_length('日本') * 10)
	println([1, 2, 3, 4].count(it % 2 == 0) + ['a', 'b', 'a'].count(it == 'a') * 10)
	println([[1, 2], [3], []int{}].map(it.count(it > 1)))
	println([1.5, 2.5]!.count(it > 2))
	first := unsafe { &u16(voidptr(64)) }
	last := unsafe { first + 3 }
	println(unsafe { last - first })
	println(unsafe { first - last } * 2)
	value := fail() or {
		unsafe { err.free() }
		3
	}
	println(value)
}
