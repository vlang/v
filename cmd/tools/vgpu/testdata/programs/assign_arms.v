struct P {
mut:
	x int
	s string
}

fn two(n int) (int, string) {
	return n, 't${n}'
}

fn three(n int) (int, u8, P) {
	a, mut b, c := match n {
		0 {
			1, u8(2), P{
				x: 3
			}
		}
		1 {
			mut k := 0
			for i in 0 .. 4 {
				k += i
			}
			k, u8(k), P{
				s: 'k'
			}
		}
		else {
			return 9, 9, P{}
		}
	}
	b++
	return a, b, c
}

enum Shift {
	left
	right
	other
}

fn shift(kind Shift, x i64, y i64) ?i64 {
	return match kind {
		.left { x << y }
		.right { x >> u64(y) }
		else { return none }
	}
}

fn append(mut list []int, n int) {
	if n > 0 {
		list << n
	} else {
		list << -1
	}
}

fn main() {
	for n in 0 .. 3 {
		a, b := if n == 0 {
			two(5)
		} else if n == 1 {
			println('one')
			7, 'x'
		} else {
			two(n)
		}
		println('${a} ${b}')
		x, y, z := three(n)
		println('${x} ${y} ${z.x} ${z.s}')
	}
	mut p := P{}
	mut l := [1, 2]
	p.x, p.s = if l.len == 2 { 4, 'four' } else { 5, 'five' }
	l[0], l[1] = if p.x == 4 { l[1], l[0] } else { 0, 0 }
	println('${p.x} ${p.s} ${l[0]} ${l[1]}')
	lo, hi := if p.x > 3 { u8(1), 2 } else { u8(3), 4 }
	println('${lo} ${hi}')
	println(shift(.left, 3, 4) or { 0 })
	println(shift(.right, 300, 4) or { 0 })
	println(shift(.other, 300, 4) or { 7 })
	mut list := []int{}
	append(mut list, 3)
	append(mut list, 0)
	last := match list.len {
		2 {
			list << 4
			list.len << 1
		}
		else {
			0
		}
	}
	println(last)
	for v in list {
		println(v)
	}
}
