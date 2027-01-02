const flags = [false, true]
const fixed_flags = [true, false, true]!
const on = true
const named = [on, false]
const half_way = 2.5
const halves = [half_way, 3.5]
const seven = u8(7)
const bytes = [seven, 8]
const fb = [seven, 8]!
const mixed = [false, on]
const r2 = [`a`, `b`]
const fl = [1.5, 2]

fn names(n int) []string {
	return if n == 0 { []string{} } else { ['a'] }
}

fn k2() {
	for i in 0 .. 2 {
		if names(i) == [] {
			println('empty')
		}
		assert names(0) == [], 'text ${i}'
		println(names(i) != [] && i == 1)
		a := names(i)
		b := a == [] || a != []
		println(b)
		println(a == [])
	}
	assert names(0) == []
	assert names(0) == []
	d := [[1], [2]]
	println(d == [])
	println(names(1) == ['a'])
	println(names(1) == ['a', 'b'])
}

fn main() {
	k2()
	for n in flags {
		println(n)
	}
	for n in fixed_flags {
		println(n)
	}
	for i, n in named {
		println('${i} ${n}')
	}
	println(mixed)
	println(flags)
	println(fl)
	println(halves)
	println(bytes)
	println(fb)

	println(r2)
	if mixed[1] && !flags[0] {
		println('ok')
	}
	println(flags.len)
}
