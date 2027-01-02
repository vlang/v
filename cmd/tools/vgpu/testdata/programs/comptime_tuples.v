fn pair(n int) (int, string) {
	return n, 's${n}'
}

fn branch(n int) string {
	a, mut b := if n == 0 {
		1, 'zero'
	} else if n == 1 {
		pair(7)
	} else {
		x := n * 2
		x, 'x'
	}
	b += '!'
	return '${a}${b}'
}

fn scale(s string) !(string, i64) {
	number, multiplier := match s[s.len - 1] {
		`K`, `k` {
			s[..s.len - 1], i64(1) << 10
		}
		`M` {
			s[..s.len - 1], i64(1) << 20
		}
		`x` {
			return error('bad suffix')
		}
		else {
			s, i64(1)
		}
	}
	return number, multiplier
}

fn main() {
	println(branch(0))
	println(branch(1))
	println(branch(5))
	for s in ['12K', '3M', '9', 'ax'] {
		number, multiplier := scale(s) or {
			println(err)
			continue
		}
		println(number)
		println(multiplier)
	}
	mut a := 1
	mut b := 2
	a, b = if a < b { b, a } else { a, b }
	println(a)
	println(b)
	_, b = if a > 1 { 0, 9 } else { 0, 8 }
	println(b)
	x, y := if a == 2 {
		c, d := if b == 9 { 5, 6 } else { 7, 8 }
		c + d, d
	} else {
		if a == 3 { 1, 2 } else { 3, 4 }
	}
	println(x)
	println(y)
	or_blocks()
	compared()
}

fn two_values(n int) ?(int, string) {
	if n == 0 { return none }
	return n, 'n${n}'
}

fn two_results(n int) !(int, string) {
	if n == 0 { return error('zero') }
	return n * 2, 'r${n}'
}

fn or_loop(n int, c bool) int {
	for i in 0 .. 2 {
		a, b := if c {
			two_values(n) or { continue }
		} else {
			two_results(n) or {
				println(err.msg())
				return -1
			}
		}
		println('${i} ${a} ${b}')
	}
	return 5
}

fn or_arms(n int) {
	mut a := 0
	mut b := ''
	a, b = match n {
		0, 1 { two_values(n) or { 7, 'seven' } }
		else {
			two_results(n - 2) or {
				println(err.msg())
				8, 'eight'
			}
		}
	}
	println('${a} ${b}')
}

fn or_blocks() {
	println(or_loop(0, true))
	println(or_loop(1, true))
	println(or_loop(0, false))
	println(or_loop(3, false))
	for i in 0 .. 4 { or_arms(i) }
}

fn compared() {
	println(two_values(0) == none)
	println(two_values(1) != none)
	_ := or_loop(1, true)
}
