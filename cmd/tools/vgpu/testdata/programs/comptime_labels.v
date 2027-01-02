fn test_loops() {
	mut n := 0
	outer: for i in 0 .. 4 {
		for j in 0 .. 4 {
			if j == 2 { continue outer }
			if i == 2 { break outer }
			n += i * 10 + j
		}
	}
	println(n)
	lp: for {
		n++
		for {
			if n > 20 { break lp }
			continue lp
		}
	}
	println(n)
}

fn words(a []string) int {
	mut c := 0
	lines: for line in a {
		for w in line.split(' ') {
			if w == 'x' { continue lines }
			if w == 'y' { break lines }
			c++
		}
		c += 100
	}
	return c
}

fn test_for_in() { println(words(['a b', 'a x b', 'c', 'd y', 'e'])) }

fn not_two(n int) ?int {
	if n == 2 { return none }
	return n
}

fn test_nested() {
	mut s := 0
	outer: for i in 0 .. 5 {
		mut j := 0
		for {
			j++
			v := not_two(i) or { continue outer }
			if i == 4 { break outer }
			w := v * 2
			x := match j {
				3 {
					if i == 3 { continue outer }
					7
				}
				else { 1 }
			}
			s += w + x
			if j > 3 { break }
		}
	}
	println(s)
	again: for i in 0 .. 2 {
		for {
			s += i
			continue again
		}
	}
	println(s)
	a: for k, v in [5, 6, 7] {
		for c in 'abc' {
			if c == `b` { continue a }
			s += k * v
			defer { println('d') }
		}
	}
	println(s)
}

fn test_jump() {
	mut i := 0
	start:
	i++
	if i < 5 {
		unsafe {
			goto start
		}
	}
	println(i)
}

fn test_safe_jump() {
	mut i := 0
	a:
	i++
	if i < 3 { goto a }
	println(i)
}

fn shift(k int, a i64, b i64) i64 {
	return match k {
		0 { a << b }
		1 { a >> b }
		else { a }
	}
}

fn shift_unsigned(k int, a u64, b int) u64 { return if k == 0 { a << b } else { a } }

fn shift_cast(k int, l i64, r i64) i64 {
	v := match k {
		0 { l << u64(r) }
		else { l }
	}
	return v
}

fn test_shifts() {
	println(shift(0, 3, 4))
	println(shift(1, 300, 4))
	println(shift_unsigned(0, 3, 4))
	println(shift_cast(0, 3, 4))
}

fn maybe(n int) ?int {
	if n == 0 { return none }
	return n
}

fn twice(n int) ?int {
	a := maybe(n)
	b := a?
	return b * 2
}

fn text(s ?string) ?string {
	t := s?
	return t + '!'
}

fn test_propagation() {
	println(twice(3) or { -1 })
	println(twice(0) or { -1 })
	println(text('a') or { 'none' })
	println(text(none) or { 'none' })
}

fn test_modifier() {
	mut volatile p := 3
	p++
	println(p)
}

struct B {
mut:
	n int
}

fn (mut b B) inc() int {
	b.n++
	return b.n
}

fn (b &B) get() int { return b.inc() }

fn test_receivers() {
	mut b := B{}
	println(b.get())
	println(b.n)
}

fn main() {
	test_loops()
	test_for_in()
	test_nested()
	test_jump()
	test_safe_jump()
	test_shifts()
	test_propagation()
	test_modifier()
	test_receivers()
}
