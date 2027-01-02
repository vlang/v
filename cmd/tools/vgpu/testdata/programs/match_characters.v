fn take(r rune) {
	println(u32(r))
}

fn ret(b u8) rune {
	return b - `0`
}

struct K {
	r rune
}

fn bytes(s string) {
	x := u8(200)
	y := x + `a`
	println(y)
	println(x + `a` > 100)
	z := x - 201
	println(z)
	println(x - 201 > 5)
	w := 3 - x
	println(w)
	println(x * `a`)
	c := `0`
	q := s[0] - c
	println(int(q))
}

fn main() {
	bytes('.5')
	s := '.5'
	c := `0`
	a := rune(-3)
	println(int(a))
	println(a > 5)
	println(a < 5)
	println(u32(a))
	println(i64(a))
	println(s[0] - c > 9)
	println(s[0] - c < 0)
	println(s[0] - `0` < 0)
	println(int(s[0] - `0`))
	println(int(s[0] - c))
	println(i64(s[0] - `0`))
	println(u64(s[0] - `0`))
	take(s[0] - `0`)
	println(int(ret(s[0])))
	println(K{s[0] - `0`}.r > 5)
	mut n := 5
	n = n * 10 + int(s[0] - `0`)
	println(n)
	println(int(c - `1`))
	println(int(c - `1`) / 2)
	println((c - `1`) / 2 > 4)
	println((s[0] - `0`) / 2 > 4)
	println(int((s[0] - `0`) / 2))
	m := c - `a`
	println(int(m))
	println(m < 0)
	println(c - `a` < 0)
	println([s[0] - `0`][0] > 7)
	mut q := `5`
	q -= `9`
	println(int(q))
	println(q > 9)
	d := (s[0] - `0`) * 10 + (s[1] - `0`)
	println(int(d))
	println(int((s[0] - `0`) * 10 + (s[1] - `0`)))
	println(n + int(s[1]) - int(`0`))
	println(int(c >> 1))
	println(int(a >> 1))
	println(int(s[0] - `0`) >> 1)
	println(f64(a))
	println(f64(s[0] - `0`))
}
