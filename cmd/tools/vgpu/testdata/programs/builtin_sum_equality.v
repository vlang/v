struct P {
	n int
	s string
}

struct Q {
	base &Typ
}

type Typ = P | Q | int

fn mk(n int) &Typ {
	return &Typ(P{ n: n, s: 'a${n}' })
}

fn main() {
	c := mk(2)
	d := mk(2)
	e := mk(3)
	println(c == d)
	println(c != d)
	println(c == e)
	println(c == c)
	f := &Typ(5)
	println(f == c)
	println(f == &Typ(5))
	println(c == unsafe { nil })
}
