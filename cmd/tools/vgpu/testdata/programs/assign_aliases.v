type Kind = int

fn (k Kind) str() string { return 'kind${int(k)}' }

type Plain = int

fn show(k Plain) string {
	return 'x'.repeat(int(k))
}

fn pick(n int) Plain {
	return Plain(n)
}

fn main() {
	p := Kind(1)
	n := 3
	a := p + 1
	println(a)
	b := 1 + p
	println(b)
	c := p + n
	println(c)
	d := n + p
	println(d)
	e := if n == 3 { n } else { p }
	println(e)
	f := if n == 3 { 7 } else { p }
	println(f)
	g := match n {
		3 { n }
		else { p }
	}
	println(g)
	h := match n {
		3 { 5 }
		else { p }
	}
	println(h)
	i := if n == 3 { p + 1 } else { p }
	println(i)
	j := if n == 3 { p } else { p + 1 }
	println(j)
	k := if n == 3 { p } else { n }
	println(k)
	l := -p
	println(l)
	m := if n == 3 { p + 1 } else { 4 }
	println(m)
	first, second := pick(1), pick(2)
	for key, value in {
		first:  pick(3)
		second: pick(4)
	} {
		println(show(key) + ' ' + show(value))
	}
	for name, value in {
		'a': p
		'b': Kind(5)
	} {
		println(name + value.str())
	}
	block := pick(3)
	mut blocks := []Plain{}
	blocks << if block >= n { block + n } else { block }
	blocks << match n {
		2 { block }
		else { block + 1 }
	}
	println(show(blocks[0]) + ' ' + show(blocks[1]))
	o := if block == 3 { block } else { p }
	println(o)
	q := if block == 3 { p } else { block }
	println(q)
}
