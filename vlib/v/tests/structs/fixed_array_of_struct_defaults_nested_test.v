struct Ratio {
	num i64
	den i64 = 1
}

struct Dim {
	e [6]Ratio
}

struct Part {
	d Dim
}

struct Deep {
	p Part
	q [2]Part
}

struct Mixed {
	n  int = 2
	xs [2][]int
	rs [2]Ratio
}

fn test_a_fixed_array_of_struct_defaults_in_a_nested_zero_value() {
	d := Dim{}
	assert d.e[0].den == 1
	parts := []Part{len: 1}
	assert parts[0].d.e[0].den == 1
	p := Part{}
	for r in p.d.e {
		assert r.den == 1
	}
	deep := Deep{}
	assert deep.p.d.e[3].den == 1
	assert deep.q[1].d.e[2].den == 1
	m := Mixed{}
	assert m.n == 2
	assert m.rs[0].den == 1 && m.rs[1].den == 1
	assert m.xs[1].len == 0
}
