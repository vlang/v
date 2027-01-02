fn arr2_case() {
	mut m := [[1], [2]]
	mut n := m.clone()
	n[0][0] = 42
	n[1] << 3
	println(m)
	println(n)
}

fn arr3_case() {
	mut m := [[[1], [2]], [[3]]]
	mut n := m.clone()
	n[0][0][0] = 42
	n[1] << [[7]]
	println(m)
	println(n)
}

fn slice2_case() {
	mut m := [[1], [2], [3]]
	mut n := m[1..].clone()
	n[0][0] = 42
	println(m)
	mut k := m[..2]
	println(k)
	mut r := m.reverse()
	r[0][0] = 50
	println(m)
}

fn filt_case() {
	mut m := [[1], [2, 3]]
	mut f := m.filter(it.len > 1)
	f[0][0] = 42
	println(m)
	mut g := m.map(it)
	g[0][0] = 43
	println(m)
	mut s := m.sorted(a.len > b.len)
	s[0][0] = 44
	println(m)
	mut r := m.repeat(2)
	r[0][0] = 45
	println(m)
	println(r)
}

fn init_case() {
	mut m := [][]int{len: 2, init: [0, 0]}
	m[0][1] = 5
	println(m)
	x := [1, 2]
	mut k := [][]int{len: 2, init: x}
	k[0][0] = 9
	println(k)
	println(x)
}

fn fixd_case() {
	mut m := [[1, 2]!, [3, 4]!]
	mut n := m.clone()
	n[0][0] = 9
	println(m)
	mut f := [2][]int{}
	f[0] << 1
	mut g := f
	g[0] << 2
	println(f)
	println(g)
}

struct SDstruct {
mut:
	x int
	a []int
}

fn dstruct_case() {
	mut m := [[SDstruct{ x: 1, a: [1] }], [SDstruct{ x: 2 }, SDstruct{ x: 3 }]]
	mut n := m.clone()
	n[0][0].x = 42
	n[1][1].x = 43
	n[1] << SDstruct{ x: 9 }
	println(m)
	println(n)
	mut r := m.reverse()
	r[0][0].x = 5
	println(m[1][0].x)
	mut e := [][]int{len: 3}
	mut f := e.clone()
	f[1] << 4
	println(e)
	println(f)
	mut g := [][2]int{len: 2}
	mut h := g.reverse()
	h[0][1] = 3
	println(g)
	println(h)
}

fn deep_case() {
	mut a := [[['a', 'b'], ['c']], [['d']], [['e'], ['f'], ['g']]]
	mut b := a.clone()
	mut c := a.reverse()
	mut d := a.repeat(2)
	mut s := a.sorted(a.len < b.len)
	b[0][0][0] = 'B'
	b[0][1] << 'BB'
	c[2][0][1] = 'C'
	d[3][0] << 'D'
	s[2][1][0] = 'S'
	println(a)
	println(b)
	println(c)
	println(d)
	println(s)
}

fn grid_case() {
	row := [0].repeat(3)
	mut g := [][]int{len: 3, init: row}
	mut i := 0
	for mut r in g {
		r[i] = 1
		i++
	}
	println(g)
	println(row)
	mut h := [][][]int{len: 2, init: [][]int{len: 2, init: [index]}}
	h[1][0][0] = 7
	println(h)
	fx := [1, 2]!
	mut k := [][2]int{len: 2, init: fx}
	k[0][0] = 5
	println(k)
	println(fx)
}

fn narrow_case() {
	mut a := [[u8(1), 2], [u8(3)]]
	mut b := a.clone()
	b[0][0] = 9
	mut c := [[true], [false, true]]
	mut d := c.repeat(1)
	d[1][0] = true
	mut e := [[i16(-1)], [i16(4)]]
	mut f := e.reverse()
	f[0][0] = 6
	println('${a} ${b} ${c} ${d} ${e} ${f}')
}

fn main() {
	arr2_case()
	arr3_case()
	slice2_case()
	filt_case()
	init_case()
	fixd_case()
	dstruct_case()
	deep_case()
	grid_case()
	narrow_case()
}
