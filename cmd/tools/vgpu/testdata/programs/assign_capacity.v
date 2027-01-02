struct P {
mut:
	a int
	s string
}

fn mk(n int) []P { return []P{len: n, cap: 7} }

fn main() {
	a := []int{len: 2, cap: 10}
	println('${a.len} ${a.cap} ${a}')
	mut b := []int{cap: 10, len: 3, init: index * 2}
	p := b.data
	b << 5
	println('${b.len} ${b.cap} ${b} ${b.data == p}')
	mut c := []string{len: 2, cap: 1, init: 'x'}
	println('${c.len} ${c.cap} ${c}')
	c << 'y'
	println(c)
	mut d := mk(2)
	d[1].s = 'q'
	d << P{1, 'z'}
	println('${d.len} ${d.cap} ${d[1].s} ${d[2].s}')
	e := []u8{cap: 100}
	println(e.len < e.cap)
	mut g := [][]int{len: 2, cap: 4, init: []int{len: 1, cap: 3}}
	g[0] << 4
	println('${g} ${g[1].cap}')
	mut view := unsafe { b[1..3] }
	println('${view.flags.has(.is_slice)} ${b.flags.has(.is_slice)} ${view.len}')
	view << 1
	println('${view.flags.has(.is_slice)} ${b} ${view}')
}
