fn main() {
	mut a := []int{cap: 8}
	a << [1, 2, 3, 4]
	b := unsafe { a[1..4] }
	a.trim(2)
	a << 9
	println('${a} ${b}')
	mut c := []int{cap: 8}
	c << [1, 2, 3, 4]
	d := unsafe { c[..] }
	c.pop()
	c << 9
	println('${c} ${d}')
	mut e := unsafe { c[..2] }
	e << 7
	println('${c} ${e}')
	c << 10
	e[0] = 5
	println('${c} ${e}')
	mut g := []int{cap: 8}
	g << 1
	h := unsafe { g[..1] }
	g << 2
	g << 3
	println('${g} ${h}')
	mut i := unsafe { g[..3] }
	i.pop()
	i << 8
	println('${g} ${i}')
	g.trim(3)
	mut l := unsafe { g[..] }
	l.trim(5)
	l[0] = 6
	println('${g} ${l}')
	g.clear()
	g << 4
	println('${g} ${g.cap} ${l}')
	mut k := []int{}
	for j in 0 .. 40000 {
		k << j
	}
	println('${k.len} ${k.cap} ${k[39999]}')
}
