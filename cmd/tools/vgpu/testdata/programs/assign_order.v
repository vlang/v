// Where V inserts a missing key, and when it runs the value before the index.
module main

struct LMm {
mut:
	x int
	n []int
}

struct TMm {
mut:
	m map[int]LMm
	a []LMm
}

fn (mut l LMm) add(n int) {
	l.x += n
	l.n << n
}

fn mm_main() {
	mut t := TMm{}
	t.m[1] = LMm{}
	t.m[1].add(5)
	t.m[2].add(5)
	t.m[1].n << 3
	println('${t.m[1].x} ${t.m[2].x} ${t.m.len} ${t.m[1].n.len}')
	mut m := map[string]LMm{}
	m['a'].add(1)
	m['b'] = LMm{}
	m['b'].add(1)
	m['b'].n.insert(0, 3)
	m['q'].n.insert(0, 3)
	m['b'].n.clear()
	m['w'].n.clear()
	println('${m['a'].x} ${m['b'].x} ${m.len} ${m['b'].n.len} ${m['q'].n.len}')
	mut r := map[string][]int{}
	r['x'].insert(0, 2)
	r['y'] = [3, 1]
	r['y'].insert(0, 2)
	r['y'].delete(0)
	z := r['y'].pop()
	println('${r.len} ${r['y'].len} ${r['x'].len} ${z} ${r['y'][0]}')
}

struct LM2 {
mut:
	x int
	n []int
}

fn (mut l LM2) add(n int) { l.x += n }

fn m2_bump(mut l LM2) { l.x++ }

struct WM2 {
mut:
	l LM2
}

fn m2_main() {
	mut r := map[string][]int{}
	r['a'].prepend(1)
	println(r.len)
	r['b'].insert(0, 1)
	println(r.len)
	r['c'] << 1
	println(r.len)
	r['d'].clear()
	println(r.len)
	mut m := map[string]LM2{}
	m['a'].n.prepend(1)
	println(m.len)
	m['b'].n.insert(0, 1)
	println(m.len)
	m['c'].n << 1
	println(m.len)
	m['d'].n.clear()
	println(m.len)
	println(m.len)
	if m['f'].n.len > 0 { m['f'].n.delete(0) }
	println(m.len)
	println(m.len)
	m['h'].x++
	println(m.len)
	mut w := map[string]WM2{}
	w['a'].l.add(1)
	println(w.len)
	println(w.len)
	mut k := map[string]map[string]int{}
	k['a']['b'] = 1
	println(k.len)
	k['c'].delete('b')
	println(k.len)
	mut g := map[string][][]int{}
	g['a'] = [[1]]
	g['a'][0].insert(0, 2)
	println(g['a'][0].len)
	g['a'][0] << 5
	println(g['a'][0].len)
}

struct SM3 {
mut:
	a []int
	f int
	m map[string][]int
}

fn m3_say(s string, n int) int {
	println(s)
	return n
}

fn m3_g(s string) ?int {
	println(s)
	return 1
}

fn m3_p(a int, b int) int { return a + b }

fn m3_main() {
	mut k := map[string]map[string]int{}
	k['z'].clear()
	println(k.len)
	mut r := map[string][]int{}
	println(r.len)
	mut a := [1, 2, 3]
	a[m3_say('i', 0)] = m3_g('v') or { 3 }
	println('-')
	a[m3_say('i', 0)] = m3_say('w', 1) + m3_g('v') or { 3 }
	println('-')
	a[m3_say('i', 0)] = m3_p(m3_say('w', 1), m3_g('v') or { 3 })
	println('-')
	a[m3_say('i', 0)] += m3_g('v') or { 3 }
	println('-')
	a[m3_say('i', 0)] = if m3_say('c', 1) == 1 { m3_say('t', 1) } else { 2 }
	println('-')
	mut m := map[string]int{}
	m['${m3_say('i', 0)}'] = m3_g('v') or { 3 }
	println('-')
	mut b := [a]
	b[m3_say('i', 0)] << m3_g('v') or { 3 }
	println('-')
	b[m3_say('i', 0)] = [1].map(it + m3_say('v', 1))
	println('-')
	a[m3_say('i', 0)] = [1].map(it + m3_say('v', 1))[0]
}

fn main() {
	mm_main()
	m2_main()
	m3_main()
}
