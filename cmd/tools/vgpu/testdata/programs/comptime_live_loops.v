fn local_case() {
	mut a := [1, 2, 3]
	for x in a {
		if a.len < 9 { a << x * 10 }
		print('${x} ')
	}
	println(a.len)
}

fn localdel_case() {
	mut a := [1, 2, 3, 4, 5]
	for x in a {
		if x == 2 { a.delete(0) }
		print('${x} ')
	}
	println(a)
}

fn assign_case() {
	mut a := [1, 2, 3]
	for x in a {
		if x == 2 { a = [7, 8, 9, 10] }
		print('${x} ')
	}
	println(a)
}

fn elem_case() {
	mut a := [1, 2, 3]
	for i, x in a {
		if i < 2 { a[i + 1] = x * 5 }
		print('${x} ')
	}
	println(a)
}

struct SField {
mut:
	a []int
}

fn field_case() {
	mut s := SField{[1, 2, 3]}
	for x in s.a {
		if s.a.len < 9 { s.a << x * 10 }
		print('${x} ')
	}
	println(s.a.len)
}

struct SFieldm {
mut:
	a []int
}

fn (mut s SFieldm) f() {
	for x in s.a {
		if s.a.len < 9 { s.a << x * 10 }
		print('${x} ')
	}
	println(s.a.len)
}

fn fieldm_case() {
	mut s := SFieldm{[1, 2, 3]}
	s.f()
}

struct SFielda {
mut:
	a []int
}

fn (mut s SFielda) g(x int) { if s.a.len < 9 { s.a << x * 10 } }

fn (mut s SFielda) f() {
	for x in s.a {
		s.g(x)
		print('${x} ')
	}
	println(s.a.len)
}

fn fielda_case() {
	mut s := SFielda{[1, 2, 3]}
	s.f()
}

struct SFieldset {
mut:
	a []int
}

fn (mut s SFieldset) f() {
	for x in s.a {
		s.a = []
		print('${x} ')
	}
	println(s.a.len)
}

fn fieldset_case() {
	mut s := SFieldset{[1, 2, 3]}
	s.f()
}

fn f_param(mut a []int) {
	for x in a {
		if a.len < 9 { a << x * 10 }
		print('${x} ')
	}
	println(a.len)
}

fn param_case() {
	mut a := [1, 2, 3]
	f_param(mut a)
}

fn indexed_case() {
	mut a := [[1, 2, 3], [4]]
	for x in a[0] {
		if a[0].len < 9 { a[0] << x * 10 }
		print('${x} ')
	}
	println(a[0].len)
}

struct PStructs {
mut:
	n int
}

fn structs_case() {
	mut a := [PStructs{1}, PStructs{2}, PStructs{3}]
	for p in a {
		if a.len < 7 { a << PStructs{p.n * 10} }
		a[1].n = 50
		print('${p.n} ')
	}
	println(a.len)
}

fn str_case() {
	mut s := 'abc'
	for c in s {
		if s.len < 6 { s += 'z' }
		print('${c} ')
	}
	println(s)
}

fn range_case() {
	mut n := 3
	for i in 0 .. n {
		n++
		print('${i} ')
		if i > 6 { break }
	}
	println(n)
}

fn mapch_case() {
	mut m := {
		'a': 1
		'b': 2
	}
	for k, v in m {
		if m.len < 5 { m[k + 'x'] = v }
		print('${k} ')
	}
	println(m.len)
}

struct SMapel {
mut:
	a []int
}

fn mapel_case() {
	mut m := {
		'a': SMapel{[1, 2]}
	}
	for x in m['a'].a {
		if m['a'].a.len < 5 { m['a'].a << x }
		print('${x} ')
	}
	println(m['a'].a.len)
}

fn idx_case() {
	mut a := [[1, 2], [3, 4, 5], [6]]
	mut k := 0
	for x in a[k] {
		print('${x} ')
		k = 1
	}
	mut j := 1
	for i in 0 .. a[j].len {
		print('${i} ')
		if i == 1 { j = 2 }
	}
	println('')
}

struct NCasts {
mut:
	c i32 = 2
	s i32
}

fn casts_case() {
	mut n := &NCasts{}
	for i in n.s .. int(n.c) {
		print('${i} ')
		if n.c < 5 { n.c++ }
	}
	println(n.c)
	for i in 0 .. n.c {
		print('${i} ')
		n.c--
	}
	println(n.c)
}

fn b_calls(mut n []int) int {
	n << 1
	return n.len
}

struct SCalls {
mut:
	a []int
}

fn (s SCalls) items() []int { return s.a }

fn calls_case() {
	mut n := []int{}
	for i in 0 .. b_calls(mut n) + 2 { print('${i} ') }
	mut s := SCalls{[1, 2]}
	for x in s.items() {
		s.a << 3
		print('${x} ')
	}
	println('${n.len} ${s.a.len}')
	for x in s.a[1..] {
		s.a << 4
		print('${x} ')
	}
	for i in 0 .. s.a.len - 8 {
		s.a << 4
		print('${i} ')
	}
	println(s.a.len)
}

struct FFixed {
mut:
	f [4]int
}

fn fixed_case() {
	mut f := [4]int{init: index}
	for i, x in f {
		if i < 3 { f[i + 1] = x + 5 }
		print('${x} ')
	}
	mut g := FFixed{}
	for i, x in g.f {
		if i < 3 { g.f[i + 1] = x + 5 }
		print('${x} ')
	}
	for x in f {
		f = [4]int{}
		print('${x} ')
	}
	h := g
	for x in h.f {
		g.f[1] = 99
		print('${x} ')
	}
	println(g.f)
}

struct SStrarr {
mut:
	names []string
	done  map[string]bool
}

fn (mut s SStrarr) add(n string) {
	if n !in s.done {
		s.done[n] = true
		s.names << n
	}
}

fn strarr_case() {
	mut s := SStrarr{}
	s.add('aaaa')
	for n in s.names {
		if n.len > 1 { s.add(n[1..]) }
		if n.len > 1 { s.add(n[..n.len - 1] + 'b') }
	}
	println(s.names)
	mut q := [[1]]
	for it2 in q { if it2.len < 4 { q << [it2.len, 2, 3, 4][..it2.len + 1].clone() } }
	println(q)
}

fn mapadd_case() {
	mut m := {
		1: 1
		2: 2
	}
	for k, v in m {
		print('${k}${v} ')
		if m.len < 6 { m[k + 2] = v }
		if k == 3 { m.delete(4) }
	}
	println(m)
}

struct TNest {
mut:
	kids []&TNest
	n    int
}

fn nest_case() {
	mut root := &TNest{ n: 1 }
	mut work := [root]
	for t in work {
		for i in 0 .. t.n {
			if work.len < 6 {
				mut c := &TNest{ n: t.n + i }
				mut tt := unsafe { t }
				tt.kids << c
				work << c
			}
		}
	}
	println(work.map(it.n))
	for t in work { print('${t.kids.len} ') }
	println('')
}

fn exits_case() {
	mut a := [5, 6, 7, 8]
	for i, x in a {
		if x == 6 {
			a.delete(i)
			continue
		}
		if x == 8 { break }
		print('${i}:${x} ')
	}
	a.clear()
	for x in a { println(x) }
	println(a.len)
}

fn mapdel_case() {
	mut m := {
		1: 1
		2: 2
		3: 3
		4: 4
	}
	for k, v in m {
		print('${k}${v} ')
		if k == 2 {
			m.delete(3)
			m.delete(2)
			m[9] = 9
			m[4] = 7
		}
	}
	println(m)
	for k, _ in m { m.delete(k) }
	println(m.len)
	mut n := {
		'a': [1]
		'b': [2]
	}
	for _, mut v in n { v << 5 }
	println(n)
}

struct SMapfn {
mut:
	m map[string]int
}

fn (mut s SMapfn) add(k string) { s.m[k] = s.m.len }

fn mapfn_case() {
	mut s := SMapfn{}
	s.add('a')
	for k, v in s.m {
		print('${k}${v} ')
		if s.m.len < 5 { s.add(k + 'b') }
	}
	println(s.m.len)
}

struct BuSumcast {
	value int
}

struct LaSumcast {
	value string
}

type CoSumcast = BuSumcast | LaSumcast

enum NegSumcast {
	a = -5
	b
}

fn rv_sumcast(control &CoSumcast) int {
	button := unsafe { &BuSumcast(control) }
	return button.value
}

fn sumcast_case() {
	c := CoSumcast(BuSumcast{7})
	println(rv_sumcast(&c))
	println(unsafe { NegSumcast(-3) })
}

fn main() {
	local_case()
	localdel_case()
	assign_case()
	elem_case()
	field_case()
	fieldm_case()
	fielda_case()
	fieldset_case()
	param_case()
	indexed_case()
	structs_case()
	str_case()
	range_case()
	mapch_case()
	mapel_case()
	idx_case()
	casts_case()
	calls_case()
	fixed_case()
	strarr_case()
	mapadd_case()
	nest_case()
	exits_case()
	mapdel_case()
	mapfn_case()
	sumcast_case()
}
