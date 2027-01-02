fn early_interp(n int) string {
	return 'a${if n > 2 {
		return 'early'
	} else {
		y := n * 2
		y + 1
	}}b${match n {
		1 {
			z := 'one'
			z
		}
		else { 'many' }
	}}c'
}

fn interp_case() {
	println(early_interp(1))
	println(early_interp(2))
	println(early_interp(3))
	k := 1
	x := '${if k == 1 {
		z := 3
		z
	} else {
		6
	}}'
	println(x)
	mut s := ''
	for i in 0 .. 4 {
		s += '<${if i == 2 {
			continue
		} else {
			j := i * i
			'${if j > 3 {
				l := j + 1
				l
			} else {
				j
			}}!'
		}}>'
	}
	println(s)
}

fn bounds_case() {
	a := [1, 2, 3, 4]
	for i in 2 .. a.filter(it > 0).len { println(i) }
	k := 3
	for i in 1 .. if k == 3 {
		z := 9
		z - 5
	} else {
		2
	} {
		println(i)
	}
	for i in a[0] .. a[1..].map(it * 2).len { println(i) }
}

struct SSteps {
mut:
	n int
}

fn inc_steps(mut n &int) { (*n)++ }

fn dec_steps(n &u8) { (*n)-- }

fn set_steps(n &string) {
	unsafe { (*n) += 'x' }
}

fn steps_case() {
	mut s := SSteps{4}
	inc_steps(mut &s.n)
	mut a := 1
	inc_steps(mut &a)
	mut b := u8(0)
	dec_steps(&b)
	mut t := 'z'
	set_steps(&t)
	println('${s.n} ${a} ${b} ${t}')
}

fn wait_mutref3(mut idle &int, m int) int {
	if m > 0 {
		(*idle)--
		return *idle
	}
	return 9
}

fn mutref3_case() {
	mut idle := 5
	x := wait_mutref3(mut &idle, 1) + wait_mutref3(mut &idle, 1)
	println(x)
	println(idle)
}

fn g_defval() int {
	x := if true {
		defer { println('d') }
		println('a')
		3
	} else {
		4
	}
	println(x)
	return x
}

fn defval_case() { println(g_defval()) }

fn h_deferor(n int) ?int {
	if n == 0 { return none }
	return n
}

fn g_deferor(n int) int {
	x := h_deferor(n) or {
		defer { println('d') }
		println('none')
		return -1
	}
	println(x)
	return x
}

fn deferor_case() {
	println(g_deferor(0))
	println(g_deferor(2))
}

fn g_defmany(n int) int {
	mut k := 1
	a, b := if n > 1 {
		defer {
			k *= 10
			println('d1')
		}
		defer { println('d2 ${k}') }
		k++
		k, k + 1
	} else {
		4, 5
	}
	s := match n {
		1 {
			defer { println('m') }
			'one'
		}
		else { 'other' }
	}
	println(s)
	x := unsafe {
		defer { println('u') }
		if n == 3 { return 99 }
		n + 1
	}
	return a * 100 + b * 10 + k + x
}

fn defmany_case() {
	println(g_defmany(1))
	println(g_defmany(2))
	println(g_defmany(3))
}

fn g_defarr(n int) []int {
	mut r := [1, 2]
	x := if n > 0 {
		defer {
			r << 7
			r[0] = 9
		}
		r
	} else {
		[]int{}
	}
	println(r)
	return x
}

fn defarr_case() {
	println(g_defarr(1))
	println(g_defarr(0))
	println('${if true {
		defer { println('in') }
		5
	} else {
		6
	}}')
	for i in 0 .. 3 {
		y := if i == 1 {
			defer { println('c') }
			continue
		} else {
			defer { println('e') }
			i * 2
		}
		println(y)
	}
}

fn f_ifvoid(n int) ! { if n == 0 { return error('zero') } }

fn ifvoid_case() {
	if _ := f_ifvoid(1) { println('ok') } else { println(err) }
	if _ := f_ifvoid(0) { println('ok') } else { println(err) }
}

fn f_ifvoid2(n int) ! { if n == 0 { return error('zero') } }

fn g_ifvoid2(n int) ?int {
	if n == 0 { return none }
	return n
}

struct SIfvoid2 {
	n int
}

fn (s SIfvoid2) check() ! { return f_ifvoid2(s.n) }

fn ifvoid2_case() {
	if _ := SIfvoid2{0}.check() { println('ok') } else { println(err) }
	if _ := g_ifvoid2(0) { println('ok') } else { println('no') }
	if _ := g_ifvoid2(1) { println('ok') } else { println('no') }
	m := {
		'a': 1
	}
	if _ := m['a'] { println('in') }
	if _ := m['b'] { println('in') } else { println('out') }
}

struct PCount {
	a []int
mut:
	k int
}

fn (mut p PCount) count() int {
	p.k++
	return p.a.len
}

fn open_count(n int) !PCount {
	if n == 0 { return error('e') }
	return PCount{ a: [1, 2, 3] }
}

fn count_case() {
	if mut r := open_count(1) {
		for _ in 0 .. r.count() { println(r.k) }
	} else {
		println(err)
	}
}

struct PCount2 {
	a []int
mut:
	k int
}

fn (mut p PCount2) count() int {
	p.k++
	return p.a.len
}

fn open_count2(n int) !PCount2 {
	if n == 0 { return error('e') }
	return PCount2{ a: [1, 2, 3] }
}

fn count2_case() {
	mut r := open_count2(1) or { return }
	for i in 0 .. r.count() { println(i + r.k) }
	mut q := open_count2(1) or { return }
	println(q.count() + q.count())
	println(q.k)
}

fn w_threads(n int) int { return n * 2 }

fn threads_case() {
	mut ts := []thread int{}
	for i in 0 .. 3 { ts << spawn w_threads(i) }
	mut s := 0
	for ts.len > 0 { s += ts.pop().wait() }
	println(s)
}

struct SOptvar {
	n int
}

fn f_optvar(a ?SOptvar, b ?string, c ?[]int, d ?bool) int {
	s := a?
	return s.n + a?.n + b?.len + c?.len + if d? { 100 } else { 0 }
}

fn optvar_case() { println(f_optvar(SOptvar{4}, 'abc', [1, 2], true)) }

struct PPopwait {
mut:
	threads []thread
}

fn w_popwait(n int) { println(n) }

fn fin_popwait(mut pre PPopwait) {
	for pre.threads.len > 0 { pre.threads.pop().wait() }
}

fn popwait_case() {
	mut p := PPopwait{}
	p.threads << spawn w_popwait(3)
	fin_popwait(mut p)
	println(p.threads.len)
}

fn main() {
	interp_case()
	bounds_case()
	steps_case()
	mutref3_case()
	defval_case()
	deferor_case()
	defmany_case()
	defarr_case()
	ifvoid_case()
	ifvoid2_case()
	count_case()
	count2_case()
	threads_case()
	optvar_case()
	popwait_case()
}
