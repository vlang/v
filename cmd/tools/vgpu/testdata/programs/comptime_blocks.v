type IdSortids = u32

fn by_last_sortids(a &u32, b &u32) int { return int(*a % 10) - int(*b % 10) }

fn wide_sortids(a &u64, b &u64) int {
	return if *a < *b {
		-1
	} else if *a > *b {
		1
	} else {
		0
	}
}

fn small_sortids(a &i16, b &i16) int { return int(*b) - int(*a) }

fn bytes_sortids(a &u8, b &u8) int { return int(*a) - int(*b) }

fn ids_sortids(a &IdSortids, b &IdSortids) int { return if *a < *b { -1 } else { 1 } }

fn flo_sortids(a &f64, b &f64) int { return if *a < *b { -1 } else { 1 } }

fn sortids_case() {
	mut a := [u32(4000000009), 15, 21, 4, 11]
	a.sort_with_compare(by_last_sortids)
	for x in a { println(x) }
	mut b := [u64(1) << 63, 5, 1 << 40, 2]
	b.sort_with_compare(wide_sortids)
	for x in b { println(x) }
	mut c := [i16(-5), 300, -300, 7]
	c.sort_with_compare(small_sortids)
	for x in c { println(x) }
	mut d := [u8(200), 3, 90]
	d.sort_with_compare(bytes_sortids)
	for x in d { println(x) }
	mut e := [IdSortids(9), 3, 7]
	e.sort_with_compare(ids_sortids)
	for x in e { println(x) }
	mut f := [2.5, -1.0, 7.25]
	f.sort_with_compare(flo_sortids)
	for x in f { println(x) }
}

fn sortanon_case() {
	mut a := [u32(4), 5, 1]
	a.sort_with_compare(fn (x &u32, y &u32) int { return int(*x) - int(*y) })
	println(a[0])
	b := a.sorted_with_compare(fn (x &u32, y &u32) int { return int(*y) - int(*x) })
	println(b[0])
}

fn block_case() {
	mut n := 1
	{
		m := 4
		n += m
	}
	{
		m := 5
		if n > 2 { n += m } else { n = 0 }
		println(m)
	}
	for i in 0 .. 3 {
		{
			if i == 1 { continue }
			n += i
		}
	}
	println(n)
}

fn cmplit_case() {
	$if 'c' == 'arm64' {
		println(1)
	} $else {
		println(2)
	}
}

struct TCallstmt {
mut:
	n int
}

fn (t TCallstmt) up() TCallstmt { return TCallstmt{t.n + 1} }

fn (t TCallstmt) wr(mut a []int) ! {
	if t.n > 5 { return error('no') }
	a << t.n
}

fn run_callstmt(t TCallstmt, mut a []int) ! {
	t.up().wr(mut a)!
	a << 9
}

fn mk_callstmt(n int) TCallstmt { return TCallstmt{n} }

fn callstmt_case() {
	mut a := []int{}
	run_callstmt(TCallstmt{1}, mut a) or { println(err) }
	run_callstmt(TCallstmt{5}, mut a) or { println(err) }
	mk_callstmt(3).wr(mut a) or { println('x') }
	mk_callstmt(30).wr(mut a) or { println('x') }
	for x in a { println(x) }
}

fn two_nestor(n int) ?(int, string) {
	if n > 3 { return none }
	return n, 's${n}'
}

fn two2_nestor(n int) ?(int, string) {
	if n > 5 { return none }
	return n * 10, 't${n}'
}

fn nestor_case() {
	for i in 0 .. 8 {
		a, b := two_nestor(i) or { two2_nestor(i) or { continue } }
		println('${a} ${b}')
	}
}

fn two_nestor2(n int) ?(int, string) {
	if n > 3 { return none }
	return n, 's${n}'
}

fn two2_nestor2(n int) ?(int, string) {
	if n > 5 { return none }
	return n * 10, 't${n}'
}

fn sure_nestor2(n int) (int, string) { return n, 'u' }

fn f_nestor2(n int) ?int {
	a, b := two_nestor2(n) or { two2_nestor2(n) or { return none } }
	return a + b.len
}

fn nestor2_case() {
	for i in 0 .. 8 {
		a, b := two_nestor2(i) or { sure_nestor2(i) }
		println('${a} ${b}')
		println(f_nestor2(i) or { -5 })
	}
}

struct TChain3 {
mut:
	n int
}

fn (t TChain3) up() !TChain3 {
	if t.n > 7 { return error('up') }
	return TChain3{t.n + 1}
}

fn (t TChain3) pr() { println(t.n) }

fn (t TChain3) pe() ! {
	if t.n > 7 { return error('pe') }
	println(t.n)
}

fn run_chain3(t TChain3) ! {
	t.up()!.pr()
	t.up()!.up()!.pe()!
}

fn chain3_case() {
	run_chain3(TChain3{1}) or { println(err) }
	run_chain3(TChain3{6}) or { println(err) }
	run_chain3(TChain3{7}) or { println(err) }
	run_chain3(TChain3{8}) or { println(err) }
	TChain3{3}.pr()
}

fn s_optbool(n int) ?bool {
	if n == 0 { return none }
	return n > 1
}

fn optbool_case() {
	for i in 0 .. 3 {
		a := s_optbool(i)
		println(a == none)
		if b := s_optbool(i) { println(b) }
		println(s_optbool(i) or { true })
	}
	x := s_optbool(1) or { return }
	println(x)
}

struct SStaticref {
mut:
	n int
}

@[unsafe]
fn f_staticref() int {
	mut static r := unsafe { &SStaticref(nil) }
	if unsafe { r == nil } { r = &SStaticref{ n: 5 } }
	r.n++
	return r.n
}

fn staticref_case() {
	println(unsafe { f_staticref() })
	println(unsafe { f_staticref() })
}

fn f_deferblock(b bool) int {
	mut x := 1
	if b {
		defer { println('d') }
		x++
		println(x)
	}
	println('e')
	return x
}

fn deferblock_case() {
	println(f_deferblock(true))
	println(f_deferblock(false))
}

struct NIfnone {
	n int
}

fn (n NIfnone) o() ?int {
	if n.n == 0 { return none }
	return n.n
}

fn f_ifnone(c bool, n NIfnone) ?int { return if c { n.o() } else { none } }

fn ifnone_case() {
	println(f_ifnone(true, NIfnone{4}) or { -1 })
	println(f_ifnone(true, NIfnone{0}) or { -1 })
	println(f_ifnone(false, NIfnone{4}) or { -1 })
	v := if 2 > 1 { NIfnone{7}.o() } else { none }
	println(v or { 3 })
}

fn f_retexit(n int) !int {
	if n > 2 { return error('big') }
	return n
}

fn g_retexit(n int) {
	x := f_retexit(n) or {
		println(err)
		exit(0)
		return
	}
	println(x)
}

fn retexit_case() {
	g_retexit(1)
	g_retexit(5)
}

fn main() {
	sortids_case()
	sortanon_case()
	block_case()
	cmplit_case()
	callstmt_case()
	nestor_case()
	nestor2_case()
	chain3_case()
	optbool_case()
	staticref_case()
	deferblock_case()
	ifnone_case()
	retexit_case()
}
