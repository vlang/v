struct TCells {
mut:
	p &int
	q &string
}

fn bump_cells(p &int) {
	unsafe { *p += 10 }
}

fn mk_cells(v int) &int {
	mut n := v * 2
	return unsafe { &n }
}

fn cells_case() {
	mut n := 5
	mut s := 'a'
	p := &n
	t := TCells{ p: &n, q: &s }
	n++
	println(*p)
	unsafe { *p = 9 }
	println(n)
	bump_cells(p)
	bump_cells(&n)
	println(n)
	s += 'b'
	println(*t.q)
	println(*t.p + n * 2)
	f := fn [n] () int { return n }
	n = 1
	println(f())
	a := mk_cells(3)
	b := mk_cells(4)
	println(*a + *b)
	if n > 0 {
		mut n2 := n
		n2 <<= 3
		q := &n2
		n2 |= 1
		println(*q)
	}
	for i in 0 .. 2 {
		mut k := i
		r := &k
		k += 3
		println(*r)
	}
	mut b1 := true
	pb := &b1
	b1 = !b1
	println(*pb)
}

fn id_immcell() u64 {
	m := u8(0)
	return u64(voidptr(&m))
}

fn f32b_immcell(v f32) u32 { return unsafe { *(&u32(&v)) } }

fn f64b_immcell(v f64) u64 { return unsafe { *(&u64(&v)) } }

fn immcell_case() {
	println(id_immcell() != 0)
	println(f32b_immcell(1.5))
	println(f64b_immcell(-2.25))
}

fn rp1_case() {
	mut r := `a`
	p := &r
	println(*p)
}

fn rp2_case() {
	mut r := `a`
	p := &r
	unsafe { *p = `b` }
	println(r)
}

fn z_rp3(p &rune) rune { return *p }

fn rp3_case() {
	mut r := `a`
	println(z_rp3(&r))
}

enum KindEnumlit {
	a
	b
	c
}

fn f_enumlit() []KindEnumlit {
	return [
		.b,
		.a,
	]
}

fn g_enumlit(x []KindEnumlit) int { return x.len }

fn enumlit_case() {
	x := f_enumlit()
	println(x[0])
	println(g_enumlit([.a, .c]))
	println(x[1])
}

fn f_sliceor(h string, n int) string { return h[..n] or { 'short' } }

fn g_sliceor(h string, n int) !string { return h[n..] or { return error('e') } }

fn a_sliceor(h []int, n int, m int) int {
	x := h[n..m] or { [7] }
	return x.len
}

fn q_sliceor(h string, n int) !string { return h[1..n]! }

fn sliceor_case() {
	println(f_sliceor('abcdef', 3))
	println(f_sliceor('ab', 3))
	println(f_sliceor('ab', -3))
	println(g_sliceor('ab', 1) or { err.msg() })
	println(g_sliceor('ab', 4) or { err.msg() })
	println(a_sliceor([1, 2, 3], 1, 3))
	println(a_sliceor([1, 2, 3], 2, 1))
	println(a_sliceor([1, 2, 3], 1, 5))
	println(q_sliceor('abc', 2) or { err.msg() })
	println(q_sliceor('abc', 9) or { err.msg() })
}

fn q_slicerr(h string, n int) !string { return h[1..n]! }

fn o_slicerr(h string, n int) ?string { return h[1..n] or { return none } }

fn slicerr_case() {
	println(o_slicerr('abc', 2) or { 'n' })
	println(o_slicerr('abc', 5) or { 'n' })
	a := [1, 2, 3]
	b := a[1..4] or { a[..1] }
	println(b.len)
	println(a[2..9] or { [] }.len)
	println(q_slicerr('abc', 9) or { 'failed' })
}

fn cmem_case() {
	s := 'x00:00'
	println(unsafe { vmemcmp(s.str + 1, c'00:00', 5) } == 0)
}

fn trimleft_case() {
	println('  ab '.trim_space_left() + '|')
	println(' ab  '.trim_space_right() + '|')
}

fn runebytes_case() {
	mut o := []u8{}
	o << rune(233).bytes()
	println(o)
	println(o.len)
}

fn main() {
	cells_case()
	immcell_case()
	rp1_case()
	rp2_case()
	rp3_case()
	enumlit_case()
	sliceor_case()
	slicerr_case()
	cmem_case()
	trimleft_case()
	runebytes_case()
}
