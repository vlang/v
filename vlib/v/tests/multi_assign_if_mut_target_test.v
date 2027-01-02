struct Point {
	x int
}

struct Holder {
mut:
	p &Point
}

fn pair(x int) (Point, []int) {
	return Point{x}, [x]
}

fn assign_if(mut a []int, mut p Point, first bool) {
	a, p = if first { [4], Point{4} } else { [5], Point{5} }
}

fn assign_match(mut a []int, mut p Point, n int) {
	a, p = match n {
		1 { [6], Point{6} }
		else { [7], Point{7} }
	}
}

fn assign_calls(mut a []int, mut p Point, first bool) {
	p, a = if first { pair(8) } else { pair(9) }
}

fn assign_guard(mut a []int, mut p Point, m map[string]int) {
	a, p = if v := m['a'] { [v], Point{v} } else { [11], Point{11} }
}

fn assign_option(mut o ?[]int, mut p Point, first bool) {
	o, p = if first { ?[]int([12]), Point{12} } else { ?[]int(none), Point{13} }
}

fn assign_reference(mut p &Point, mut a []int, first bool) {
	p, a = if first { &Point{14}, [14] } else { &Point{15}, [15] }
}

fn swap(mut a []int, mut b []int, yes bool) {
	a, b = if yes { b.clone(), a.clone() } else { a.clone(), b.clone() }
}

fn escaping(first bool) (&Point, &Point) {
	mut p := Point{1}
	mut q := Point{2}
	rp := &p
	rq := &q
	p, q = if first { Point{16}, Point{17} } else { Point{18}, Point{19} }
	return rp, rq
}

fn test_if_assigns_through_mut_parameters() {
	mut a := [1]
	mut p := Point{1}
	assign_if(mut a, mut p, true)
	assert a == [4] && p.x == 4
	assign_if(mut a, mut p, false)
	assert a == [5] && p.x == 5
	assign_match(mut a, mut p, 1)
	assert a == [6] && p.x == 6
	assign_match(mut a, mut p, 2)
	assert a == [7] && p.x == 7
	assign_calls(mut a, mut p, true)
	assert a == [8] && p.x == 8
	assign_calls(mut a, mut p, false)
	assert a == [9] && p.x == 9
	assign_guard(mut a, mut p, {
		'a': 10
	})
	assert a == [10] && p.x == 10
	assign_guard(mut a, mut p, map[string]int{})
	assert a == [11] && p.x == 11
}

fn test_if_assigns_through_mut_option_and_reference_parameters() {
	mut o := ?[]int([1])
	mut p := Point{1}
	assign_option(mut o, mut p, true)
	assert o? == [12] && p.x == 12
	assign_option(mut o, mut p, false)
	assert o == none && p.x == 13
	mut r := &Point{1}
	mut a := [1]
	assign_reference(mut r, mut a, true)
	assert r.x == 14 && a == [14]
	assign_reference(mut r, mut a, false)
	assert r.x == 15 && a == [15]
}

fn test_if_reads_the_mut_parameters_it_assigns() {
	mut a := [1]
	mut b := [2]
	swap(mut a, mut b, true)
	assert a == [2] && b == [1]
	swap(mut a, mut b, false)
	assert a == [2] && b == [1]
}

fn test_if_assigns_locals_whose_address_escapes() {
	p, q := escaping(true)
	assert p.x == 16 && q.x == 17
	r, s := escaping(false)
	assert r.x == 18 && s.x == 19
}

fn test_if_assigns_fields_and_elements() {
	mut h := Holder{
		p: &Point{1}
	}
	mut a := [1, 2]
	small := a.len < 3
	h.p, a[1] = if small { &Point{20}, 20 } else { &Point{21}, 21 }
	assert h.p.x == 20 && a == [1, 20]
}

fn test_if_assigns_through_mut_captures() {
	mut n := 1
	mut p := Point{1}
	mut o := ?int(3)
	mut text := ?string('a')
	f := fn [mut n, mut p, mut o, mut text] () string {
		n, p = if n < 3 { n + 1, Point{n + 1} } else { 0, Point{0} }
		o, text = if p.x == 2 { ?int(none), ?string('x') } else { ?int(p.x), ?string('y') }
		return '${n} ${p.x} ${o} ${text}'
	}
	assert f() == "2 2 Option(none) Option('x')"
	// The captures themselves were written, not pointers to the values of the branch.
	assert f() == "3 3 Option(3) Option('y')"
	assert f() == "0 0 Option(0) Option('y')"
}
