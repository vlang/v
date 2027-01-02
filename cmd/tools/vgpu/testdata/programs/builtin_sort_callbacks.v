type Id_ = u32

enum E_ {
	a
	b
	c
}

@[heap]
struct P_ {
	x int
}

type Sum_ = int | string | P_

struct H_ {
mut:
	s Sum_
	l []Sum_
	m map[string]Sum_
}

fn cu_(a &u32, b &u32) int {
	return if *a < *b {
		-1
	} else if *a > *b {
		1
	} else {
		0
	}
}

fn ci_(a &int, b &int) int {
	return *b - *a
}

fn cb_(a &u8, b &u8) int {
	return int(*a) - int(*b)
}

fn cl_(a &i64, b &i64) int {
	return if *a < *b { -1 } else { 1 }
}

fn cs_(a &string, b &string) int {
	return a.len - b.len
}

fn cs2_(a &string, b &string) int {
	return compare_strings(*b, *a)
}

fn cd_(a &Id_, b &Id_) int {
	return if *a < *b { -1 } else { 1 }
}

fn cf_(a &f64, b &f64) int {
	return if *a < *b { -1 } else { 1 }
}

fn cp_(a &P_, b &P_) int {
	return a.x - b.x
}

fn cpp_(a &&P_, b &&P_) int {
	return (*a).x - (*b).x
}

fn show_(x &Sum_) string {
	return match *x {
		int { 'i' }
		string { 's' }
		P_ { 'p' }
	}
}

fn eq_(a &Sum_, b &Sum_) bool {
	return *a == *b && a == b
}

fn id_(a &Sum_) voidptr {
	return voidptr(a)
}

fn len_(a &string) int {
	return a.len
}

fn num_(a &int) int {
	return *a
}

fn arr_(a &[]int) int {
	return a.len
}

fn last_(a []Sum_) &Sum_ {
	return unsafe { &a[a.len - 1] }
}

fn join_(a []u32) string {
	return a.map(it.str()).join(',')
}

fn case0() {
	mut a := [u32(5), 1, 4000000000, 3]
	a.sort_with_compare(cu_)
	println(join_(a))
}

fn case1() {
	mut a := [5, 1, 9, 3]
	a.sort_with_compare(ci_)
	println(a.map(it.str()).join(','))
}

fn case2() {
	mut a := [u8(5), 1, 200, 3]
	a.sort_with_compare(cb_)
	println(a.map(it.str()).join(','))
}

fn case3() {
	mut a := [i64(5), -1, 200, 3]
	a.sort_with_compare(cl_)
	println(a.map(it.str()).join(','))
}

fn case4() {
	mut a := ['abc', 'a', '', 'ab']
	a.sort_with_compare(cs_)
	println(a.join(','))
}

fn case5() {
	mut a := ['abc', 'a', '', 'ab']
	a.sort_with_compare(cs2_)
	println(a.join(','))
}

fn case6() {
	mut a := ['abc', 'a', '', 'ab']
	a.sort_with_compare(compare_strings)
	println(a.join(','))
}

fn case7() {
	mut a := [Id_(5), Id_(1), Id_(3)]
	a.sort_with_compare(cd_)
	println(u32(a[0]))
}

fn case8() {
	mut a := [Id_(5), Id_(1), Id_(3)]
	a.sort_with_compare(cu_)
	println(u32(a[0]))
}

fn case9() {
	mut a := [1.5, 0.5]
	a.sort_with_compare(cf_)
	println(a[0] < 1.0)
}

fn case10() {
	mut a := [P_{3}, P_{1}]
	a.sort_with_compare(cp_)
	println(a[0].x)
}

fn case11() {
	mut a := [&P_{3}, &P_{1}]
	a.sort_with_compare(cpp_)
	println(a[0].x)
}

fn case12() {
	a := [u32(3), 1, 2]
	println(join_(a.sorted_with_compare(cu_)))
	println(join_(a))
}

fn case13() {
	mut a := [u32(3), 1, 2]
	a.sort_with_compare(fn (a &u32, b &u32) int {
		return int(*b) - int(*a)
	})
	println(join_(a))
}

fn case14() {
	mut a := []u32{}
	a.sort_with_compare(cu_)
	println(a.len)
}

fn case15() {
	x := 5
	println(num_(x))
}

fn case16() {
	a := [1, 2]
	println(arr_(a))
}

fn case17() {
	h := H_{ s: 'abc', l: [Sum_(1), Sum_('q')] }
	println(show_(&h.s))
	println(show_(&h.l[1]))
	println(eq_(&h.s, &h.s))
	println(eq_(&h.l[0], &h.l[0]))
	println(eq_(&h.l[0], &h.l[1]))
}

fn case18() {
	h := H_{ s: 'abc', l: [Sum_(1), Sum_(2)] }
	println(id_(&h.l[0]) == id_(&h.l[1]))
	println(id_(&h.l[0]) == id_(&h.l[0]))
	println(id_(&h.s) == id_(&h.s))
}

fn case19() {
	h := &H_{ s: 5 }
	println(show_(&h.s))
}

fn case20() {
	mut h := H_{ s: 5 }
	println(show_(&h.s))
	h.s = 'x'
	println(show_(&h.s))
}

fn case21() {
	mut h := H_{ s: 5, l: [Sum_(1)] }
	println(show_(&h.l[0]))
}

fn case22() {
	mut h := H_{ s: 5, l: [Sum_(1)] }
	println(unsafe { show_(&h.l[0]) })
}

fn case23() {
	mut h := H_{ s: 5, l: [Sum_(1)] }
	println(show_(unsafe { &h.l[0] }))
}

fn case24() {
	l := [Sum_(1), Sum_('z')]
	println(show_(last_(l)))
	println(show_(&l[0]))
}

fn case25() {
	a := 'x'
	b := 'y'
	println(compare_strings(a, b))
	println(compare_strings(&a, &b))
}

fn case26() {
	a := ['x', 'a']
	println(compare_strings(a[0], a[1]))
	println(compare_strings(a[1].clone(), a[0]))
}

fn case27() {
	a := [3]
	println(num_(a[0]))
	println(num_(a.len))
}

fn main() {
	case0()
	case1()
	case2()
	case3()
	case4()
	case5()
	case6()
	case7()
	case8()
	case9()
	case10()
	case11()
	case12()
	case13()
	case14()
	case15()
	case16()
	case17()
	case18()
	case19()
	case20()
	case21()
	case22()
	case23()
	case24()
	case25()
	case26()
	case27()
}
