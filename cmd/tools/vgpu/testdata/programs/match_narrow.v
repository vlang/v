type BlockID = int

type Ty = Arr | Ptr | int | string

struct Arr {
	elem int
	name string
}

struct Ptr {
	base &Ty
}

struct Ctx {
	name string
	n    int
}

fn find(n int) ?Ctx {
	if n > 1 { return Ctx{ name: 'c${n}', n: n } }
	return none
}

fn num(n int) ?int {
	if n > 1 { return n }
	return none
}

fn text(n int) ?string {
	if n > 1 { return 't${n}' }
	return none
}

fn check_0() {
	for i in 0 .. 4 {
		s := if i > 0 { find(i) } else { none }
		if s != none { println(s.name) } else { println('none') }
	}
}

fn check_1() {
	for i in 0 .. 4 {
		s := if i > 0 { num(i) } else { none }
		if v := s { println(v) } else { println('none') }
	}
}

fn check_2() {
	for i in 0 .. 4 {
		s := if i > 0 { text(i) } else { none }
		println(s or { 'x' })
	}
}

fn check_3() {
	for i in 0 .. 4 {
		s := match i {
			0 { none }
			1 { find(5) }
			else { find(i) }
		}
		println(s or { Ctx{} }.n)
	}
}

fn f_4(t Ty) ?int { return if t is Arr { t.elem } else { none } }

fn check_4() {
	println(f_4(Arr{3, 'a'}) or { -1 })
	println(f_4(4) or { -1 })
}

fn f_5(t Ty) ?string {
	return match t {
		Arr { t.name }
		string { t }
		else { none }
	}
}

fn check_5() {
	println(f_5(Arr{3, 'a'}) or { 'no' })
	println(f_5(4) or { 'no' })
	println(f_5('z') or { 'no' })
}

fn f_6(n int) ?string { return if n > 2 { text(n) } else { none } }

fn check_6() {
	println(f_6(3) or { 'no' })
	println(f_6(0) or { 'no' })
}

struct O7 {
	a ?Ctx
	b ?int
}

fn check_7() {
	for i in 0 .. 4 {
		o := O7{ a: if i > 2 { find(i) } else { none }, b: if i > 2 { num(i) } else { none } }
		if o.a != none { println('some') }
		println(o.b or { -1 })
	}
}

fn f_8(a []Ty) int {
	mut n := 0
	for x in a {
		n += match x {
			Arr { x.elem }
			int { x }
			string { x.len }
			Ptr { 0 }
		}
	}
	return n
}

fn check_8() { println(f_8([Ty(Arr{1, ''}), 4, 'abc'])) }

fn f_9(t Ty) []Ty { return [t] }

fn check_9() {
	println(f_9(3).len)
	a := Arr{1, 'x'}
	b := [Ty(a), 'x']
	println(b.len)
}

fn f_10(t Ty) Ty {
	mut cur := t
	for cur is Ptr { cur = *cur.base }
	return cur
}

fn check_10() {
	x := Ty(5)
	println(f_10(Ty(Ptr{ base: &x })) is int)
}

fn f_11(t Ty) Ty {
	mut cur := t
	for { if cur is Ptr { cur = *cur.base } else { return cur } }
	return cur
}

fn check_11() {
	x := Ty(5)
	println(f_11(Ty(Ptr{ base: &x })) is int)
}

fn f_12(t Ty) Ty {
	mut cur := t
	for {
		match cur {
			Ptr { cur = *cur.base }
			else { return cur }
		}
	}
	return cur
}

fn check_12() {
	x := Ty(5)
	println(f_12(Ty(Ptr{ base: &x })) is int)
}

fn f_13(t Ty) string {
	s := match t {
		Arr, Ptr { 'rec' }
		int { '${t + 1}' }
		string { t.to_upper() }
	}
	return s
}

fn check_13() {
	println(f_13(3))
	println(f_13('ab'))
	println(f_13(Arr{1, ''}))
}

fn f_14(t Ty) bool {
	return match t {
		Arr { t.elem == 1 }
		else { false }
	}
}

fn check_14() {
	println(f_14(Arr{1, ''}))
	println(f_14(1))
}

fn f_15(t ?Ty) int {
	if t != none {
		if t is Arr { return t.elem }
	}
	return 0
}

fn check_15() {
	println(f_15(Ty(Arr{1, ''})))
	println(f_15(none))
}

fn f_16(t ?Ty) int {
	if x := t {
		if x is Arr { return x.elem }
	}
	return 0
}

fn check_16() {
	println(f_16(Ty(Arr{1, ''})))
	println(f_16(none))
}

fn check_17() {
	m := {
		'a': Ty(1)
		'b': Ty('s')
	}
	if m['b'] or { Ty(0) } is string { println('s') }
	if x := m['a'] {
		if x is int { println(x + 1) }
	}
}

fn check_18() {
	m := {
		'a': Ty(1)
	}
	v := m['a'] or { return }
	if v is int { println(v + 1) }
	if v !is int { println('no') } else { println(v * 3) }
}

fn check_19() {
	s := num(3)
	if s != none { println(s + 1) }
}

fn check_20() {
	s := find(3)
	if s != none { println(s.name) }
}

fn check_21() {
	s := find(3)
	if s == none { return }
	println(s.name)
}

fn check_22() {
	s := find(3)
	if s != none && s.n == 3 { println(s.name) }
	if s == none || s.n == 4 { println(4) }
}

fn check_23() {
	s := text(3)
	if s != none { println(s.len) }
}

fn f_24(t ?Ty) int {
	if t != none {
		if t is Arr { return t.elem }
	}
	return 0
}

fn check_24() {
	println(f_24(Ty(Arr{1, ''})))
	println(f_24(none))
}

fn f_25(t ?Ty) int {
	if t != none {
		x := t
		if x is Arr { return x.elem }
	}
	return 0
}

fn check_25() {
	println(f_25(Ty(Arr{1, ''})))
	println(f_25(none))
}

struct W26 {
	a ?Ctx
	b ?int
}

fn check_26() {
	w := W26{ a: find(3), b: num(4) }
	if w.a != none { println(w.a.name) }
	if w.b != none { println(w.b + 1) }
	if w.a != none && w.a.n > 2 { println(1) }
}

fn check_27() {
	s := find(3)
	if s != none {
		show_27(s)
		c := s
		println(c.n)
	}
}

fn show_27(c Ctx) { println(c.n) }

fn check_28() {
	mut s := find(3)
	for s != none {
		println(s.n)
		s = find(s.n - 1)
	}
}

fn f_29() ?Ty { return Arr{3, 'x'} }

fn g_29() ?Ty {
	a := Arr{3, 'x'}
	return a
}

fn h_29(t Ty) ?Ty {
	if t is Arr { return t }
	return none
}

fn check_29() {
	println(f_29() or { Ty(1) } is Arr)
	println(g_29() or { Ty(1) } is Arr)
	println(h_29(Arr{}) or { Ty(1) } is Arr)
	println(h_29(4) or { Ty(1) } is int)
}

fn f_30(t Ty) ?Ty {
	return match t {
		Arr { t }
		else { none }
	}
}

fn check_30() {
	println(f_30(4) == none)
	println(f_30(Arr{1, ''}) != none)
}

fn f_31(t Ty) ?Ty {
	return match t {
		string { Ty(1) }
		else { none }
	}
}

fn check_31() {
	println(f_31(4) == none)
	println(f_31('s') != none)
}

fn f_32(t Ty) ?Ty {
	match t {
		string { return Ty(1) }
		else { return none }
	}
}

fn check_32() {
	println(f_32(4) == none)
	println(f_32('s') != none)
}

fn f_33(t Ty) ?Ty { return if t is string { Ty(1) } else { none } }

fn check_33() {
	println(f_33(4) == none)
	println(f_33('s') != none)
}

fn f_34(t Ty) ?Ty { return if t is string { t } else { none } }

fn check_34() {
	println(f_34(4) == none)
	println(f_34('s') != none)
}

fn f_35(t Ty) Ty { return if t is string { Ty(1) } else { t } }

fn check_35() {
	println(f_35(4) is int)
	println(f_35('s') is int)
}

fn f_36(t Ty) ?Ty { return if t is string { Ty(1) } else { t } }

fn check_36() {
	println(f_36(4) == none)
	println(f_36('s') != none)
}

fn check_37() {
	s := num(3)
	if s == none { println('n') } else { println(s + 1) }
}

fn check_38() {
	s := num(3)
	println(s != none && s > 2)
	println(s == none || s > 2)
	r := if s != none { s * 2 } else { 0 }
	println(r)
}

fn check_39() {
	mut s := num(3)
	if s != none { s = num(0) }
	println(s == none)
}

fn check_40() {
	s := find(3)
	if s != none { println('${s.n} ${s.name}') }
	n := num(4)
	if n != none { println('${n}') }
}

struct W41 {
mut:
	a ?Ctx
}

fn (mut w W41) f() {
	if w.a != none {
		println(w.a.n)
		w.a = none
	}
	println(w.a == none)
}

fn check_41() {
	mut w := W41{ a: find(3) }
	w.f()
}

fn check_42() {
	s := find(3)
	t := find(4)
	if s != none && t != none { println(s.n + t.n) }
}

fn g_43(c ?Ctx) int {
	if c != none { return h_43(c) }
	return 0
}

fn h_43(c ?Ctx) int { return if c == none { 1 } else { c.n } }

fn check_43() {
	println(g_43(find(3)))
	println(g_43(none))
	println(h_43(none))
}

fn g_44(c ?Ctx) ?Ctx {
	if c != none { return c }
	return none
}

fn check_44() { println(g_44(find(3)) != none) }

fn g_45(c ?Ctx) Ctx {
	if c != none { return c }
	return Ctx{}
}

fn check_45() {
	println(g_45(find(3)).n)
	println(g_45(none).n)
}

fn g_46(c ?[]int) int {
	if c != none { return c.len + c[0] }
	return 0
}

fn check_46() {
	println(g_46([3, 4]))
	println(g_46(none))
}

fn g_47(c ?string) int {
	if c != none && c.len > 0 { return c.len }
	return 0
}

fn check_47() {
	println(g_47('abc'))
	println(g_47(''))
	println(g_47(none))
}

fn f_48(a []Ty) int {
	mut n := 0
	for x in a {
		n += match x {
			Arr { x.elem }
			int { x }
			string { x.len }
			Ptr { 0 }
		}
	}
	return n
}

fn check_48() {
	println(f_48([Ty(Arr{1, ''}), 4, 'abc']))
	println(f_48([Arr{1, ''}, Arr{5, ''}]))
	println(f_48([]))
	println(f_48([4]))
}

fn f_49(t Ty) []Ty { return [t] }

fn check_49() {
	println(f_49(3).len)
	a := Arr{1, 'x'}
	b := [Ty(a), 'x']
	println(b.len)
	println(b[1] is string)
}

fn f_50(t Ty) []Ty {
	if t is Arr { return [t] }
	return [t, t]
}

fn check_50() {
	println(f_50(3).len)
	println(f_50(Arr{1, ''})[0] is Arr)
}

struct S51 {
mut:
	a []Ty
}

fn check_51() {
	mut s := S51{ a: [1, 'x'] }
	s.a = ['x']
	s.a << [Ty(3), 5]
	println(s.a.len)
	println(s.a[2] is int)
}

fn check_52() {
	mut a := []Ty{}
	a = [Arr{1, ''}]
	a << 'x'
	a << 5
	a << [Ty(1)]
	println(a.len)
	println(a[0] is Arr)
	println(a[2] is int)
}

fn check_53() {
	a := [[Ty(1), 's'], [Ty('x')]]
	println(a[0][1] is string)
}

fn main() {
	check_0()
	check_1()
	check_2()
	check_3()
	check_4()
	check_5()
	check_6()
	check_7()
	check_8()
	check_9()
	check_10()
	check_11()
	check_12()
	check_13()
	check_14()
	check_15()
	check_16()
	check_17()
	check_18()
	check_19()
	check_20()
	check_21()
	check_22()
	check_23()
	check_24()
	check_25()
	check_26()
	check_27()
	check_28()
	check_29()
	check_30()
	check_31()
	check_32()
	check_33()
	check_34()
	check_35()
	check_36()
	check_37()
	check_38()
	check_39()
	check_40()
	check_41()
	check_42()
	check_43()
	check_44()
	check_45()
	check_46()
	check_47()
	check_48()
	check_49()
	check_50()
	check_51()
	check_52()
	check_53()
}
