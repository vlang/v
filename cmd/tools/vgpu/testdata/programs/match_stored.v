struct Ho {
	s Su
}

struct Ea {
	f bool
}

type Su = Ea | int

fn g(a Su) Su {
	return a
}

fn form_0(a Su, b Su, k int) {
	both := a is Ea && b is Ea
	println(both && a.f && b.f)
}

fn form_1(a Su, b Su, k int) {
	both := a is Ea && b is Ea
	if both { println(a.f) }
}

fn form_2(a Su, b Su, k int) {
	both := a is Ea && b is Ea
	if both && a.f { println(b.f) }
}

fn form_3(a Su, b Su, k int) {
	one := a is Ea
	if one { println(a.f) }
}

fn form_4(a Su, b Su, k int) {
	one := a is Ea
	println(one && a.f)
}

fn form_5(a Su, b Su, k int) {
	no := a !is Ea
	if no { return }
	println(a.f)
}

fn form_6(a Su, b Su, k int) {
	no := a !is Ea
	println(no || a.f)
}

fn form_7(a Su, b Su, k int) {
	one := (a is Ea)
	if one { println(a.f) }
}

fn form_8(a Su, b Su, k int) {
	one := a is Ea && k > 1
	if one { println(a.f) }
}

fn form_9(a Su, b Su, k int) {
	one := k > 0 && a is Ea
	if one { println(a.f) }
}

fn form_10(a Su, b Su, k int) {
	one := k > 0 && a is Ea
	if one && k == 2 { println(a.f) } else { println(k) }
}

fn form_11(a Su, b Su, k int) {
	one := a is Ea
	two := one && b is Ea
	if two { println(a.f) }
}

fn form_12(a Su, b Su, k int) {
	one := a is Ea
	two := one && b is Ea
	if two { println(b.f) }
}

fn form_13(a Su, b Su, k int) {
	t := if a is Ea { a } else { g(b) }
	println(t is int)
}

fn form_14(a Su, b Su, k int) {
	t := if a is Ea { a } else { b }
	println(t is int)
}

fn form_15(a Su, b Su, k int) {
	t := if a is Ea && k > 0 { a } else { g(b) }
	println(t is int)
}

fn form_16(a Su, b Su, k int) {
	one := a is Ea
	t := if one { a } else { g(b) }
	println(t is int)
}

fn form_17(a Su, b Su, k int) {
	one := a is Ea
	t := if one { a } else { b }
	println(t is int)
}

fn form_18(a Su, b Su, k int) {
	one := k > 0 && a is Ea
	t := if one { a } else { g(b) }
	println(t is int)
}

fn form_19(a Su, b Su, k int) {
	one := k > 0 && a is Ea
	t := if one { a } else { Ea{false} }
	println(t)
}

fn form_20(a Su, b Su, k int) {
	if a is Ea {
		t := a
		println(t.f)
	}
}

fn form_21(a Su, b Su, k int) {
	one := a is Ea
	if one { println(g(a) is int) }
}

fn form_23(a Su, b Su, k int) {
	t := if k > 0 { Ea{true} } else { g(b) }
	println(t is int)
}

fn form_24(a Su, b Su, k int) {
	t := if k > 0 { g(b) } else { Ea{true} }
	println(t is int)
}

fn form_25(a Su, b Su, k int) {
	t := if a is Ea { a } else { Ea{false} }
	println(t)
}

fn form_26(a Su, b Su, k int) {
	t := if a is Ea && k > 0 { a } else { Ea{false} }
	println(t)
}

fn form_27(a Su, b Su, k int) {
	t := if a is Ea { Ea{a.f} } else { g(b) }
	println(t is int)
}

fn form_28(a Su, b Su, k int) {
	t := if a is Ea {
		a
	} else if b is Ea {
		b
	} else {
		Ea{false}
	}
	println(t)
}

fn form_29(a Su, b Su, k int) {
	h := Ho{b}
	t := if h.s is Ea { h.s } else { g(a) }
	println(t is int)
}

fn form_30(a Su, b Su, k int) {
	t := if a !is int { a } else { g(b) }
	println(t is int)
}

fn form_31(a Su, b Su, k int) {
	t := if a is Ea {
		x := a
		x
	} else {
		g(b)
	}
	println(t is int)
}

fn form_32(a Su, b Su, k int) {
	t := if a is Ea {
		println('x')
		a
	} else {
		g(b)
	}
	println(t is int)
}

fn form_33(a Su, b Su, k int) {
	t := if b is int {
		g(a)
	} else if a is Ea {
		a
	} else {
		b
	}
	println(t is int)
}

fn form_34(a Su, b Su, k int) {
	mut m := g(a)
	m = if m is Ea { m } else { g(b) }
	println(m is int)
}

fn form_35(a Su, b Su, k int) {
	t := if a is Ea { a } else { b }
	println(t is int)
	println(t == b)
}

fn form_36(a Su, b Su, k int) {
	t := if k > 0 { g(b) } else { 3 }
	println(t is int)
}

fn form_37(a Su, b Su, k int) {
	t := if k > 0 { 3 } else { g(b) }
	println(t is int)
}

fn form_38(a Su, b Su, k int) {
	t := match k {
		0 { g(b) }
		else { Ea{true} }
	}
	println(t is int)
}

fn form_39(a Su, b Su, k int) {
	t := match k {
		0 { g(b) }
		else { 4 }
	}
	println(t is int)
}

fn form_40(a Su, b Su, k int) {
	t := match a {
		int { g(b) }
		Ea { a }
	}
	println(t is int)
}

fn form_41(a Su, b Su, k int) {
	println(if k > 0 { g(b) } else { Ea{true} } is int)
}

fn form_42(a Su, b Su, k int) {
	t := [if k > 0 { Ea{true} } else { g(b) }]
	println(t[0] is int)
}

fn form_43(a Su, b Su, k int) {
	t := if k > 0 {
		Ea{true}
	} else if k > 1 {
		3
	} else {
		g(b)
	}
	println(t is int)
}

fn form_44(a Su, b Su, k int) {
	t := if k > 0 {
		Ea{true}
	} else if k > 1 {
		g(b)
	} else {
		3
	}
	println(t is int)
}

fn form_45(a Su, b Su, k int) {
	t := if k > 0 {
		if k > 1 { Ea{true} } else { g(a) }
	} else {
		3
	}
	println(t is int)
}

fn form_46(a Su, b Su, k int) {
	t := if k > 0 {
		if k > 1 { Ea{true} } else { Ea{false} }
	} else {
		g(a)
	}
	println(t is int)
}

fn form_47(a Su, b Su, k int) {
	mut t := if k > 0 { Ea{true} } else { g(b) }
	t = 5
	println(t is int)
}

fn form_48(a Su, b Su, k int) {
	t := if k > 0 { Ea{true} } else { b }
	u := if k > 1 { Ea{true} } else { g(t) }
	println(t is int)
	println(u == t)
}

fn form_49(a Su, b Su, k int) {
	for t := if k > 0 { 3 } else { g(b) }; t is Ea; {
		println('x')
		break
	}
}

fn form_50(a Su, b Su, k int) {
	t := k + if k > 0 { 3 } else { 4 }
	println(t)
}

fn form_51(a Su, b Su, k int) {
	t := g(if k > 0 { Ea{false} } else { g(b) })
	println(t is int)
}

fn form_52(a Su, b Su, k int) {
	t := if k > 0 { Ea{false} } else { return }
	println(t)
}

fn form_53(a Su, b Su, k int) {
	t := if k > 0 { &a } else { &b }
	println(t is int)
}

fn main() {
	form_0(Ea{true}, Ea{false}, 2)
	form_0(Ea{false}, 1, 0)
	form_0(1, Ea{true}, 1)
	form_1(Ea{true}, Ea{false}, 2)
	form_1(Ea{false}, 1, 0)
	form_1(1, Ea{true}, 1)
	form_2(Ea{true}, Ea{false}, 2)
	form_2(Ea{false}, 1, 0)
	form_2(1, Ea{true}, 1)
	form_3(Ea{true}, Ea{false}, 2)
	form_3(Ea{false}, 1, 0)
	form_3(1, Ea{true}, 1)
	form_4(Ea{true}, Ea{false}, 2)
	form_4(Ea{false}, 1, 0)
	form_4(1, Ea{true}, 1)
	form_5(Ea{true}, Ea{false}, 2)
	form_5(Ea{false}, 1, 0)
	form_5(1, Ea{true}, 1)
	form_6(Ea{true}, Ea{false}, 2)
	form_6(Ea{false}, 1, 0)
	form_6(1, Ea{true}, 1)
	form_7(Ea{true}, Ea{false}, 2)
	form_7(Ea{false}, 1, 0)
	form_7(1, Ea{true}, 1)
	form_8(Ea{true}, Ea{false}, 2)
	form_8(Ea{false}, 1, 0)
	form_8(1, Ea{true}, 1)
	form_9(Ea{true}, Ea{false}, 2)
	form_9(Ea{false}, 1, 0)
	form_9(1, Ea{true}, 1)
	form_10(Ea{true}, Ea{false}, 2)
	form_10(Ea{false}, 1, 0)
	form_10(1, Ea{true}, 1)
	form_11(Ea{true}, Ea{false}, 2)
	form_11(Ea{false}, 1, 0)
	form_11(1, Ea{true}, 1)
	form_12(Ea{true}, Ea{false}, 2)
	form_12(Ea{false}, 1, 0)
	form_12(1, Ea{true}, 1)
	form_13(Ea{true}, Ea{false}, 2)
	form_13(Ea{false}, 1, 0)
	form_13(1, Ea{true}, 1)
	form_14(Ea{true}, Ea{false}, 2)
	form_14(Ea{false}, 1, 0)
	form_14(1, Ea{true}, 1)
	form_15(Ea{true}, Ea{false}, 2)
	form_15(Ea{false}, 1, 0)
	form_15(1, Ea{true}, 1)
	form_16(Ea{true}, Ea{false}, 2)
	form_16(Ea{false}, 1, 0)
	form_16(1, Ea{true}, 1)
	form_17(Ea{true}, Ea{false}, 2)
	form_17(Ea{false}, 1, 0)
	form_17(1, Ea{true}, 1)
	form_18(Ea{true}, Ea{false}, 2)
	form_18(Ea{false}, 1, 0)
	form_18(1, Ea{true}, 1)
	form_19(Ea{true}, Ea{false}, 2)
	form_19(Ea{false}, 1, 0)
	form_19(1, Ea{true}, 1)
	form_20(Ea{true}, Ea{false}, 2)
	form_20(Ea{false}, 1, 0)
	form_20(1, Ea{true}, 1)
	form_21(Ea{true}, Ea{false}, 2)
	form_21(Ea{false}, 1, 0)
	form_21(1, Ea{true}, 1)
	form_23(Ea{true}, Ea{false}, 2)
	form_23(Ea{false}, 1, 0)
	form_23(1, Ea{true}, 1)
	form_24(Ea{true}, Ea{false}, 2)
	form_24(Ea{false}, 1, 0)
	form_24(1, Ea{true}, 1)
	form_25(Ea{true}, Ea{false}, 2)
	form_25(Ea{false}, 1, 0)
	form_25(1, Ea{true}, 1)
	form_26(Ea{true}, Ea{false}, 2)
	form_26(Ea{false}, 1, 0)
	form_26(1, Ea{true}, 1)
	form_27(Ea{true}, Ea{false}, 2)
	form_27(Ea{false}, 1, 0)
	form_27(1, Ea{true}, 1)
	form_28(Ea{true}, Ea{false}, 2)
	form_28(Ea{false}, 1, 0)
	form_28(1, Ea{true}, 1)
	form_29(Ea{true}, Ea{false}, 2)
	form_29(Ea{false}, 1, 0)
	form_29(1, Ea{true}, 1)
	form_30(Ea{true}, Ea{false}, 2)
	form_30(Ea{false}, 1, 0)
	form_30(1, Ea{true}, 1)
	form_31(Ea{true}, Ea{false}, 2)
	form_31(Ea{false}, 1, 0)
	form_31(1, Ea{true}, 1)
	form_32(Ea{true}, Ea{false}, 2)
	form_32(Ea{false}, 1, 0)
	form_32(1, Ea{true}, 1)
	form_33(Ea{true}, Ea{false}, 2)
	form_33(Ea{false}, 1, 0)
	form_33(1, Ea{true}, 1)
	form_34(Ea{true}, Ea{false}, 2)
	form_34(Ea{false}, 1, 0)
	form_34(1, Ea{true}, 1)
	form_35(Ea{true}, Ea{false}, 2)
	form_35(Ea{false}, 1, 0)
	form_35(1, Ea{true}, 1)
	form_36(Ea{true}, Ea{false}, 2)
	form_36(Ea{false}, 1, 0)
	form_36(1, Ea{true}, 1)
	form_37(Ea{true}, Ea{false}, 2)
	form_37(Ea{false}, 1, 0)
	form_37(1, Ea{true}, 1)
	form_38(Ea{true}, Ea{false}, 2)
	form_38(Ea{false}, 1, 0)
	form_38(1, Ea{true}, 1)
	form_39(Ea{true}, Ea{false}, 2)
	form_39(Ea{false}, 1, 0)
	form_39(1, Ea{true}, 1)
	form_40(Ea{true}, Ea{false}, 2)
	form_40(Ea{false}, 1, 0)
	form_40(1, Ea{true}, 1)
	form_41(Ea{true}, Ea{false}, 2)
	form_41(Ea{false}, 1, 0)
	form_41(1, Ea{true}, 1)
	form_42(Ea{true}, Ea{false}, 2)
	form_42(Ea{false}, 1, 0)
	form_42(1, Ea{true}, 1)
	form_43(Ea{true}, Ea{false}, 2)
	form_43(Ea{false}, 1, 0)
	form_43(1, Ea{true}, 1)
	form_44(Ea{true}, Ea{false}, 2)
	form_44(Ea{false}, 1, 0)
	form_44(1, Ea{true}, 1)
	form_45(Ea{true}, Ea{false}, 2)
	form_45(Ea{false}, 1, 0)
	form_45(1, Ea{true}, 1)
	form_46(Ea{true}, Ea{false}, 2)
	form_46(Ea{false}, 1, 0)
	form_46(1, Ea{true}, 1)
	form_47(Ea{true}, Ea{false}, 2)
	form_47(Ea{false}, 1, 0)
	form_47(1, Ea{true}, 1)
	form_48(Ea{true}, Ea{false}, 2)
	form_48(Ea{false}, 1, 0)
	form_48(1, Ea{true}, 1)
	form_49(Ea{true}, Ea{false}, 2)
	form_49(Ea{false}, 1, 0)
	form_49(1, Ea{true}, 1)
	form_50(Ea{true}, Ea{false}, 2)
	form_50(Ea{false}, 1, 0)
	form_50(1, Ea{true}, 1)
	form_51(Ea{true}, Ea{false}, 2)
	form_51(Ea{false}, 1, 0)
	form_51(1, Ea{true}, 1)
	form_52(Ea{true}, Ea{false}, 2)
	form_52(Ea{false}, 1, 0)
	form_52(1, Ea{true}, 1)
	form_53(Ea{true}, Ea{false}, 2)
	form_53(Ea{false}, 1, 0)
	form_53(1, Ea{true}, 1)
}
