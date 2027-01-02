struct R {
mut:
	a int
}

struct W {
	a int
}

type Type = W | int | string

struct H {
mut:
	v Type
	r R
	l []R
}

fn val(t Type) string {
	return match t {
		W { 'W' + t.a.str() }
		int { 'i' + t.str() }
		string { t }
	}
}

fn rv(r R) int { return r.a }

const shared_r = R{ a: 50 }

struct M {
	z int
}

fn (m M) tv(t Type) string { return val(t) }

fn (m M) rv(r R) int { return r.a }

fn (mut m M) rvm(r R, n int) int { return r.a + n }

fn mk() &R { return &R{ a: 6 } }

fn two() (&R, int) { return &R{ a: 61 }, 2 }

fn opt(f bool) ?&R {
	if f { return &R{ a: 62 } }
	return none
}

fn t0() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	x = k
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t1() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	x = e
	e.a = 9
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t2() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	x = e
	x.a = 9
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t3() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	x = &R{ a: 5 }
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t5() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	x = &h.r
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t8() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	x = k
	h.r = x
	x.a = 8
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t10() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	h.r = e
	e.a = 9
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t12() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	h.v = t
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t14() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	ar[0] = k
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t15() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	ar[1] = e
	e.a = 9
	println(ar[1].a)
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t16() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	ar << k
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t17() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	ar << e
	e.a = 9
	println(ar[2].a)
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t20() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	h.l << k
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t22() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	mm['a'] = k
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t24() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	mm['a'] = mk()
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t26() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	ts << t
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t27() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	h = H{ v: t }
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t30() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	h = H{ r: mk() }
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t31() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	h = H{ r: &R{ a: 5 } }
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t32() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	h = H{ v: t, r: k }
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t35() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	h = H{ ...h, r: k }
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t37() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	h = &H{ r: k }
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t40() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	x, h.r = e, x
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t41() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	x = if b == 1 { k } else { e }
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t42() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	x = opt(true) or { k }
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t43() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	x = opt(true) or { return }
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t45() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	y := opt(true) or { k }
	x = y
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t46() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	if y := opt(true) { x = y }
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t47() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	for r in [k, e] { x = r }
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t49() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	println(m.rv(k))
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t53() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	println(m.rvm(k, 2))
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t63() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	println(val(&Type(4)))
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t65() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	z := Type(*t)
	println(val(z))
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t67() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	mut z := R{}
	z = k
	z.a++
	println(z.a)
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t70() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	ar.prepend(*k)
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t72() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	println(k in ar)
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t78() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	println(k == e)
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t79() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	println(*k == *e)
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t80() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	println(x != k)
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn t81() {
	k := &R{ a: 2 }
	mut e := &R{ a: 3 }
	t := &Type(4)
	mut x := R{}
	mut h := H{ v: Type(1) }
	mut ar := [R{}, R{}]
	mut ts := [Type(7)]
	mut mm := map[string]R{}
	mut m := M{}
	b := 1
	e = k
	println(h.r.a)
	println(val(h.v))
	println(x.a)
	println(e.a)
	println(ar.len)
	println(ar[0].a)
	println(h.l.len)
	println(b + m.z)
	println(val(ts[0]))
	println(k.a)
	println(mm.len)
}

fn main() {
	t0()
	t1()
	t2()
	t3()
	t5()
	t8()
	t10()
	t12()
	t14()
	t15()
	t16()
	t17()
	t20()
	t22()
	t24()
	t26()
	t27()
	t30()
	t31()
	t32()
	t35()
	t37()
	t40()
	t41()
	t42()
	t43()
	t45()
	t46()
	t47()
	t49()
	t53()
	t63()
	t65()
	t67()
	t70()
	t72()
	t78()
	t79()
	t80()
	t81()
}
