type Expr = fn() int | fn(int) int

fn id(n int) int {
	return n
}

fn func() Expr {
	return id
}

fn test_sumtype_with_fntype() {
	f := func()

	f1 := f as fn (int) int
	println(123)
	assert f1(123) == 123

	if f is fn (int) int {
		ret := f(123)
		println(ret)
		assert ret == 123
	}

	match f {
		fn(int) int {
			ret := f(321)
			println(ret)
			assert ret == 321
		}
		else {}
	}
}

struct None {}

type Myfn = fn (int) int

type Myfnfact = fn () Myfn

type Maybefnfact = Myfnfact | None

// Myfn
fn abc(i int) int {
	return i
}

fn run(mmff Maybefnfact) string {
	match mmff {
		Myfnfact { return 'yes fn' }
		None { return 'None fn' }
	}
}

fn test_sumtype_with_alias_fntype() {
	// create Myfn
	myfnfact := fn () Myfn {
		return abc
	}
	r1 := myfnfact()(1)
	println(r1)
	assert r1 == 1

	r2 := run(None{})
	println(r2)
	assert r2 == 'None fn'

	r3 := run(myfnfact)
	println(r3)
	assert r3 == 'yes fn'
}
