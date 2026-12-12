module main

interface ISomeStruct {
	something string
}

struct SomeStruct {
	something string
}

fn test(s &ISomeStruct) {
	assert '${s}' == '&nil'
	if s == unsafe { nil } {
		assert true
	} else {
		assert false
	}
}

fn test_nil_interface_argument() {
	y := unsafe { nil }
	test(y)
	test(unsafe { nil })
}

pub struct Expr1 {}

pub struct Expr2 {}

pub type Expr = Expr1 | Expr2

pub struct Gen {
}

fn (mut g Gen) foo(mut expr Expr1) string {
	return '${expr}'
}

pub fn (mut g Gen) bar(mut expr Expr) string {
	return match mut expr {
		Expr1 { g.foo(mut &expr) }
		Expr2 { '' }
	}
}

fn test_fn_mut_arg_of_sumtype_ref() {
	mut expr := &Expr(Expr1{})
	mut g := Gen{}
	ret := g.bar(mut expr)
	println(ret)
	assert ret == 'Expr1{}'
}
