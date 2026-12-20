// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// A local sum type value from a call that returns `!Sum` (`e := make(1)!`) is
// freed, as it is with `or { }`.
__global freed_sum int

struct Test {
	a int
}

fn (t &Test) free() {
	unsafe {
		freed_sum += t.a
	}
}

struct Other {
	x int
}

type Value = Other | Test

fn make(a int) !Value {
	if a < 0 {
		return error('negative')
	}
	return Value(Test{a})
}

fn run() ! {
	e := make(1)!
	if e is Test {
		assert e.a == 1
	}
	f := make(10)!
	assert f is Test
}

fn test_sum_result_local() {
	unsafe {
		freed_sum = 0
	}
	run()!
	assert unsafe { freed_sum } == 11
}

struct Term {
	s string
}

type Expr = Other | Term

fn make_expr(n int) !Expr {
	return Expr(Term{'c${n}'})
}

fn ident_expr(e Expr) !Expr {
	return e
}

fn ident_expr_opt(e Expr) ?Expr {
	return e
}

fn term_text_ptr(e Expr) voidptr {
	if e is Term {
		return e.s.str
	}
	return unsafe { nil }
}

// A `!`/`?` call that returns its argument gives the unwrapped local its own copy,
// as a plain call does: both the argument and the local are freed.
fn run_ident() ! {
	x := make_expr(3)!
	px := term_text_ptr(x)
	y := ident_expr(x)!
	py := term_text_ptr(y)
	assert py != px
	z := ident_expr(y) or { return err }
	pz := term_text_ptr(z)
	assert pz != py
	w := ident_expr_opt(z) or { return error('none') }
	assert term_text_ptr(w) != pz
	if w is Term {
		assert w.s == 'c3'
	} else {
		assert false
	}
}

fn test_sum_result_returning_argument() {
	run_ident()!
}

fn make_term(n int) !Term {
	return Term{'t${n}'}
}

fn ident_term(t Term) !Term {
	return t
}

fn run_ident_struct() ! {
	a := make_term(1)!
	pa := a.s.str
	b := ident_term(a)!
	pb := b.s.str
	assert pb != pa
	c := ident_term(b) or { return err }
	assert c.s.str != pb
	assert c.s == 't1'
}

fn test_struct_result_returning_argument() {
	run_ident_struct()!
}
