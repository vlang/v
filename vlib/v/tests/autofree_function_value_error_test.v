import os

// These functions return their parameter or fail. If they fail, no result contains the argument, so
// the caller must free it.
const autofree_function_value_error_source = "struct MyError {
	Error
	text string
}

fn (e MyError) msg() string {
	return e.text
}

type Check = fn (int) !int

fn check(i int) !int {
	if i > 1 {
		return MyError{
			text: 'bad \${i}'
		}
	}
	return i
}

fn param(f Check, i int) int {
	return f(i) or { -1 }
}

fn pointer(i int) !int {
	if i > 2 {
		return &MyError{
			text: 'pointer \${i}'
		}
	}
	return check(i)!
}

fn local(i int) int {
	f := check
	return f(i) or { -1 }
}

fn chosen(i int) int {
	f := if i % 2 == 0 { check } else { pointer }
	return f(i) or { -1 }
}

struct Expr {
	eval_fn fn (&Expr, int) !int = eval_check
	n       int
}

fn eval_check(e &Expr, i int) !int {
	return check(i + e.n)
}

fn eval_nested(e &Expr, i int) !int {
	if i > 5 {
		return e.eval(i - 1)!
	}
	return eval_check(e, i)!
}

fn (e &Expr) eval(i int) !int {
	return e.eval_fn(e, i)
}

fn field(e &Expr, i int) ?int {
	return e.eval(i) or { return none }
}

fn from_map(m map[string]Check, i int) !int {
	if f := m['a'] {
		return f(i)!
	}
	return 0
}

fn pick() Check {
	return pointer
}

fn curried(i int) !int {
	return pick()(i)!
}

fn passed_on(f Check, i int) !int {
	return f(i) or {
		if err.code() == 7 {
			return 7
		}
		return err
	}
}

interface Checker {
	verify(i int) !int
}

struct Plus {
	n int
}

fn (p &Plus) verify(i int) !int {
	return check(i + p.n)
}

fn method(c Checker, i int) int {
	return c.verify(i) or { -1 }
}

fn run(m map[string]Check, c Checker, captured Check, one &Expr, two &Expr) int {
	mut total := 0
	for i in 0 .. 5 {
		total += local(i) + chosen(i) + param(check, i) + param(pointer, i)
		total += param(captured, i) + param(|x| check(x + 1), i) + method(c, i)
		total += field(one, i) or { -1 }
		total += field(two, i) or { -1 }
		total += from_map(m, i) or { -1 }
		total += curried(i) or { -1 }
		total += passed_on(check, i) or { -1 }
	}
	return total
}

fn main() {
	m := {
		'a': Check(check)
	}
	n := 1
	captured := fn [n] (i int) !int {
		return check(i + n)
	}
	plus := &Plus{1}
	c := Checker(plus)
	one := &Expr{
		n: 1
	}
	two := &Expr{
		eval_fn: eval_nested
	}
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run(m, c, captured, one, two)
	}
	eprintln('END')
	assert total == -84
	println('ok')
}
"

const autofree_function_value_stored_error_source = "struct MyError {
	Error
	text string
}

fn (e MyError) msg() string {
	return e.text
}

type Check = fn (int) !int

fn check(i int) !int {
	if i > 1 {
		return MyError{
			text: 'bad \${i}'
		}
	}
	return i
}

fn param(f Check, i int) int {
	return f(i) or { -1 }
}

struct Store {
	err IError
}

fn (s &Store) stored(i int) !int {
	if i > 1 {
		return s.err
	}
	return i
}

struct Node {
	store &Store
	f     fn (&Node, int) !int = one
}

fn one(n &Node, i int) !int {
	if i > 1 {
		return two(n, i)
	}
	return i
}

fn two(n &Node, i int) !int {
	if i > 2 {
		return n.store.err
	}
	return n.f(n, i - 1)
}

fn (n &Node) run(i int) !int {
	return n.f(n, i)
}

const constant_error = &MyError{
	text: 'constant'
}

fn constant(i int) !int {
	if i > 1 {
		return constant_error
	}
	return i
}

fn generic[T](e T, i int) !int {
	if i > 1 {
		return e
	}
	return i
}

fn with_error(f fn (IError, int) !int, e IError, i int) int {
	return f(e, i) or { -1 }
}

struct Log {
mut:
	errs []IError
}

fn logged(mut l Log, f Check, i int) int {
	return f(i) or {
		l.errs << err
		-1
	}
}

fn returned(mut l Log, f Check, i int) !int {
	return f(i) or {
		l.errs << err
		return err
	}
}

fn main() {
	s := &Store{MyError{
		text: 'kept \${1}'
	}}
	n := &Node{
		store: s
	}
	stored := s.err
	captured := fn [stored] (i int) !int {
		if i > 1 {
			return stored
		}
		return i
	}
	list := [Check(check), captured, s.stored]
	mut l := Log{}
	mut total := 0
	for _ in 0 .. 3 {
		for i in 0 .. 5 {
			for f in list {
				total += param(f, i)
			}
			total += param(|x| s.stored(x), i) + param(constant, i)
			total += n.run(i) or { -1 }
			total += with_error(generic[IError], s.err, i)
			total += logged(mut l, check, i)
			total += returned(mut l, check, i) or { -1 }
		}
	}
	assert total == -48
	assert s.err.msg() == 'kept 1'
	assert stored.msg() == 'kept 1'
	assert constant_error.msg() == 'constant'
	assert l.errs.len == 18
	for i, e in l.errs {
		assert e.msg() == 'bad \${2 + i / 2 % 3}'
	}
	println('ok')
}
"

fn test_autofree_frees_the_error_of_a_function_value() {
	root := os.join_path(os.vtmp_dir(), 'autofree_function_value_error_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_function_value_error_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN').all_before('END').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}

// A function value can return an error that something else keeps, or the caller can keep it.
fn test_autofree_keeps_a_stored_error_of_a_function_value() {
	root := os.join_path(os.vtmp_dir(), 'autofree_function_value_stored_error_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_function_value_stored_error_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.trim_space().ends_with('ok'), '${jobs}: ${out.output}'
	}
}
