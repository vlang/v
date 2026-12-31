// Regression tests for https://github.com/vlang/v/issues/32455 : a borrow held by a local
// lasts until the local's last use, not the end of its scope. The plain struct borrow was
// already accepted before; the field and method reads, the mutable smartcast reference and
// the borrower declared in a loop are what ownership_loan_ends_before now also accepts.
import os
import sync

const borrow_last_use_flags = ['-autofree -check', '-ownership -d ownership -check']

const borrow_last_use_types = 'struct Conn {
mut:
	name    string
	in_work bool
}

struct Stmt {
	c &Conn
}

fn (s Stmt) run() {
	println(s.c.name)
}

fn (s Stmt) label(n int) string {
	return s.c.name.repeat(n)
}

fn (s Stmt) get_conn() &Conn {
	return s.c
}

struct Keeper {
mut:
	c &Conn = unsafe { nil }
}

fn (s Stmt) stash(mut k Keeper) {
	k.c = s.c
}

fn (s Stmt) stash_ref(k &Keeper) {
	unsafe {
		k.c = s.c
	}
}

fn keep(mut k Keeper, c &Conn) {
	k.c = c
}

fn (s Stmt) stash_count(mut k Keeper) int {
	k.c = s.c
	return 1
}

fn (s Stmt) wrap() Stmt {
	return s
}

fn (s Stmt) self_label() string {
	return s.self_label()
}

fn main() {
	mut conn := Conn{}
	start(mut conn)
}
'

fn borrow_last_use_check(name string, code string) []os.Result {
	root := os.join_path(os.vtmp_dir(), 'ownership_borrow_last_use_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, code) or { panic(err) }
	return check_borrow_modes(source)
}

fn check_borrow_modes(source string) []os.Result {
	mut jobs := []thread os.Result{}
	for flags in borrow_last_use_flags {
		jobs << spawn os.exec([@VEXE, '-nocache', ...flags.split(' '), source])
	}
	return jobs.wait()
}

fn check_borrow_cases(group string, cases map[string]string) ![]os.Result {
	root := os.join_path(os.vtmp_dir(), 'ownership_borrow_last_use_${group}_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut calls := []string{}
	for name, body in cases {
		file := os.join_path(root, 'borrow_${name}.v')
		if name == 'smartcast' {
			// The smartcast case borrows from a local Plan.
			os.write_file(file, 'module main\n\n${smartcast_types}\nfn borrow_smartcast() {\n${body}\n}\n')!
			calls << '\tborrow_smartcast()'
			continue
		}
		os.write_file(file, 'module main\n\nfn borrow_${name}(mut conn Conn) {\n${body}\n}\n')!
		calls << '\tborrow_${name}(mut conn)'
	}
	os.write_file(os.join_path(root, 'main.v'), borrow_last_use_types +
		'\nfn start(mut conn Conn) {\n${calls.join('\n')}\n}\n')!
	return check_borrow_modes(root)
}

const smartcast_types = 'struct A {
	x int
}

struct B {
	y int
}

type Op = A | B

struct Plan {
mut:
	operations []Op
}
'

const accepted_borrows = {
	'struct':     '	s := Stmt{
		c: &conn
	}
	s.run()
	conn.in_work = false'
	'value_read': '	s := Stmt{
		c: &conn
	}
	n := s.c.name
	l := s.label(2)
	conn.in_work = false
	println(n + l)'
	'smartcast':  '	mut plan := Plan{
		operations: [Op(A{1})]
	}
	mut operation := &plan.operations[0]
	if mut operation is A {
		println(operation.x)
	}
	plan.operations[0] = B{2}
	mut again := &plan.operations[0]
	if mut again is B {
		println(again.y)
	}'
	'loop_decl':  '	for _ in 0 .. 2 {
		s := Stmt{
			c: &conn
		}
		s.run()
		conn.in_work = false
	}'
	'mut_read':   '	mut p := &conn
	println(p.name)
	conn.in_work = true'
}

const accepted_borrow_checks = sync.new_lazy_lock[[]os.Result](fn () []os.Result {
	return check_borrow_cases('accepted', accepted_borrows) or { panic(err) }
})

fn check_single_borrow(name string, body string) []os.Result {
	if name == 'smartcast' {
		return borrow_last_use_check(name, '${smartcast_types}\nfn main() {\n${body}\n}\n')
	}
	code := borrow_last_use_types + '\nfn start(mut conn Conn) {\n${body}\n}\n'
	return borrow_last_use_check(name, code)
}

fn check_accepted_borrow(name string) {
	body := accepted_borrows[name] or { panic('unknown borrow case: ${name}') }
	mut checks := accepted_borrow_checks
	mut single := []os.Result{}
	for i, out in checks.get() {
		// A diagnostic in another file can prevent this case from being checked.
		// Retry it alone, but keep errors from this file or the compiler itself.
		if out.exit_code != 0 && !out.output.contains('borrow_${name}.v:')
			&& accepted_borrows.keys().any(out.output.contains('borrow_${it}.v:')) {
			if single.len == 0 {
				single = check_single_borrow(name, body)
			}
			assert single[i].exit_code == 0, single[i].output
			continue
		}
		assert out.exit_code == 0, out.output
	}
}

const rejected_borrow_checks = sync.new_lazy_lock[[]os.Result](fn () []os.Result {
	mut cases := rejected_field_borrows.clone()
	for name, body in rejected_mutable_borrows {
		cases[name] = body
	}
	return check_borrow_cases('rejected', cases) or { panic(err) }
})

fn check_rejected_borrows(cases map[string]string, borrower string) {
	expected := 'because `conn` is borrowed by `${borrower}`'
	// Custom flags can limit the number of diagnostics per compilation.
	if os.getenv('VFLAGS').trim_space() !in ['', '-gc none'] {
		for name, body in cases {
			for out in check_single_borrow(name, body) {
				assert out.exit_code != 0, '${name}: ${out.output}'
				assert out.output.contains(expected), '${name}: ${out.output}'
			}
		}
		return
	}
	mut checks := rejected_borrow_checks
	for i, out in checks.get() {
		flags := borrow_last_use_flags[i]
		assert out.exit_code != 0, '${flags}: ${out.output}'
		// Match the borrower and source file on the same diagnostic line.
		errors := out.output.split_into_lines().filter(it.contains(expected))
		for name, _ in cases {
			assert errors.any(it.contains('borrow_${name}.v:')), '${flags} ${name}: ${out.output}'
		}
	}
}

fn test_a_struct_borrow_ends_after_its_last_use() {
	check_accepted_borrow('struct')
}

fn test_a_value_read_through_a_method_or_field_ends_the_borrow() {
	check_accepted_borrow('value_read')
}

fn test_a_smartcast_reference_ends_after_its_last_use() {
	check_accepted_borrow('smartcast')
}

fn test_a_borrow_declared_in_a_loop_ends_each_iteration() {
	check_accepted_borrow('loop_decl')
}

const rejected_field_borrows = {
	'later':               '	s := Stmt{
		c: &conn
	}
	conn.in_work = false
	s.run()'
	'loop':                '	s := Stmt{
		c: &conn
	}
	for _ in 0 .. 2 {
		s.run()
		conn.in_work = false
	}'
	'defer':               '	s := Stmt{
		c: &conn
	}
	defer {
		s.run()
	}
	conn.in_work = false'
	'closure':             '	s := Stmt{
		c: &conn
	}
	f := fn [s] () {
		s.run()
	}
	conn.in_work = false
	f()'
	'copy':                '	s := Stmt{
		c: &conn
	}
	t := s
	conn.in_work = false
	t.run()'
	'same_stmt':           '	s := Stmt{
		c: &conn
	}
	conn.name = s.c.name'
	'method_returns_ref':  '	s := Stmt{
		c: &conn
	}
	p := s.get_conn()
	conn.in_work = false
	println(p.name)'
	'method_stores_mut':   '	mut k := Keeper{}
	s := Stmt{
		c: &conn
	}
	s.stash(mut k)
	conn.in_work = false
	println(k.c.name)'
	'method_stores_ref':   '	k := Keeper{}
	s := Stmt{
		c: &conn
	}
	s.stash_ref(&k)
	conn.in_work = false
	println(k.c.name)'
	'field_ref_to_fn':     '	mut k := Keeper{}
	s := Stmt{
		c: &conn
	}
	keep(mut k, s.c)
	conn.in_work = false
	println(k.c.name)'
	'field_ref_to_local':  '	s := Stmt{
		c: &conn
	}
	p := s.c
	conn.in_work = false
	println(p.name)'
	'method_body_stores':  '	mut k := Keeper{}
	s := Stmt{
		c: &conn
	}
	n := s.stash_count(mut k)
	conn.in_work = false
	println(k.c.name)
	println(n)'
	'method_returns_copy': '	s := Stmt{
		c: &conn
	}
	t := s.wrap()
	conn.in_work = false
	println(t.c.name)'
	'recursive_method':    '	s := Stmt{
		c: &conn
	}
	l := s.self_label()
	conn.in_work = false
	println(l)'
	'loop_later':          '	for _ in 0 .. 2 {
		s := Stmt{
			c: &conn
		}
		conn.in_work = false
		println(s.c.name)
	}'
}

const rejected_mutable_borrows = {
	'mut_later': '	mut p := &conn
	conn.in_work = true
	p.in_work = false'
	'mut_loop':  '	mut p := &conn
	for _ in 0 .. 2 {
		println(p.name)
		conn.in_work = true
	}'
}

fn test_a_borrow_still_used_later_is_rejected() {
	check_rejected_borrows(rejected_field_borrows, 's.c')
}

fn test_a_mutable_borrow_ends_after_its_last_use() {
	check_accepted_borrow('mut_read')
	check_rejected_borrows(rejected_mutable_borrows, 'p')
}
