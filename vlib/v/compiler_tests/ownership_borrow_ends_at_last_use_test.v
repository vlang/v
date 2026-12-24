// Regression tests for https://github.com/vlang/v/issues/32455 : a borrow held by a local
// lasts until the local's last use, not the end of its scope. The plain struct borrow was
// already accepted before; the field and method reads, the mutable smartcast reference and
// the borrower declared in a loop are what ownership_loan_ends_before now also accepts.
import arrays.parallel
import os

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
	mut jobs := []thread os.Result{}
	for flags in borrow_last_use_flags {
		jobs << spawn os.exec([@VEXE, '-nocache', ...flags.split(' '), source])
	}
	return jobs.wait()
}

fn check_rejected_borrows(cases map[string]string, borrower string) {
	names := cases.keys()
	// Two fixtures at a time, each checked in both compiler modes.
	results := parallel.amap(names, fn [cases] (name string) []os.Result {
		body := cases[name]
		return borrow_last_use_check(name, borrow_last_use_types +
			'\nfn start(mut conn Conn) {\n${body}\n}\n')
	}, workers: 2)
	for i, outputs in results {
		name := names[i]
		for out in outputs {
			assert out.exit_code != 0, '${name}: ${out.output}'
			assert out.output.contains('because `conn` is borrowed by `${borrower}`'), '${name}: ${out.output}'
		}
	}
}

fn test_a_struct_borrow_ends_after_its_last_use() {
	for out in borrow_last_use_check('struct', borrow_last_use_types + '
fn start(mut conn Conn) {
	s := Stmt{
		c: &conn
	}
	s.run()
	conn.in_work = false
}
') {
		assert out.exit_code == 0, out.output
	}
}

fn test_a_value_read_through_a_method_or_field_ends_the_borrow() {
	for out in borrow_last_use_check('value_read', borrow_last_use_types + '
fn start(mut conn Conn) {
	s := Stmt{
		c: &conn
	}
	n := s.c.name
	l := s.label(2)
	conn.in_work = false
	println(n + l)
}
') {
		assert out.exit_code == 0, out.output
	}
}

fn test_a_smartcast_reference_ends_after_its_last_use() {
	for out in borrow_last_use_check('smartcast', 'struct A {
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

fn main() {
	mut plan := Plan{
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
	}
}
') {
		assert out.exit_code == 0, out.output
	}
}

fn test_a_borrow_declared_in_a_loop_ends_each_iteration() {
	for out in borrow_last_use_check('loop_decl', borrow_last_use_types + '
fn start(mut conn Conn) {
	for _ in 0 .. 2 {
		s := Stmt{
			c: &conn
		}
		s.run()
		conn.in_work = false
	}
}
') {
		assert out.exit_code == 0, out.output
	}
}

fn test_a_borrow_still_used_later_is_rejected() {
	cases := {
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
	check_rejected_borrows(cases, 's.c')
}

fn test_a_mutable_borrow_ends_after_its_last_use() {
	for out in borrow_last_use_check('mut_read', borrow_last_use_types + '
fn start(mut conn Conn) {
	mut p := &conn
	println(p.name)
	conn.in_work = true
}
') {
		assert out.exit_code == 0, out.output
	}
	cases := {
		'mut_later': '	mut p := &conn
	conn.in_work = true
	p.in_work = false'
		'mut_loop':  '	mut p := &conn
	for _ in 0 .. 2 {
		println(p.name)
		conn.in_work = true
	}'
	}
	check_rejected_borrows(cases, 'p')
}
