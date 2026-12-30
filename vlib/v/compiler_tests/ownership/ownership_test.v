module ownership

import arrays.parallel
import os
import v.tempname

const ownership_tests_dir = os.dir(@FILE)
const ownership_v_dir = os.dir(os.dir(ownership_tests_dir))
const ownership_vlib_dir = os.dir(ownership_v_dir)
const ownership_v_src = os.join_path(ownership_v_dir, 'v.v')
const ownership_vexe = @VEXE
const ownership_work_dir = os.join_path(os.temp_dir(), 'v3_ownership_test_${tempname.unique_token()}')
const ownership_shared_v3 = find_ownership_shared_v3()
const ownership_compiler = if ownership_shared_v3 != '' {
	ownership_shared_v3
} else {
	os.join_path(ownership_work_dir, 'compiler') + $if windows { '.exe' } $else { '' }
}

fn find_ownership_shared_v3() string {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(ownership_v_src) {
		return os.real_path(shared)
	}
	return ''
}

fn testsuite_begin() {
	os.mkdir(ownership_work_dir) or { panic(err) }
	if ownership_shared_v3 != '' {
		return
	}
	build :=
		os.exec([ownership_vexe, '-gc', 'none', '-d', 'ownership', '-path', ownership_vlib_dir,
			'-o', ownership_compiler, ownership_v_src])
	assert build.exit_code == 0, build.output
}

fn testsuite_end() {
	os.rmdir_all(ownership_work_dir) or {}
}

fn run_ownership_check(v_bin string, name string, code string) os.Result {
	return run_ownership_check_with_flags(v_bin, name, code, ['-ownership'])
}

fn run_ownership_check_with_flags(v_bin string, name string, code string, flags []string) os.Result {
	tmp_dir := os.join_path(ownership_work_dir, name)
	os.rmdir_all(tmp_dir) or {}
	os.mkdir_all(tmp_dir) or { panic(err) }
	src := os.join_path(tmp_dir, 'main.v')
	out := os.join_path(tmp_dir, 'out')
	os.write_file(src, code) or { panic(err) }
	return os.exec([v_bin, ...flags, '-b', 'c', '-o', '${out}', '${src}'])
}

fn run_autofree_check(v_bin string, name string, code string) os.Result {
	tmp_dir := os.join_path(ownership_work_dir, name)
	os.rmdir_all(tmp_dir) or {}
	os.mkdir_all(tmp_dir) or { panic(err) }
	src := os.join_path(tmp_dir, 'main.v')
	out := os.join_path(tmp_dir, 'out')
	os.write_file(src, code) or { panic(err) }
	return os.exec([v_bin, '-ownership', '-autofree', '-b', 'c', '-o', '${out}', '${src}'])
}

// run_autofree_program compiles `code` with -autofree and runs the result, so a
// regression that only appears at runtime, such as a double free, fails the test.
fn run_autofree_program(v_bin string, name string, code string) os.Result {
	tmp_dir := os.join_path(ownership_work_dir, name)
	os.rmdir_all(tmp_dir) or {}
	os.mkdir_all(tmp_dir) or { panic(err) }
	src := os.join_path(tmp_dir, 'main.v')
	out := os.join_path(tmp_dir, 'out')
	os.write_file(src, code) or { panic(err) }
	build := os.exec([v_bin, '-ownership', '-autofree', '-b', 'c', '-o', '${out}', '${src}'])
	if build.exit_code != 0 {
		return build
	}
	exe := out + $if windows { '.exe' } $else { '' }
	return os.exec([exe])
}

fn run_ownership_c_only_cases(cases []OwnershipModuleCase) []os.Result {
	return parallel.amap(cases, fn (item OwnershipModuleCase) os.Result {
		return run_ownership_check_c_only(ownership_compiler, item.name, item.source)
	}, workers: 3)
}

fn run_ownership_check_c_only(v_bin string, name string, code string) os.Result {
	tmp_dir := os.join_path(ownership_work_dir, name)
	os.rmdir_all(tmp_dir) or {}
	os.mkdir_all(tmp_dir) or { panic(err) }
	src := os.join_path(tmp_dir, 'main.v')
	out := os.join_path(tmp_dir, 'out.c')
	os.write_file(src, code) or { panic(err) }
	return os.exec([v_bin, '-ownership', '-b', 'c', '-o', '${out}', '${src}'])
}

fn run_autofree_check_c_only(v_bin string, name string, code string) os.Result {
	tmp_dir := os.join_path(ownership_work_dir, name)
	os.rmdir_all(tmp_dir) or {}
	os.mkdir_all(tmp_dir) or { panic(err) }
	src := os.join_path(tmp_dir, 'main.v')
	out := os.join_path(tmp_dir, 'out.c')
	os.write_file(src, code) or { panic(err) }
	return os.exec([v_bin, '-ownership', '-autofree', '-b', 'c', '-o', '${out}', '${src}'])
}

fn run_ownership_check_with_module(v_bin string, name string, main_code string, module_name string, module_code string) os.Result {
	tmp_dir := os.join_path(ownership_work_dir, name)
	os.rmdir_all(tmp_dir) or {}
	os.mkdir_all(tmp_dir) or { panic(err) }
	module_dir := os.join_path(tmp_dir, module_name)
	os.mkdir_all(module_dir) or { panic(err) }
	src := os.join_path(tmp_dir, 'main.v')
	mod_src := os.join_path(module_dir, '${module_name}.v')
	out := os.join_path(tmp_dir, 'out')
	os.write_file(src, main_code) or { panic(err) }
	os.write_file(mod_src, module_code) or { panic(err) }
	return os.exec([v_bin, '-ownership', '-b', 'c', '-o', '${out}', '${src}'])
}

fn test_autofree_drops_replaced_element_for_local_assoc_base() {
	v_bin := ownership_compiler
	name := 'autofree_local_assoc_base_drop'
	result := run_autofree_check(v_bin, name, '
struct Fk {
	name string
	refd string
}

fn update(mut a []Fk) {
	for k in 0 .. 5 {
		i := k % 2
		key := a[i]
		a[i] = Fk{
			...key
			refd: "x".repeat(k + 1)
		}
	}
}

fn main() {
	mut a := [Fk{"a".repeat(2), "r".repeat(2)}, Fk{"b".repeat(2), "s".repeat(2)}]
	update(mut a)
	println("\${a[0].name} \${a[0].refd} \${a[1].refd}")
}
')
	assert result.exit_code == 0, result.output
	generated := os.read_file(os.join_path(ownership_work_dir, name, 'out.c')) or {
		panic(err)
	}
	// The old element is dropped into a stabilized destination before the store.
	assert generated.contains('__drop_lvalue_index'), generated
	run := os.exec([os.join_path(ownership_work_dir, name, 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'aa xxxxx xxxx', run.output
}

fn test_ownership_build_define_is_isolated_and_mode_defines_target() {
	v_bin := ownership_compiler
	plain := run_ownership_check_with_flags(v_bin, 'build_define_not_forwarded', r'
$if ownership ? {
	$compile_error("compiler build define leaked into target")
}

fn main() {}
', [])
	assert plain.exit_code == 0, plain.output

	ownership := run_ownership_check(v_bin, 'mode_defines_target', r'
$if !ownership ? {
	$compile_error("ownership mode did not define the target option")
}

fn main() {}
')
	assert ownership.exit_code == 0, ownership.output
}

fn test_ownership_prescan_converges_for_long_acyclic_call_chains() {
	v_bin := ownership_compiler
	for reverse in [false, true] {
		mut declarations := ['struct ChainNode { name string }',
			'fn link_0(p &ChainNode) &ChainNode { return p }']
		for i in 1 .. 90 {
			declarations << 'fn link_${i}(p &ChainNode) &ChainNode { return link_${i - 1}(p) }'
		}
		if reverse {
			declarations.reverse_in_place()
		}
		declarations << 'fn main() { n := ChainNode{name: "node"}; assert link_89(&n).name == "node" }'
		result := run_ownership_check(v_bin, 'long_acyclic_chain_${reverse}',
			declarations.join('\n'))
		assert result.exit_code == 0, result.output
	}
}

// Every `!` in a chain used to resolve its whole source subtree twice, so the
// work and memory doubled per link: a 21-link chain already peaked above 1.4 GB.
// A 32-link chain must stay well below the limit.
fn test_ownership_chained_result_calls_use_linear_memory() {
	v_bin := ownership_compiler
	mut code := '@[heap]
struct Item {}

fn (item &Item) next() !&Item {
	return item
}

fn test_chain() ! {
	mut item := Item{}
	result := item.next()!'
	for _ in 1 .. 32 {
		code += '\n\t\t.next()!'
	}
	code += '\n\tassert result == &item\n}\n'
	result := run_ownership_check_with_flags(v_bin, 'chained_result_memory', code, [
		'-ownership',
		'-memory-limit',
		'384',
	])
	assert result.exit_code == 0, result.output
}

fn test_autofree_main_enum_symbols_are_namespaced() {
	v_bin := ownership_compiler
	name := 'main_enum_namespace'
	result := run_autofree_check_c_only(v_bin, name, '
enum Cursor {
	block
	beam
}

fn main() {
	println(Cursor.block)
}
')
	assert result.exit_code == 0, result.output
	c_path := os.join_path(ownership_work_dir, name, 'out.c')
	c_source := os.read_file(c_path) or { panic(err) }
	assert c_source.contains('main__Cursor__block'), c_source
	assert c_source.contains('string Cursor__autostr(main__Cursor it)'), c_source
	assert c_source.contains('} main__Cursor;'), c_source
	assert !c_source.contains('} Cursor;'), c_source
}

struct MoveDiagnosticCase {
	name       string
	source     string
	foo_source string
	expected   string
}

fn check_move_diagnostics(cases []MoveDiagnosticCase) {
	results := parallel.amap(cases, fn (item MoveDiagnosticCase) os.Result {
		if item.foo_source == '' {
			return run_ownership_check(ownership_compiler, item.name, item.source)
		}
		return run_ownership_check_with_module(ownership_compiler, item.name, item.source, 'foo', item.foo_source)
	}, workers: 4)
	for i, item in cases {
		result := results[i]
		assert result.exit_code != 0, item.name
		assert result.output.contains(item.expected), '${item.name}: ${result.output}'
	}
}

fn test_ownership_move_on_assign_and_clone_escape() {
	check_move_diagnostics([
		MoveDiagnosticCase{'user_string_receiver_moves', '
fn (s string) consume() {
	_ = s
}

fn main() {
	s := "hello".to_owned()
	s.consume()
	println(s)
}
	', '', 'use of moved value: `s`'},
		MoveDiagnosticCase{'owned_global_value_receiver', '
struct Resource implements Owned {
	id int
}

fn (r Resource) consume() {
	_ = r
}

__global g = Resource{id: 1}

fn main() {
	g.consume()
}
', '', 'cannot move owned global `g`'},
		MoveDiagnosticCase{'module_owned_return_global', '
import foo

fn main() {
	x := foo.s
	y := foo.s
	_ = x
	_ = y
}
', '
module foo

pub __global s = make_owned()

fn make_owned() string {
	return "global".to_owned()
}
', 'cannot move owned global `foo.s`'},
		MoveDiagnosticCase{'module_global_assoc_base_owned_descendant', '
import foo

fn main() {
	x := foo.copy.value
	y := foo.copy.value
	_ = x
	_ = y
}
', '
module foo

pub struct Holder {
pub:
	value string
}

pub __global base = Holder{value: "global".to_owned()}
pub __global copy = Holder{...base}
', 'cannot move owned global `foo.copy.value`'},
		MoveDiagnosticCase{'qualified_owned_global', '
import foo

fn main() {
	x := foo.g
	y := foo.g
	_ = x
	_ = y
}
', '
module foo

pub struct Resource implements Owned {
	id int
}

pub __global g = Resource{id: 1}
', 'cannot move owned global `foo.g`'},
		MoveDiagnosticCase{'aliased_qualified_owned_global', '
import foo as f

fn main() {
	x := f.g
	y := f.g
	_ = x
	_ = y
}
', '
module foo

pub struct Resource implements Owned {
	id int
}

pub __global g = Resource{id: 1}
', 'cannot move owned global `foo.g`'},
	])
}

fn test_ownership_loop_defer_and_assignment_move_rejections() {
	check_ownership_move_rejections('loop_defer_and_assignment_moves', [
		OwnershipMoveRejection{'zero_loop_preserves_owned', "
	mut s := 'hello'.to_owned()
	for false {
		s = 'literal'
	}
	t := s
	println(s)
	_ = t
", 'println(s)', 's'},
		OwnershipMoveRejection{'c_loop_post_after_body', "
	mut s := 'hello'.to_owned()
	for i := 0; i < 1; s = 'literal' {
		t := s
		println(s)
		_ = t
		break
	}
", 'println(s)', 's'},
		OwnershipMoveRejection{'empty_for_in_preserves_owned', "
	mut s := 'hello'.to_owned()
	for _ in []int{} {
		s = 'literal'
	}
	t := s
	println(s)
	_ = t
", 'println(s)', 's'},
		OwnershipMoveRejection{'compound_assign_preserves_owned', "
	mut s := 'hello'.to_owned()
	s += ' world'
	t := s
	println(s)
	_ = t
", 'println(s)', 's'},
		OwnershipMoveRejection{'compound_assign_checks_moved_lhs', "
	mut s := 'hello'.to_owned()
	t := s
	s += ' world'
	_ = t
", "s += ' world'", 's'},
		OwnershipMoveRejection{'defer_assign_does_not_clear_early', "
	mut s := 'hello'.to_owned()
	defer {
		s = 'literal'
	}
	t := s
	println(s)
	_ = t
", 'println(s)', 's'},
		OwnershipMoveRejection{'defer_read_sees_exit_state', "
	s := 'hello'.to_owned()
	defer {
		println(s)
	}
	t := s
	_ = t
", 'println(s)', 's'},
		OwnershipMoveRejection{'defer_read_on_return_path', "
	cond := true
	mut s := 'hello'.to_owned()
	defer {
		println(s)
	}
	if cond {
		t := s
		_ = t
		return
	}
	s = 'literal'
", 'println(s)', 's'},
		OwnershipMoveRejection{'function_defer_continuing_branch_is_merged', "
	cond := true
	s := 'hello'.to_owned()
	if cond {
		defer(fn) {
			println(s)
		}
	}
	t := s
	_ = t
", 'println(s)', 's'},
		OwnershipMoveRejection{'blank_assign_consumes_owned', "
	s := 'hello'.to_owned()
	_ = s
	println(s)
", 'println(s)', 's'},
		OwnershipMoveRejection{'blank_decl_consumes_owned', "
	s := 'hello'.to_owned()
	_ := s
	println(s)
", 'println(s)', 's'},
	])
}

fn test_ownership_fn_literal_uses_isolated_frame() {
	cases := [
		OwnershipModuleCase{'lambda_shadow_param_call', "
fn take(s string) {
	_ = s
}

fn keep(f fn (string)) {
	_ = f
}

fn main() {
	s := 'hello'.to_owned()
	keep(|s| take(s))
	println(s)
}
"},
		OwnershipModuleCase{'lambda_if_guard_local', "
fn take(s string) {
	_ = s
}

fn keep(f fn (int)) {
	_ = f
}

fn maybe() ?string {
	return 'inner'
}

fn main() {
	s := 'outer'.to_owned()
	keep(|_| if inner := maybe() {
		take(inner)
	})
	println(s)
}
"},
		OwnershipModuleCase{'lambda_match_branch_local', "
fn keep(f fn ()) {
	_ = f
}

fn main() {
	s := 'outer'.to_owned()
	keep(|| {
		match 0 {
			0 {
				inner := 'inner'.to_owned()
				println(inner)
			}
			else {}
		}
	})
	println(s)
}
"},
	]
	check_ownership_c_only_acceptances('isolated_fn_literal_frames', cases)
}

fn check_ownership_c_only_acceptances(name string, cases []OwnershipModuleCase) {
	root := os.join_path(ownership_work_dir, name)
	main_path := write_ownership_module_cases(root, cases)
	result := os.exec([ownership_compiler, '-ownership', '-b', 'c', '-o', os.join_path(root, 'out.c'),
		main_path])
	assert result.exit_code == 0, result.output
}

// #34039: the upstream generic anon fn test must also build under -ownership.
// It combines a generic registry, $for field reflection, a generic callback
// captured in a struct and an `or` branch holding a reflected type local.
fn test_ownership_generic_anon_fn_inside_generic_fn() {
	v_bin := ownership_compiler
	source_path := os.join_path(ownership_vlib_dir, 'v', 'tests', 'generics',
		'generic_anon_fn_inside_generic_fn_test.v')
	source := os.read_file(source_path) or { panic(err) }
	// run_ownership_check writes the program as main.v, so the upstream
	// `test_main` entry point becomes `main`.
	result := run_ownership_check(v_bin, 'generic_anon_fn_inside_generic_fn',
		source.replace_once('fn test_main()', 'fn main()'))
	assert result.exit_code == 0, result.output
}

// #34040: an imported generic default value instantiated with a concrete
// single-letter type must keep its array identity under -ownership.
fn test_ownership_generic_json_single_letter_type() {
	v_bin := ownership_compiler
	source_path := os.join_path(ownership_vlib_dir, 'v', 'tests', 'generics',
		'generic_json2_single_letter_type_test.v')
	source := os.read_file(source_path) or { panic(err) }
	result := run_ownership_check(v_bin, 'generic_json2_single_letter_type', source +
		'
fn main() {
	test_imported_generics_keep_concrete_single_letter_type_arguments()
	test_generic_parameter_shadows_concrete_single_letter_type_in_forwarded_calls()
}
')
	assert result.exit_code == 0, result.output
}

fn test_ownership_closure_capture_map_read_keeps_entry() {
	v_bin := ownership_compiler
	name := 'closure_capture_map_read'
	code := "
fn from_map() {
	values := map[string]string{'a': 'one'}
	handler := fn [values] () string {
		return values['a'] or { '' }
	}
	assert handler() == 'one'
	assert handler() == 'one'
}

fn from_map_of_arrays() {
	values := map[string][]string{'a': ['one']}
	handler := fn [values] () []string {
		return values['a'] or { [] }
	}
	assert handler() == ['one']
	assert handler() == ['one']
}

struct Holder {
	values map[string]string
}

fn from_struct_field() {
	holder := Holder{values: {'a': 'one'}}
	handler := fn [holder] () string {
		return holder.values['a'] or { '' }
	}
	assert handler() == 'one'
	assert handler() == 'one'
}

fn from_nested_closure() {
	values := map[string]string{'a': 'one'}
	handler := fn [values] () string {
		inner := fn [values] () string {
			return values['a'] or { '' }
		}
		return inner() + inner()
	}
	assert handler() == 'oneone'
	assert handler() == 'oneone'
}

fn main() {
	from_map()
	from_map_of_arrays()
	from_struct_field()
	from_nested_closure()
}
"
	build := run_ownership_check(v_bin, name, code)
	assert build.exit_code == 0, build.output
	binary := os.join_path(ownership_work_dir, name, 'out') + $if windows { '.exe' } $else { '' }
	run := os.exec([binary])
	assert run.exit_code == 0, run.output
}

fn test_ownership_rejects_local_shadowing() {
	mut cases := []OwnershipModuleCase{}
	for i, body in [
		'if true { s := "inner".to_owned(); _ = s }',
		'if s := maybe_string() { _ = s }',
		'keep(|_| if s := maybe_string() { _ = s })',
	] {
		cases << OwnershipModuleCase{'local_shadow_${i}', '
fn maybe_string() ?string { return "inner" }
fn keep(f fn (int)) { _ = f }
fn main() {
	s := "outer".to_owned()
	${body}
	println(s)
}
'}
	}
	for i, fail in run_ownership_c_only_cases(cases) {
		assert fail.exit_code != 0, cases[i].name
		assert fail.output.contains('redefinition of `s`'), fail.output
	}
}

fn test_ownership_reassigned_reference_releases_old_borrow() {
	cases := {
		'reassign_ref_releases_borrow':   "
fn main() {
	mut s := 's'.to_owned()
	mut t := 't'.to_owned()
	mut r := &s
	r = &t
	u := s
	println(u)
	_ = r
}
"
		'block_borrow_released':          "
fn main() {
	s := 'hello'.to_owned()
	{
		r := &s
		_ = r
	}
	u := s
	println(u)
}
"
		'borrow_before_owned_reassign':   "
fn main() {
	mut s := ''
	r := &s
	s = 'hello'.to_owned()
	t := s
	_ = r
	_ = t
}
"
		'parenthesized_borrow_then_move': "
fn main() {
	s := 'hello'.to_owned()
	r := (&s)
	t := s
	_ = r
	_ = t
}
"
		'array_stored_borrow_then_move':  "
fn main() {
	s := 'hello'.to_owned()
	arr := [&s]
	t := s
	_ = arr
	_ = t
}
"
		'struct_stored_borrow_then_move': "
struct Holder {
	p &string
}

fn main() {
	s := 'hello'.to_owned()
	h := Holder{p: &s}
	t := s
	_ = h
	_ = t
}
"
		'reference_alias_keeps_borrow':   "
fn main() {
	s := 's'.to_owned()
	other := 'other'.to_owned()
	mut r := &s
	r2 := r
	r = &other
	u := s
	println(u)
	_ = r2
}
"
	}
	check_ownership_build_cases('reassigned_reference', '', cases, {
		'borrow_before_owned_reassign':   'cannot assign to `s` because it is borrowed by `r`'
		'parenthesized_borrow_then_move': 'cannot move `s` because it is borrowed by `r`'
		'array_stored_borrow_then_move':  'cannot move `s` because it is borrowed by `arr[0]`'
		'struct_stored_borrow_then_move': 'cannot move `s` because it is borrowed by `h.p`'
		'reference_alias_keeps_borrow':   'cannot move `s` because it is borrowed by `r2`'
	})
}

fn test_ownership_dead_borrower_releases_borrow_on_reassign() {
	v3_bin := ownership_compiler
	// NLL-lite (see #32455): `s` is never read after `s.run()`, so its loan on
	// `conn` is dead and the reassignment below must be accepted.
	build_job := spawn run_autofree_check(v3_bin, 'dead_borrow_reassign', "
struct Conn {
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

fn start(mut conn Conn) {
	s := Stmt{
		c: &conn
	}
	s.run()
	conn.in_work = false
}

fn main() {
	mut conn := Conn{
		name: 'x'
	}
	start(mut conn)
}
")

	// A borrower that is read after the reassignment keeps the loan alive.
	fail := run_autofree_check(v3_bin, 'live_borrow_reassign', "
struct Conn {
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

fn start(mut conn Conn) {
	s := Stmt{
		c: &conn
	}
	s.run()
	conn.in_work = false
	s.run()
}

fn main() {
	mut conn := Conn{
		name: 'x'
	}
	start(mut conn)
}
")
	ok := build_job.wait()
	assert ok.exit_code == 0, ok.output
	assert fail.exit_code != 0
	assert fail.output.contains('cannot assign to `conn.in_work` because `conn` is borrowed by `s.c`'), fail.output
}

// test_ownership_dead_borrower_releases_borrow_on_move extends NLL-lite to
// move sites: a borrower that is never read after the move must not block it.
fn test_ownership_dead_borrower_releases_borrow_on_move() {
	v3_bin := ownership_compiler
	build_job := spawn run_ownership_check(v3_bin, 'dead_borrow_move', "
struct Conn {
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

fn start(mut conn Conn) {
	s := Stmt{
		c: &conn
	}
	s.run()
	other := conn
	println(other.name)
}

fn main() {
	mut conn := Conn{
		name: 'x'
	}
	start(mut conn)
}
")

	fail := run_ownership_check(v3_bin, 'live_borrow_move', "
struct Conn {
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

fn start(mut conn Conn) {
	s := Stmt{
		c: &conn
	}
	s.run()
	other := conn
	s.run()
	println(other.name)
}

fn main() {
	mut conn := Conn{
		name: 'x'
	}
	start(mut conn)
}
")
	ok := build_job.wait()
	assert ok.exit_code == 0, ok.output
	assert fail.exit_code != 0
	assert fail.output.contains('cannot move `conn` because it is borrowed by `s.c`'), fail.output
}

// test_ownership_dead_plus_live_borrow_still_rejects covers the multi-borrow
// hole: releasing one dead loan must not accept the move/reassign while a
// second loan on the same place is still live.
fn test_ownership_dead_plus_live_borrow_still_rejects() {
	v3_bin := ownership_compiler
	move_job := spawn run_ownership_check(v3_bin, 'dead_plus_live_borrow_move', "
struct Conn {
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

fn start(mut conn Conn) {
	s := Stmt{
		c: &conn
	}
	t := Stmt{
		c: &conn
	}
	s.run()
	other := conn
	t.run()
	println(other.name)
}

fn main() {
	mut conn := Conn{
		name: 'x'
	}
	start(mut conn)
}
")

	reassign_job := spawn run_autofree_check(v3_bin, 'dead_plus_live_borrow_reassign', "
struct Conn {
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

fn start(mut conn Conn) {
	s := Stmt{
		c: &conn
	}
	t := Stmt{
		c: &conn
	}
	s.run()
	conn.in_work = false
	t.run()
}

fn main() {
	mut conn := Conn{
		name: 'x'
	}
	start(mut conn)
}
")

	alias_job := spawn run_ownership_check(v3_bin, 'dead_plus_live_borrow_alias', "
fn main() {
	conn := 'hello'.to_owned()
	s := &conn
	t := s
	println(s)
	other := conn
	println(t)
	println(other)
}
")

	ok_both_dead := run_ownership_check(v3_bin, 'dead_dead_borrow_alias', "
fn main() {
	conn := 'hello'.to_owned()
	s := &conn
	t := s
	println(s)
	println(t)
	other := conn
	println(other)
}
")
	fail_move := move_job.wait()
	fail_reassign := reassign_job.wait()
	fail_alias := alias_job.wait()
	assert fail_move.exit_code != 0
	assert fail_move.output.contains('cannot move `conn` because it is borrowed by `t.c`'), fail_move.output
	assert fail_reassign.exit_code != 0
	assert fail_reassign.output.contains('cannot assign to `conn.in_work` because `conn` is borrowed by `t.c`'), fail_reassign.output
	assert fail_alias.exit_code != 0
	assert fail_alias.output.contains('cannot move `conn` because it is borrowed by `t`'), fail_alias.output
	assert ok_both_dead.exit_code == 0, ok_both_dead.output
}

fn test_ownership_copied_loan_still_checks_escapes() {
	mut cases := []OwnershipModuleRejection{}
	for scenario, body in {
		'array':   'refs := [t]'
		'return':  'ref := preserve(t)'
		'mut_arg': 'mut refs := []&string{}
	set(mut refs, t)'
	} {
		use := if scenario == 'return' { 'ref' } else { 'refs[0]' }
		cases << OwnershipModuleRejection{'copied_loan_${scenario}', "
fn preserve(p &string) &string {
	return p
}

fn set(mut dst []&string, p &string) {
	dst << p
}

fn main() {
	conn := 'hello'.to_owned()
	s := &conn
	t := s
	${body}
	other := conn
	println(*${use})
	println(other)
}
", 'other := conn', 'cannot move `conn` because it is borrowed by `t`'}
	}
	check_ownership_rejections('copied_loan_escapes', cases)
}

fn test_ownership_move_on_call_and_borrowed_call_ok() {
	v_bin := ownership_compiler

	fail_imported_mut_receiver := run_ownership_check_with_module(v_bin, 'imported_method_mut_receiver', '
import foo

fn main() {
	mut r := foo.Resource{id: 1}
	r.use(&r)
}
', 'foo', '
module foo

pub struct Resource implements Owned {
pub:
	id int
}

pub fn (mut r Resource) use(other &Resource) {
	_ = other
}
')
	assert fail_imported_mut_receiver.exit_code != 0
	assert fail_imported_mut_receiver.output.contains('cannot borrow `r` as immutable because it is borrowed as mutable'), fail_imported_mut_receiver.output
}

fn test_ownership_local_borrow_ends_after_last_read() {
	code := '
struct Conn {
mut:
	name string
	in_work bool
}

struct Stmt {
	c &Conn
}

fn (s Stmt) run() {
	println(s.c.name)
}

fn start(mut conn Conn, cond bool) {
	s := Stmt{c: &conn}
	s.run()
	conn.in_work = false
	other := &conn
	if cond {
		conn.in_work = true
	} else {
		println(other.name)
	}
	conn.in_work = false
}

fn main() {
	mut conn := Conn{name: "test"}
	start(mut conn, true)
	start(mut conn, false)
	assert !conn.in_work
	text := "text".clone()
	r := &text
	println(*r)
	moved := text
	assert moved == "text"
}
'
	flags := ['-ownership', '-autofree']
	builds := parallel.amap(flags, fn [code] (flag string) os.Result {
		return run_ownership_check_with_flags(ownership_compiler, 'last_read${flag}', code, [
			'-gc',
			'none',
			flag,
		])
	}, workers: 2)
	for i, flag in flags {
		name := 'last_read${flag}'
		build := builds[i]
		assert build.exit_code == 0, build.output
		binary := os.join_path(ownership_work_dir, name, 'out') + $if windows { '.exe' } $else { '' }
		run := os.exec([binary])
		assert run.exit_code == 0, run.output
	}
}

fn test_ownership_local_borrow_stays_live() {
	check_ownership_module_multi_rejections('live_loans', [
		OwnershipModuleRejections{'live_references', '
interface Drop {
mut:
	drop()
}

struct Reader implements Drop {
	text &string
}

fn (mut r Reader) drop() {
	println(*r.text)
}

fn live_sibling() {
	mut text := "one".to_owned()
	first := &text
	second := &text
	println(*first)
	text = "second".to_owned()
	println(*second)
}

fn deferred() {
	text := "one".to_owned()
	r := &text
	defer { println(*r) }
	transferred := text
	println(transferred)
}

fn dropped() {
	text := "one".to_owned()
	reader := Reader{text: &text}
	println(*reader.text)
	moved := text
	println(moved)
}

fn in_loop() {
	mut text := "one".to_owned()
	r := &text
	for _ in 0 .. 2 {
		println(*r)
		text = "again".to_owned()
	}
}

fn after_join(cond bool) {
	mut text := "one".to_owned()
	r := &text
	if cond {
		text = "two".to_owned()
	}
	println(*r)
}

fn main() {
	live_sibling()
	deferred()
	dropped()
	in_loop()
	after_join(true)
}
', [
			OwnershipRejectionSite{'text = "second".to_owned()', 'borrowed by `second`'},
			OwnershipRejectionSite{'transferred := text', 'borrowed by `r`'},
			OwnershipRejectionSite{'moved := text', 'borrowed by `reader.text`'},
			OwnershipRejectionSite{'text = "again".to_owned()', 'borrowed by `r`'},
			OwnershipRejectionSite{'text = "two".to_owned()', 'borrowed by `r`'},
		]},
	])
}

fn test_ownership_borrow_conflict_rejections() {
	check_ownership_module_rejections('borrow_conflict_rejections', [
		OwnershipModuleRejection{'explicit_borrow_then_move_call', "
fn foo(a &string, b string) {
	_ = a
	_ = b
}

fn main() {
	s := 'hello'.to_owned()
	foo(&s, s)
}
", 'foo(&s, s)', 'cannot move `s` because it is borrowed'},
		OwnershipModuleRejection{'move_then_explicit_borrow_call', "
fn foo(a string, b &string) {
	_ = a
	_ = b
}

fn main() {
	s := 'hello'.to_owned()
	foo(s, &s)
}
", 'foo(s, &s)', 'use of moved value: `s`'},
		OwnershipModuleRejection{'borrow_before_owned_reassign', "
fn main() {
	mut s := ''
	r := &s
	s = 'hello'.to_owned()
	t := s
	_ = r
	_ = t
}
", "s = 'hello'.to_owned()", 'cannot assign to `s` because it is borrowed by `r`'},
		OwnershipModuleRejection{'parenthesized_borrow_then_move', "
fn main() {
	s := 'hello'.to_owned()
	r := (&s)
	t := s
	_ = r
	_ = t
}
", 't := s', 'cannot move `s` because it is borrowed by `r`'},
		OwnershipModuleRejection{'array_stored_borrow_then_move', "
fn main() {
	s := 'hello'.to_owned()
	arr := [&s]
	t := s
	_ = arr
	_ = t
}
", 't := s', 'cannot move `s` because it is borrowed by `arr[0]`'},
		OwnershipModuleRejection{'struct_stored_borrow_then_move', "
struct Holder {
	p &string
}

fn main() {
	s := 'hello'.to_owned()
	h := Holder{p: &s}
	t := s
	_ = h
	_ = t
}
", 't := s', 'cannot move `s` because it is borrowed by `h.p`'},
		OwnershipModuleRejection{'reference_alias_keeps_borrow', "
fn main() {
	s := 's'.to_owned()
	other := 'other'.to_owned()
	mut r := &s
	r2 := r
	r = &other
	u := s
	println(u)
	_ = r2
}
", 'u := s', 'cannot move `s` because it is borrowed by `r2`'},
		OwnershipModuleRejection{'returned_borrow_keeps_alias', "
fn id(s &string) &string {
	return s
}

fn main() {
	s := 'hello'.to_owned()
	r := id(&s)
	t := s
	println(r)
	_ = t
}
", 't := s', 'cannot move `s` because it is borrowed by `r`'},
		OwnershipModuleRejection{'mut_param_borrow_twice', "
fn both[T](mut a T, mut b T) {
	_ = a
	_ = b
}

fn main() {
	mut s := 'hello'.to_owned()
	both[string](mut s, mut s)
}
", 'both[string](mut s, mut s)', 'cannot borrow `s` as mutable more than once'},
		OwnershipModuleRejection{'field_borrow_blocks_whole_assign', '
struct Holder {
mut:
	value string
}

fn main() {
	mut h := Holder{value: "old".to_owned()}
	r := &h.value
	h = Holder{value: "new".to_owned()}
	_ = r
}
', 'h = Holder{value: "new".to_owned()}', 'cannot assign to `h` because `h.value` is borrowed by `r`'},
		OwnershipModuleRejection{'whole_borrow_blocks_field_assign', '
struct Holder {
mut:
	value string
}

fn main() {
	mut h := Holder{value: "old".to_owned()}
	r := &h
	h.value = "new".to_owned()
	_ = r
}
', 'h.value = "new".to_owned()', 'cannot assign to `h.value` because `h` is borrowed by `r`'},
	])
}

fn test_ownership_returning_owned_value_and_param() {
	// Owning calls copy literals, so their returned copies keep move tracking.
	check_move_diagnostics([
		MoveDiagnosticCase{'module_return_owned', '
import foo

fn main() {
	s1 := foo.make()
	s2 := s1
	println(s1)
	_ = s2
}
', "
module foo

pub fn make() string {
	return 'hello'.to_owned()
}
", 'use of moved value: `s1`'},
		MoveDiagnosticCase{'module_return_param', "
import foo

fn main() {
	owned := 'hello'.to_owned()
	s1 := foo.pass(owned)
	s2 := s1
	println(s1)
	_ = s2
}
", '
module foo

pub fn pass(s string) string {
	return s
}
', 'use of moved value: `s1`'},
	])
}

struct OwnershipModuleMoveRejection {
	name        string
	source      string
	moved_value string
}

fn test_ownership_return_move_rejections() {
	cases := [
		OwnershipModuleMoveRejection{'return_method_param', "
struct Helper {}

fn (h Helper) pass(s string) string {
	_ = h
	return s
}

fn main() {
	h := Helper{}
	s1 := 'hello'.to_owned()
	s2 := h.pass(s1)
	s3 := s2
	println(s2)
	_ = s3
}
", 's2'},
		OwnershipModuleMoveRejection{'return_any_param', "
fn choose(cond bool, a string, b string) string {
	if cond {
		return a
	}
	return b
}

fn main() {
	cond := true
	owned := 'hello'.to_owned()
	s1 := choose(cond, owned, '')
	s2 := s1
	println(s1)
	_ = s2
}
", 's1'},
		OwnershipModuleMoveRejection{'return_param_wrapper', "
fn wrap(s string) string {
	return pass(s)
}

fn main() {
	owned := 'hello'.to_owned()
	x := wrap(owned)
	y := x
	println(x)
	_ = y
}

fn pass(s string) string {
	return s
}
", 'x'},
		OwnershipModuleMoveRejection{'return_field_literal_arg', "
struct Holder {
	value string
}

fn get(h Holder) string {
	return h.value
}

fn main() {
	s := 'field'.to_owned()
	x := get(Holder{value: s})
	y := x
	println(x)
	_ = y
}
", 'x'},
		OwnershipModuleMoveRejection{'return_field_call_arg', "
struct Holder {
	value string
}

fn make(s string) Holder {
	return Holder{value: s}
}

fn get(h Holder) string {
	return h.value
}

fn main() {
	s := 'field'.to_owned()
	x := get(make(s))
	y := x
	println(x)
	_ = y
}
", 'x'},
		OwnershipModuleMoveRejection{'return_field_value_receiver', "
struct Holder {
	value string
}

fn (h Holder) get() string {
	return h.value
}

fn main() {
	s := 'field'.to_owned()
	x := Holder{value: s}.get()
	y := x
	println(x)
	_ = y
}
", 'x'},
		OwnershipModuleMoveRejection{'return_variadic_elem_arg', "
fn main() {
	owned := 'field'.to_owned()
	x := pick('', owned)
	y := x
	println(x)
	_ = y
}

fn pick(xs ...string) string {
	return xs[1]
}
", 'x'},
		OwnershipModuleMoveRejection{'return_params_field_arg', "
@[params]
struct Cfg {
	s string
}

fn main() {
	owned := 'field'.to_owned()
	x := get(s: owned)
	y := x
	println(x)
	_ = y
}

fn get(cfg Cfg) string {
	return cfg.s
}
", 'x'},
		OwnershipModuleMoveRejection{'multi_return_owned_slot', "
fn make() (string, int) {
	return 'hello'.to_owned(), 0
}

fn main() {
	s, _ := make()
	t := s
	println(s)
	_ = t
}
", 's'},
		OwnershipModuleMoveRejection{'multi_return_param_slot', "
fn main() {
	owned := 'hello'.to_owned()
	s1, _ := pass(owned)
	s2 := s1
	println(s1)
	_ = s2
}

fn pass(s string) (string, int) {
	return s, 0
}
", 's1'},
		OwnershipModuleMoveRejection{'multi_return_wrapper_slot', "
fn main() {
	_, s := wrap()
	t := s
	println(s)
	_ = t
}

fn wrap() (int, string) {
	return make()
}

fn make() (int, string) {
	return 0, 'hello'.to_owned()
}
", 's'},
	]
	check_ownership_module_move_rejections('return_move_rejections', cases)
}

fn test_ownership_return_prescan_move_rejections() {
	check_ownership_module_move_rejections('return_prescan_move_rejections', [
		OwnershipModuleMoveRejection{'or_fallback_return_owned', "
fn main() {
	s1 := make()
	s2 := s1
	println(s1)
	_ = s2
}

fn maybe() ?string {
	return none
}

fn make() string {
	return maybe() or { 'hello'.to_owned() }
}
", 's1'},
		OwnershipModuleMoveRejection{'select_prescan_return_owned', "
fn main() {
	s1 := make()
	s2 := s1
	println(s1)
	_ = s2
}

fn make() string {
	ch := chan bool{cap: 1}
	mut s := 'hello'.to_owned()
	select {
		ch <- true {
			s = ''
		}
		else {}
	}
	return s
}
", 's1'},
		OwnershipModuleMoveRejection{'value_if_side_effect_prescan_return_owned', "
fn main() {
	s1 := make(true)
	s2 := s1
	println(s1)
	_ = s2
}

fn make(cond bool) string {
	mut s := ''
	_ := if cond {
		s = 'hello'.to_owned()
		0
	} else {
		0
	}
	return s
}
", 's1'},
		OwnershipModuleMoveRejection{'defer_prescan_return_owned', "
fn main() {
	s1 := make()
	s2 := s1
	println(s1)
	_ = s2
}

fn make() string {
	mut s := 'hello'.to_owned()
	defer {
		s = ''
	}
	return s
}
", 's1'},
		OwnershipModuleMoveRejection{'loop_break_prescan_return_owned', "
fn main() {
	s1 := make()
	s2 := s1
	println(s1)
	_ = s2
}

fn make() string {
	mut s := 'hello'.to_owned()
	for {
		break
		s = ''
	}
	return s
}
", 's1'},
		OwnershipModuleMoveRejection{'return_default_field_local_prescan', "
struct Holder {
	value string = 'field'.to_owned()
}

fn main() {
	h := make()
	x := h.value
	println(h.value)
	_ = x
}

fn make() Holder {
	h := Holder{}
	return h
}
", 'h.value'},
		OwnershipModuleMoveRejection{'return_array_init_local_prescan', "
fn main() {
	arr := make()
	x := arr[0]
	println(arr[0])
	_ = x
}

fn make() []string {
	a := []string{len: 1, init: 'item'.to_owned()}
	return a
}
", 'arr[*]'},
		OwnershipModuleMoveRejection{'return_assoc_local_prescan', "
struct Holder {
	value string
}

fn main() {
	h := make()
	x := h.value
	println(h.value)
	_ = x
}

fn make() Holder {
	base := Holder{value: 'field'.to_owned()}
	h := Holder{...base}
	return h
}
", 'h.value'},
		OwnershipModuleMoveRejection{'conditional_return_param', "
fn main() {
	cond := true
	owned := 'hello'.to_owned()
	x := choose(cond, owned, '')
	y := x
	println(x)
	_ = y
}

fn choose(cond bool, a string, b string) string {
	return if cond { a } else { b }
}
", 'x'},
		OwnershipModuleMoveRejection{'match_return_param', "
enum Pick {
	a
	b
}

fn main() {
	owned := 'hello'.to_owned()
	x := choose(Pick.a, owned, '')
	y := x
	println(x)
	_ = y
}

fn choose(p Pick, a string, b string) string {
	return match p {
		.a { a }
		.b { b }
	}
}
", 'x'},
		OwnershipModuleMoveRejection{'or_fallback_return_param', "
fn main() {
	owned := 'hello'.to_owned()
	x := pass(owned)
	y := x
	println(x)
	_ = y
}

fn maybe() ?string {
	return none
}

fn pass(a string) string {
	return maybe() or { a }
}
", 'x'},
	])
}

fn test_ownership_return_call_move_rejections() {
	check_ownership_module_move_rejections('return_call_move_rejections', [
		OwnershipModuleMoveRejection{'return_owned', "
fn make() string {
	return 'hello'.to_owned()
}

fn main() {
	s1 := make()
	s2 := s1
	println(s1)
	_ = s2
}
", 's1'},
		OwnershipModuleMoveRejection{'return_param', "
fn pass(s string) string {
	return s
}

fn main() {
	s1 := 'hello'.to_owned()
	s2 := pass(s1)
	s3 := s2
	println(s2)
	_ = s3
}
", 's2'},
		OwnershipModuleMoveRejection{'return_param_expr_arg', "
fn main() {
	x := pass('hello'.to_owned())
	y := x
	println(x)
	_ = y
}

fn pass(s string) string {
	return s
}
", 'x'},
		OwnershipModuleMoveRejection{'multi_return_reassign_owned_slot', "
fn make() (string, int) {
	return 'hello'.to_owned(), 0
}

fn main() {
	mut s := ''
	s, _ = make()
	t := s
	println(s)
	_ = t
}
", 's'},
		OwnershipModuleMoveRejection{'clone_return_before_decl', "
fn main() {
	s1 := make()
	s2 := s1
	println(s1)
	_ = s2
}

fn make() string {
	s := 'hello'.to_owned()
	return s.clone()
}
", 's1'},
		OwnershipModuleMoveRejection{'conditional_return_owned', "
fn main() {
	s1 := make(true)
	s2 := s1
	println(s1)
	_ = s2
}

fn make(cond bool) string {
	return if cond {
		'a'.to_owned()
	} else {
		'b'.to_owned()
	}
}
", 's1'},
		OwnershipModuleMoveRejection{'fn_value_return_owned', "
fn make() string {
	return 'hello'.to_owned()
}

fn main() {
	f := make
	s := f()
	t := s
	println(s)
	_ = t
}
", 's'},
		OwnershipModuleMoveRejection{'fn_literal_return_owned', "
fn main() {
	f := fn () string {
		return 'hello'.to_owned()
	}
	s := f()
	t := s
	println(s)
	_ = t
}
", 's'},
		OwnershipModuleMoveRejection{'static_call_return_metadata', "
struct Factory {}

fn Factory.make() string {
	return 'hello'.to_owned()
}

fn wrap() string {
	return Factory.make()
}

fn main() {
	s1 := wrap()
	s2 := s1
	println(s1)
	_ = s2
}
", 's1'},
		OwnershipModuleMoveRejection{'static_call_return_param_metadata', "
struct Factory {}

fn Factory.pass(value string) string {
	return value
}

fn wrap(value string) string {
	return Factory.pass(value)
}

fn main() {
	owned := 'hello'.to_owned()
	s1 := wrap(owned)
	s2 := s1
	println(s1)
	_ = s2
}
", 's1'},
		OwnershipModuleMoveRejection{'array_pop_return_from_later_fn', '
fn main() {
	x := make()
	y := x
	println(x)
	_ = y
}

fn make() string {
	mut arr := ["item".to_owned()]
	return arr.pop()
}
', 'x'},
	])
}

fn check_ownership_module_move_rejections(name string, cases []OwnershipModuleMoveRejection) {
	mut rejections := []OwnershipModuleRejection{cap: cases.len}
	for case in cases {
		reads := case.source.split_into_lines().filter(it.starts_with('\tprintln('))
		assert reads.len == 1, '${case.name}: expected one print of the moved value'
		rejections << OwnershipModuleRejection{case.name, case.source, reads[0].trim_space(), 'use of moved value: `${case.moved_value}`'}
	}
	check_ownership_module_rejections(name, rejections)
}

struct OwnershipModuleRejection {
	name      string
	source    string
	statement string
	expected  string
}

struct OwnershipRejectionSite {
	statement string
	expected  string
}

// OwnershipModuleRejections is a module case rejected at more than one statement.
struct OwnershipModuleRejections {
	name   string
	source string
	sites  []OwnershipRejectionSite
}

fn check_ownership_module_rejections(name string, cases []OwnershipModuleRejection) {
	check_ownership_module_multi_rejections(name, cases.map(OwnershipModuleRejections{it.name, it.source, [
		OwnershipRejectionSite{it.statement, it.expected},
	]}))
}

fn check_ownership_module_multi_rejections(name string, cases []OwnershipModuleRejections) {
	root := os.join_path(ownership_work_dir, name)
	mut rejected_lines := [][]int{cap: cases.len}
	for case in cases {
		lines := ownership_module_source(case.name, case.source).split_into_lines().map(it.trim_space())
		mut case_lines := []int{cap: case.sites.len}
		for site in case.sites {
			line := lines.index(site.statement)
			assert line >= 0, '${case.name}: missing statement `${site.statement}`'
			case_lines << line + 1
		}
		rejected_lines << case_lines
	}
	main_path := write_ownership_module_cases(root, cases.map(OwnershipModuleCase{it.name, it.source}))
	// Every case reports its own errors, so the default cap of 20 printed errors is lifted.
	// Globals in modules other than `main` need -enable-globals.
	result := os.exec([ownership_compiler, '-ownership', '-enable-globals', '-message-limit', '100000',
		'-b', 'c', '-o', os.join_path(root, 'out'), main_path])
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: '))
	for i, case in cases {
		for j, site in case.sites {
			location := '${case.name}.v:${rejected_lines[i][j]}:'
			assert diagnostics.any(it.contains(location) && it.contains(site.expected)), '${case.name}: expected `${site.expected}` at ${location}\n${result.output}'
		}
	}
}

struct OwnershipModuleCase {
	name   string
	source string
}

// check_ownership_module_acceptances builds all cases as modules of one program, which must
// compile and link.
fn check_ownership_module_acceptances(name string, cases []OwnershipModuleCase) {
	build_ownership_module_acceptances(name, ['-ownership'], cases)
}

// check_autofree_module_acceptances is check_ownership_module_acceptances under -autofree.
fn check_autofree_module_acceptances(name string, cases []OwnershipModuleCase) {
	build_ownership_module_acceptances(name, ['-ownership', '-autofree'], cases)
}

fn build_ownership_module_acceptances(name string, flags []string, cases []OwnershipModuleCase) {
	root := os.join_path(ownership_work_dir, name)
	main_path := write_ownership_module_cases(root, cases)
	result := os.exec([ownership_compiler, ...flags, '-b', 'c', '-o', os.join_path(root, 'out'),
		main_path])
	assert result.exit_code == 0, result.output
}

// ownership_module_source turns a case program into module `name`, its `main` into `exercise`.
fn ownership_module_source(name string, source string) string {
	return 'module ${name}\n' + source.replace_once('\nfn main() {', '\npub fn exercise() {')
}

// write_ownership_module_cases writes every case as a module under `root` and a main.v that
// calls each case. It returns the path of main.v.
fn write_ownership_module_cases(root string, cases []OwnershipModuleCase) string {
	calls := cases.map('\t${it.name}.exercise()')
	return write_ownership_module_program(root, cases, 'fn main() {\n${calls.join('\n')}\n}\n')
}

fn write_ownership_module_program(root string, cases []OwnershipModuleCase, entry string) string {
	mut imports := []string{cap: cases.len}
	for case in cases {
		dir := os.join_path(root, case.name)
		os.mkdir_all(dir) or { panic(err) }
		os.write_file(os.join_path(dir, '${case.name}.v'), ownership_module_source(case.name,
			case.source)) or { panic(err) }
		imports << 'import ${case.name}'
	}
	main_path := os.join_path(root, 'main.v')
	os.write_file(main_path, '${imports.join('\n')}\n\n${entry}') or { panic(err) }
	return main_path
}

// Share one build, but isolate runtime failures such as double frees in separate processes.
fn run_ownership_programs(name string, flags []string, programs map[string]string) map[string]string {
	root := os.join_path(ownership_work_dir, name)
	mut cases := []OwnershipModuleCase{cap: programs.len}
	mut branches := []string{cap: programs.len}
	for key, source in programs {
		cases << OwnershipModuleCase{key, source}
		branches << "\t\t'${key}' { ${key}.exercise() }"
	}
	main := write_ownership_module_program(root, cases, "fn main() {
	match arguments()[1] {
${branches.join('\n')}
		else { panic('unknown fixture') }
	}
}
")
	out := os.join_path(root, 'out')
	build := os.exec([ownership_compiler, ...flags, '-b', 'c', '-o', out, main])
	assert build.exit_code == 0, build.output
	exe := out + $if windows { '.exe' } $else { '' }
	mut outputs := map[string]string{}
	for item in cases {
		run := os.exec([exe, item.name])
		assert run.exit_code == 0, '${item.name}: ${run.output}'
		outputs[item.name] = run.output.trim_space()
	}
	return outputs
}

fn test_ownership_aggregate_storage_move_rejections() {
	check_ownership_module_move_rejections('aggregate_storage_move_rejections', [
		OwnershipModuleMoveRejection{'assign_field', '
struct Holder {
mut:
	value string
}

fn main() {
	mut h := Holder{value: ""}
	r := "field".to_owned()
	h.value = r
	println(r)
}
', 'r'},
		OwnershipModuleMoveRejection{'assign_field_then_duplicate_read', '
struct Holder {
mut:
	value string
}

fn main() {
	mut h := Holder{value: ""}
	r := "field".to_owned()
	h.value = r
	t := h.value
	println(h.value)
	_ = t
}
', 'h.value'},
		OwnershipModuleMoveRejection{'assign_field_then_expression_read', '
struct Holder {
mut:
	value string
}

fn main() {
	mut h := Holder{value: ""}
	r := "field".to_owned()
	h.value = r
	t := h.value
	println(h.value + "")
	_ = t
}
', 'h.value'},
		OwnershipModuleMoveRejection{'struct_literal_field_then_duplicate_read', '
struct Holder {
	value string
}

fn main() {
	r := "field".to_owned()
	h := Holder{value: r}
	t := h.value
	println(h.value)
	_ = t
}
', 'h.value'},
		OwnershipModuleMoveRejection{'returned_default_field_then_duplicate_read', '
struct Holder {
	value string = "item".to_owned()
}

fn main() {
	h := make()
	t := h.value
	println(h.value)
	_ = t
}

fn make() Holder {
	return Holder{}
}
', 'h.value'},
		OwnershipModuleMoveRejection{'returned_array_literal_then_duplicate_read', '
fn main() {
	arr := make()
	t := arr[0]
	println(arr[0])
	_ = t
}

fn make() []string {
	s := "item".to_owned()
	return [s]
}
', 'arr[0]'},
		OwnershipModuleMoveRejection{'projected_return_field', '
struct Holder {
	value string
}

fn main() {
	s := make().value
	t := s
	println(s)
	_ = t
}

fn make() Holder {
	s := "field".to_owned()
	return Holder{value: s}
}
', 's'},
		OwnershipModuleMoveRejection{'map_literal_then_duplicate_read', '
fn main() {
	s := "item".to_owned()
	m := {"k": s}
	t := m["k"]
	println(m["k"])
	_ = t
}
', 'm[k]'},
		OwnershipModuleMoveRejection{'collapsed_later_variadic_owned_field', '
struct PlainCfg {
	s string
}

fn dup_variadic(cfgs ...PlainCfg) {
	t := cfgs[1].s
	println(cfgs[1].s)
	_ = t
}

fn main() {
	owned := "later".to_owned()
	dup_variadic(PlainCfg{s: "first"}, s: owned)
}
', 'cfgs[1].s'},
		OwnershipModuleMoveRejection{'collapsed_variadic_return_field', "
struct Cfg {
	s string
}

fn get(cfgs ...Cfg) string {
	return cfgs[1].s
}

fn main() {
	owned := 'field'.to_owned()
	x := get(Cfg{s: 'first'}, s: owned)
	y := x
	println(x)
	_ = y
}
", 'x'},
		OwnershipModuleMoveRejection{'collapsed_pointer_alias_owned_field', '
@[params]
struct Config {
	s string
}

type ConfigRef = &Config

fn take(config ConfigRef) {
	_ = config
}

fn main() {
	owned := "field".to_owned()
	take(s: owned)
	println(owned)
}
', 'owned'},
	])
}

struct OwnershipMoveRejection {
	name        string
	body        string
	read        string
	moved_value string
}

fn test_ownership_array_storage_rejects_reads_after_moves() {
	cases := [
		OwnershipMoveRejection{'array_dynamic_index_then_literal_read', '
	s := "item".to_owned()
	arr := [s]
	i := 0
	t := arr[i]
	u := arr[0]
	_ = t
	_ = u
', 'u := arr[0]', 'arr[0]'},
		OwnershipMoveRejection{'array_append_then_duplicate_read', '
	mut arr := []string{}
	s := "item".to_owned()
	arr << s
	t := arr[0]
	println(arr[0])
	_ = t
', 'println(arr[0])', 'arr[0]'},
		OwnershipMoveRejection{'array_append_array_then_duplicate_read', '
	mut dst := []string{}
	s := "item".to_owned()
	src := [s]
	dst << src
	t := dst[0]
	println(dst[0])
	_ = t
', 'println(dst[0])', 'dst[0]'},
		OwnershipMoveRejection{'array_append_len_init_then_duplicate_read', '
	mut arr := []string{len: 1}
	s := "item".to_owned()
	arr << s
	t := arr[1]
	println(arr[1])
	_ = t
', 'println(arr[1])', 'arr[1]'},
		OwnershipMoveRejection{'array_append_unknown_len_then_duplicate_read', '
	n := 1
	mut arr := []string{len: n}
	s := "item".to_owned()
	arr << s
	t := arr[1]
	println(arr[1])
	_ = t
', 'println(arr[1])', 'arr[*]'},
		OwnershipMoveRejection{'array_pop_left_shifted_owned_read', '
	a := "old".to_owned()
	b := "new".to_owned()
	mut arr := [a, b]
	arr.pop_left()
	x := arr[0]
	y := x
	println(x)
	_ = y
', 'println(x)', 'x'},
		OwnershipMoveRejection{'array_insert_then_duplicate_read', '
	mut arr := []string{}
	s := "item".to_owned()
	arr.insert(0, s)
	x := arr[0]
	y := x
	println(x)
	_ = y
', 'println(x)', 'x'},
		OwnershipMoveRejection{'array_insert_shifted_owned_read', '
	a := "old".to_owned()
	mut arr := [a]
	b := "new".to_owned()
	arr.insert(0, b)
	x := arr[1]
	y := x
	println(x)
	_ = y
', 'println(x)', 'x'},
		OwnershipMoveRejection{'array_prepend_then_duplicate_read', '
	mut arr := []string{}
	s := "item".to_owned()
	arr.prepend(s)
	x := arr[0]
	y := x
	println(x)
	_ = y
', 'println(x)', 'x'},
		OwnershipMoveRejection{'array_prepend_shifted_owned_read', '
	a := "old".to_owned()
	mut arr := [a]
	b := "new".to_owned()
	arr.prepend(b)
	x := arr[1]
	y := x
	println(x)
	_ = y
', 'println(x)', 'x'},
		OwnershipMoveRejection{'array_prepend_self_owned_read', '
	a := "old".to_owned()
	mut arr := [a]
	arr.prepend(arr[0])
	x := arr[0]
	y := x
	println(x)
	_ = y
', 'println(x)', 'x'},
	]
	check_ownership_move_rejections('array_storage_rejections', cases)
}

fn test_ownership_array_access_move_rejections() {
	mut cases := [
		OwnershipMoveRejection{'assign_index', '
	mut arr := [""]
	r := "item".to_owned()
	arr[0] = r
	println(r)
', 'println(r)', 'r'},
		OwnershipMoveRejection{'assign_index_then_duplicate_read', '
	mut arr := [""]
	r := "item".to_owned()
	arr[0] = r
	t := arr[0]
	println(arr[0])
	_ = t
', 'println(arr[0])', 'arr[0]'},
		OwnershipMoveRejection{'array_literal_then_duplicate_read', '
	s := "item".to_owned()
	arr := [s]
	t := arr[0]
	println(arr[0])
	_ = t
', 'println(arr[0])', 'arr[0]'},
		OwnershipMoveRejection{'for_in_owned_element', '
	s := "item".to_owned()
	arr := [s]
	for x in arr {
		y := x
		println(x)
		_ = y
	}
', 'println(x)', 'x'},
		OwnershipMoveRejection{'conditional_array_literal_then_duplicate_read', '
	cond := true
	s := "item".to_owned()
	arr := if cond { [s] } else { []string{} }
	t := arr[0]
	println(arr[0])
	_ = t
', 'println(arr[0])', 'arr[0]'},
		OwnershipMoveRejection{'array_literal_then_expression_read', '
	s := "item".to_owned()
	arr := [s]
	t := arr[0]
	println(arr[0] + "")
	_ = t
', 'println(arr[0] + "")', 'arr[0]'},
		OwnershipMoveRejection{'array_pop_returns_owned', '
	mut arr := ["item".to_owned()]
	x := arr.pop()
	y := x
	println(x)
	_ = y
', 'println(x)', 'x'},
		OwnershipMoveRejection{'array_first_discard_moves_element', '
	mut arr := ["item".to_owned()]
	arr.first()
	x := arr[0]
	_ = x
', 'x := arr[0]', 'arr[0]'},
		OwnershipMoveRejection{'array_first_blank_moves_element', '
	mut arr := ["item".to_owned()]
	_ = arr.first()
	x := arr[0]
	_ = x
', 'x := arr[0]', 'arr[0]'},
	]
	for method in ['first', 'last'] {
		cases << OwnershipMoveRejection{'array_${method}_result_is_owned', '
	arr := ["item".to_owned()]
	x := arr.${method}()
	y := x
	println(x)
	_ = y
', 'println(x)', 'x'}
	}
	check_ownership_move_rejections('array_access_move_rejections', cases)
}

fn check_ownership_move_rejections(name string, cases []OwnershipMoveRejection) {
	mut source := ''
	mut calls := []string{cap: cases.len}
	mut rejected_lines := []int{cap: cases.len}
	for case in cases {
		source += 'fn ${case.name}() {'
		read_line := case.body.split_into_lines().map(it.trim_space()).index(case.read)
		assert read_line > 0, '${case.name}: missing read `${case.read}`'
		rejected_lines << source.count('\n') + read_line + 1
		source += case.body + '}\n\n'
		calls << '\t${case.name}()'
	}
	source += 'fn main() {\n${calls.join('\n')}\n}\n'
	result := run_ownership_check(ownership_compiler, name, source)
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: use of moved value: '))
	for i, case in cases {
		line := rejected_lines[i]
		expected := 'use of moved value: `${case.moved_value}`'
		assert diagnostics.any(it.contains('main.v:${line}:') && it.contains(expected)), '${case.name}: expected `${expected}` on line ${line}\n${result.output}'
	}
}

fn ownership_array_pop_runtime_fixture() string {
	mut source := ''
	mut calls := []string{cap: 8}
	for method in ['pop', 'pop_left'] {
		pointers := if method == 'pop' {
			['last_ptr', 'first_ptr']
		} else {
			['first_ptr', 'last_ptr']
		}
		// Use a distinct sink for each case so its other call sites cannot affect ownership inference.
		source += '
fn sink_${method}_storage(s string, original &u8) {
	assert s.str == original
	assert s == "item"
}

fn check_${method}_storage() {
	value := "item".to_owned()
	original := value.str
	mut arr := [value]
	sink_${method}_storage(arr.${method}(), original)
	arr << "literal"
	x := arr[0]
	y := x
	assert x == "literal"
	_ = y
}

fn sink_${method}_literal(s string) {
	assert s == "seed" || s == "literal"
}

fn check_${method}_literal() {
	sink_${method}_literal("seed".to_owned())
	mut arr := ["literal"]
	sink_${method}_literal(arr.${method}())
	assert arr.len == 0
}

fn count_${method}() int {
	return 0
}

fn sink_${method}_unknown_length(s string, original &u8) {
	assert s.str == original
	assert s == "item"
}

fn check_${method}_unknown_length() {
	value := "item".to_owned()
	original := value.str
	mut arr := []string{len: count_${method}()}
	arr << value
	sink_${method}_unknown_length(arr.${method}(), original)
	assert arr.len == 0
}

fn sink_${method}_consecutive(s string, original &u8) {
	assert s.str == original
	assert s == "first" || s == "last"
}

fn check_${method}_consecutive() {
	first := "first".to_owned()
	last := "last".to_owned()
	first_ptr := first.str
	last_ptr := last.str
	mut arr := [first, last]
	sink_${method}_consecutive(arr.${method}(), ${pointers[0]})
	assert arr.len == 1
	sink_${method}_consecutive(arr.${method}(), ${pointers[1]})
	assert arr.len == 0
	arr << "literal"
	x := arr[0]
	y := x
	assert x == "literal"
	_ = y
}
'
		for case in ['storage', 'literal', 'unknown_length', 'consecutive'] {
			calls << '\tcheck_${method}_${case}()'
		}
	}
	return source + '\nfn main() {\n${calls.join('\n')}\n}\n'
}

fn test_ownership_array_pop_call_arguments_update_storage() {
	v_bin := ownership_compiler
	name := 'array_pop_call_arguments'
	compiled := run_ownership_check(v_bin, name, ownership_array_pop_runtime_fixture())
	assert compiled.exit_code == 0, compiled.output
	binary := os.join_path(ownership_work_dir, name, 'out')
	generated := os.read_file(binary + '.c') or { panic(err) }
	for method in ['pop', 'pop_left'] {
		assert generated.contains('sink_${method}_literal(string__clone('), 'missing literal clone for ${method}'
	}
	run := os.exec([binary])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '', run.output

	check_ownership_array_pop_rejections(v_bin)
}

fn test_ownership_slice_of_temporary_clones_before_drop() {
	v_bin := ownership_compiler
	name := 'slice_of_temporary_clone_order'
	compiled := run_ownership_check(v_bin, name, '
fn source() []int {
	return [0, 1, 2, 3]
}

fn main() {
	values := source()[1..3]
	assert values == [1, 2]
}
')
	assert compiled.exit_code == 0, compiled.output
	binary := os.join_path(ownership_work_dir, name, 'out')
	generated := os.read_file(binary + '.c') or { panic(err) }
	source_at := generated.index('__owned_slice_source') or { -1 }
	assert source_at >= 0, generated
	clone_at := generated.index_after('array__clone(', source_at) or { -1 }
	free_at := generated.index_after('array__free(', source_at) or { -1 }
	assert clone_at >= 0, 'missing slice clone in:\n${generated}'
	assert free_at >= 0, 'missing base drop in:\n${generated}'
	assert clone_at < free_at, 'the slice must be cloned before its temporary base is freed'
	run := os.exec([binary + $if windows { '.exe' } $else { '' }])
	assert run.exit_code == 0, run.output
}

fn test_ownership_array_map_fn_value_runtime() {
	v_bin := ownership_compiler
	name := 'array_map_fn_value'
	compiled := run_ownership_check(v_bin, name, '
fn main() {
	values := [10]
	functions := values.map(it.hex)
	assert functions[0]() == "a"
}
')
	assert compiled.exit_code == 0, compiled.output
	binary := os.join_path(ownership_work_dir, name, 'out') + $if windows { '.exe' } $else { '' }
	run := os.exec([binary])
	assert run.exit_code == 0, run.output
}

fn check_ownership_array_pop_rejections(v_bin string) {
	mut source := ''
	mut calls := []string{cap: 3}
	mut rejected_lines := map[int]string{}
	for case in ['pop', 'pop_left', 'pop_left_shifted'] {
		shifted := case == 'pop_left_shifted'
		method := if shifted { 'pop_left' } else { case }
		setup := if shifted {
			'\tsink_${case}("seed".to_owned())\n\tmut arr := ["literal", "owned".to_owned()]'
		} else {
			'\tmut arr := ["first".to_owned(), "last".to_owned()]'
		}
		source += '
fn sink_${case}(s string) {
	_ = s
}

fn reject_${case}() {
${setup}
	sink_${case}(arr.${method}())
	x := arr[0]
	y := x
'
		rejected_lines[source.count('\n') + 1] = case
		source += '\tprintln(x)
	_ = y
}
'
		calls << '\treject_${case}()'
	}
	source += '\nfn main() {\n${calls.join('\n')}\n}\n'
	result := run_ownership_check(v_bin, 'array_pop_rejections', source)
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: use of moved value: `x`'))
	for line, case in rejected_lines {
		assert diagnostics.any(it.contains('main.v:${line}:')), '${case}: ${result.output}'
	}
}

fn test_ownership_defer_in_unsafe_block_stays_unsafe_at_scope_exits() {
	v_bin := ownership_compiler
	ok := run_ownership_check(v_bin, 'defer_in_unsafe_block', '
fn fill(n int) u8 {
	mut last := u8(0)
	unsafe {
		p := malloc_noscan(16)
		defer {
			free(p)
		}
		if n > 8 {
			return last
		}
		defer {
			mut q := p + n
			q[0] = 7
			last = q[0]
		}
	}
	return last
}

fn fill_at_fn_end(n int) {
	p := unsafe { malloc_noscan(16) }
	if n > 0 {
		unsafe {
			defer(fn) {
				q := p + n
				q[0] = 7
				free(p)
			}
		}
	}
	println(n)
}

fn main() {
	println(fill(2))
	fill_at_fn_end(2)
}
')
	assert ok.exit_code == 0, ok.output
	assert !ok.output.contains('unsafe'), ok.output
}

struct OwnershipOutputCase {
	name     string
	code     string
	flags    []string
	expected string
}

fn check_ownership_outputs(cases []OwnershipOutputCase) {
	builds := parallel.amap(cases, fn (item OwnershipOutputCase) os.Result {
		return run_ownership_check_with_flags(ownership_compiler, item.name, item.code, item.flags)
	}, workers: 3)
	for i, item in cases {
		build := builds[i]
		assert build.exit_code == 0, '${item.name}: ${build.output}'
		run := os.exec([os.join_path(ownership_work_dir, item.name, 'out')])
		assert run.exit_code == 0, '${item.name}: ${run.output}'
		assert run.output.trim_space() == item.expected, '${item.name}: ${run.output}'
	}
}

fn test_ownership_mut_param_deref_aliases_caller_storage() {
	code := '
fn fill(mut dst []u8) {
	unsafe {
		mut local := *dst
		local[0] = 42
	}
}

fn main() {
	mut a := []u8{len: 1}
	fill(mut a)
	println(a)
}
'
	check_ownership_outputs([
		OwnershipOutputCase{'mut_param_deref_aliases_ownership', code, ['-ownership'], '[42]'},
		OwnershipOutputCase{'mut_param_deref_aliases_autofree', code, ['-ownership', '-autofree'], '[42]'},
	])
}

fn test_ownership_callee_params_are_order_independent() {
	check_ownership_module_move_rejections('callee_argument_move_rejections', [
		OwnershipModuleMoveRejection{'callee_before_owned_call', "
fn sink(s string) {
	t := s
	println(s)
	_ = t
}

fn main() {
	r := 'hello'.to_owned()
	sink(r)
}
", 's'},
		OwnershipModuleMoveRejection{'receiver_method_before_owned_call', "
struct Holder {}

fn (h Holder) sink(s string) {
	_ = h
	t := s
	println(s)
	_ = t
}

fn main() {
	h := Holder{}
	r := 'hello'.to_owned()
	h.sink(r)
}
", 's'},
		OwnershipModuleMoveRejection{'aggregate_param_owned_field', '
struct Holder {
	value string
}

fn dup(h Holder) {
	t := h.value
	println(h.value)
	_ = t
}

fn main() {
	s := "field".to_owned()
	h := Holder{value: s}
	dup(h)
}
	', 'h.value'},
		OwnershipModuleMoveRejection{'aggregate_literal_param_owned_element', '
fn main() {
	s := "field".to_owned()
	dup([s])
}

fn dup(arr []string) {
	t := arr[0]
	println(arr[0])
	_ = t
}
	', 'arr[0]'},
		OwnershipModuleMoveRejection{'array_init_param_owned_element', '
fn main() {
	s := "field".to_owned()
	dup([]string{len: 1, init: s})
}

fn dup(arr []string) {
	t := arr[0]
	println(arr[0])
	_ = t
}
	', 'arr[*]'},
		OwnershipModuleMoveRejection{'fixed_array_init_param_owned_element', '
fn main() {
	s := "field".to_owned()
	dup([1]string[s])
}

fn dup(arr [1]string) {
	t := arr[0]
	println(arr[0])
	_ = t
}
	', 'arr[0]'},
		OwnershipModuleMoveRejection{'variadic_owned_arg_element', '
fn dup(args ...string) {
	t := args[0]
	println(args[0])
	_ = t
}

fn main() {
	s := "field".to_owned()
	dup(s)
}
', 'args[0]'},
		OwnershipModuleMoveRejection{'params_field_owned_arg', '
@[params]
struct Cfg {
	s string
}

fn dup(cfg Cfg) {
	t := cfg.s
	println(cfg.s)
	_ = t
}

fn main() {
	owned := "field".to_owned()
	dup(s: owned)
}
', 'cfg.s'},
		OwnershipModuleMoveRejection{'deferred_call_param_fixed_point', "
fn forward(s string) int {
	sink(s)
	println(s)
	return 0
}

fn seed() int {
	defer {
		forward('owned'.to_owned())
	}
	return 0
}

fn sink(s string) {}

fn main() {
	_ = seed()
}
", 's'},
		OwnershipModuleMoveRejection{'expression_statement_call_param_fixed_point', "
fn forward(s string) int {
	sink(s)
	println(s)
	return 0
}

fn seed() int {
	forward('owned'.to_owned())
	return 0
}

fn sink(s string) {}

fn main() {
	_ = seed()
}
", 's'},
		OwnershipModuleMoveRejection{'assert_call_param_fixed_point', "
fn forward(s string) bool {
	sink(s)
	println(s)
	return true
}

fn seed() int {
	assert forward('owned'.to_owned())
	return 0
}

fn sink(s string) {}

fn main() {
	_ = seed()
}
", 's'},
	])
}

fn test_ownership_branch_field_moves_skip_sibling_drops_without_double_drop() {
	v_bin := ownership_compiler
	distinct_field_moves := run_ownership_check(v_bin, 'branch_distinct_field_moves', '
interface Drop {
mut:
	drop()
}

struct Resource implements Drop {
	id int
}

fn (mut resource Resource) drop() {
	println(resource.id)
}

struct Pair {
	left  Resource
	right Resource
}

fn consume(resource Resource) {
	_ = resource.id
}

fn run(cond bool, base int) {
	value := Pair{
		left: Resource{
			id: base
		}
		right: Resource{
			id: base + 1
		}
	}
	if cond {
		consume(value.left)
	} else {
		consume(value.right)
	}
}

fn main() {
	run(true, 1)
	run(false, 3)
}
')
	assert distinct_field_moves.exit_code == 0, distinct_field_moves.output
	distinct_field_binary := os.join_path(ownership_work_dir, 'branch_distinct_field_moves', 'out')
	distinct_field_run := os.exec([distinct_field_binary])
	assert distinct_field_run.exit_code == 0, distinct_field_run.output
	dropped_ids := distinct_field_run.output.fields()
	// Each consumed field is destroyed by `consume`, and never again by the scope exit.
	// Like a conditionally moved local, a field moved on only one path is treated as
	// moved, so the scope exit does not destroy its sibling on the other path either.
	// TODO: with runtime drop flags for conditionally moved fields, the expected output
	// is `1 2 4 3`: the sibling that stayed in `value` (2, then 3) is dropped at scope exit.
	// Before #33009 the scope exit destroyed both fields, so 1 and 4 were dropped twice.
	assert dropped_ids == ['1', '4'], distinct_field_run.output
}

fn test_ownership_conditional_move_rejections() {
	check_ownership_module_rejections('conditional_move_rejections', [
		OwnershipModuleRejection{'or_fallback_side_effect_branch', "
fn maybe() ?int {
	return 1
}

fn main() {
	mut s := 'hello'.to_owned()
	x := maybe() or {
		s = 'literal'
		0
	}
	t := s
	println(s)
	_ = x
	_ = t
}
", 'println(s)', 'use of moved value: `s`'},
		OwnershipModuleRejection{'conditional_blank_sink_move', "
fn main() {
	cond := true
	s := 'hello'.to_owned()
	_ = if cond { s } else { '' }
	println(s)
}
", 'println(s)', 'use of moved value: `s`'},
		OwnershipModuleRejection{'conditional_blank_aggregate_sink_move', '
struct Holder {
	value string
}

fn main() {
	cond := true
	h := Holder{value: "hello".to_owned()}
	_ = if cond { h } else { Holder{value: "fallback".to_owned()} }
	t := h.value
	_ = t
}
', 't := h.value', 'use of moved value: `h`'},
		OwnershipModuleRejection{'conditional_assign_aggregate_descendant', '
struct Holder {
	value string
}

fn main() {
	cond := true
	h := Holder{value: "hello".to_owned()}
	out := if cond { h } else { Holder{value: "fallback".to_owned()} }
	t := out.value
	println(out.value)
	_ = t
}
', 'println(out.value)', 'use of moved value: `out.value`'},
		OwnershipModuleRejection{'conditional_channel_send_move', "
fn main() {
	cond := true
	ch := chan string{cap: 1}
	s := 'hello'.to_owned()
	ch <- if cond { s } else { '' }
	println(s)
}
", 'println(s)', 'use of moved value: `s`'},
		OwnershipModuleRejection{'if_guard_preserves_outer_owned', "
fn maybe_string() ?string {
	return 'inner'
}

fn main() {
	s := 'outer'.to_owned()
	if inner := maybe_string() {
		println(inner)
	}
	t := s
	println(s)
	_ = t
}
", 'println(s)', 'use of moved value: `s`'},
		OwnershipModuleRejection{'if_guard_moves_owned_option_source', '
struct Resource implements Owned {
	id int
}

fn maybe_resource() ?Resource {
	return Resource{id: 1}
}

fn main() {
	opt := maybe_resource()
	if r := opt {
		t := r
		_ = t
	}
	u := opt
	_ = u
}
', 'u := opt', 'use of moved value: `opt`'},
		OwnershipModuleRejection{'branch_merge_after_if', "
fn main() {
	cond := true
	s := 'hello'.to_owned()
	if cond {
		t := s
		println(t)
	}
	println(s)
}
	", 'println(s)', 'use of moved value: `s`'},
		OwnershipModuleRejection{'select_branch_merge', "
fn main() {
	ch := chan bool{cap: 1}
	mut s := 'hello'.to_owned()
	select {
		ch <- true {
			s = 'literal'
		}
		else {}
	}
	t := s
	println(s)
	_ = t
}
", 'println(s)', 'use of moved value: `s`'},
		OwnershipModuleRejection{'branch_merge_owned_assignment', "
fn main() {
	cond := true
	mut s := ''
	if cond {
		s = 'a'.to_owned()
	} else {
		s = 'b'.to_owned()
	}
	t := s
	println(s)
	_ = t
}
", 'println(s)', 'use of moved value: `s`'},
		OwnershipModuleRejection{'branch_plain_assignment_without_else_keeps_owned', "
fn main() {
	cond := true
	mut s := 'hello'.to_owned()
	if cond {
		s = ''
	}
	t := s
	println(s)
	_ = t
}
", 'println(s)', 'use of moved value: `s`'},
	])
}

fn test_ownership_veb_implicit_context_arg_moves() {
	v_bin := ownership_compiler
	fail := run_ownership_check_with_module(v_bin, 'veb_implicit_ctx_arg_move', '
import veb

pub struct Context {
	veb.Context
}

pub struct App {}

pub fn (app &App) index() veb.Result {
	s := "hello".to_owned()
	app.show(s)
	println(s)
	return veb.Result{}
}

pub fn (app &App) show(s string) veb.Result {
	_ = s
	return veb.Result{}
}

fn main() {
	app := &App{}
	_ = app
}
', 'veb', '
module veb

pub struct Context {}

pub struct Result {}
')
	assert fail.exit_code != 0
	assert fail.output.contains('use of moved value: `s`'), fail.output
	assert fail.output.contains('value moved into function `App.show`'), fail.output
}

fn test_ownership_struct_marker_and_copy_marker() {
	v_bin := ownership_compiler

	fail_qualified_marker := run_ownership_check_with_module(v_bin, 'qualified_owned_marker_ignores_main_copy', '
import foo

struct Resource implements Copy {
	id int
}

fn main() {
	r := foo.Resource{id: 1}
	r2 := r
	println(r.id)
	_ = r2
}
', 'foo', '
module foo

pub struct Resource implements Owned {
pub:
	id int
}
')
	assert fail_qualified_marker.exit_code != 0
	assert fail_qualified_marker.output.contains('use of moved value: `r`'), fail_qualified_marker.output
}

fn test_ownership_must_consume_marker() {
	check_ownership_module_acceptances('must_consume_accepted', [
		OwnershipModuleCase{'must_consume_call', '
struct Handle implements MustConsume {
	value string
}

fn consume(handle Handle) {
	println(handle.value)
}

fn main() {
	handle := Handle{value: "hello".to_owned()}
	consume(handle)
}
'},
		OwnershipModuleCase{'must_consume_receiver', '
struct Handle implements MustConsume {
	value string
}

fn (handle Handle) consume() {
	println(handle.value)
}

fn main() {
	handle := Handle{value: "hello".to_owned()}
	handle.consume()
}
'},
		OwnershipModuleCase{'must_consume_return', '
struct Handle implements MustConsume {
	value string
}

fn make() Handle {
	handle := Handle{value: "hello".to_owned()}
	return handle
}

fn consume(handle Handle) {
	println(handle.value)
}

fn main() {
	consume(make())
}
'},
		OwnershipModuleCase{'must_consume_replace_after_move', '
struct Handle implements MustConsume {
	value int
}

fn consume(handle Handle) {
	println(handle.value)
}

fn main() {
	mut handle := Handle{value: 1}
	consume(handle)
	handle = Handle{value: 2}
	consume(handle)
}
'},
	])
	exe := os.join_path(ownership_work_dir, 'must_consume_accepted', 'out') + $if windows { '.exe' } $else { '' }
	run := os.exec([exe])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['hello', 'hello', 'hello', '1', '2'], run.output

	// Keep the unqualified type name in the full diagnostic below.
	fail_dropped := run_ownership_check(ownership_compiler, 'must_consume_dropped', '
struct Handle implements MustConsume {
	value string
}

fn main() {
	handle := Handle{value: "hello".to_owned()}
	println(handle.value)
}
')
	assert fail_dropped.exit_code != 0
	assert fail_dropped.output.contains('unconsumed value `handle` of type `Handle`; types implementing `MustConsume` must be consumed before they leave scope'), fail_dropped.output

	check_ownership_rejections('must_consume_rejected', [
		OwnershipModuleRejection{'must_consume_replace', '
struct Handle implements MustConsume {
	value int
}

fn consume(handle Handle) {
	println(handle.value)
}

fn main() {
	mut handle := Handle{value: 1}
	handle = Handle{value: 2}
	consume(handle)
}
', 'mut handle := Handle{value: 1}', 'unconsumed value `handle`'},
		OwnershipModuleRejection{'must_consume_block', '
struct Handle implements MustConsume {
	value string
}

fn main() {
	{
		handle := Handle{value: "hello".to_owned()}
		println(handle.value)
	}
	println("done")
}
', 'handle := Handle{value: "hello".to_owned()}', 'unconsumed value `handle`'},
		OwnershipModuleRejection{'must_consume_conditional', '
struct Handle implements MustConsume {
	value string
}

fn consume(handle Handle) {
	println(handle.value)
}

fn run(cond bool) {
	handle := Handle{value: "hello".to_owned()}
	if cond {
		consume(handle)
	}
}

fn main() {
	run(false)
}
', 'handle := Handle{value: "hello".to_owned()}', 'unconsumed value `handle`'},
	])
}

fn test_ownership_must_consume_conflicts_with_copy() {
	res := run_ownership_check(ownership_compiler, 'must_consume_copy_conflict', '
struct Handle implements Copy, MustConsume {
	id int
}

fn main() {
	handle := Handle{id: 1}
	println(handle.id)
}
')
	assert res.exit_code != 0
	assert res.output.contains('cannot implement both `Copy` and `MustConsume`'), res.output
}

fn test_ownership_must_consume_parameter() {
	v_bin := ownership_compiler

	ok_param_job := spawn run_ownership_check(v_bin, 'must_consume_param_ok', '
interface Drop {
mut:
	drop()
}

struct Resource implements Drop {
	id int
}

fn (mut resource Resource) drop() {
	println(resource.id)
}

struct Handle implements MustConsume {
	resource Resource
}

fn forward(handle Handle) Handle {
	return handle
}

fn borrow(handle &Handle) {
	println(handle.resource.id)
}

fn mborrow(mut handle Handle) {
	println(handle.resource.id)
}

fn borrows_only() Handle {
	mut handle := Handle{resource: Resource{id: 1}}
	borrow(handle)
	mborrow(mut handle)
	return handle
}

fn main() {
	_ := forward(forward(Handle{resource: Resource{id: 2}}))
	_ := borrows_only()
}
')

	fail_param := run_ownership_check(v_bin, 'must_consume_param_leak', '
interface Drop {
mut:
	drop()
}

struct Resource implements Drop {
	id int
}

fn (mut resource Resource) drop() {
	println(resource.id)
}

struct Handle implements MustConsume {
	resource Resource
}

fn leak(handle Handle) {
	println(handle.resource.id)
}

fn main() {
	leak(Handle{resource: Resource{id: 3}})
}
')
	ok_param := ok_param_job.wait()
	assert ok_param.exit_code == 0, ok_param.output
	assert fail_param.exit_code != 0
	assert fail_param.output.contains('unconsumed value `handle` of type `Handle`; types implementing `MustConsume` must be consumed before they leave scope'), fail_param.output
}

fn test_ownership_must_consume_option_payload() {
	v_bin := ownership_compiler

	ok_job := spawn run_ownership_check(v_bin, 'must_consume_option_payload_ok', '
struct Handle implements MustConsume {
	value string
}

fn consume(handle Handle) {
	println(handle.value)
}

fn maybe(flag bool) ?Handle {
	if flag {
		return Handle{value: "hello".to_owned()}
	}
	return none
}

fn main() {
	if handle := maybe(true) {
		consume(handle)
	}
}
')

	fail := run_ownership_check(v_bin, 'must_consume_option_payload_dropped', '
struct Handle implements MustConsume {
	value string
}

fn maybe(flag bool) ?Handle {
	if flag {
		return Handle{value: "hello".to_owned()}
	}
	return none
}

fn main() {
	if handle := maybe(true) {
		println(handle.value)
	}
}
')
	ok := ok_job.wait()
	assert ok.exit_code == 0, ok.output
	assert fail.exit_code != 0
	assert fail.output.contains('unconsumed value `handle`'), fail.output
}

fn test_ownership_must_consume_capture_is_rejected() {
	v_bin := ownership_compiler

	fail_capture_job := spawn run_ownership_check(v_bin, 'must_consume_captured', '
struct Handle implements MustConsume {
	value string
}

fn main() {
	handle := Handle{value: "hello".to_owned()}
	printer := fn [handle] () {
		println(handle.value)
	}
	printer()
}
')

	ok := run_ownership_check(v_bin, 'must_consume_consumed_before_capture', '
struct Handle implements MustConsume {
	value string
}

fn consume(handle Handle) {
	println(handle.value)
}

fn main() {
	handle := Handle{value: "hello".to_owned()}
	consume(handle)
	printer := fn () {
		println("done")
	}
	printer()
}
')
	fail_capture := fail_capture_job.wait()
	assert fail_capture.exit_code != 0
	assert fail_capture.output.contains('cannot capture `handle`'), fail_capture.output
	assert ok.exit_code == 0, ok.output
}

fn test_autofree_literal_only_program_keeps_ierror_destructors() {
	v_bin := ownership_compiler
	ok_multi := run_autofree_check(v_bin, 'literal_only_mixed_output', "
fn main() {
	print('a')
	eprintln('b')
	println('c')
}
")
	assert ok_multi.exit_code == 0, ok_multi.output
}

const shape_coverage_programs = {
	'literal_only':       "fn main() {\n\tprintln('hello')\n}\n"
	'loop_accumulate':    'fn main() {\n\tmut n := 0\n\tfor i in 0 .. 4 {\n\t\tn += i\n\t}\n\tprintln(n)\n}\n'
	'string_interp':      "fn main() {\n\tname := 'world'\n\tprintln('hello \${name} \${name.len}')\n}\n"
	'array_and_map':      "fn main() {\n\tmut rows := []string{}\n\trows << 'a'.clone()\n\tmut seen := map[string]int{}\n\tseen['a'] = rows.len\n\tprintln(seen['a'])\n}\n"
	'error_propagation':  "fn parse(s string) !int {\n\tif s == '' {\n\t\treturn error('empty')\n\t}\n\treturn s.len\n}\n\nfn run() ! {\n\tn := parse('abc')!\n\tprintln(n)\n}\n\nfn main() {\n\trun() or { println(err) }\n}\n"
	'owned_struct':       "struct Row {\nmut:\n\tname  string\n\tlabel ?string\n}\n\nfn build() Row {\n\treturn Row{\n\t\tname: 'x'.clone()\n\t}\n}\n\nfn main() {\n\tr := build()\n\tprintln(r.name)\n}\n"
	'generic_fn':         "fn first[T](items []T, fallback T) T {\n\tif items.len == 0 {\n\t\treturn fallback\n\t}\n\treturn items[0]\n}\n\nfn main() {\n\tprintln(first([]string{}, 'none'.clone()))\n}\n"
	'interface_dispatch': 'interface Shape {\n\tarea() int\n}\n\nstruct Box {\n\tside int\n}\n\nfn (b Box) area() int {\n\treturn b.side * b.side\n}\n\nfn main() {\n\ts := Shape(Box{side: 3})\n\tprintln(s.area())\n}\n'
	'match_option_arms':  "struct DictHeader {\nmut:\n\tn         int\n\tis_sorted ?bool\n}\n\nstruct DataHeader {\nmut:\n\tn        int\n\tencoding string\n}\n\nstruct DataHeaderV2 {\nmut:\n\tn          int\n\tstatistics ?string\n}\n\nenum PageType {\n\tindex_page\n\tdictionary_page\n\tdata_page\n\tdata_page_v2\n}\n\nstruct PageHeader {\nmut:\n\ttyp  PageType\n\tdict ?DictHeader\n\tdata ?DataHeader\n\tv2   ?DataHeaderV2\n}\n\nfn consume(n int) !int {\n\tif n < 0 {\n\t\treturn error('negative')\n\t}\n\treturn n\n}\n\nfn take(header &PageHeader) ! {\n\tmatch header.typ {\n\t\t.index_page {}\n\t\t.dictionary_page {\n\t\t\thead := header.dict or { return error('no dictionary header') }\n\t\t\tsorted := head.is_sorted or { false }\n\t\t\tif sorted {\n\t\t\t\treturn error('sorted')\n\t\t\t}\n\t\t\tconsume(head.n)!\n\t\t}\n\t\t.data_page {\n\t\t\thead := header.data or { return error('no data header') }\n\t\t\tif head.encoding == '' {\n\t\t\t\treturn error('no encoding')\n\t\t\t}\n\t\t\tconsume(head.n)!\n\t\t}\n\t\t.data_page_v2 {\n\t\t\thead := header.v2 or { return error('no v2 header') }\n\t\t\tstats := head.statistics or { '' }\n\t\t\t_ = stats\n\t\t\tconsume(head.n)!\n\t\t}\n\t}\n}\n\nfn main() {\n\th := PageHeader{\n\t\ttyp:  .data_page\n\t\tdata: DataHeader{\n\t\t\tn:        1\n\t\t\tencoding: 'plain'\n\t\t}\n\t}\n\ttake(&h) or { println(err) }\n\tprintln('ok')\n}\n"
}

struct ShapeBuildResults {
	dropped os.Result
	freed   os.Result
}

fn test_ownership_and_autofree_build_every_program_shape() {
	names := shape_coverage_programs.keys()
	results := parallel.amap(names, fn (name string) ShapeBuildResults {
		code := shape_coverage_programs[name]
		return ShapeBuildResults{
			dropped: run_ownership_check(ownership_compiler, 'shape_drop_${name}', code)
			freed:   run_autofree_check(ownership_compiler, 'shape_free_${name}', code)
		}
	}, workers: 4)
	for i, result in results {
		name := names[i]
		assert result.dropped.exit_code == 0, '${name} under -ownership:\n${result.dropped.output}'
		assert result.freed.exit_code == 0, '${name} under -autofree:\n${result.freed.output}'
	}
}

// A custom free() type has no way to duplicate its resource, so every autofree
// path that would copy one into new owning storage must reject the program
// instead of releasing the resource twice.
const custom_free_resource = r"struct Resource {
	id  int
	ptr voidptr
}

@[unsafe]
fn (mut r Resource) free() {
	unsafe { free(r.ptr) }
}

"

struct CloneRejection {
	name     string
	source   string
	expected string
}

fn check_clone_rejections(prelude string, flags []string, cases []CloneRejection) ! {
	// Custom flags can limit diagnostics or change how a directory is compiled.
	if os.getenv('VFLAGS').trim_space() !in ['', '-gc none'] {
		results := parallel.amap(cases, fn [prelude, flags] (item CloneRejection) os.Result {
			return run_ownership_check_with_flags(ownership_compiler, item.name, prelude + item.source, flags)
		}, workers: 4)
		for i, item in cases {
			result := results[i]
			assert result.exit_code != 0, '${item.name}: expected a missing-clone error'
			assert result.output.contains(item.expected), '${item.name}: ${result.output}'
		}
		return
	}
	dir := os.join_path(ownership_work_dir, 'clone_rejections_${tempname.unique_token()}')
	os.mkdir(dir)!
	mut calls := []string{}
	for item in cases {
		source := item.source.replace_once('fn main()', 'fn ${item.name}()')
		os.write_file(os.join_path(dir, '${item.name}.v'), 'module main\n${source}')!
		calls << '\t${item.name}()'
	}
	os.write_file(os.join_path(dir, 'main.v'), prelude + '\nfn main() {\n${calls.join('\n')}\n}\n')!
	result := os.exec([ownership_compiler, ...flags, '-b', 'c', '-o', os.join_path(dir, 'out'),
		dir])
	assert result.exit_code != 0, 'expected missing-clone errors'
	errors := result.output.split_into_lines().filter(it.contains(': error: '))
	for item in cases {
		assert errors.any(it.contains('${item.name}.v:') && it.contains(item.expected)), '${item.name}: ${result.output}'
	}
}

fn test_autofree_custom_free_copies_require_clone() {
	check_clone_rejections(custom_free_resource, ['-ownership', '-autofree'], [
		CloneRejection{'custom_free_filter_requires_clone', r"fn main() {
	a := [Resource{id: 7, ptr: unsafe { malloc(64) }}]
	out := a.filter(fn (r Resource) bool {
		return r.id > 0
	})
	println(out.len)
}
", 'cannot filter array elements'},
		CloneRejection{'custom_free_map_requires_clone', r"fn main() {
	a := [Resource{id: 7, ptr: unsafe { malloc(64) }}]
	out := a.map(fn (r Resource) Resource {
		return r
	})
	println(out.len)
}
", 'cannot clone borrowed array.map result'},
		CloneRejection{'custom_free_array_clone_requires_clone', r"fn main() {
	a := [Resource{id: 7, ptr: unsafe { malloc(64) }}]
	b := a.clone()
	println(b.len)
}
", 'cannot clone array elements'},
		CloneRejection{'custom_free_map_clone_requires_clone', r"fn main() {
	m := {
		'a': Resource{id: 7, ptr: unsafe { malloc(64) }}
	}
	b := m.clone()
	println(b.len)
}
", 'cannot clone map values'},
		CloneRejection{'custom_free_borrowed_return_requires_clone', r"struct Holder {
	r Resource
}

fn read(h &Holder) Resource {
	return h.r
}

fn main() {
	h := Holder{
		r: Resource{id: 7, ptr: unsafe { malloc(64) }}
	}
	got := read(&h)
	println(got.id)
}
", 'cannot copy borrowed `Resource` value'},
	])!
}

fn test_autofree_custom_free_iteration_runs_cleanly() {
	programs := {
		'custom_free_for_array_runs': custom_free_resource + r"fn main() {
	a := [Resource{id: 7, ptr: unsafe { malloc(64) }}]
	for r in a {
		println(r.id)
	}
}
"
		'custom_free_for_map_runs':   custom_free_resource + r"fn main() {
	m := {
		'a': Resource{id: 7, ptr: unsafe { malloc(64) }}
	}
	for k, v in m {
		println(k)
		println(v.id)
	}
}
"
	}
	outputs := run_ownership_programs('custom_free_iteration', ['-ownership', '-autofree'], programs)
	assert outputs['custom_free_for_array_runs'] == '7'
	assert outputs['custom_free_for_map_runs'].split_into_lines() == ['a', '7']
}

// A custom free() type without clone() keeps moving out of its map slot under
// -autofree (the map read is not a borrowed copy), so it compiles and frees once.
fn test_autofree_custom_free_map_read_moves_out() {
	v_bin := ownership_compiler
	res := run_autofree_program(v_bin, 'custom_free_map_or_moves', custom_free_resource + r"fn main() {
	mut m := map[string]Resource{}
	m['x'] = Resource{id: 7, ptr: unsafe { malloc(64) }}
	got := m['x'] or { return }
	println(got.id)
}
")
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '7', res.output
}

fn test_autofree_struct_container_reads_run_cleanly() {
	child := r"struct Child {
	s string
}

"
	programs := {
		'struct_map_or_runs':       child + r"fn main() {
	m := {'a': Child{s: 'x'.repeat(1000)}}
	got := m['a'] or { panic('missing') }
	println(got.s.len)
}
"
		'struct_map_or_array_runs': child + r"fn main() {
	m := {'a': [Child{s: 'x'.repeat(1000)}]}
	got := m['a'] or { panic('missing') }
	println(got.len)
}
"
		'struct_array_map_runs':    child + r"fn main() {
	a := [Child{s: 'x'.repeat(1000)}]
	out := a.map(fn (c Child) Child {
		return c
	})
	println(out.len)
}
"
	}
	outputs := run_ownership_programs('struct_container_reads', ['-ownership', '-autofree'], programs)
	assert outputs['struct_map_or_runs'] == '1000'
	assert outputs['struct_map_or_array_runs'] == '1'
	assert outputs['struct_array_map_runs'] == '1'
}

// A named function that returns its by-value aggregate parameter moves a fresh
// argument into the result (no extra copy), and still runs cleanly for a named one.
fn test_autofree_named_fn_returning_struct_param_runs_cleanly() {
	v_bin := ownership_compiler
	res := run_autofree_program(v_bin, 'named_identity_struct_param_runs', r"struct Child {
	s string
}

fn make(v string) Child {
	return Child{v.repeat(100)}
}

fn identity(c Child) Child {
	return c
}

fn main() {
	a := identity(make('a'))
	x := make('b')
	y := identity(x)
	println(a.s.len + x.s.len + y.s.len)
}
")
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '300', res.output
}

fn test_ownership_projected_pointer_loans_reject_invalid_uses() {
	source := r'
struct ProjectionItem {
mut:
	text string
}

fn check_projection_mutation() {
	mut items := [ProjectionItem{text: "hello".to_owned()}]
	mut bytes := unsafe { &u8(nil) }
	unsafe {
		item := &items[0]
		bytes = item.text.str
	}
	items[0].text = "changed".to_owned()
	unsafe { assert bytes[0] == `h` }
}

struct EscapeItem {
	text string
}

fn escape() &u8 {
	items := [EscapeItem{text: "hello".to_owned()}]
	mut bytes := unsafe { &u8(nil) }
	unsafe {
		item := &items[0]
		bytes = item.text.str
	}
	return bytes
}

fn check_projection_return() {
	println(escape())
}

struct BranchItem {
mut:
	text string
}

fn check(pick_right bool) {
	mut left := [BranchItem{text: "left".to_owned()}]
	mut right := [BranchItem{text: "right".to_owned()}]
	mut bytes := unsafe { &u8(nil) }
	unsafe {
		mut item := &left[0]
		if pick_right {
			item = &right[0]
		}
		bytes = item.text.str
	}
	left[0].text = "changed".to_owned()
	right[0].text = "changed".to_owned()
	unsafe { println(bytes[0]) }
}

fn check_projection_branches() {
	check(false)
}

fn main() {
	check_projection_mutation()
	check_projection_return()
	check_projection_branches()
}
'
	res := run_ownership_check(ownership_compiler, 'borrowed_pointer_projection_rejections', source)
	assert res.exit_code != 0, res.output
	expected := {
		'items[0].text = "changed".to_owned()': 'because `items[0].text.str` is borrowed by `bytes`'
		'return bytes':                         'cannot return a reference to local storage `items`'
		'left[0].text = "changed".to_owned()':  'because `left[0].text.str` is borrowed by `bytes`'
		'right[0].text = "changed".to_owned()': 'because `right[0].text.str` is borrowed by `bytes`'
	}
	lines := source.split_into_lines()
	diagnostics := res.output.split_into_lines().filter(it.contains(': error: '))
	for statement, message in expected {
		line := lines.index('\t${statement}') + 1
		assert line > 0, statement
		assert diagnostics.any(it.contains('main.v:${line}:') && it.contains(message)), '${statement}: ${res.output}'
	}
}

fn test_ownership_clone_and_sink_move_rejections() {
	check_ownership_module_rejections('clone_and_sink_move_rejections', [
		OwnershipModuleRejection{'borrow_literal_temporary', '
fn borrowed_len(value &string) int {
	return value.len
}

fn main() {
	assert borrowed_len("literal") == 7
}
', 'assert borrowed_len("literal") == 7', 'literal argument cannot be passed as reference parameter `&string`'},
		OwnershipModuleRejection{'clone_move', "
fn main() {
	s1 := 'hello'.to_owned()
	s2 := s1.clone()
	s3 := s2
	println(s2)
	println(s1)
	_ = s3
}
", 'println(s2)', 'use of moved value: `s2`'},
		OwnershipModuleRejection{'clone_owned_temporary', "
fn main() {
	a := 'hello'.to_owned().clone()
	b := a
	println(a)
	_ = b
}
", 'println(a)', 'use of moved value: `a`'},
		OwnershipModuleRejection{'clone_owned_return_temporary', "
fn main() {
	a := make_owned().clone()
	b := a
	println(a)
	_ = b
}

fn make_owned() string {
	return 'hello'.to_owned()
}
", 'println(a)', 'use of moved value: `a`'},
		OwnershipModuleRejection{'paren_to_owned_move', "
fn main() {
	s := ('hello'.to_owned())
	t := s
	println(s)
	_ = t
}
", 'println(s)', 'use of moved value: `s`'},
		OwnershipModuleRejection{'fn_literal_capture_moves_owned', "
fn take(s string) {
	_ = s
}

fn run(f fn ()) {
	f()
}

fn main() {
	s := 'hello'.to_owned()
	run(fn [s] () {
		take(s)
	})
	println(s)
}
", 'println(s)', 'use of moved value: `s`'},
		OwnershipModuleRejection{'plain_struct_clone_unknown', '
struct Plain {
	id int
}

fn main() {
	_ := Plain{id: 1}.clone()
}
	', '_ := Plain{id: 1}.clone()', 'unknown method or field: `Plain.clone`'},
		OwnershipModuleRejection{'defer_after_return_move', "
fn take(s string) {
	_ = s
}

fn make() string {
	s := 'hello'.to_owned()
	defer {
		take(s)
	}
	return s
}

fn main() {
	_ = make()
}
", 'take(s)', 'use of moved value: `s`'},
		OwnershipModuleRejection{'blank_aggregate_sink_move', '
struct Holder {
	value string
}

fn main() {
	h := Holder{value: "hello".to_owned()}
	_ = h
	t := h.value
	_ = t
}
', 't := h.value', 'use of moved value: `h`'},
		OwnershipModuleRejection{'channel_aggregate_send_move', '
struct Holder {
	value string
}

fn main() {
	ch := chan Holder{cap: 1}
	h := Holder{value: "hello".to_owned()}
	ch <- h
	t := h.value
	_ = t
}
', 't := h.value', 'use of moved value: `h`'},
	])
}

fn test_ownership_receiver_and_field_move_rejections() {
	check_ownership_module_multi_rejections('receiver_and_field_move_rejections', [
		OwnershipModuleRejections{'move_assign', "
fn main() {
	s1 := 'hello'.to_owned()
	s2 := s1
	println(s1)
	_ = s2
}
", [
			OwnershipRejectionSite{'println(s1)', 'use of moved value: `s1`'},
			OwnershipRejectionSite{'println(s1)', 'value moved to `s2`'},
		]},
		OwnershipModuleRejections{'method_value_receiver_moves', '
struct Resource implements Owned {
	id int
}

fn (r Resource) consume() {
	_ = r
}

fn run(f fn ()) {
	f()
}

fn main() {
	r := Resource{id: 1}
	run(r.consume)
	println(r)
}
', [
			OwnershipRejectionSite{'println(r)', 'use of moved value: `r`'},
		]},
		OwnershipModuleRejections{'conditional_value_receiver_moves', '
struct Resource implements Owned {
	id int
}

fn (r Resource) consume() {
	_ = r
}

fn main() {
	cond := true
	r := Resource{id: 1}
	(if cond { r } else { Resource{id: 2} }).consume()
	println(r)
}
', [
			OwnershipRejectionSite{'println(r)', 'use of moved value: `r`'},
		]},
		OwnershipModuleRejections{'duplicate_call_move', "
fn take(a string, b string) {
	println(a)
	println(b)
}

fn main() {
	s := 'hello'.to_owned()
	take(s, s)
}
", [
			OwnershipRejectionSite{'take(s, s)', 'use of moved value: `s`'},
		]},
		OwnershipModuleRejections{'duplicate_array_move', "
fn main() {
	s := 'hello'.to_owned()
	arr := [s, s]
	println(arr.len)
}
", [
			OwnershipRejectionSite{'arr := [s, s]', 'use of moved value: `s`'},
		]},
		OwnershipModuleRejections{'return_param_literal_after_owned_call', "
fn main() {
	owned := 'hello'.to_owned()
	x := pass(owned)
	println(x)
	y := pass('literal')
	z := y
	println(y)
	_ = z
}

fn pass(s string) string {
	return s
}
	", [
			OwnershipRejectionSite{'println(y)', 'use of moved value: `y`'},
		]},
		OwnershipModuleRejections{'default_owned_field_then_duplicate_read', '
struct Resource implements Owned {
	id int
}

struct Holder {
	r Resource
}

fn main() {
	h := Holder{}
	x := h.r
	y := h.r
	_ = x
	_ = y
}
', [
			OwnershipRejectionSite{'y := h.r', 'use of moved value: `h.r`'},
		]},
		OwnershipModuleRejections{'default_to_owned_field_then_duplicate_read', '
struct Holder {
	value string = "field".to_owned()
}

fn main() {
	h := Holder{}
	x := h.value
	y := h.value
	_ = x
	_ = y
}
', [
			OwnershipRejectionSite{'y := h.value', 'use of moved value: `h.value`'},
		]},
		OwnershipModuleRejections{'fixed_array_init_owned_elements', '
fn main() {
	s := "item".to_owned()
	arr := [2]string[s, s]
	_ = arr
}
', [
			OwnershipRejectionSite{'arr := [2]string[s, s]', 'use of moved value: `s`'},
		]},
		OwnershipModuleRejections{'map_dynamic_index_then_literal_read', '
fn main() {
	s := "item".to_owned()
	m := {"k": s}
	key := "k"
	t := m[key]
	u := m["k"]
	_ = t
	_ = u
}
', [
			OwnershipRejectionSite{'u := m["k"]', 'use of moved value: `m[k]`'},
		]},
	])
}

fn test_ownership_accepts_clone_and_receiver_programs() {
	check_ownership_module_acceptances('clone_and_receiver_acceptances', [
		OwnershipModuleCase{'borrow_named_value', '
fn borrowed_len(value &string) int {
	return value.len
}

fn main() {
	value := "literal"
	assert borrowed_len(value) == 7
}
'},
		OwnershipModuleCase{'clone_assign', "
fn main() {
	s1 := 'hello'.to_owned()
	s2 := s1.clone()
	println(s1)
	println(s2)
}
"},
		OwnershipModuleCase{'plain_to_owned_method', '
struct Foo {}

fn (f Foo) to_owned() Foo {
	return f
}

fn main() {
	f := Foo{}
	g := f.to_owned()
	h := g
	println(g)
	_ = h
}
	'},
		OwnershipModuleCase{'builtin_string_receiver_borrows', "
fn main() {
	s := 'hello'.to_owned()
	println(s.contains('h'))
	println(s.contains('e'))
}
	"},
		OwnershipModuleCase{'owned_receiver_clone_returns_int', '
struct Resource implements Owned {
	id int
}

fn (r Resource) clone() int {
	return r.id
}

fn main() {
	r := Resource{id: 1}
	n := r.clone()
	m := n
	println(n)
	_ = m
}
	'},
		OwnershipModuleCase{'iclone_default_clone', '
struct Resource implements IClone {
	id int
}

fn main() {
	r := Resource{id: 7}
	c := r.clone()
	println(c.id)
}
	'},
		OwnershipModuleCase{'iclone_drop_temporary', '
interface Drop {
mut:
	drop()
}

struct Resource implements IClone, Drop {
	id int
}

fn make_resource() Resource {
	return Resource{id: 7}
}

fn (mut resource Resource) drop() {
	println(resource.id)
}

fn main() {
	_ := make_resource().clone()
}
	'},
		OwnershipModuleCase{'iclone_if_expr_clone', '
struct Resource implements IClone {
	id int
}

fn pick(cond bool, left Resource, right Resource) Resource {
	res := if cond {
		left.clone()
	} else {
		right.clone()
	}
	return res
}

fn main() {
	left := Resource{id: 7}
	right := Resource{id: 9}
	res := pick(true, left, right)
	println(res.id)
}
	'},
		OwnershipModuleCase{'plain_reassign', "
fn main() {
	mut s := 'hello'.to_owned()
	s = 'literal'
	t := s
	println(s)
	_ = t
}
"},
		OwnershipModuleCase{'defer_read_after_reassign_at_exit', "
fn main() {
	mut s := 'hello'.to_owned()
	t := s
	defer {
		println(s)
	}
	s = 'literal'
	_ = t
}
"},
	])
}

fn test_ownership_accepts_scoped_borrow_and_return_programs() {
	check_ownership_module_acceptances('scoped_borrow_and_return_acceptances', [
		OwnershipModuleCase{'function_defer_return_branch_does_not_leak', "
fn main() {
	cond := false
	s := 'hello'.to_owned()
	if cond {
		defer(fn) {
			println(s)
		}
		return
	}
	t := s
	_ = t
}
"},
		OwnershipModuleCase{'function_defer_loop_return_does_not_leak', "
fn main() {
	cond := false
	s := 'hello'.to_owned()
	for cond {
		defer(fn) {
			println(s)
		}
		return
	}
	t := s
	_ = t
}
"},
		OwnershipModuleCase{'fn_literal_shadow_param_return', "
fn main() {
	s := 'hello'.to_owned()
	f := fn (s string) string {
		return s
	}
	println(s)
	_ = f
}
	"},
		OwnershipModuleCase{'scoped_owned_local', "
fn main() {
	cond := true
	s := 'outer'.to_owned()
	if cond {
		inner := 'inner'.to_owned()
		t := inner
		println(t)
	}
	println(s)
}
"},
		OwnershipModuleCase{'if_guard_scoped_owned_local', "
fn maybe_string() ?string {
	return 'inner'
}

fn main() {
	s := 'outer'.to_owned()
	if inner := maybe_string() {
		t := inner
		println(t)
	}
	println(s)
}
	"},
		OwnershipModuleCase{'reassign_ref_releases_borrow', "
fn main() {
	mut s := 's'.to_owned()
	mut t := 't'.to_owned()
	mut r := &s
	r = &t
	u := s
	println(u)
	_ = r
}
"},
		OwnershipModuleCase{'block_borrow_released', "
fn main() {
	s := 'hello'.to_owned()
	{
		r := &s
		_ = r
	}
	u := s
	println(u)
}
"},
		OwnershipModuleCase{'borrow_call', "
fn borrow(s &string) {
	_ = s
}

fn main() {
	s := 'hello'.to_owned()
	borrow(&s)
	println(s)
}
"},
		OwnershipModuleCase{'return_local_owned', "
fn make() string {
	s := 'hello'.to_owned()
	return s
}

fn main() {
	s := make()
	println(s)
}
"},
		OwnershipModuleCase{'cloned_return_param_literal_after_owned_call', "
fn main() {
	owned := 'hello'.to_owned()
	x := pass(owned)
	println(x)
	y := pass('literal')
	z := y.clone()
	assert z == y
	assert unsafe { z.str != y.str }
	println(y)
}

fn pass(s string) string {
	return s
}
	"},
	])
}

fn test_ownership_accepts_return_and_array_storage_programs() {
	check_ownership_module_acceptances('return_and_array_storage_acceptances', [
		OwnershipModuleCase{'nested_fn_literal_return_ignored', "
fn run(f fn () string) {
	_ = f
}

fn outer() string {
	run(fn () string {
		return 'hello'.to_owned()
	})
	return ''
}

fn main() {
	s := outer()
	t := s
	println(s)
	_ = t
}
"},
		OwnershipModuleCase{'multi_return_reassign_plain_slot', "
fn make() (string, int) {
	return 'literal', 0
}

fn main() {
	mut s := 'hello'.to_owned()
	s, _ = make()
	t := s
	println(s)
	_ = t
}
"},
		OwnershipModuleCase{'owned_swap_multi_assign', "
fn main() {
	mut a := 'left'.to_owned()
	mut b := 'right'.to_owned()
	a, b = b, a
	x := a
	y := b
	_ = x
	_ = y
}
"},
		OwnershipModuleCase{'return_conditional_move_does_not_leak', "
fn f(cond bool) string {
	s := 'x'.to_owned()
	return if cond {
		t := s
		_ = t
		''
	} else {
		''
	}
}

fn g() {
	s := 'y'.to_owned()
	println(s)
}

fn main() {
	_ = f(false)
	g()
}
"},
		OwnershipModuleCase{'whole_overwrite_clears_owned_field', '
struct Holder {
mut:
	value string
}

fn main() {
	mut h := Holder{value: "field".to_owned()}
	old := h.value
	h = Holder{value: ""}
	t := h.value
	println(h.value)
	_ = old
	_ = t
}
'},
		OwnershipModuleCase{'array_loop_dynamic_append_return', '
fn split_parts(glob string) []string {
	mut parts := []string{}
	for i := 0; i < glob.len; i++ {
		if glob[i] == `,` {
			parts << glob[0..i].to_owned()
		}
	}
	parts << glob[0..].to_owned()
	return parts
}

fn main() {
	parts := split_parts("a,b")
	println(int_str(parts.len))
}
'},
		OwnershipModuleCase{'array_first_call_arg_clones_element', '
fn sink(s string) {
	_ = s
}

fn main() {
	mut arr := ["item".to_owned()]
	sink(arr.first())
	x := arr[0]
	_ = x
}
'},
		OwnershipModuleCase{'array_pop_discard_updates_length', '
fn main() {
	mut arr := ["item".to_owned()]
	arr.pop()
	arr << "literal"
	x := arr[0]
	y := x
	println(x)
	_ = y
}
'},
		OwnershipModuleCase{'array_pop_call_arg_updates_length', '
fn sink(s string) {
	_ = s
}

fn main() {
	mut arr := ["item".to_owned()]
	sink(arr.pop())
	arr << "literal"
	x := arr[0]
	y := x
	println(x)
	_ = y
}
'},
		OwnershipModuleCase{'array_alias_insert_keeps_receiver', '
type Strings = []string

struct State {
mut:
	values map[string]string
}

fn (mut state State) reset() {
	state.values = map[string]string{}
}

fn main() {
	mut values := Strings{}
	values.insert(0, "item".to_owned())
	println(values.len)
	mut state := State{}
	state.reset()
}
'},
	])
}

fn test_ownership_accepts_branch_and_scope_programs() {
	check_ownership_module_acceptances('branch_and_scope_acceptances', [
		OwnershipModuleCase{'scoped_owned_field_removed', '
struct Holder {
	value string
}

fn main() {
	{
		s := "old".to_owned()
		h := Holder{value: s}
		t := h.value
		_ = t
	}
	h := Holder{value: ""}
	t := h.value
	println(h.value)
	_ = t
}
'},
		OwnershipModuleCase{'unsafe_expression_scope_drop', '
fn use_owned(flag bool, pointer voidptr) {
	if pointer == unsafe { nil } {
		return
	}
	if flag {
		value := "owned".to_owned()
		println(value)
	} else {
		println("not owned")
	}
}

fn main() {
	use_owned(true, voidptr(1))
}
'},
		OwnershipModuleCase{'branch_sibling_isolation', "
fn main() {
	cond := true
	s := 'hello'.to_owned()
	if cond {
		t := s
		println(t)
	} else {
		println(s)
	}
}
"},
		OwnershipModuleCase{'branch_local_borrow_released', "
fn main() {
	cond := true
	s := 'hello'.to_owned()
	if cond {
		r := &s
		_ = r
	}
	u := s
	println(u)
}
"},
		OwnershipModuleCase{'match_return_branch_isolation', "
fn main() {
	x := 0
	s := 'hello'.to_owned()
	match x {
		0 {
			t := s
			println(t)
			return
		}
		else {}
	}
	println(s)
}
"},
		OwnershipModuleCase{'labeled_break_targets_outer_loop', "
fn main() {
	mut s := 'hello'.to_owned()
	outer:
	for {
		for {
			break outer
		}
		t := s
		_ = t
	}
	u := s
	_ = u
}
"},
		OwnershipModuleCase{'labeled_continue_targets_outer_loop', "
fn main() {
	mut i := 0
	mut s := 'hello'.to_owned()
	outer:
	for i < 1 {
		i++
		for {
			continue outer
		}
		t := s
		_ = t
	}
	u := s
	_ = u
}
"},
		OwnershipModuleCase{'branch_plain_assignment_clears_owned', "
fn main() {
	cond := true
	mut s := 'hello'.to_owned()
	if cond {
		s = ''
	} else {
		s = ''
	}
	t := s
	println(s)
	_ = t
}
"},
		OwnershipModuleCase{'exhaustive_match_plain_assignment_clears_owned', "
enum Pick {
	a
	b
}

fn main() {
	p := Pick.a
	mut s := 'hello'.to_owned()
	match p {
		.a {
			s = ''
		}
		.b {
			s = ''
		}
	}
	t := s
	println(s)
	_ = t
}
"},
		OwnershipModuleCase{'exhaustive_sum_match_plain_assignment_clears_owned', "
struct A {}
struct B {}
type Choice = A | B

fn main() {
	c := Choice(A{})
	mut s := 'hello'.to_owned()
	match c {
		A {
			s = ''
		}
		B {
			s = ''
		}
	}
	t := s
	println(s)
	_ = t
}
"},
	])
}

fn test_ownership_owned_result_and_marker_rejections() {
	check_ownership_module_multi_rejections('owned_result_and_marker_rejections', [
		OwnershipModuleRejections{'if_expr_owned_result', "
fn main() {
	cond := true
	s := 'hello'.to_owned()
	x := if cond { s } else { 'fallback'.to_owned() }
	println(s)
	y := x
	println(x)
	_ = y
}
", [
			OwnershipRejectionSite{'println(s)', 'use of moved value: `s`'},
			OwnershipRejectionSite{'println(x)', 'use of moved value: `x`'},
		]},
		OwnershipModuleRejections{'match_expr_owned_result', "
fn main() {
	n := 0
	s := 'hello'.to_owned()
	x := match n {
		0 { s }
		else { 'fallback'.to_owned() }
	}
	println(s)
	y := x
	println(x)
	_ = y
}
", [
			OwnershipRejectionSite{'println(s)', 'use of moved value: `s`'},
			OwnershipRejectionSite{'println(x)', 'use of moved value: `x`'},
		]},
		OwnershipModuleRejections{'or_fallback_owned_result', "
fn maybe() ?string {
	return none
}

fn main() {
	s := 'hello'.to_owned()
	x := maybe() or { s }
	println(s)
	y := x
	println(x)
	_ = y
}
", [
			OwnershipRejectionSite{'println(s)', 'use of moved value: `s`'},
			OwnershipRejectionSite{'println(x)', 'use of moved value: `x`'},
		]},
		OwnershipModuleRejections{'aggregate_copy_moves_owned_field', '
struct Holder {
	value string
}

fn main() {
	s := "field".to_owned()
	h := Holder{value: s}
	h2 := h
	t := h2.value
	println(h2.value)
	println(h.value)
	_ = t
}
', [
			OwnershipRejectionSite{'println(h2.value)', 'use of moved value: `h2.value`'},
			OwnershipRejectionSite{'println(h.value)', 'use of moved value: `h`'},
		]},
		OwnershipModuleRejections{'array_len_init_owned_element', '
fn main() {
	s := "item".to_owned()
	arr := []string{len: 2, init: s}
	println(s)
	t := arr[0]
	println(arr[0])
	_ = t
}
', [
			OwnershipRejectionSite{'println(s)', 'use of moved value: `s`'},
			OwnershipRejectionSite{'println(arr[0])', 'use of moved value: `arr[*]`'},
		]},
		OwnershipModuleRejections{'loop_post_body_local_scope', '
fn main() {
	mut cond := true
	for ; cond; j++ {
		mut j := 0
		cond = false
		_ = j
	}
	}
', [
			OwnershipRejectionSite{'for ; cond; j++ {', 'undefined variable `j`'},
		]},
		OwnershipModuleRejections{'branch_borrow_merge', "
fn main() {
	cond := true
	other := 'other'.to_owned()
	s := 'hello'.to_owned()
	mut r := &other
	if cond {
		r = &s
	}
	u := s
	println(u)
	_ = r
}
", [
			OwnershipRejectionSite{'u := s', 'cannot move `s` because it is borrowed by `r`'},
		]},
		OwnershipModuleRejections{'params_field_borrow_then_move', '
@[params]
struct Cfg {
	r &string
	v string
}

fn foo(cfg Cfg) {
	_ = cfg
}

fn main() {
	s := "field".to_owned()
	foo(r: &s, v: s)
}
', [
			OwnershipRejectionSite{'foo(r: &s, v: s)', 'cannot move `s` because it is borrowed'},
		]},
		OwnershipModuleRejections{'owned_struct', '
struct Resource implements Owned {
	id int
}

fn main() {
	r := Resource{id: 1}
	r2 := r
	println(r.id)
	_ = r2
}
', [
			OwnershipRejectionSite{'println(r.id)', 'use of moved value: `r`'},
		]},
		OwnershipModuleRejections{'generic_owned_struct', '
struct Box[T] implements Owned {
	value T
}

fn main() {
	b := Box[string]{value: "x"}
	b2 := b
	println(b.value)
	_ = b2
}
', [
			OwnershipRejectionSite{'println(b.value)', 'use of moved value: `b`'},
		]},
	])
}

fn test_ownership_payload_and_call_argument_rejections() {
	check_ownership_module_multi_rejections('payload_and_call_argument_rejections', [
		OwnershipModuleRejections{'generic_interface_owned_marker', '
interface Marker[T, U] {}

struct Resource implements Marker[int, string], Owned {
	id int
}

fn main() {
	r := Resource{id: 1}
	r2 := r
	println(r.id)
	_ = r2
}
', [
			OwnershipRejectionSite{'println(r.id)', 'use of moved value: `r`'},
		]},
		OwnershipModuleRejections{'option_owned_payload', '
struct Resource implements Owned {
	id int
}

fn dup(o ?Resource) {
	o2 := o
	o3 := o
	_ = o2
	_ = o3
}

fn main() {}
', [
			OwnershipRejectionSite{'o3 := o', 'use of moved value: `o`'},
		]},
		OwnershipModuleRejections{'result_owned_payload', '
struct Resource implements Owned {
	id int
}

fn dup(r !Resource) {
	r2 := r
	r3 := r
	_ = r2
	_ = r3
}

fn main() {}
', [
			OwnershipRejectionSite{'r3 := r', 'use of moved value: `r`'},
		]},
		OwnershipModuleRejections{'fn_literal_owned_param_from_call', "
fn take(s string) {
	_ = s
}

fn main() {
	f := fn (s string) {
		take(s)
		println(s)
	}
	f('hello'.to_owned())
}
", [
			OwnershipRejectionSite{'println(s)', 'use of moved value: `s`'},
		]},
		OwnershipModuleRejections{'move_call', "
fn take(s string) {
	_ = s
}

fn main() {
	s := 'hello'.to_owned()
	take(s)
	println(s)
}
", [
			OwnershipRejectionSite{'println(s)', 'use of moved value: `s`'},
			OwnershipRejectionSite{'println(s)', 'value moved into function `move_call.take`'},
		]},
		OwnershipModuleRejections{'collapsed_struct_owned_fields', '
@[params]
struct ParamsCfg {
	s string
}

struct PlainCfg {
	s string
}

fn dup_params(params_cfg ParamsCfg) {
	t := params_cfg.s
	println(params_cfg.s)
	_ = t
}

fn dup_plain(plain_cfg PlainCfg) {
	t := plain_cfg.s
	println(plain_cfg.s)
	_ = t
}

fn dup_variadic(cfgs ...PlainCfg) {
	t := cfgs[0].s
	println(cfgs[0].s)
	_ = t
}

fn main() {
	params_owned := "params".to_owned()
	plain_owned := "plain".to_owned()
	variadic_owned := "variadic".to_owned()
	dup_params(s: params_owned)
	dup_plain(s: plain_owned)
	dup_variadic(s: variadic_owned)
}
', [
			OwnershipRejectionSite{'println(params_cfg.s)', 'use of moved value: `params_cfg.s`'},
			OwnershipRejectionSite{'println(plain_cfg.s)', 'use of moved value: `plain_cfg.s`'},
			OwnershipRejectionSite{'println(cfgs[0].s)', 'use of moved value: `cfgs[0].s`'},
		]},
	])
}

fn test_ownership_accepts_copy_programs() {
	check_ownership_module_acceptances('copy_acceptances', [
		OwnershipModuleCase{'copy_struct', '
struct Small implements Copy {
	id int
}

fn main() {
	s1 := Small{id: 1}
	s2 := s1
	println(s1.id)
	println(s2.id)
}
'},
		OwnershipModuleCase{'copy_borrowed_projections', r'
struct Item {
	value int
	text string
}

fn main() {
	items := [Item{value: 42, text: "hello".to_owned()}]
	item := &items[0]
	alias := item
	value := u8(alias.value)
	mut out := [0]
	out[0] = alias.value
	assert value == 42
	assert out[0] == 42
	unsafe {
		bytes := alias.text.str
		assert bytes[0] == `h`
	}
}
'},
	])
}

fn test_autofree_accepts_aggregate_transfer_programs() {
	check_autofree_module_acceptances('autofree_aggregate_transfer_acceptances', [
		OwnershipModuleCase{'returned_pointer_aggregate_drop', '
struct HeapBox {
	err IError = none
}

fn make_heap_box() &HeapBox {
	mut value := HeapBox{}
	return &value
}

fn main() {
	_ := make_heap_box()
	println("ok")
}
'},
		OwnershipModuleCase{'nested_aggregate_transfer', '
struct Data {
	value ?string
}

fn main() {
	value := "owned".to_owned()
	mut rows := map[string]Data{}
	rows["key"] = Data{
		value: ?string(value)
	}
	println(rows.len)
}
'},
	])
}

fn test_ownership_global_move_rejections() {
	check_ownership_module_rejections('global_move_rejections', [
		OwnershipModuleRejection{'inferred_owned_global', '
struct Resource implements Owned {
	id int
}

__global g = Resource{id: 1}

fn main() {
	x := g
	y := g
	_ = x
	_ = y
}
', 'x := g', 'cannot move owned global `g`'},
		OwnershipModuleRejection{'forward_owned_global', '
__global g Resource

struct Resource implements Owned {
	id int
}

fn main() {
	x := g
	y := g
	_ = x
	_ = y
}
', 'x := g', 'cannot move owned global `g`'},
		OwnershipModuleRejection{'to_owned_global', '
__global g = "global".to_owned()

fn main() {
	x := g
	y := g
	_ = x
	_ = y
}
', 'x := g', 'cannot move owned global `g`'},
		OwnershipModuleRejection{'owned_return_global', '
__global g = make()

fn make() string {
	return "global".to_owned()
}

fn main() {
	x := g
	y := g
	_ = x
	_ = y
}
', 'x := g', 'cannot move owned global `g`'},
		OwnershipModuleRejection{'global_call_return_owned_descendant', '
struct Holder {
	value string
}

__global h = make_holder()

fn make_holder() Holder {
	return Holder{value: "global".to_owned()}
}

fn main() {
	x := h.value
	y := h.value
	_ = x
	_ = y
}
', 'x := h.value', 'cannot move owned global `h.value`'},
		OwnershipModuleRejection{'global_aggregate_owned_descendant_move', '
struct Holder {
	value string
}

__global h = Holder{value: "global".to_owned()}

fn main() {
	x := h
	y := x.value
	println(x.value)
	_ = y
}
', 'x := h', 'cannot move owned global `h`'},
		OwnershipModuleRejection{'global_array_owned_entry', '
__global g = ["global".to_owned()]

fn main() {
	x := g[0]
	y := g[0]
	_ = x
	_ = y
}
', 'x := g[0]', 'cannot move owned global `g[0]`'},
		OwnershipModuleRejection{'global_assoc_owned_field', '
struct Holder {
	value string
}

__global g = Holder{...Holder{}, value: "global".to_owned()}

fn main() {
	x := g.value
	y := g.value
	_ = x
	_ = y
}
', 'x := g.value', 'cannot move owned global `g.value`'},
	])
}

fn test_ownership_drops_generic_with_qualified_argument_in_option() {
	v_bin := ownership_compiler
	name := 'qualified_generic_option_drop'
	result := run_ownership_check_with_module(v_bin, name, r'
import owner

type Filter = owner.Slot[&owner.Label, bool]

struct Holder {
	filter ?Filter
}

fn create(released chan bool) Holder {
	return Holder{filter: owner.new_slot[&owner.Label, bool](released)}
}

fn main() {
	released := chan bool{cap: 2}
	{
		holder := create(released)
		assert holder.filter != none
	}
	mut was_released := false
	assert released.try_pop(mut was_released) == .success
	assert was_released
	assert released.try_pop(mut was_released) == .not_ready
}
', 'owner', r'
module owner

pub struct Label {}

pub struct Slot[A, R] implements Drop {
	released chan bool
}

pub fn new_slot[A, R](released chan bool) Slot[A, R] {
	return Slot[A, R]{
		released: released
	}
}

pub fn (mut slot Slot[A, R]) drop() {
	slot.released <- true
}
')
	assert result.exit_code == 0, result.output
	binary := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([binary])
	assert run.exit_code == 0, run.output
}

fn test_ownership_generic_array_default_keeps_module_scope() {
	v_bin := ownership_compiler
	name := 'generic_array_default_module_scope'
	result := run_ownership_check_with_module(v_bin, name, r'
import owner

fn default_number() int {
	return -1
}

fn main() {
	count := 2
	boxes := []owner.Box[int]{len: count}
	assert boxes[0].value == 42
	assert boxes[1].value == 42
}
', 'owner', r'
module owner

fn default_number() int {
	return 42
}

pub struct Box[T] {
pub:
	value T = T(default_number())
}
')
	assert result.exit_code == 0, result.output
	binary := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([binary])
	assert run.exit_code == 0, run.output
}

fn test_ownership_retains_destructors_for_explicit_generic_drops() {
	v_bin := ownership_compiler
	name := 'explicit_generic_drop'
	res := run_ownership_check(v_bin, name, r'
struct Tracked implements Drop {
	text string
	released chan int
}

fn report_drop(released chan int, length int) {
	released <- length
}

fn (mut tracked Tracked) drop() {
	report_drop(tracked.released, tracked.text.len)
	drop_owned(tracked.text)
}

fn destroy[T](address voidptr) {
	payload := unsafe { &T(address) }
	drop_owned(*payload)
	unsafe { free(payload) }
}

fn main() {
	released := chan int{cap: 2}
	address := unsafe { memdup(&Tracked{text: "drop".to_owned(), released: released}, int(sizeof(Tracked))) }
	destroy[Tracked](address)
	assert <-released == 4
	mut extra := 0
	assert released.try_pop(mut extra) == .not_ready
}
')
	assert res.exit_code == 0, res.output
	binary := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([binary])
	assert run.exit_code == 0, run.output
}

// The autofree cleanup of clone and filter results must not change what plain
// `-ownership` accepts: neither result makes the parameter it is passed to an owner.
fn test_ownership_ignores_autofree_clone_and_filter_results() {
	v_bin := ownership_compiler

	clone_arg := run_ownership_check(v_bin, 'clone_arg_keeps_param_borrowed', '
fn decimal_end(text string, start int) int {
	return start + text.len
}

fn capture(filename string) int {
	first := decimal_end(filename, 0)
	return decimal_end(filename, first)
}

fn main() {
	source := "ab"
	assert capture(source.clone()) == 4
}
')
	assert clone_arg.exit_code == 0, clone_arg.output

	filter_result := run_ownership_check(v_bin, 'filter_result_is_not_moved', '
fn count(ids ?[]u64) int {
	values := ids or { return 0 }
	return values.len
}

fn main() {
	all := [u64(1), 2, 3]
	missing := all.filter(it > 1)
	first := count(missing)
	second := count(missing)
	assert first + second == 4
}
')
	assert filter_result.exit_code == 0, filter_result.output
}

fn test_borrowed_drop_field_conversion_is_rejected() {
	v_bin := ownership_compiler
	// An interface init or alias conversion copies its source into a new owner.
	// Copying a borrowed Drop field must be rejected like any other by-value use
	// instead of creating a second owner that double frees.
	alias_cast := run_ownership_check(v_bin, 'borrowed_drop_alias_cast', '
type Alias = Resource

struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

struct Holder {
	r Resource
}

fn make_alias(h &Holder) Alias {
	return Alias(h.r)
}

fn main() {
	h := Holder{}
	_ := make_alias(&h)
}
')
	assert alias_cast.exit_code != 0
	assert alias_cast.output.contains('cannot copy borrowed'), alias_cast.output

	interface_cast := run_ownership_check(v_bin, 'borrowed_drop_interface_cast', '
interface Runner {
	id() int
}

struct Resource implements Runner, Drop {
	id int
}

fn (mut r Resource) drop() {}

fn (r Resource) id() int {
	return r.id
}

struct Holder {
	r Resource
}

fn make_runner(h &Holder) Runner {
	return Runner(h.r)
}

fn main() {
	h := Holder{}
	_ := make_runner(&h)
}
')
	assert interface_cast.exit_code != 0
	assert interface_cast.output.contains('cannot copy borrowed'), interface_cast.output
}

fn ownership_module_build_command(name string, cases []OwnershipModuleCase) []string {
	root := os.join_path(ownership_work_dir, name)
	main := write_ownership_module_cases(root, cases)
	return [ownership_compiler, '-ownership', '-b', 'c', '-o', os.join_path(root, 'out'), main]
}

fn check_ownership_build_cases(name string, prelude string, cases map[string]string, expected_errors map[string]string) {
	// Custom flags can limit diagnostics or change how a project is resolved.
	if os.getenv('VFLAGS').trim_space() !in ['', '-gc none'] {
		for key, result in run_ownership_cases(ownership_compiler, prelude, cases) {
			if expected := expected_errors[key] {
				assert result.exit_code != 0, key
				assert result.output.contains(expected), '${key}: ${result.output}'
			} else {
				assert result.exit_code == 0, '${key}: ${result.output}'
			}
		}
		return
	}
	mut accepted := []OwnershipModuleCase{}
	mut rejected := []OwnershipModuleCase{}
	for key, source in cases {
		item := OwnershipModuleCase{key, prelude + source}
		if key in expected_errors {
			rejected << item
		} else {
			accepted << item
		}
	}
	// Link the accepted cases separately so an expected error cannot mask a build failure.
	valid := ownership_module_build_command('${name}_accepted', accepted)
	invalid := ownership_module_build_command('${name}_rejected', rejected)
	job := spawn os.exec(valid)
	failed := os.exec(invalid)
	built := job.wait()
	assert built.exit_code == 0, built.output
	assert failed.exit_code != 0, failed.output
	errors := failed.output.split_into_lines().filter(it.contains(': error: '))
	for key, expected in expected_errors {
		assert errors.any(it.contains('${key}.v:') && it.contains(expected)), '${key}: ${failed.output}'
	}
}

fn test_ownership_spawn_handle_outlives_borrowed_local() {
	prelude := '
fn read(p &int) int {
	return *p
}
'
	cases := {
		'spawn_handle_outlives_borrowed_local': '
fn main() {
	x := 1
	h := spawn read(unsafe { &x })
	_ = h
	println(x)
}
'
		'spawn_handle_joined_before_local':     '
fn main() {
	x := 1
	h := spawn read(unsafe { &x })
	println(h.wait())
	println(x)
}
'
		'spawn_handle_passed_to_joiner':        '
fn join(h thread int) int {
	return h.wait()
}

fn main() {
	x := 1
	h := spawn read(unsafe { &x })
	println(join(h))
	println(x)
}
'
		'spawn_handle_renamed_and_joined':      '
fn main() {
	x := 1
	h := spawn read(unsafe { &x })
	g := h
	println(g.wait())
	println(x)
}
'
		'spawn_handle_appended_and_joined':     '
fn main() {
	x := 1
	h := spawn read(unsafe { &x })
	mut threads := []thread int{}
	threads << h
	println(threads.wait())
	println(x)
}
'
		'spawn_handle_captured_and_joined':     '
fn main() {
	x := 1
	h := spawn read(unsafe { &x })
	f := fn [h] () {
		println(h.wait())
	}
	f()
	k := spawn read(unsafe { &x })
	g := fn [k] () int {
		return k.wait()
	}
	println(g())
	println(x)
}
'
		'spawn_handle_outlives_inner_local':    '
fn main() {
	{
		y := 2
		t := spawn read(unsafe { &y })
		_ = t
	}
	println(1)
}
'
	}
	check_ownership_build_cases('spawn_borrow', prelude, cases, {
		'spawn_handle_outlives_borrowed_local': 'thread handle `h` outlives borrowed local `x`; call `h.wait()` first'
		'spawn_handle_outlives_inner_local':    'thread handle `t` outlives borrowed local `y`; call `t.wait()` first'
	})
}

fn test_ownership_spawn_borrow_on_early_return() {
	prelude := '
fn read(s &string) int {
	return s.len
}
'
	cases := {
		'thread_borrow_early_return':  r"
fn work(n int) {
	s := 'text ${n}'.to_owned()
	t := spawn read(unsafe { &s })
	if n == 1 {
		return
	}
	println(t.wait())
}

fn main() {
	work(1)
}
"
		'thread_borrow_propagation':   r"
fn check(n int) ! {
	if n == 1 {
		return error('stop')
	}
}

fn work(n int) ! {
	s := 'text ${n}'.to_owned()
	t := spawn read(unsafe { &s })
	check(n)!
	println(t.wait())
}

fn main() {
	work(1) or { println(err) }
}
"
		'thread_borrow_waited_first':  r"
fn work(n int) {
	s := 'text ${n}'.to_owned()
	t := spawn read(unsafe { &s })
	println(t.wait())
	if n == 1 {
		return
	}
	println(n)
}

fn main() {
	work(1)
}
"
		'thread_borrow_return_wait':   r"
fn work(n int) int {
	s := 'text ${n}'.to_owned()
	t := spawn read(unsafe { &s })
	return t.wait()
}

fn main() {
	println(work(1))
}
"
		'thread_borrow_deferred_wait': r"
fn work(n int) {
	s := 'text ${n}'.to_owned()
	t := spawn read(unsafe { &s })
	defer {
		println(t.wait())
	}
	if n == 1 {
		return
	}
	println(n)
}

fn main() {
	work(1)
}
"
	}
	expected := 'thread handle `t` outlives borrowed local `s`; call `t.wait()` first'
	check_ownership_build_cases('thread_return', prelude, cases, {
		'thread_borrow_early_return': expected
		'thread_borrow_propagation':  expected
	})
}

fn test_ownership_unwaited_spawn_handle_is_rejected() {
	prelude := '
fn work() int {
	return 7
}
'
	cases := {
		'spawn_handle_never_waited':         '
fn main() {
	{
		t := spawn work()
	}
	println(1)
}
'
		'spawn_handle_explicitly_discarded': '
fn main() {
	t := spawn work()
	_ = t
	println(1)
}
'
		'spawn_handle_waited':               '
fn main() {
	t := spawn work()
	println(t.wait())
}
'
		'spawn_handle_waited_in_defer':      '
fn main() {
	t := spawn work()
	defer {
		println(t.wait())
	}
	println(1)
}
'
		'spawn_handle_not_bound':            '
fn main() {
	_ := spawn work()
	println(1)
}
'
	}
	expected := 'thread handle `t` is never waited; call `t.wait()` or pass it on'
	check_ownership_build_cases('unwaited_spawn', prelude, cases, {
		'spawn_handle_never_waited':         expected
		'spawn_handle_explicitly_discarded': expected
	})
}

fn test_borrowed_cloneable_field_interface_cast_is_cloned() {
	// The clone-or-reject rule for an interface cast applies to the concrete source
	// type: a borrowed struct that can be cloned is cloned before it is boxed.
	code := '
interface Shape {
	area() int
}

struct Rect {
	name string
	w    int
}

fn (r Rect) area() int {
	return r.w
}

struct Holder {
	r Rect
}

fn get_shape(h &Holder) Shape {
	return Shape(h.r)
}

fn main() {
	h := Holder{
		r: Rect{
			name: "r".repeat(4)
			w:    8
		}
	}
	s := get_shape(&h)
	println(s.area())
	if s is Rect {
		println(s.name)
	}
	println(h.r.name)
}
'
	check_ownership_outputs([
		OwnershipOutputCase{'borrowed_cloneable_interface_cast_ownership', code, ['-ownership'], '8\nrrrr\nrrrr'},
		OwnershipOutputCase{'borrowed_cloneable_interface_cast_autofree', code, [
			'-ownership',
			'-autofree',
		], '8\nrrrr\nrrrr'},
	])
}

fn test_unrelated_zero_argument_result_keeps_local_storage() {
	v_bin := ownership_compiler
	name := 'unrelated_zero_argument_result_storage'
	compiled := run_ownership_check(v_bin, name, '
fn C.memset(voidptr, int, u64) voidptr

struct Owner {
mut:
	value i32
}

fn (mut o Owner) destroy() {
	C.memset(&o.value, 0, u64(sizeof(i32)))
}

fn read() !u8 {
	return 7
}

fn main() {
	mut o := Owner{value: 1}
	o.destroy()
	assert o.value == 0
	assert read()! == 7
}
')
	assert compiled.exit_code == 0, compiled.output
	binary := os.join_path(ownership_work_dir, name, 'out')
	generated := os.read_file(binary + '.c') or { panic(err) }
	// The zero-argument narrow Result carries no provenance from `o`, so the
	// escaping scan must not move `o` to the heap for `destroy`.
	assert generated.contains('main__Owner o = '), 'local was moved to the heap'
	assert generated.contains('Owner__destroy(&o)'), 'local storage was not borrowed'
	assert !generated.contains('main__Owner* o = '), 'local was moved to the heap'
	run := os.exec([binary])
	assert run.exit_code == 0, run.output
}

fn test_ownership_spread_append_existing_interface_values() {
	v_bin := ownership_compiler
	// A spread append copies interface values, but their boxed payloads stay
	// owned by the source array. The destination has to receive them without the
	// source releasing them again at scope exit (heap-use-after-free / double free).
	code := '
interface Value {}

fn main() {
	values := [Value("IT"), Value("US")]
	mut params := []Value{}
	params << ...values
	assert params.len == 2
	assert "\${params}" == "[Value(\'IT\'), Value(\'US\')]"
}
'
	name := 'spread_append_existing_interface_values'
	build := run_ownership_check_with_flags(v_bin, name, code, ['-ownership', '-gc', 'none'])
	assert build.exit_code == 0, build.output
	binary := os.join_path(ownership_work_dir, name, 'out') + $if windows { '.exe' } $else { '' }
	run := os.exec([binary])
	assert run.exit_code == 0, run.output
}

const append_variants = {
	'spread': '...values'
	'plain':  'values'
}

// Share the type definitions but run each append variant in its own process.
fn run_append_source_programs(name string, flag string, code string) {
	build := run_ownership_check_with_flags(ownership_compiler, name, code + r'
fn main() {
	match arguments()[1] {
		"plain" { plain() }
		"spread" { spread() }
		else { panic("unknown append variant") }
	}
}
', [flag, '-gc', 'none'])
	assert build.exit_code == 0, build.output
	binary := os.join_path(ownership_work_dir, name, 'out') + $if windows { '.exe' } $else { '' }
	for variant in append_variants.keys() {
		run := os.exec([binary, variant])
		assert run.exit_code == 0, '${name} ${variant}: ${run.output}'
	}
}

fn test_ownership_append_keeps_source_with_tracked_elements() {
	// Elements tracked one by one are moved individually, so the append must not
	// also empty the source array: its length stays observable.
	mut code := '
struct Item {
	name string
}
'
	for variant, op in append_variants {
		code += '
fn strings_${variant}() {
	values := ["a".repeat(2), "b".repeat(2)]
	mut params := []string{}
	params << ${op}
	assert params == ["aa", "bb"]
	assert values.len == 2
}

fn items_${variant}() {
	values := [Item{"a".repeat(2)}, Item{"b".repeat(2)}]
	mut params := []Item{}
	params << ${op}
	assert params.len == 2
	assert params[1].name == "bb"
	assert values.len == 2
}

fn ${variant}() {
	strings_${variant}()
	items_${variant}()
}
'
	}
	run_append_source_programs('append_tracked_source', '-ownership', code)
}

fn test_autofree_append_interface_values_keeps_source_readable() {
	// -autofree keeps V aliasing semantics: appending interface values, which
	// have no default clone, must leave the source readable and must not
	// release the shared boxed payloads twice.
	mut code := '
interface Value {}
'
	for variant, op in append_variants {
		code += '
fn ${variant}() {
	values := [Value("IT"), Value("US")]
	mut params := []Value{}
	params << ${op}
	assert values.len == 2
	assert "\${values}" == "[Value(\'IT\'), Value(\'US\')]"
	assert "\${params}" == "[Value(\'IT\'), Value(\'US\')]"
}
'
	}
	run_append_source_programs('autofree_append_interface', '-autofree', code)
}

fn test_ownership_accepts_params_struct_aggregate_fields() {
	check_ownership_module_acceptances('params_struct_aggregate_acceptances', [
		OwnershipModuleCase{'owning_struct_field', '
struct Group {
	values []string
}

@[params]
struct Config {
	group Group
}

fn consume(config Config) string {
	return config.group.values[0]
}

fn main() {
	group := Group{
		values: ["one"]
	}
	println(consume(group: group))
}
'},
		OwnershipModuleCase{'nested_array_field', '
@[params]
struct Config {
	values [][]string
}

fn consume(config Config) int {
	return config.values.len
}

fn main() {
	values := [["one"]]
	println(consume(values: values))
}
'},
		OwnershipModuleCase{'owning_map_field', '
@[params]
struct Config {
	values map[string][]string
}

fn consume(config Config) int {
	return config.values.len
}

fn main() {
	values := map[string][]string{}
	println(consume(values: values))
}
'},
	])
}

fn test_ownership_params_struct_owning_field_move_rejections() {
	check_ownership_module_rejections('params_owning_field_move_rejections', [
		OwnershipModuleRejection{'owning_struct_field_reuse', '
struct Group {
	values []string
}

@[params]
struct Config {
	group Group
}

fn consume(config Config) {
	_ = config
}

fn main() {
	group := Group{
		values: ["one"]
	}
	consume(group: group)
	println(group.values)
}
', 'println(group.values)', 'use of moved value: `group`'},
	])
}

fn test_ownership_accepts_distinct_const_map_keys() {
	check_ownership_module_acceptances('distinct_const_map_keys', [
		OwnershipModuleCase{'distinct_keys', '
const first_key = "a"
const second_key = "b"

fn main() {
	mut values := map[string]string{}
	values["a"] = "b"
	values["b"] = "c"
	first := values[first_key] or { "" }
	second := values[second_key] or { "" }
	println(first + second)
}
'},
	])
}

fn test_ownership_const_map_key_reuse_rejections() {
	check_ownership_module_rejections('const_map_key_reuse_rejections', [
		OwnershipModuleRejection{'same_const_key_twice', '
const first_key = "a"

fn main() {
	mut values := map[string]string{}
	values["a"] = "b"
	first := values[first_key] or { "" }
	second := values[first_key] or { "" }
	println(first + second)
}
', 'second := values[first_key] or { "" }', 'use of moved value: `values[a]`'},
		OwnershipModuleRejection{'local_shadowing_builtin_const_map_key', '
fn main() {
	mut arr := map[int]string{}
	arr[5] = "x".repeat(2)
	max_u8 := 5
	a := arr[max_u8] or { "" }
	b := arr[5] or { "" }
	println(a)
	println(b)
}
', 'b := arr[5] or { "" }', 'use of moved value: `arr[*]`'},
		OwnershipModuleRejection{'local_shadowing_builtin_const_array_index', '
fn main() {
	mut arr := []string{len: 6, init: "x".repeat(2)}
	max_u8 := 5
	a := arr[max_u8]
	b := arr[5]
	println(a)
	println(b)
}
', 'b := arr[5]', 'use of moved value: `arr[*]`'},
		OwnershipModuleRejection{'const_keys_with_different_spellings', '
const ka = 1
const kb = 0x1

fn main() {
	mut arr := map[int]string{}
	arr[1] = "x".repeat(2)
	a := arr[ka] or { "" }
	b := arr[kb] or { "" }
	println(a)
	println(b)
}
', 'b := arr[kb] or { "" }', 'use of moved value: `arr[1]`'},
		OwnershipModuleRejection{'const_key_and_hex_literal_key', '
const ka = 1

fn main() {
	mut arr := map[int]string{}
	arr[1] = "x".repeat(2)
	a := arr[ka] or { "" }
	b := arr[0x1] or { "" }
	println(a)
	println(b)
}
', 'b := arr[0x1] or { "" }', 'use of moved value: `arr[1]`'},
		OwnershipModuleRejection{'literal_keys_with_different_spellings', '
fn main() {
	mut arr := map[int]string{}
	arr[1] = "x".repeat(2)
	a := arr[1] or { "" }
	b := arr[0b0_1] or { "" }
	println(a)
	println(b)
}
', 'b := arr[0b0_1] or { "" }', 'use of moved value: `arr[1]`'},
		OwnershipModuleRejection{'char_and_int_literal_keys', '
fn main() {
	mut arr := map[rune]string{}
	arr[97] = "x".repeat(2)
	a := arr[`a`] or { "" }
	b := arr[97] or { "" }
	println(a)
	println(b)
}
', 'b := arr[97] or { "" }', 'use of moved value: `arr[97]`'},
	])
}

fn test_ownership_map_literal_key_stays_usable() {
	v_bin := ownership_compiler
	name := 'map_literal_key_reuse'
	code := '
fn main() {
	key := "a".to_owned()
	values := {
		key: "one"
	}
	println(key)
	println(values)
}
'
	result := run_ownership_check_with_flags(v_bin, name, code, ['-gc', 'none', '-ownership'])
	assert result.exit_code == 0, result.output
	binary := os.join_path(ownership_work_dir, name, 'out') + $if windows { '.exe' } $else { '' }
	run := os.exec([binary])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == "a\n{'a': 'one'}", run.output
}

fn test_ownership_json2_any_clone() {
	check_ownership_module_acceptances('json2_any_clone_acceptance', [
		OwnershipModuleCase{'clone_is_independent', '
import json2

fn take(v json2.Any) int {
	return v.as_map().len
}

fn main() {
	value := json2.Any(map[string]json2.Any{
		"name": json2.Any("demo")
		"tags": json2.Any(["a", "b"])
	})
	duplicate := value.clone()
	println(take(value))
	m := duplicate.as_map()
	println(m.len)
	println((m["tags"] or { json2.null }).as_array().len)
}
'},
	])
}

fn test_interface_borrowed_reads_do_not_require_clone() {
	cases := {
		'interface_array_iteration_readonly':        r'
interface Widget {
mut:
	init()
}

struct Label {}

fn (mut label Label) init() {}

fn main() {
	values := [
		Widget(Label{}),
	]
	for value in values {
		_ = value
	}
}
'
		'interface_map_iteration_readonly':          r'
interface Value {}

fn main() {
	values := map[string]Value{
		"key": Value(1)
	}
	for key, value in values {
		assert key == "key"
		assert value is int
	}
}
'
		'interface_smartcast_return':                r'
interface Empty {}

interface Named {
	name string
}

struct Item {
	name string
}

fn convert(value Empty) ?Named {
	if value is Named {
		return value
	}
	return none
}

fn main() {
	result := convert(Empty(Item{"x"})) or { panic("missing") }
	assert result.name == "x"
}
'
		'interface_mut_guard_through_pointer_field': r'
interface Counter {
mut:
	next() int
}

struct RealCounter {
mut:
	n int
}

fn (mut counter RealCounter) next() int {
	counter.n++
	return counter.n
}

struct Holder {
mut:
	slot ?Counter
}

fn make_counter() ?&RealCounter {
	return &RealCounter{}
}

fn main() {
	mut holder := &Holder{}
	value := make_counter()
	holder.slot = value
	if mut counter := holder.slot {
		assert counter.next() == 1
		assert counter.next() == 2
	}
}
'
		'interface_deref_argument':                  r'
interface Named {
	name() string
}

struct Record {
	label string
}

fn (r &Record) name() string {
	return r.label
}

fn read(item ?Named) string {
	value := item or { return "" }
	return value.name()
}

fn main() {
	mut boxed := Named(Record{"record"})
	pointer := &boxed
	assert read(*pointer) == "record"
}
'
	}
	run_ownership_programs('interface_borrowed_reads', ['-ownership'], cases)
}

fn run_ownership_cases(v_bin string, prelude string, cases map[string]string) map[string]os.Result {
	names := cases.keys()
	results := parallel.amap(names, fn [v_bin, prelude, cases] (name string) os.Result {
		return run_ownership_check(v_bin, name, prelude + cases[name])
	}, workers: 4)
	mut by_name := map[string]os.Result{}
	for i, name in names {
		by_name[name] = results[i]
	}
	return by_name
}

fn check_ownership_rejections(name string, cases []OwnershipModuleRejection) {
	// Custom flags can limit diagnostics or change how a project is resolved.
	if os.getenv('VFLAGS').trim_space() !in ['', '-gc none'] {
		results := parallel.amap(cases, fn (item OwnershipModuleRejection) os.Result {
			return run_ownership_check(ownership_compiler, item.name, item.source)
		}, workers: 4)
		for i, item in cases {
			result := results[i]
			assert result.exit_code != 0, item.name
			assert result.output.contains(item.expected), '${item.name}: ${result.output}'
		}
		return
	}
	check_ownership_module_rejections(name, cases)
}

fn test_interface_loop_view_binding_cannot_move_out() {
	// An interface loop binding is a shallow view of its container slot: moving it
	// into another owner would let both owners drop the same heap box.
	prelude := r'
interface Drop {
mut:
	drop()
}

interface Value {
	name() string
}

struct Res implements Drop {
mut:
	s string
}

fn (mut r Res) drop() {}

fn (r &Res) name() string {
	return r.s
}
'
	// Share the interface types and run each read in a separate process.
	build := run_ownership_check(ownership_compiler, 'interface_loop_view_reads', prelude + r'
fn read_view() {
	values := [Value(Res{s: "a".repeat(3)})]
	mut total := 0
	for v in values {
		_ = v
		total += v.name().len
	}
	println(total)
}

// A local copied from a smartcast view can still be read.
fn read_smartcast_local() {
	values := [Value(Res{s: "a".repeat(3)})]
	for v in values {
		if v is Res {
			w := Value(v)
			println(w.name())
		}
	}
}

fn main() {
	match arguments()[1] {
		"view" { read_view() }
		"smartcast" { read_smartcast_local() }
		else { panic("unknown fixture") }
	}
}
')
	assert build.exit_code == 0, build.output
	exe := os.join_path(ownership_work_dir, 'interface_loop_view_reads', 'out') + $if windows { '.exe' } $else { '' }
	for name, expected in {
		'view':      '3'
		'smartcast': 'aaa'
	} {
		run := os.exec([exe, name])
		assert run.exit_code == 0, '${name}: ${run.output}'
		assert run.output.trim_space() == expected, '${name}: ${run.output}'
	}
	check_ownership_rejections('interface_loop_view_rejections', [
		OwnershipModuleRejection{'interface_loop_view_push', prelude + r'
fn main() {
	values := [Value(Res{s: "a".repeat(3)})]
	mut keep := []Value{}
	for v in values {
		keep << v
	}
	println(keep.len)
}
', 'keep << v', 'cannot copy borrowed'},
		OwnershipModuleRejection{'interface_loop_view_copy_push', prelude + r'
fn main() {
	values := [Value(Res{s: "a".repeat(3)})]
	mut keep := []Value{}
	for v in values {
		w := v
		keep << w
	}
	println(keep.len)
}
', 'keep << w', 'cannot copy borrowed'},
		OwnershipModuleRejection{'interface_map_loop_view_push', prelude + r'
fn main() {
	values := {
		"k": Value(Res{s: "a".repeat(3)})
	}
	mut keep := []Value{}
	for _, v in values {
		keep << v
	}
	println(keep.len)
}
', 'keep << v', 'cannot copy borrowed'},
		OwnershipModuleRejection{'interface_loop_view_smartcast_push', prelude + r'
fn main() {
	values := [Value(Res{s: "a".repeat(3)})]
	mut keep := []Value{}
	for v in values {
		if v is Res {
			keep << v
		}
	}
	println(keep.len)
}
', 'keep << v', 'cannot copy borrowed'},
		OwnershipModuleRejection{'interface_loop_view_smartcast_rebox', prelude + r'
fn main() {
	values := [Value(Res{s: "a".repeat(3)})]
	mut keep := []Value{}
	for v in values {
		if v is Res {
			keep << Value(v)
		}
	}
	println(keep.len)
}
', 'keep << Value(v)', 'cannot copy borrowed'},
		OwnershipModuleRejection{'interface_loop_view_map_set', prelude + r'
fn main() {
	values := [Value(Res{s: "a".repeat(3)})]
	mut m := map[string]Value{}
	for v in values {
		m["k"] = v
	}
	println(m.len)
}
', 'm["k"] = v', 'cannot copy borrowed'},
		OwnershipModuleRejection{'interface_loop_view_smartcast_local_rebox', prelude + r'
fn main() {
	values := [Value(Res{s: "a".repeat(3)})]
	mut keep := []Value{}
	for v in values {
		if v is Res {
			w := Value(v)
			keep << w
		}
	}
	println(keep.len)
}
', 'keep << w', 'cannot copy borrowed'},
		OwnershipModuleRejection{'interface_loop_view_smartcast_local_copy', prelude + r'
fn run() []Value {
	values := [Value(Res{s: "a".repeat(3)})]
	mut keep := []Value{}
	for v in values {
		if v is Res {
			w := v
			keep << w
		}
	}
	return keep
}

fn main() {
	k := run()
	println(k[0].name())
}
', 'keep << w', 'cannot copy borrowed'},
		OwnershipModuleRejection{'interface_loop_view_closure_capture', prelude + r'
fn pick() fn () string {
	values := [Value(Res{s: "a".repeat(3)})]
	mut f := fn () string {
		return ""
	}
	for v in values {
		f = fn [v] () string {
			return v.name()
		}
	}
	return f
}

fn main() {
	f := pick()
	println(f())
}
', 'f = fn [v] () string {', 'cannot copy borrowed'},
		OwnershipModuleRejection{'interface_loop_view_closure_capture_local', prelude + r'
fn main() {
	values := [Value(Res{s: "a".repeat(3)})]
	mut fs := []fn () string{}
	for v in values {
		fs << fn [v] () string {
			return v.name()
		}
	}
	println(fs.len)
}
', 'fs << fn [v] () string {', 'cannot copy borrowed'},
		OwnershipModuleRejection{'interface_loop_view_smartcast_local_capture', prelude + r'
fn main() {
	values := [Value(Res{s: "a".repeat(3)})]
	mut fs := []fn () string{}
	for v in values {
		if v is Res {
			w := Value(v)
			fs << fn [w] () string {
				return w.name()
			}
		}
	}
	println(fs.len)
}
', 'fs << fn [w] () string {', 'cannot copy borrowed'},
		OwnershipModuleRejection{'interface_loop_view_smartcast_local_map_set', prelude + r'
fn main() {
	values := [Value(Res{s: "a".repeat(3)})]
	mut m := map[string]Value{}
	for v in values {
		if v is Res {
			w := v
			m["k"] = w
		}
	}
	println(m.len)
}
', 'm["k"] = w', 'cannot copy borrowed'},
		// A temporary container has no name for its view bindings to borrow from.
		OwnershipModuleRejection{'interface_loop_view_temp_array', prelude + r'
fn main() {
	for v in [Value(Res{s: "a".repeat(3)})] {
		println(v.name())
	}
}
', 'for v in [Value(Res{s: "a".repeat(3)})] {', 'cannot iterate over ownership-bearing array element'},
		OwnershipModuleRejection{'interface_loop_view_temp_map', prelude + r'
fn main() {
	for _, v in {
		"k": Value(Res{s: "a".repeat(3)})
	} {
		println(v.name())
	}
}
', 'for _, v in {', 'cannot iterate over ownership-bearing map value'},
		// Returning a local copied from a smartcast view escapes the container's storage.
		OwnershipModuleRejection{'interface_loop_view_smartcast_local_return', prelude + r'
fn run() ?Value {
	values := [Value(Res{s: "a".repeat(3)})]
	for v in values {
		if v is Res {
			w := Value(v)
			return w
		}
	}
	return none
}

fn main() {
	k := run() or { return }
	println(k.name())
}
', 'return w', 'cannot return a reference to local storage `values`'},
	])
}

fn test_interface_deref_argument_cannot_be_retained_by_callee() {
	// A deref argument `*p` shares the pointee's interface box. A callee that can store
	// its by-value parameter in caller-visible storage would keep that box after the
	// pointee's owner dropped it.
	prelude := r'
interface Drop {
mut:
	drop()
}

interface Value {
	name() string
}

struct Res implements Drop {
mut:
	s string
}

fn (mut r Res) drop() {}

fn (r &Res) name() string {
	return r.s
}

struct Holder {
mut:
	v Value
}
'
	check_ownership_rejections('interface_deref_arg_rejections', [
		OwnershipModuleRejection{'interface_deref_arg_stored_in_mut_param', prelude + r'
fn store(mut h Holder, v Value) {
	h.v = v
}

fn fill(mut h Holder, src &Value) {
	store(mut h, *src)
}

fn main() {
	mut h := Holder{v: Value(Res{s: "z".repeat(2)})}
	{
		src := Holder{v: Value(Res{s: "a".repeat(2)})}
		fill(mut h, &src.v)
	}
	println(h.v.name())
}
', 'store(mut h, *src)', 'cannot copy borrowed'},
		OwnershipModuleRejection{'interface_deref_arg_appended_to_mut_array', prelude + r'
fn keep(mut arr []Value, v Value) {
	arr << v
}

fn main() {
	mut arr := []Value{}
	{
		vals := [Value(Res{s: "a".repeat(2)})]
		p := &vals[0]
		keep(mut arr, *p)
	}
	println(arr[0].name())
}
', 'keep(mut arr, *p)', 'cannot copy borrowed'},
	])
}

fn test_mut_guard_through_pointer_cannot_move_out() {
	v_bin := ownership_compiler
	// `if mut v := ptr.field` aliases the pointee's payload: moving the binding into
	// another owner would let both owners drop the same heap box.
	prelude := r'
interface Drop {
mut:
	drop()
}

interface Value {
	name() string
}

struct Res implements Drop {
mut:
	s string
}

fn (mut r Res) drop() {}

fn (r &Res) name() string {
	return r.s
}

struct Box {
mut:
	v ?Value
}

fn take(v Value) int {
	return v.name().len
}
'
	check_ownership_rejections('mut_guard_ptr_rejections', [
		OwnershipModuleRejection{'mut_guard_ptr_push', prelude + r'
fn run(b &Box) []Value {
	mut keep := []Value{}
	if mut v := b.v {
		keep << v
	}
	return keep
}

fn main() {
	bx := Box{v: Value(Res{s: "a".repeat(3)})}
	k := run(&bx)
	println(k.len)
}
', 'keep << v', 'cannot copy borrowed'},
		// `w := v` re-lends the mutable guard borrow, which conflicts with the guard itself.
		OwnershipModuleRejection{'mut_guard_ptr_copy', prelude + r'
fn run(b &Box) []Value {
	mut keep := []Value{}
	if mut v := b.v {
		w := v
		keep << w
	}
	return keep
}

fn main() {
	bx := Box{v: Value(Res{s: "a".repeat(3)})}
	println(run(&bx).len)
}
', 'w := v', 'cannot borrow `b.v` as mutable more than once'},
		OwnershipModuleRejection{'mut_guard_ptr_smartcast_local_copy', prelude + r'
fn run(b &Box) []Value {
	mut keep := []Value{}
	if mut v := b.v {
		if mut v is Res {
			w := v
			keep << w
		}
	}
	return keep
}

fn main() {
	bx := Box{v: Value(Res{s: "a".repeat(3)})}
	println(run(&bx).len)
}
', 'keep << w', 'cannot copy borrowed'},
		OwnershipModuleRejection{'mut_guard_ptr_smartcast_local_rebox', prelude + r'
fn run(b &Box) []Value {
	mut keep := []Value{}
	if mut v := b.v {
		if mut v is Res {
			w := Value(v)
			keep << w
		}
	}
	return keep
}

fn main() {
	bx := Box{v: Value(Res{s: "a".repeat(3)})}
	println(run(&bx).len)
}
', 'keep << w', 'cannot copy borrowed'},
		OwnershipModuleRejection{'mut_guard_ptr_closure_capture', prelude + r'
fn pick(b &Box) fn () string {
	mut f := fn () string {
		return ""
	}
	if mut v := b.v {
		f = fn [v] () string {
			return v.name()
		}
	}
	return f
}

fn work() fn () string {
	bx := Box{v: Value(Res{s: "a".repeat(3)})}
	return pick(&bx)
}

fn main() {
	f := work()
	println(f())
}
', 'f = fn [v] () string {', 'cannot copy borrowed'},
		OwnershipModuleRejection{'mut_guard_ptr_return', prelude + r'
fn run(b &Box) ?Value {
	if mut v := b.v {
		return v
	}
	return none
}

fn main() {
	bx := Box{v: Value(Res{s: "a".repeat(3)})}
	k := run(&bx) or { return }
	println(k.name())
}
', 'return v', 'cannot copy borrowed'},
		OwnershipModuleRejection{'mut_guard_ptr_pass', prelude + r'
fn run(b &Box) int {
	if mut v := b.v {
		return take(v)
	}
	return 0
}

fn main() {
	bx := Box{v: Value(Res{s: "a".repeat(3)})}
	println(run(&bx))
}
', 'return take(v)', 'cannot copy borrowed'},
	])
	readonly := prelude + r'
fn run(b &Box) int {
	if mut v := b.v {
		return v.name().len * 2
	}
	return 0
}

fn main() {
	bx := Box{v: Value(Res{s: "a".repeat(3)})}
	println(run(&bx))
}
'
	ok := run_ownership_check(v_bin, 'mut_guard_ptr_readonly', readonly)
	assert ok.exit_code == 0, ok.output
	run := os.exec([os.join_path(ownership_work_dir, 'mut_guard_ptr_readonly', 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '6', run.output
}

fn test_ownership_container_reference_borrows_end_at_last_use() {
	check_ownership_module_acceptances('container_reference_borrows_end', [
		OwnershipModuleCase{'array_reference_loop', r'
fn main() {
	mut row := [3, 5]
	mut entries := [&row]
	for mut values in &entries {
		assert values.len == 2
	}
	row[0] = 9
	assert row == [9, 5]
}
'},
		OwnershipModuleCase{'map_reference_loop', r'
fn main() {
	mut row := [3, 5]
	mut entries := map[string]&[]int{
		"a": &row
	}
	for _, mut values in &entries {
		assert values.len == 2
	}
	row[0] = 9
	assert row == [9, 5]
}
'},
		OwnershipModuleCase{'array_reference_discarded', r'
fn main() {
	mut row := [3, 5]
	entries := [&row]
	_ = entries
	row[0] = 9
	assert row == [9, 5]
}
'},
	])
}

fn test_ownership_heap_reference_forwarded_through_call() {
	check_ownership_module_acceptances('heap_reference_forwarded', [
		OwnershipModuleCase{'forward_heap_item', r'
@[heap]
struct HeapForwardItem {
	value int
}

fn forward(item &HeapForwardItem) &HeapForwardItem {
	return item
}

fn make_item() &HeapForwardItem {
	item := HeapForwardItem{
		value: 7
	}
	return forward(&item)
}

fn main() {
	item := make_item()
	assert item.value == 7
}
'},
	])
}

// A forwarded `@[heap]` value without owned storage stays readable after the
// function that created it returns.
fn test_ownership_heap_reference_forwarded_through_call_runs() {
	v_bin := ownership_compiler
	name := 'heap_reference_forwarded_runs'
	build := run_ownership_check_with_flags(v_bin, name, r'
@[heap]
struct HeapForwardRunItem {
	value int
	extra i64
}

fn forward(item &HeapForwardRunItem) &HeapForwardRunItem {
	return item
}

fn make_item(value int) &HeapForwardRunItem {
	item := HeapForwardRunItem{
		value: value
		extra: i64(value) * 3
	}
	return forward(&item)
}

fn main() {
	first := make_item(7)
	mut others := []&HeapForwardRunItem{}
	for i in 0 .. 64 {
		others << make_item(i)
	}
	println(first.value)
	println(first.extra)
	println(others[63].extra)
}
', ['-ownership', '-gc', 'none'])
	assert build.exit_code == 0, build.output
	run := os.exec([os.join_path(ownership_work_dir, name, 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '7\n21\n189', run.output
}

// A `@[heap]` local that owns storage is still dropped when its function returns,
// so a reference forwarded through a call must not escape it. An element type
// that is dropped (here with a Drop that reads the reference) keeps the loan of
// a container alive until the container's scope ends.
fn test_ownership_dropped_storage_keeps_forwarded_and_container_loans() {
	check_ownership_module_rejections('dropped_storage_keeps_loans', [
		OwnershipModuleRejection{'forward_heap_item_with_string', r"
@[heap]
struct HeapOwnedItem {
	value int
	name  string
}

fn forward(item &HeapOwnedItem) &HeapOwnedItem {
	return item
}

fn make_item() &HeapOwnedItem {
	item := HeapOwnedItem{
		value: 7
		name:  'n'.repeat(5)
	}
	return forward(&item)
}

fn main() {
	item := make_item()
	println(item.name.clone())
}
", 'return forward(&item)', 'cannot return a reference to local storage `item`'},
		OwnershipModuleRejection{'forward_heap_item_field', r"
@[heap]
struct HeapOwnedField {
	value int
	name  string
}

fn forward_s(s &string) &string {
	return s
}

fn field_ref() &string {
	item := HeapOwnedField{
		value: 7
		name:  'n'.repeat(5)
	}
	return forward_s(&item.name)
}

fn main() {
	name := field_ref()
	println(name.clone())
}
", 'return forward_s(&item.name)', 'cannot return a reference to local storage `item`'},
		OwnershipModuleRejection{'drop_element_container_loan', r"
struct DropReader implements Drop {
	p &[]string
}

fn (mut w DropReader) drop() {
	println((*w.p)[0])
}

fn main() {
	mut row := ['abc'.repeat(3), 'def'.repeat(2)]
	entries := [DropReader{&row}]
	println(entries.len)
	mut other := row
	other = ['y'.repeat(2)]
	println(other.len)
}
", 'mut other := row', 'cannot move `row` because it is borrowed by `entries[0].p`'},
	])
}

// https://github.com/vlang/v/issues/34064 : reusing a result guard binding name in
// sibling guards must keep each cleanup inside the scope that owns it.
fn test_ownership_result_guard_cleanup_stays_in_scope() {
	check_ownership_module_acceptances('result_guard_cleanup_scope', [
		OwnershipModuleCase{'sibling_result_guards', r"
struct GuardPayload {
	reason string
}

fn payload_pair() (int, !GuardPayload) {
	return 1, GuardPayload{'payload'}
}

fn main() {
	for flag in [true, false] {
		_, item := match flag {
			true { payload_pair() }
			else { 2, unsafe { error('failed') } }
		}
		if got := item {
			assert got.reason == 'payload'
		} else {
			assert err.msg() == 'failed'
		}
		_, other_item := if flag {
			payload_pair()
		} else {
			2, unsafe { error('other failure') }
		}
		if got := other_item {
			assert got.reason == 'payload'
		} else {
			assert err.msg() == 'other failure'
		}
	}
}
"},
	])
}

fn test_ownership_thread_panic_recovery_is_independent() {
	v_bin := ownership_compiler
	name := 'thread_panic_recovery'
	build := run_ownership_check_with_flags(v_bin, name, r"
fn worker(id int) string {
	defer {
		recover()
	}
	panic('odd ${id}')
}

fn main() {
	mut threads := []thread string{}
	for _ in 0 .. 10 {
		threads << spawn worker(1)
	}
	results := threads.wait()
	assert results.all(it == '')
}
", ['-ownership', '-gc', 'none'])
	assert build.exit_code == 0, build.output
	binary := os.join_path(ownership_work_dir, name, 'out') + $if windows { '.exe' } $else { '' }
	for _ in 0 .. 5 {
		run := os.exec([binary])
		assert run.exit_code == 0, run.output
	}
}

fn test_ownership_sum_pointer_payload_moves_with_wrapper() {
	v_bin := ownership_compiler
	// A sum with a pointer variant carries its loan: a by-value method call on
	// the wrapper moves that loan instead of being rejected as a use of the
	// pointee, and the pointer payload stays valid (#34042).
	code := '
struct None {}

type Maybe[T] = None | T

fn (m Maybe[T]) or_else[T](fallback T) T {
	return match m {
		T { m }
		None { fallback }
	}
}

fn main() {
	value := 123
	ptr := &value
	some := Maybe[&int](ptr)
	fallback := 0
	held := some.or_else(&fallback)
	assert *held == 123
	println(*held)
}
'
	name := 'sum_pointer_payload_moves_with_wrapper'
	build_job := spawn run_ownership_check(v_bin, name, code)

	// The wrapper itself is still borrowed by `other`, so it cannot move.
	borrowed := run_ownership_check(v_bin, 'sum_borrowed_wrapper_move', '
struct None {}

type Maybe[T] = None | T

fn (m Maybe[T]) or_else[T](fallback T) T {
	return match m {
		T { m }
		None { fallback }
	}
}

fn main() {
	value := 123
	ptr := &value
	some := Maybe[&int](ptr)
	other := &some
	fallback := 0
	held := some.or_else(&fallback)
	assert *held == 123
	assert *other == some
}
')
	compiled := build_job.wait()
	assert compiled.exit_code == 0, compiled.output
	run := os.exec([os.join_path(ownership_work_dir, name, 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '123', run.output
	assert borrowed.exit_code != 0
	assert borrowed.output.contains('cannot move `some` because it borrows'), borrowed.output
}

fn test_borrowed_drop_field_value_receiver_is_rejected() {
	v_bin := ownership_compiler
	res := run_ownership_check(v_bin, 'borrowed_drop_value_receiver', '
struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn (r Resource) id() int {
	return r.id
}

struct Holder {
	r Resource
}

fn measure(h &Holder) int {
	return h.r.id()
}

fn main() {
	h := Holder{}
	println(measure(&h))
}
')
	assert res.exit_code != 0
	assert res.output.contains('cannot copy borrowed'), res.output
}

fn test_borrowed_cloneable_drop_field_value_receiver_is_cloned() {
	v_bin := ownership_compiler
	res := run_ownership_check(v_bin, 'borrowed_cloneable_drop_value_receiver', '
struct Resource implements Drop {
	id  int
	ptr voidptr
}

fn (mut r Resource) drop() {
	println("drop " + r.id.str())
	unsafe { free(r.ptr) }
}

fn (r &Resource) clone() Resource {
	return Resource{
		id:  r.id + 100
		ptr: unsafe { malloc(64) }
	}
}

fn (r Resource) id() int {
	return r.id
}

struct Holder {
	r Resource
}

fn measure(h &Holder) int {
	return h.r.id()
}

fn measure_mut(mut h Holder) int {
	return h.r.id()
}

fn main() {
	mut h := Holder{
		r: Resource{
			id:  7
			ptr: unsafe { malloc(64) }
		}
	}
	println(measure(&h))
	println(measure_mut(mut h))
	println("after")
}
')
	assert res.exit_code == 0, res.output
	run := os.exec([os.join_path(ownership_work_dir, 'borrowed_cloneable_drop_value_receiver', 'out')])
	assert run.exit_code == 0, run.output
	// Each call drops its own clone; the field is dropped once, with its holder.
	assert run.output.trim_space() == 'drop 107\n107\ndrop 107\n107\nafter\ndrop 7', run.output
}

fn test_borrowed_drop_operator_operands_are_cloned_or_rejected() {
	v_bin := ownership_compiler
	// An overloaded operator lowers to a call whose by-value parameters are
	// owned and dropped by the callee. A borrowed operand must not be a shallow
	// copy of live storage.
	rejection_job := spawn run_ownership_check(v_bin, 'borrowed_drop_operator_reject', '
struct Resource implements Drop {
	id  int
	ptr voidptr
}

fn (a Resource) < (b Resource) bool {
	return a.id < b.id
}

fn (mut r Resource) drop() {
	unsafe { free(r.ptr) }
}

struct Holder {
	r Resource
}

fn compare(a &Holder, b &Holder) bool {
	return a.r < b.r
}

fn main() {
	a := Holder{
		r: Resource{id: 7, ptr: unsafe { malloc(64) }}
	}
	b := Holder{
		r: Resource{id: 8, ptr: unsafe { malloc(128) }}
	}
	println(compare(&a, &b))
}
')

	// With a compatible clone() each operand owns an independent copy, so the
	// operator and the original owners each drop their own storage once.
	cloned := run_ownership_check(v_bin, 'borrowed_drop_operator_clone', '
struct Resource implements Drop {
	id  int
	ptr voidptr
}

fn (r &Resource) clone() Resource {
	return Resource{
		id:  r.id
		ptr: unsafe { malloc(64) }
	}
}

fn (a Resource) < (b Resource) bool {
	return a.id < b.id
}

fn (a Resource) == (b Resource) bool {
	return a.id == b.id
}

fn (mut r Resource) drop() {
	println("drop " + r.id.str())
	unsafe { free(r.ptr) }
}

struct Holder {
	r Resource
}

fn compare_lt(a &Holder, b &Holder) bool {
	return a.r < b.r
}

fn compare_gt(a &Holder, b &Holder) bool {
	return a.r > b.r
}

fn compare_eq(a &Holder, b &Holder) bool {
	return a.r == b.r
}

fn main() {
	a := Holder{
		r: Resource{id: 7, ptr: unsafe { malloc(64) }}
	}
	b := Holder{
		r: Resource{id: 8, ptr: unsafe { malloc(128) }}
	}
	println(compare_lt(&a, &b))
	println(compare_gt(&a, &b))
	println(compare_eq(&a, &b))
	println("after")
}
')
	reject := rejection_job.wait()
	assert reject.exit_code != 0
	assert reject.output.contains('cannot copy borrowed'), reject.output
	assert cloned.exit_code == 0, cloned.output
	run := os.exec([os.join_path(ownership_work_dir, 'borrowed_drop_operator_clone', 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.contains('after'), run.output
	// Two clones per comparison plus the two originals at scope exit.
	assert run.output.split_into_lines().filter(it.starts_with('drop')).len == 8, run.output
}

fn test_borrowed_drop_string_interp_field_is_cloned_or_rejected() {
	v_bin := ownership_compiler
	// Interpolating a borrowed field calls its value-receiver str(), which owns
	// and drops its parameter.
	rejection_job := spawn run_ownership_check(v_bin, 'borrowed_drop_interp_reject', '
struct Resource implements Drop {
	id  int
	ptr voidptr
}

fn (r Resource) str() string {
	return "res" + r.id.str()
}

fn (mut r Resource) drop() {
	unsafe { free(r.ptr) }
}

struct Holder {
	r Resource
}

fn render(h &Holder) string {
	return "\${h.r}"
}

fn main() {
	h := Holder{
		r: Resource{id: 7, ptr: unsafe { malloc(64) }}
	}
	println(render(&h))
}
')

	cloned := run_ownership_check(v_bin, 'borrowed_drop_interp_clone', '
struct Resource implements Drop {
	id  int
	ptr voidptr
}

fn (r &Resource) clone() Resource {
	return Resource{
		id:  r.id
		ptr: unsafe { malloc(64) }
	}
}

fn (r Resource) str() string {
	return "res" + r.id.str()
}

fn (mut r Resource) drop() {
	println("drop " + r.id.str())
	unsafe { free(r.ptr) }
}

struct Holder {
	r Resource
}

fn render(h &Holder) string {
	return "\${h.r}"
}

fn main() {
	h := Holder{
		r: Resource{id: 7, ptr: unsafe { malloc(64) }}
	}
	println(render(&h))
	println("after")
}
')
	reject := rejection_job.wait()
	assert reject.exit_code != 0
	assert reject.output.contains('cannot copy borrowed'), reject.output
	assert cloned.exit_code == 0, cloned.output
	run := os.exec([os.join_path(ownership_work_dir, 'borrowed_drop_interp_clone', 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.contains('res7'), run.output
	assert run.output.contains('after'), run.output
	assert run.output.split_into_lines().filter(it.starts_with('drop')).len == 2, run.output
}

fn test_interface_value_receiver_drop_payload_is_rejected() {
	v_bin := ownership_compiler
	// The dispatcher passes a shallow copy of the boxed payload to a by-value
	// method; with an explicit Drop both the callee and the box destroy it.
	rejection_job := spawn run_ownership_check(v_bin, 'interface_value_receiver_drop', '
interface Runner {
	id() int
}

struct Resource implements Runner, Drop {
	id  int
	ptr voidptr
}

fn (mut r Resource) drop() {
	unsafe { free(r.ptr) }
}

fn (r Resource) id() int {
	return r.id
}

fn make() Runner {
	return Resource{id: 7, ptr: unsafe { malloc(64) }}
}

fn main() {
	r := make()
	println(r.id())
	println("after")
}
')

	// A reference receiver dispatches through the box without copying it.
	ok := run_ownership_check(v_bin, 'interface_reference_receiver_drop', '
interface Runner {
	id() int
}

struct Resource implements Runner, Drop {
	id  int
	ptr voidptr
}

fn (mut r Resource) drop() {
	unsafe { free(r.ptr) }
}

fn (r &Resource) id() int {
	return r.id
}

fn make() Runner {
	return Resource{id: 7, ptr: unsafe { malloc(64) }}
}

fn main() {
	r := make()
	println(r.id())
	println("after")
}
')
	res := rejection_job.wait()
	assert res.exit_code != 0
	assert res.output.contains('declare the method with a reference receiver'), res.output
	assert ok.exit_code == 0, ok.output
	run := os.exec([os.join_path(ownership_work_dir, 'interface_reference_receiver_drop', 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '7\nafter', run.output
}

// A closure returned by a call owns its captured context, so the receiving local
// must destroy it at scope exit like a local closure literal (issue 34584).
fn test_returned_closure_destroys_owned_capture() {
	free_code := r'
struct Resource {
	id int
}

@[unsafe]
fn (mut r Resource) free() {
	println("resource freed")
}

fn make_closure() fn () int {
	r := Resource{id: 7}
	return fn [r] () int {
		return r.id
	}
}

fn main() {
	{
		f := make_closure()
		println(f())
	}
	println("after")
}
'
	drop_code := r'
struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {
	println("resource dropped")
}

fn make_closure() fn () int {
	r := Resource{id: 7}
	return fn [r] () int {
		return r.id
	}
}

fn main() {
	{
		f := make_closure()
		println(f())
	}
	println("after")
}
'
	check_ownership_outputs([
		OwnershipOutputCase{'returned_closure_autofree', free_code, ['-ownership', '-autofree'], '7\nresource freed\nafter'},
		OwnershipOutputCase{'returned_closure_ownership', drop_code, ['-ownership'], '7\nresource dropped\nafter'},
	])
}

// A factory closure that captures a parameter shares the caller's value, so the
// receiving local must not destroy it: the caller frees its own copy once.
fn test_returned_closure_keeps_borrowed_parameter_capture() {
	v_bin := ownership_compiler
	code := r'
struct Resource {
	id int
}

@[unsafe]
fn (mut r Resource) free() {
	println("resource freed ${r.id}")
}

fn make_from(r Resource) fn () int {
	return fn [r] () int {
		return r.id
	}
}

fn make_from_copy(r Resource) fn () int {
	x := r
	return fn [x] () int {
		return x.id
	}
}

fn main() {
	res := Resource{id: 9}
	{
		g := make_from(res)
		println(g())
		h := make_from_copy(res)
		println(h())
	}
	println(res.id)
	println("after")
}
'
	result := run_autofree_check(v_bin, 'returned_closure_borrowed_parameter', code)
	assert result.exit_code == 0, result.output
	run := os.exec([os.join_path(ownership_work_dir, 'returned_closure_borrowed_parameter', 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '9\n9\n9\nafter\nresource freed 9', run.output
}

// A factory closure that captures a heap-owning parameter must leave the caller's buffer alive
// after the closure's scope ends, and the caller must free it exactly once (a second `free`
// aborts in the system allocator, so the test builds with `-gc none`).
fn test_returned_closure_keeps_borrowed_heap_parameter_capture() {
	v_bin := ownership_compiler
	code := r'
struct Resource {
mut:
	data &u8
}

@[unsafe]
fn (mut r Resource) free() {
	unsafe { free(r.data) }
	println("resource freed")
}

fn make_closure(r Resource) fn () u8 {
	return fn [r] () u8 {
		return unsafe { r.data[0] }
	}
}

fn main() {
	r := Resource{
		data: unsafe { malloc(16) }
	}
	unsafe {
		r.data[0] = 42
	}
	{
		f := make_closure(r)
		println(f())
	}
	println(unsafe { r.data[0] })
	println("after")
}
'
	result := run_ownership_check_with_flags(v_bin, 'returned_closure_borrowed_heap_parameter',
		code, ['-ownership', '-autofree', '-gc', 'none'])
	assert result.exit_code == 0, result.output
	run := os.exec([os.join_path(ownership_work_dir, 'returned_closure_borrowed_heap_parameter',
		'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '42\n42\nafter\nresource freed', run.output
}

// Reassigning a closure local lowers to a synthetic destroy block. It must not take the
// scope-exit cleanup slot of a later sibling block, which would free that block's locals
// before they are declared.
fn test_reassigned_closure_keeps_sibling_block_cleanup() {
	factory_code := r'
fn make() fn () int {
	r := [1, 2, 3]
	return fn [r] () int {
		return r.len
	}
}

fn main() {
	{
		mut f := make()
		println(f())
		f = make()
		println(f())
	}
	{
		s := "abc".repeat(2)
		println(s)
	}
}
'
	literal_code := r'
fn main() {
	a := [1, 2, 3]
	b := [4, 5]
	{
		mut f := fn [a] () int {
			return a.len
		}
		println(f())
		f = fn [b] () int {
			return b.len
		}
		println(f())
	}
	{
		s := "abc".repeat(2)
		println(s)
	}
}
'
	resource_code := r'
struct Resource {
	id int
}

@[unsafe]
fn (mut r Resource) free() {
	println("resource freed")
}

fn make() fn () int {
	r := [1, 2, 3]
	return fn [r] () int {
		return r.len
	}
}

fn main() {
	{
		mut f := make()
		println(f())
		f = make()
		println(f())
	}
	{
		x := Resource{id: 7}
		println(x.id)
	}
	println("after")
}
'
	check_ownership_outputs([
		OwnershipOutputCase{'reassigned_closure_factory', factory_code, ['-autofree'], '3\n3\nabcabc'},
		OwnershipOutputCase{'reassigned_closure_literal', literal_code, ['-autofree'], '3\n2\nabcabc'},
		OwnershipOutputCase{'reassigned_closure_resource', resource_code, ['-ownership', '-autofree'], '3\n3\n7\nresource freed\nafter'},
	])
}

fn test_array_map_interface_box_of_copyable_element_is_owned() {
	v_bin := ownership_compiler
	// Boxing a copyable element into an interface owns the box. The map result
	// must not be treated as borrowing the source array's element, which would
	// demand a clone() of the interface itself.
	code := '
interface Value {}

struct Item {
	n int
}

fn main() {
	items := [Item{1}, Item{2}]
	values := items.map(Value(it))
	assert values.len == 2
	second := values[1]
	if second is Item {
		assert second.n == 2
	} else {
		assert false
	}
	fixed := [Item{3}]!
	fixed_values := fixed.map(Value(it))
	assert fixed_values.len == 1
}
'
	result := run_ownership_check(v_bin, 'array_map_interface_box', code)
	assert result.exit_code == 0, result.output
	run := os.exec([os.join_path(ownership_work_dir, 'array_map_interface_box', 'out')])
	assert run.exit_code == 0, run.output
}

// An option whose base is an alias of another option shares the inner option's
// C representation. The ownership storage temporary must read that payload, not
// declare a second option wrapper over it.
fn test_ownership_option_alias_of_sum_type_storage() {
	v_bin := ownership_compiler
	name := 'option_alias_sum_type_storage'
	res := run_ownership_check(v_bin, name, r'
type AorB = u8 | u16

type MaybeAorB = ?AorB

fn main() {
	alias := ?MaybeAorB(u8(1))
	assert "${alias}" == "Option(AorB(1))"
}
')
	assert res.exit_code == 0, res.output
	run := os.exec([os.join_path(ownership_work_dir, name, 'out')])
	assert run.exit_code == 0, run.output
}

// A generic function's specialized body is transformed in the declaring module,
// where a same-named sum type can capture the caller's bare program-module type
// when an ownership drop temporary is declared.
fn test_ownership_generic_sum_cast_keeps_callers_same_named_type() {
	v_bin := ownership_compiler
	name := 'generic_sum_module_name_collision'
	result := run_ownership_check_with_module(v_bin, name, r'
import sum_name_collision

type Thing = string | bool
type OtherThing = string | bool

fn main() {
	value := sum_name_collision.to_sum[Thing]("direct")
	assert value is string
	if value is string {
		assert value == "direct"
	}
	reflected := sum_name_collision.to_sum_comptime[Thing]("reflected")
	assert reflected is string
	if reflected is string {
		assert reflected == "reflected"
	}
	foreign := sum_name_collision.to_sum[sum_name_collision.Thing]("foreign")
	assert foreign is string
	if foreign is string {
		assert foreign == "foreign"
	}
	local := sum_name_collision.local_sum("local")
	assert local is string
	if local is string {
		assert local == "local"
	}
	other := sum_name_collision.to_sum[OtherThing]("other")
	assert other is string
	if other is string {
		assert other == "other"
	}
}
', 'sum_name_collision', r'
module sum_name_collision

pub type Thing = int | bool | string

pub fn to_sum[T](s string) T {
	return T(s)
}

pub fn to_sum_comptime[T](s string) T {
	mut result := T{}
	$for variant in T.variants {
		$if variant.typ is string {
			result = T(s)
		}
	}
	return result
}

pub fn local_sum(s string) Thing {
	return Thing(s)
}
')
	assert result.exit_code == 0, result.output
	binary := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([binary])
	assert run.exit_code == 0, run.output
}

// generated_fn_body returns the C body of the function whose definition starts with
// `signature`, up to its closing brace in the first column.
fn generated_fn_body(code string, signature string) string {
	start := code.index(signature) or { panic('missing generated function `${signature}`') }
	end := code.index_after('\n}', start) or { return code[start..] }
	return code[start..end]
}

fn test_autofree_keeps_returned_by_value_string_params_independent() {
	v_bin := ownership_compiler
	name := 'autofree_returned_string_params'
	result := run_autofree_check(v_bin, name, "
fn pick_opt(s string) ?string {
	if s.len > 0 {
		return s
	}
	return none
}

fn pick_res(s string) !string {
	if s.len > 0 {
		return s
	}
	return error('empty')
}

fn pick_plain(s string) string {
	return s
}

fn opt_escape(n int) string {
	x := 'ab'.repeat(n)
	y := pick_opt(x) or { '' }
	return y
}

fn res_escape(n int) string {
	x := 'cd'.repeat(n)
	y := pick_res(x) or { '' }
	return y
}

fn plain_escape(n int) string {
	x := 'ef'.repeat(n)
	y := pick_plain(x)
	return y
}

fn main() {
	opt := opt_escape(3)
	res := res_escape(3)
	plain := plain_escape(3)
	// Churn the heap so a buffer freed before its value was returned is reused.
	mut junk := []string{}
	for i in 0 .. 2000 {
		junk << 'zzzzzzzzzzzzzzzzzzzz'.repeat(i % 7 + 1)
	}
	println('\${opt} \${res} \${plain} \${junk.len}')
}
")
	assert result.exit_code == 0, result.output
	generated := os.read_file(os.join_path(ownership_work_dir, name, 'out.c')) or {
		panic(err)
	}
	// The callee borrows its parameter, while the caller frees its argument and
	// the returned wrapper, so every returned payload needs its own copy.
	for signature in ['main__pick_opt(string s) {', 'main__pick_res(string s) {',
		'main__pick_plain(string s) {'] {
		body := generated_fn_body(generated, signature)
		assert body.contains('string__clone(s)'), '${signature}: ${body}'
	}
	run := os.exec([os.join_path(ownership_work_dir, name, 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ababab cdcdcd efefef 2000', run.output
}

fn test_autofree_frees_moved_for_in_binding_after_call() {
	v_bin := ownership_compiler
	name := 'autofree_for_in_binding_move'
	result := run_autofree_check(v_bin, name, "
struct Func {
	name string
}

fn new_func(name string) Func {
	return Func{name}
}

fn main() {
	mut funcs := []Func{}
	for name in ['abs'.repeat(3), 'mod'.repeat(3)] {
		funcs << new_func(name)
	}
	println(funcs.map(it.name))
}
")
	assert result.exit_code == 0, result.output
	run := os.exec([os.join_path(ownership_work_dir, name, 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == "['absabsabs', 'modmodmod']", run.output
}

fn test_autofree_frees_locals_read_for_their_length() {
	v_bin := ownership_compiler
	name := 'autofree_local_length_reads'
	result := run_autofree_check(v_bin, name, "
fn str_len(i int) int {
	s := 'x \${i}'
	return s.len
}

fn arr_len(n int) int {
	mut a := []int{}
	for i in 0 .. n {
		a << i
	}
	return a.len
}

fn passed_on(i int) int {
	s := 'y \${i}'
	println(s.len)
	return s.len
}

fn main() {
	println(str_len(1) + arr_len(3) + passed_on(2))
}
")
	assert result.exit_code == 0, result.output
	generated := os.read_file(os.join_path(ownership_work_dir, name, 'out.c')) or {
		panic(err)
	}
	str_body := generated_fn_body(generated, 'main__str_len(i64 i) {')
	assert str_body.contains('string__free(&(s))'), str_body
	arr_body := generated_fn_body(generated, 'main__arr_len(i64 n) {')
	assert arr_body.contains('array__free(&(a))'), arr_body
	passed_body := generated_fn_body(generated, 'main__passed_on(i64 i) {')
	assert passed_body.contains('string__free(&(s))'), passed_body
	run := os.exec([os.join_path(ownership_work_dir, name, 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['3', '9'], run.output
}

fn test_autofree_frees_a_clone_projection_temporary() {
	v_bin := ownership_compiler
	name := 'autofree_clone_projection_temporary'
	result := run_autofree_check(v_bin, name, '
fn dup(key []u8) []u8 {
	return key.clone()
}

fn dup_len(k []u8) int {
	return dup(k).len
}

fn main() {
	k := []u8{len: 3}
	println(dup_len(k))
}
')
	assert result.exit_code == 0, result.output
	generated := os.read_file(os.join_path(ownership_work_dir, name, 'out.c')) or {
		panic(err)
	}
	// dup returns a clone, not the parameter, so the array read by .len is freed.
	body := generated_fn_body(generated, 'main__dup_len(Array k) {')
	assert body.contains('array__free'), body
	run := os.exec([os.join_path(ownership_work_dir, name, 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '3', run.output
}

fn test_autofree_frees_a_builtin_string_projection_temporary() {
	v_bin := ownership_compiler
	name := 'autofree_string_projection_temporary'
	result := run_autofree_check(v_bin, name, '
fn lower_len(s string) int {
	return s.to_lower().len
}

fn main() {
	println(lower_len("AB".repeat(2)))
}
')
	assert result.exit_code == 0, result.output
	generated := os.read_file(os.join_path(ownership_work_dir, name, 'out.c')) or {
		panic(err)
	}
	// to_lower always allocates, so the string read by .len is freed.
	body := generated_fn_body(generated, 'main__lower_len(string s) {')
	assert body.contains('string__free'), body
	run := os.exec([os.join_path(ownership_work_dir, name, 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '4', run.output
}

// A returned call result owns its storage when the callee returns a new string
// through a projection of a map loop binding, or of a parameter. The caller
// releases it instead of treating it as a borrow of the argument.
fn test_autofree_frees_string_returned_through_call_projection() {
	v_bin := ownership_compiler
	name := 'autofree_fresh_string_return_projection'
	result := run_autofree_check(v_bin, name, '
struct Ident {
	name string
}

fn (e Ident) id() string {
	return "\${e.name}.x"
}

struct Table {
	columns []Ident
}

fn column_id(tables map[string]&Table) string {
	for _, table in tables {
		return table.columns[0].id()
	}
	return ""
}

fn from_ref(t &Table) string {
	return t.columns[0].id()
}

fn use_column_id(tables map[string]&Table) int {
	id := column_id(tables)
	return id.len
}

fn use_from_ref(t &Table) int {
	id := from_ref(t)
	return id.len
}

fn main() {
	tables := {
		"t": &Table{
			columns: [Ident{"c0"}]
		}
	}
	t := &Table{
		columns: [Ident{"c0"}]
	}
	println(use_column_id(tables) + use_from_ref(t))
}
')
	assert result.exit_code == 0, result.output
	generated := os.read_file(os.join_path(ownership_work_dir, name, 'out.c')) or {
		panic(err)
	}
	for signature in ['main__use_column_id(map tables) {', 'main__use_from_ref(main__Table* t) {'] {
		body := generated_fn_body(generated, signature)
		assert body.contains('string__free(&(id))'), '${signature}: ${body}'
	}
	run := os.exec([os.join_path(ownership_work_dir, name, 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '8', run.output
}

// An array literal returned from a function copies each by-value parameter:
// -autofree clones the owning fields into the new array. The result is owned by
// the caller even when a field is a reference that the drop never frees, so the
// caller must free the array and its elements (#35827).
fn test_autofree_frees_returned_array_literal_of_parameters_with_reference_field() {
	v_bin := ownership_compiler
	name := 'autofree_returned_array_literal_reference_field'
	result := run_autofree_check(v_bin, name, '
@[heap]
struct Box {
	n int
}

struct Expr {
	op  string
	box &Box
}

fn pair(a Expr, b Expr) []Expr {
	return [a, b]
}

fn main() {
	shared_box := &Box{}
	mut n := 0
	for i in 0 .. 5 {
		l := Expr{"l".repeat(i + 1), shared_box}
		r := Expr{"r".repeat(i + 1), shared_box}
		args := pair(l, r)
		n += args.len
	}
	println(n)
}
')
	assert result.exit_code == 0, result.output
	generated := os.read_file(os.join_path(ownership_work_dir, name, 'out.c')) or {
		panic(err)
	}
	args_at := generated.index('Array args =') or { -1 }
	assert args_at >= 0, generated
	// The caller drops the array and its element fields; the shared `box`
	// reference is not freed by the element drop.
	free_at := generated.index_after('array__free(&(args))', args_at) or { -1 }
	assert free_at >= 0, 'missing drop of the returned array:\n${generated}'
	drop_at := generated.index_after('__v_ownership_drop_Expr', args_at) or { -1 }
	assert drop_at >= 0, 'missing drop of the returned elements:\n${generated}'
	run := os.exec([os.join_path(ownership_work_dir, name, 'out') + $if windows {
		'.exe'
	} $else {
		''
	}])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '10', run.output
}

// The caller frees the returned array only when the callee copies the parameters. A
// `@[manualfree]` function does not, and a type with a handwritten free() and no clone()
// has no copy of its own.
fn test_autofree_keeps_arguments_of_returned_array_literals_valid() {
	result := run_autofree_program(ownership_compiler, 'autofree_returned_array_literal_arguments', '
@[heap]
struct Box {
	n int
}

struct Expr {
	op  string
	box &Box
}

struct Resource {
mut:
	name string
	box  &Box
}

fn (mut r Resource) free() {
	unsafe { r.name.free() }
}

@[manualfree]
fn pair_manualfree(a Expr, b Expr) []Expr {
	return [a, b]
}

fn twice(a Expr) []Expr {
	return [a, a]
}

fn one_copy(a Expr) []Expr {
	if a.op.len > 2 {
		return [Expr{"x".repeat(a.op.len), a.box}]
	}
	return [a]
}

fn resources(a Resource, b Resource) []Resource {
	return [a, b]
}

fn generic_pair[T](a T, b T) []T {
	return [a, b]
}

fn main() {
	box := &Box{1}
	mut n := 0
	for i in 1 .. 5 {
		l := Expr{"l".repeat(i), box}
		r := Expr{"r".repeat(i), box}
		manual := pair_manualfree(l, r)
		same := twice(l)
		one := one_copy(l)
		generic := generic_pair(l, r)
		words := generic_pair("w".repeat(i), "word")
		literal := fn (a Expr, b Expr) []Expr {
			return [a, b]
		}
		from_literal := literal(l, r)
		resource := Resource{"s".repeat(i), box}
		held := resources(resource, resource)
		for e in [manual[1], same[0], same[1], one[0], generic[1], from_literal[1], l, r] {
			n += e.op.len + e.box.n
		}
		n += words[0].len + words[1].len + held[0].name.len + held[1].name.len + resource.name.len
	}
	println(n)
}
')
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == '168', result.output
}

// The caller owns the copies in a returned aggregate, but their reference fields still
// point where the argument's do, so the result must not outlive a local behind them.
fn test_autofree_rejects_returned_parameter_copies_that_refer_to_local_storage() {
	result := run_autofree_check_c_only(ownership_compiler, 'autofree_returned_parameter_copy_local_reference', '
@[heap]
struct Box {
	n    int
	name string
}

struct Expr {
	op  string
	box &Box
}

struct Holder {
	extra Expr
}

struct Nested {
	items []Expr
}

fn pair(a Expr, b Expr) []Expr {
	return [a, b]
}

fn hold(a Expr) Holder {
	return Holder{
		extra: a
	}
}

fn forward(a Expr) []Expr {
	return pair(a, a)
}

fn nest(a Expr) Nested {
	return Nested{
		items: forward(a)
	}
}

fn several(a Expr) ([]Expr, int) {
	return [a], 1
}

fn escape_array(i int) []Expr {
	array_box := Box{i, "a".repeat(i)}
	l := Expr{"l".repeat(i), &array_box}
	args := pair(l, l)
	return args
}

fn escape_direct(i int) []Expr {
	direct_box := Box{i, "a".repeat(i)}
	l := Expr{"l".repeat(i), &direct_box}
	return pair(l, l)
}

fn escape_struct(i int) Holder {
	struct_box := Box{i, "a".repeat(i)}
	l := Expr{"l".repeat(i), &struct_box}
	h := hold(l)
	return h
}

fn escape_forwarded(i int) []Expr {
	forwarded_box := Box{i, "a".repeat(i)}
	l := Expr{"l".repeat(i), &forwarded_box}
	return forward(l)
}

fn escape_nested(i int) Nested {
	nested_box := Box{i, "a".repeat(i)}
	l := Expr{"l".repeat(i), &nested_box}
	return nest(l)
}

fn escape_multi(i int) []Expr {
	multi_box := Box{i, "a".repeat(i)}
	l := Expr{"l".repeat(i), &multi_box}
	items, _ := several(l)
	return items
}

fn main() {
	println(escape_array(1).len + escape_direct(1).len + escape_struct(1).extra.op.len)
	println(escape_forwarded(1).len + escape_nested(1).items.len + escape_multi(1).len)
}
')
	assert result.exit_code != 0, result.output
	for local in ['array_box', 'direct_box', 'struct_box', 'forwarded_box', 'nested_box', 'multi_box'] {
		assert result.output.contains('cannot return a reference to local storage `${local}`'), '${local}: ${result.output}'
	}
}

// Read-only standard library helpers inspect their arguments instead of taking
// ownership of them. Every case reuses the value after the call.
fn test_ownership_read_only_stdlib_helpers_borrow_owned_arguments() {
	check_ownership_module_acceptances('stdlib_read_only_borrow', [
		OwnershipModuleCase{'print_arguments', '
fn main() {
	value := "one".to_owned()
	println(value)
	println(value)
	print(value)
	eprintln(value)
	eprint(value)
	assert value.len == 3
}
'},
		OwnershipModuleCase{'os_path_inspection', '
import os

fn main() {
	path := "./etc/config_dev.toml".to_owned()
	directory := os.dir(path)
	assert path.len > 0
	assert directory == "./etc"
}
'},
		OwnershipModuleCase{'os_filesystem_paths', '
import os

fn main() {
	path := "./ownership-borrow-file.txt".to_owned()
	os.write_file(path, "value") or { panic(err) }
	assert path.len > 0
	os.rm(path) or { panic(err) }
	assert path.len > 0
	old := "./ownership-borrow-old.txt".to_owned()
	target := "./ownership-borrow-new.txt".to_owned()
	os.mv(old, target) or { panic(err) }
	assert old.len > 0
	assert target.len > 0
	os.cp(target, old) or { panic(err) }
	assert old.len > 0
	assert target.len > 0
}
'},
		OwnershipModuleCase{'toml_parsing', '
import toml

struct Item {
	name string
}

fn main() {
	text := "name = \\"one\\"".to_owned()
	doc := toml.parse_text(text) or { panic(err) }
	assert text.len > 0
	item := toml.decode[Item](text) or { panic(err) }
	assert text.len > 0
	assert item.name == "one"
	_ = doc
}
'},
		OwnershipModuleCase{'yaml_codec', '
import yaml

struct Item {
	name string
}

fn main() {
	text := "name: one".to_owned()
	item := yaml.decode[Item](text) or { panic(err) }
	assert text.len > 0
	assert item.name == "one"
	encoded := yaml.encode(item)
	assert item.name == "one"
	assert encoded.len > 0
}
'},
		OwnershipModuleCase{'xml_parsing', '
import encoding.xml

fn main() {
	text := "<root><item>one</item></root>".to_owned()
	doc := xml.XMLDocument.from_string(text) or { panic(err) }
	assert text.len > 0
	escaped := xml.escape_text(text)
	assert text.len > 0
	unescaped := xml.unescape_text(escaped) or { panic(err) }
	assert text.len > 0
	_ = doc
	_ = unescaped
}
'},
		OwnershipModuleCase{'regex_matching', '
import regex

fn main() {
	pattern := "^one$".to_owned()
	text := "one".to_owned()
	matcher := regex.regex_opt(pattern) or { panic(err) }
	found := matcher.matches_string(text)
	assert pattern.len == 5
	assert text.len == 3
	assert found
}
'},
		OwnershipModuleCase{'urllib_parsing', '
import net.urllib

fn main() {
	raw := "https://example.com/path".to_owned()
	url := urllib.parse(raw) or { panic(err) }
	assert raw.len > 0
	assert url.str().len > 0
}
'},
		OwnershipModuleCase{'http_requests', '
import net.http

fn main() {
	url := "https://example.com".to_owned()
	_ := http.get(url) or { http.Response{} }
	assert url.len > 0
}
'},
		OwnershipModuleCase{'term_formatting', '
import term

fn main() {
	text := "one".to_owned()
	styled := term.bold(text)
	assert text.len == 3
	formatted := term.format(text, "\\x1b[1m", "\\x1b[0m")
	assert text.len == 3
	assert styled.len >= text.len
	assert formatted.len >= text.len
}
'},
		OwnershipModuleCase{'compress_sources', '
import compress.gzip
import compress.snappy

fn main() {
	data := [u8(1), 2, 3]
	compressed := gzip.compress(data) or { panic(err) }
	assert data.len == 3
	_ := gzip.decompress(compressed) or { panic(err) }
	assert data.len == 3
	snappy_data := [u8(4), 5, 6]
	snappy_compressed := snappy.compress(snappy_data)
	assert snappy_data.len == 3
	_ := snappy.decompress(snappy_compressed) or { panic(err) }
	assert snappy_data.len == 3
}
'},
		OwnershipModuleCase{'array_queries', '
import arrays

fn main() {
	values := ["one", "one", "two"]
	unique := arrays.uniq(values)
	assert values.len == 3
	assert unique == ["one", "two"]
	left := [1, 3]
	right := [2, 4]
	merged := arrays.merge(left, right)
	assert left.len == 2
	assert right.len == 2
	assert merged == [1, 2, 3, 4]
	flattened := arrays.flatten([[1], [2]])
	assert flattened == [1, 2]
}
'},
		OwnershipModuleCase{'array_search', '
import arrays

fn main() {
	needle := "two".to_owned()
	haystack := ["one", "two", "three"]
	found := arrays.binary_search(haystack, needle) or { -1 }
	assert needle.len == 3
	assert haystack.len == 3
	assert found == 1
}
'},
		OwnershipModuleCase{'string_helpers', '
import strings

fn main() {
	text := "ab".to_owned()
	repeated := strings.repeat_string(text, 3)
	assert text.len == 2
	assert repeated == "ababab"
	separator := "b".to_owned()
	left, right, found := strings.cut("ab", separator)
	assert separator.len == 1
	assert left == "a"
	assert right == ""
	assert found
	indented := strings.indent(text, "> ", false)
	assert text.len == 2
	assert indented == "> ab"
	distance := strings.levenshtein_distance(text, "abc")
	assert text.len == 2
	assert distance == 1
}
'},
	])
}

// Exercise replacement, bulk append and duplicate returns in strict ownership mode.
fn test_mut_param_replacement_and_owned_collection_drops() {
	v_bin := ownership_compiler
	prelude := r"
interface Closer {
	id int
}

struct Conn implements Drop {
	id int
}

fn (mut c Conn) drop() {
	println('close ${c.id}')
}
"
	// Run each case in a fresh process so its drop order can be checked independently.
	build := run_ownership_check(v_bin, 'owned_collection_drops', prelude + r"
fn reconnect(mut c Conn) {
	c = Conn{2}
}

fn mut_param_replacement() {
	mut c := Conn{1}
	reconnect(mut c)
	println('use ${c.id}')
}

fn reset(mut conns []Conn) {
	conns = [Conn{2}]
}

fn mut_array_param_replacement() {
	mut conns := [Conn{1}]
	reset(mut conns)
	println(conns.len)
}

fn fill(mut pool []Conn) {
	batch := [Conn{1}, Conn{2}]
	pool << batch
}

fn bulk_append_local_array() {
	mut pool := []Conn{}
	fill(mut pool)
	println('use ${pool[0].id}')
}

fn interface_local_replacement() {
	mut c := Closer(Conn{1})
	c = Conn{2}
	println('use ${c.id}')
}

// Slices of the same parameter are valid independent return expressions.
fn split_at(s string, i int) (string, string) {
	return s[..i], s[i..]
}

fn returned_parameter_slices() {
	a, b := split_at('hello', 2)
	assert a == 'he' && b == 'llo'
	println(a + b)
}

fn main() {
	match arguments()[1] {
		'mut_param_replacement' { mut_param_replacement() }
		'mut_array_param_replacement' { mut_array_param_replacement() }
		'bulk_append_local_array' { bulk_append_local_array() }
		'interface_local_replacement' { interface_local_replacement() }
		'returned_parameter_slices' { returned_parameter_slices() }
		else { panic('unknown fixture') }
	}
}
")
	assert build.exit_code == 0, build.output
	exe := os.join_path(ownership_work_dir, 'owned_collection_drops', 'out') + $if windows { '.exe' } $else { '' }
	expected := {
		'mut_param_replacement':       'close 1\nuse 2\nclose 2'
		'mut_array_param_replacement': 'close 1\n1\nclose 2'
		'bulk_append_local_array':     'use 1\nclose 1\nclose 2'
		'interface_local_replacement': 'close 1\nuse 2\nclose 2'
		'returned_parameter_slices':   'hello'
	}
	for name, output in expected {
		run := os.exec([exe, name])
		assert run.exit_code == 0, '${name}: ${run.output}'
		assert run.output.trim_space().split_into_lines() == output.split_into_lines(), '${name}: ${run.output}'
	}
	// Returning the same owned value twice must be rejected (#35948).
	dup := run_ownership_check(v_bin, 'duplicate_owned_return', prelude + r"
fn pair() (Conn, Conn) {
	c := Conn{1}
	return c, c
}

fn main() {
	a, b := pair()
	println(a.id + b.id)
}
")
	assert dup.exit_code != 0, dup.output
	assert dup.output.contains('use of moved value: `c`'), dup.output
}

// A map index read in a generic function moves the value out of its entry, as
// the same read in a concrete function does. Lowering a specialization must
// clear the source slot, or replacing the entry frees storage that the moved
// value still uses (#35315).
fn test_ownership_generic_map_index_read_moves_out() {
	v_bin := ownership_compiler
	name := 'generic_map_index_move'
	source := r"
fn run[T]() {
	mut m := map[string][]int{}
	mut a := m['k'] or { []int{} }
	a << 1
	m['k'] = a
	mut b := m['k'] or { []int{} }
	b << 2
	m['k'] = b
	println(m)
}

fn main() {
	run[int]()
}
"
	modes := [['-no-parallel'], []string{}]
	builds := parallel.amap(modes, fn [v_bin, name, source] (mode []string) os.Result {
		return run_ownership_check_with_flags(v_bin, '${name}_${mode.len}', source, [
			'-ownership',
			...mode,
		])
	}, workers: 2)
	for i, mode in modes {
		build := builds[i]
		assert build.exit_code == 0, build.output
		binary := os.join_path(ownership_work_dir, '${name}_${mode.len}', 'out')
		generated := os.read_file(binary + '.c') or { panic(err) }
		body := generated_fn_body(generated, 'void run_T_v_int(void) {')
		mut cleared := 0
		for line in body.split_into_lines() {
			trimmed := line.trim_space()
			// Match any map slot clear, not one temporary name, so a rename of the
			// generated map pointer temporaries does not break this test.
			if trimmed.starts_with('*(Array*)(') && trimmed.contains('= __new_array_noscan(') {
				cleared++
			}
		}
		// One clear for each of the two moved-out reads.
		assert cleared >= 2, body
		run := os.exec([binary])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == "{'k': [1, 2]}", run.output
	}
}

// A second read of a map entry that a generic function already moved out must be
// rejected as in a concrete function. The specialization lowers the first read
// as a move and clears the entry, so accepting the second read would silently
// return an empty value.
fn test_ownership_generic_map_index_reread_reports_use_of_moved() {
	v_bin := ownership_compiler
	source := r"
fn read_arr[T](m map[string][]T) int {
	a := m['k'] or { []T{} }
	b := m['k'] or { []T{} }
	return a.len + b.len
}

fn main() {
	println(read_arr[int]({'k': [1, 2]}))
}
"
	result := run_ownership_check(v_bin, 'generic_map_index_reread', source)
	assert result.exit_code != 0, 'expected a use-of-moved error: ${result.output}'
	assert result.output.contains('use of moved value: `m[k]`'), result.output
}

const generic_collection_resource = r"
struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}
"

// A generic specialization must report the same missing-clone diagnostics as a
// concrete collection method call instead of lowering to an alias, a
// placeholder or a skipped copy (#35345, #35346).
fn test_ownership_generic_collection_methods_report_missing_clone() {
	rejection := '`Resource` requires ownership destruction but has no `clone()` method'
	check_clone_rejections(generic_collection_resource, ['-ownership'], [
		CloneRejection{'generic_collection_array_clone', r"fn clone_generic[T](arr &[]T) []T {
	return arr.clone()
}

fn main() {
	a := [Resource{id: 1}]
	_ = clone_generic[Resource](&a)
}", 'cannot clone array elements: ${rejection}'},
		CloneRejection{'generic_collection_array_reverse', r"fn reverse_generic[T](arr &[]T) []T {
	return arr.reverse()
}

fn main() {
	a := [Resource{id: 1}]
	_ = reverse_generic[Resource](&a)
}", 'cannot reverse array elements: ${rejection}'},
		CloneRejection{'generic_collection_array_repeat', r"fn repeat_generic[T](arr []T) []T {
	return arr.repeat(2)
}

fn main() {
	a := [Resource{id: 1}]
	_ = repeat_generic[Resource](a)
}", 'cannot repeat array elements: ${rejection}'},
		CloneRejection{'generic_collection_array_filter', r"fn filter_generic[T](arr []T) []T {
	return arr.filter(true)
}

fn main() {
	a := [Resource{id: 1}]
	_ = filter_generic[Resource](a)
}", 'cannot filter array elements: ${rejection}'},
		CloneRejection{'generic_collection_array_map', r"fn map_generic[T](arr []T) []T {
	return arr.map(it)
}

fn main() {
	a := [Resource{id: 1}]
	_ = map_generic[Resource](a)
}", 'cannot clone borrowed array.map result: ${rejection}'},
		CloneRejection{'generic_collection_array_spread', r"fn spread_generic[T](arr []T) []T {
	return [...arr]
}

fn main() {
	a := [Resource{id: 1}]
	_ = spread_generic[Resource](a)
}", 'cannot clone array spread elements: ${rejection}'},
		CloneRejection{'generic_collection_map_clone', r"fn clone_map_generic[T](m &map[string]T) map[string]T {
	return m.clone()
}

fn main() {
	m := {'a': Resource{id: 7}}
	_ = clone_map_generic[Resource](&m)
}", 'cannot clone map values: ${rejection}'},
		CloneRejection{'generic_collection_map_values', r"fn values_generic[T](m &map[string]T) []T {
	return m.values()
}

fn main() {
	m := {'a': Resource{id: 7}}
	_ = values_generic[Resource](&m)
}", 'cannot return independent map values: ${rejection}'},
		CloneRejection{'generic_collection_map_spread', r"fn spread_map_generic[T](m map[string]T) map[string]T {
	return map[string]T{...m}
}

fn main() {
	m := {'a': Resource{id: 7}}
	_ = spread_map_generic[Resource](m)
}", 'cannot clone map spread values: ${rejection}'},
	])!
}

// Cloneable Drop elements must keep compiling through generic specializations,
// and a generic array.repeat must mark its owned helper used (#35345, #35346, #35347).
fn test_ownership_generic_collection_methods_with_clone_work() {
	v_bin := ownership_compiler
	name := 'generic_collection_cloneable'
	source := r"
struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn (mut r Resource) clone() Resource {
	return Resource{id: r.id}
}

fn clone_generic[T](arr &[]T) []T {
	return arr.clone()
}

fn repeat_generic[T](arr []T) []T {
	return arr.repeat(2)
}

fn clone_map[T](m &map[string]T) map[string]T {
	return m.clone()
}

fn values_map[T](m &map[string]T) []T {
	return m.values()
}

fn main() {
	a := [Resource{id: 1}]
	println(clone_generic[Resource](&a).len)
	println(repeat_generic[Resource](a).len)
	m := {'a': Resource{id: 7}}
	println(clone_map[Resource](&m)['a'].id)
	println(values_map[Resource](&m)[0].id)
}
"
	result := run_ownership_check(v_bin, name, source)
	assert result.exit_code == 0, result.output
	run := os.exec([os.join_path(ownership_work_dir, name, 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['1', '2', '7', '7'], run.output
}

// test_autofree_yaml_parser_indexed_receiver_field_store covers #34576: the
// autofree lowering of an indexed store into an array field of a mutable
// receiver (`p.lines[p.idx] = ...`) stabilized the array through a pointer
// temporary and indexed that pointer. The annotation pass of the lowered body
// then reported "pointer indexing is only allowed in `unsafe` blocks" for
// vlib/yaml/parser.v.
fn test_autofree_yaml_parser_indexed_receiver_field_store() {
	v3_bin := ownership_compiler
	ok := run_autofree_check(v3_bin, 'autofree_yaml_parser_indexed_store', "
import yaml

fn main() {
	doc := yaml.decode[map[string]string]('a: b') or { panic(err) }
	println(doc)
}
")
	assert ok.exit_code == 0, ok.output
}

fn test_autofree_sum_variant_pointer_cast_projects_the_stored_variant() {
	v_bin := ownership_compiler
	name := 'sum_variant_pointer_cast'
	result := run_autofree_check_c_only(v_bin, name, '
struct Name {
	text string
}

type Inner = Name | int

type Outer = Inner | bool

struct Holder {
	value Outer
}

fn variant_is_name(h &Holder) bool {
	outer := unsafe { &h.value }
	if outer is Inner {
		inner := unsafe { &Inner(outer) }
		return inner is Name
	}
	return false
}

fn main() {
	h := Holder{value: Outer(Inner(Name{"abc"}))}
	assert variant_is_name(&h)
}
')
	assert result.exit_code == 0, result.output
	c_path := os.join_path(ownership_work_dir, name, 'out.c')
	c_source := os.read_file(c_path) or { panic(err) }
	body := c_source.all_after('bool main__variant_is_name(main__Holder* h) {').all_before('\n}')
	assert body.contains('&outer->Inner'), body
	assert !body.contains('memdup'), body
}

// A local initialized from an if expression whose arms allocate strings owns
// its value, so autofree has to release it at every return.
fn test_autofree_if_expr_string_local_is_freed() {
	v_bin := ownership_compiler
	name := 'if_expr_string_local'
	result := run_autofree_check_c_only(v_bin, name, '
fn make(flag bool, source string) string {
	extra := if flag { "a" + source } else { "" }
	return "b" + extra
}

fn main() {
	println(make(true, "x"))
	println(make(false, "x"))
}
')
	assert result.exit_code == 0, result.output
	c_path := os.join_path(ownership_work_dir, name, 'out.c')
	c_source := os.read_file(c_path) or { panic(err) }
	assert c_source.contains('string__free(&(extra))'), 'the if expression local is not freed'
}

// test_autofree_mut_loop_map_clone covers #36147: a `for mut row in rows` binding
// is stored behind a pointer, but its value expression is already dereferenced,
// so map.clone() must not add a second dereference (which produced `**row`).
fn test_autofree_mut_loop_map_clone() {
	source := "
fn main() {
	mut rows := [{
		'a': 1
	}]
	for mut row in rows {
		old := row.clone()
		row['a'] = 2
		println(old)
	}
	println(rows)
}
"
	ok := run_autofree_check(ownership_compiler, 'autofree_mut_loop_map_clone', source)
	assert ok.exit_code == 0, ok.output
	run := os.exec([os.join_path(ownership_work_dir, 'autofree_mut_loop_map_clone', 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ["{'a': 1}", "[{'a': 2}]"], run.output
}

// test_autofree_generic_map_method covers #36160: in autofree mode main-module
// declarations use the `main__` C symbol prefix, so a generic specialization
// calling a method on a map must target the same symbol.
fn test_autofree_generic_map_method() {
	source := "
type Any = int | string

fn (m map[string]Any) describe() string {
	return 'map of \${m.len}'
}

fn encode[T](value T) string {
	mut m := map[string]Any{}
	m['value'] = Any(value)
	return m.describe()
}

fn main() {
	println(encode(1))
}
"
	ok := run_autofree_program(ownership_compiler, 'autofree_generic_map_method', source)
	assert ok.exit_code == 0, ok.output
	assert ok.output.trim_space() == 'map of 1', ok.output
}

// test_autofree_comptime_generic_string_clone covers #36161: ownership transforms
// insert a string clone that the compile-time evaluator must understand.
fn test_autofree_comptime_generic_string_clone() {
	source := "
comptime fn first[T](items []T) T {
	return items[0]
}

const word = $first(['a', 'b'])

fn main() {
	assert word == 'a'
	println($first(['a', 'b']))
}
"
	ok := run_autofree_program(ownership_compiler, 'autofree_comptime_generic_string_clone', source)
	assert ok.exit_code == 0, ok.output
	assert ok.output.trim_space() == 'a', ok.output
}

// test_autofree_detached_spawn_drop covers #36162: a discarded spawn's result
// must run its `drop()` even in autofree mode.
fn test_autofree_detached_spawn_drop() {
	source := "
import time

struct Res {
	done chan int
}

fn (mut r Res) drop() {
	r.done <- 1
}

fn work(done chan int) Res {
	return Res{done}
}

fn main() {
	done := chan int{cap: 1}
	spawn work(done)
	select {
		_ := <-done { println('dropped') }
		500 * time.millisecond { println('not dropped') }
	}
}
"
	ok := run_autofree_program(ownership_compiler, 'autofree_detached_spawn_drop', source)
	assert ok.exit_code == 0, ok.output
	assert ok.output.trim_space() == 'dropped', ok.output
}

// test_autofree_alias_fn_param covers #36159: an alias used in a function value's
// parameter must remain compatible with the unaliased function type in autofree mode.
fn test_autofree_alias_fn_param() {
	source := "
type Env = map[string]string

fn run(callback fn (map[string]string) int) int {
	return callback({
		'home': '/root'
	})
}

fn size(env Env) int {
	return env.len
}

fn main() {
	println(run(size))
}
"
	ok := run_autofree_program(ownership_compiler, 'autofree_alias_fn_param', source)
	assert ok.exit_code == 0, ok.output
	assert ok.output.trim_space() == '1', ok.output
}

// Custom iterator loop bindings own the value returned by next() and must be
// dropped at the end of each iteration (#35963).
fn test_ownership_custom_iterator_loop_variable_drop() {
	v_bin := ownership_compiler
	name := 'custom_iterator_loop_variable_drop'
	source := r"
struct Conn implements Drop {
	id int
}

fn (mut c Conn) drop() {
	println('close ${c.id}')
}

struct Pool {
mut:
	i int
}

fn (mut p Pool) next() ?Conn {
	if p.i >= 2 {
		return none
	}
	p.i++
	return Conn{p.i}
}

fn main() {
	for c in Pool{} {
		println('use ${c.id}')
	}
	println('end')
}
"
	result := run_ownership_check(v_bin, name, source)
	assert result.exit_code == 0, result.output
	run := os.exec([os.join_path(ownership_work_dir, name, 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == [
		'use 1',
		'close 1',
		'use 2',
		'close 2',
		'end',
	], run.output
}

// Owned locals in function literals and generic functions still run drop()
// when the function returns (#35955).
fn test_ownership_drop_in_fn_literal_and_generic() {
	v_bin := ownership_compiler
	name := 'drop_fn_literal_generic'
	source := r"
struct Conn implements Drop {
	id int
}

fn (mut c Conn) drop() {
	println('close ${c.id}')
}

fn generic[T](value T) {
	c := Conn{2}
	println('generic ${c.id}')
}

fn main() {
	f := fn () {
		c := Conn{1}
		println('literal ${c.id}')
	}
	f()
	generic[string]('x')
	n := 3
	g := fn [n] () {
		c := Conn{n}
		println('captured ${c.id}')
	}
	g()
	g()
	println('end')
}
"
	result := run_ownership_check(v_bin, name, source)
	assert result.exit_code == 0, result.output
	run := os.exec([os.join_path(ownership_work_dir, name, 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == [
		'literal 1',
		'close 1',
		'generic 2',
		'close 2',
		'captured 3',
		'close 3',
		'captured 3',
		'close 3',
		'end',
	], run.output
}

// A stored single string interpolation needs its own buffer (#35950).
fn test_ownership_single_interpolation_copies_owned_string() {
	v_bin := ownership_compiler
	name := 'single_interpolation_owned_string'
	source := r"
struct Item {
	tags []string
}

fn first_word(line string) string {
	word := line.all_before(' ').to_owned()
	return '${word}'
}

fn main() {
	n := 1
	println(first_word('hello${n} world'))
	name := 'bob'.to_owned()
	greeting := '${name}'
	println(greeting)
	println(name)
	item := Item{['a']}
	s := '${item}'
	assert s.contains('a')
}
"
	result := run_ownership_check(v_bin, name, source)
	assert result.exit_code == 0, result.output
	run := os.exec([os.join_path(ownership_work_dir, name, 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['hello1', 'bob', 'bob'], run.output
}

// Array and fixed-array `init:` evaluate their expression once per element;
// reading an existing owned value must give each element its own copy (#35949).
fn test_ownership_array_init_clones_projected_elements() {
	v_bin := ownership_compiler
	name := 'array_init_clones_projected_elements'
	source := r"
struct Row {
	name string
}

fn main() {
	n := 1
	r := Row{'row ${n}'}
	names := []string{len: 2, init: r.name}
	println(names)
	fixed := [2]string{init: r.name}
	println(fixed)
	src := ['a${n}', 'b${n}']
	by_index := []string{len: 2, init: src[0]}
	println(by_index)
	conditional := []string{len: 2, init: if index == 1 { src[0] } else { 'x' }}
	println(conditional)
	println(src)
}
"
	result := run_ownership_check(v_bin, name, source)
	assert result.exit_code == 0, result.output
	run := os.exec([os.join_path(ownership_work_dir, name, 'out')])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == [
		"['row 1', 'row 1']",
		"['row 1', 'row 1']",
		"['a1', 'a1']",
		"['x', 'a1']",
		"['a1', 'b1']",
	], run.output
}

// test_ownership_loop_and_return_literal_rejections covers moving an outer local
// inside a loop (#35919) and returning a literal holding the address of an owned
// local (#35921).
fn test_ownership_loop_and_return_literal_rejections() {
	check_ownership_module_rejections('loop_and_return_literal_moves', [
		OwnershipModuleRejection{'loop_move_outer_string', r'
fn eat(s string) {
	println(s)
}

fn main() {
	s := "hello".to_owned()
	for _ in 0 .. 2 {
		eat(s)
	}
}
', 'eat(s)', 'use of moved value: `s`'},
		OwnershipModuleRejection{'returned_struct_literal_address', r'
struct View {
	s &string
}

fn mk() View {
	s := "hello".to_owned()
	return View{
		s: &s
	}
}

fn main() {
	v := mk()
	println(*v.s)
}
', 'return View{', 'cannot return a reference to local storage `s`'},
	])
}

// test_ownership_shared_and_struct_update_acceptances covers passing a shared
// variable (#35928) and updating a struct whose array field is inherited (#35929).
fn test_ownership_shared_and_struct_update_acceptances() {
	check_ownership_module_acceptances('shared_and_struct_update', [
		OwnershipModuleCase{'shared_argument_stays_usable', r'
struct Results {
mut:
	lines []string
}

fn work(id int, shared res Results) {
	lock res {
		res.lines << "worker ${id} done"
	}
}

fn main() {
	shared res := Results{}
	t := spawn work(1, shared res)
	t.wait()
	rlock res {
		println(res.lines)
	}
}
'},
		OwnershipModuleCase{'struct_update_inherits_array_field', r'
struct Config {
	tags []string
	path string
}

fn main() {
	base := Config{
		tags: ["a"]
		path: "p"
	}
	c := Config{
		...base
		path: "q"
	}
	println(c.tags)
}
'},
		OwnershipModuleCase{'loop_move_with_break_or_reassign', r'
fn eat(s string) {
	println(s)
}

fn main() {
	s := "hello".to_owned()
	for {
		eat(s)
		break
	}
	mut t := "x".to_owned()
	for i in 0 .. 2 {
		eat(t)
		t = "y${i}"
	}
}
'},
		OwnershipModuleCase{'direct_reference_return_still_promotes', r'
struct Buffer {
mut:
	data []int
}

fn new_buffer() &Buffer {
	mut b := Buffer{}
	b.data << 1
	return &b
}

fn main() {
	println(new_buffer().data)
}
'},
	])
}

fn test_ownership_fixed_array_moved_element_drops() {
	check_ownership_outputs([
		OwnershipOutputCase{'fixed_array_moved_element_drop_once', r'
struct Fd implements Drop {
	fd int
}

fn (mut f Fd) drop() {
	println("close ${f.fd}")
}

fn main() {
	fds := [Fd{1}, Fd{2}]!
	first := fds[0]
	println("first is ${first.fd}")
}
', ['-ownership', '-gc', 'none'], 'first is 1\nclose 1\nclose 2'},
		OwnershipOutputCase{'fixed_array_moved_argument_keeps_live_zero', r'
struct Fd implements Drop {
	fd int
}

fn (mut f Fd) drop() {
	println("close ${f.fd}")
}

fn consume(f Fd) {
	println("use ${f.fd}")
}

fn main() {
	fds := [Fd{0}, Fd{2}, Fd{3}]!
	consume(fds[1])
}
', ['-ownership', '-gc', 'none'], 'use 2\nclose 2\nclose 0\nclose 3'},
	])
}

const boxed_visitor_source = '
@[heap]
struct VisitorData {
	text string
}

interface Visitor {
	visit() int
}

struct BorrowedVisitor {
	data &VisitorData
}

fn (visitor &BorrowedVisitor) visit() int {
	return visitor.data.text.len
}

fn boxed(data &VisitorData) Visitor {
	return Visitor(BorrowedVisitor{data: data})
}

fn forwarded(data &VisitorData) Visitor {
	return boxed(data)
}

struct VisitorFactory {
	data &VisitorData
}

fn (mut factory VisitorFactory) create() Visitor {
	visitor := BorrowedVisitor{data: factory.data}
	return Visitor(visitor)
}

fn (mut factory VisitorFactory) create_named() Visitor {
	visitor := BorrowedVisitor{data: factory.data}
	box := Visitor(visitor)
	result := box
	return result
}
'

fn test_ownership_boxed_visitor_retains_local_storage() {
	mut cases := []OwnershipModuleRejection{}
	for i, build in ['return forwarded(&data)',
		'mut factory := VisitorFactory{data: &data}; return factory.create()',
		'mut factory := VisitorFactory{data: &data}; return factory.create_named()'] {
		cases << OwnershipModuleRejection{
			name:      'boxed_visitor_escape_${i}'
			source:    boxed_visitor_source + "
fn dangling() Visitor {
	data := VisitorData{text: 'local'.clone()}
	${build}
}

fn main() {
	visitor := dangling()
	assert visitor.visit() == 5
}
"
			statement: build
			expected:  'cannot return a reference to local storage `data`'
		}
	}
	check_ownership_rejections('boxed_visitor_escape', cases)
}

fn test_ownership_boxed_visitor_retains_loan_through_a_move() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'boxed_visitor_mutation', boxed_visitor_source + "
fn main() {
	mut data := VisitorData{text: 'local'.clone()}
	mut moved := Visitor(BorrowedVisitor{data: &data})
	{
		visitor := forwarded(&data)
		moved = visitor
	}
	data = VisitorData{text: 'changed'.clone()}
	assert moved.visit() == 7
}
")
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot assign to `data` because it is borrowed by `moved.data`'), result.output
}

fn test_ownership_boxed_visitor_accepts_storage_that_outlives_box() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'boxed_visitor_live_borrow', boxed_visitor_source + "
fn main() {
	mut data := VisitorData{text: 'local'.clone()}
	{
		visitor := forwarded(&data)
		assert visitor.visit() == 5
	}
	data = VisitorData{text: 'changed'.clone()}
	assert data.text == 'changed'
}
")
	assert result.exit_code == 0, result.output
}

fn test_ownership_named_boxed_visitor_accepts_storage_that_outlives_box() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'named_boxed_visitor_live_borrow', boxed_visitor_source + r'
fn main() {
	data := VisitorData{text: "local".clone()}
	mut factory := VisitorFactory{data: &data}
	visitor := factory.create_named()
	assert visitor.visit() == 5
}
')
	assert result.exit_code == 0, result.output
}

const interface_reference_argument_source = "
struct LoanValue {
	text string
}

interface Borrower {
	borrow['a](value &'a LoanValue) &'a LoanValue
}

struct PassThrough {}

fn (_ PassThrough) borrow['a](value &'a LoanValue) &'a LoanValue {
	return value
}

fn forward(borrower Borrower, value &LoanValue) &LoanValue {
	return borrower.borrow(value)
}
"

fn test_ownership_interface_reference_argument_cannot_escape() {
	mut cases := []OwnershipModuleRejection{}
	for i, expr in ['borrower.borrow(&value)', 'forward(borrower, &value)'] {
		cases << OwnershipModuleRejection{
			name:      'interface_reference_argument_escape_${i}'
			source:    interface_reference_argument_source + "
fn escape(borrower Borrower) &LoanValue {
	value := LoanValue{text: 'local'.clone()}
	return ${expr}
}

fn main() {
	value := escape(Borrower(PassThrough{}))
	assert value.text == 'local'
}
"
			statement: 'return ${expr}'
			expected:  'cannot return a reference to local storage `value`'
		}
	}
	check_ownership_rejections('interface_reference_argument_escape', cases)
}

fn test_ownership_interface_reference_argument_through_embedded_and_generic_methods() {
	embedded := interface_reference_argument_source.replace('interface Borrower {', 'interface BaseBorrower {').replace('struct PassThrough {}',
		'interface Borrower {\n\tBaseBorrower\n}\n\nstruct PassThrough {}')
	generic := interface_reference_argument_source.replace('interface Borrower {', 'interface Borrower[T] {').replace("borrow['a](value &'a LoanValue) &'a LoanValue\n",
		"borrow['a](value &'a T) &'a T\n").replace('forward(borrower Borrower,',
		'forward(borrower Borrower[LoanValue],')
	mut cases := []OwnershipModuleRejection{}
	for i, source in [embedded, generic] {
		cases << OwnershipModuleRejection{
			name:      'interface_reference_argument_signature_${i}'
			source:    source + r'
fn escape() &LoanValue {
	value := LoanValue{text: "local".clone()}
	return forward(PassThrough{}, &value)
}

fn main() {
	value := escape()
	assert value.text == "local"
}
'
			statement: 'return forward(PassThrough{}, &value)'
			expected:  'cannot return a reference to local storage `value`'
		}
	}
	check_ownership_rejections('interface_reference_argument_signature', cases)
}

fn test_ownership_interface_reference_argument_stays_borrowed() {
	v3_bin := ownership_compiler
	for body in [
		"view := borrower.borrow(&value); value = LoanValue{text: 'updated'.clone()}; assert view.text == 'local'",
		"{ view := borrower.borrow(&value); assert view.text == 'local' }; value = LoanValue{text: 'updated'.clone()}; assert value.text == 'updated'",
	] {
		result := run_ownership_check(v3_bin, 'interface_reference_argument_live',
			interface_reference_argument_source + "
fn main() {
	borrower := Borrower(PassThrough{})
	mut value := LoanValue{text: 'local'.clone()}
	${body}
}
")
		if body.starts_with('view') {
			assert result.exit_code != 0, result.output
			assert result.output.contains('cannot assign to `value` because it is borrowed by `view`'), result.output
		} else {
			assert result.exit_code == 0, result.output
		}
	}
}

const interface_box_factory_source = r'
@[heap]
struct Resource {
	text string
}

interface Visitor {
	read() int
}

struct Reader {
	resource &Resource
}

fn (v &Reader) read() int {
	return v.resource.text.len
}

interface Factory {
	create(resource &Resource) Visitor
}

struct Builder {}

fn (_ Builder) create(resource &Resource) Visitor {
	return Visitor(Reader{resource: resource})
}

fn forward(factory Factory, resource &Resource) Visitor {
	return factory.create(resource)
}
'

fn test_ownership_interface_box_from_dispatched_factory_cannot_escape() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'dispatched_box_escape', interface_box_factory_source + r'
fn escape(factory Factory) Visitor {
	resource := Resource{text: "local".clone()}
	return forward(factory, &resource)
}

fn main() {
	visitor := escape(Factory(Builder{}))
	assert visitor.read() == 5
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot return a reference to local storage `resource`'), result.output
}

fn test_ownership_interface_box_from_dispatched_factory_retains_argument() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'dispatched_box_mutation', interface_box_factory_source + r'
fn main() {
	mut resource := Resource{text: "local".clone()}
	factory := Factory(Builder{})
	visitor := forward(factory, &resource)
	resource = Resource{text: "updated".clone()}
	assert visitor.read() == 5
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot assign to `resource` because it is borrowed by `visitor`'), result.output
}

fn test_ownership_interface_box_from_dispatched_factory_can_drop_before_argument() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'dispatched_box_live', interface_box_factory_source + r'
fn main() {
	mut resource := Resource{text: "local".clone()}
	{
		factory := Factory(Builder{})
		visitor := forward(factory, &resource)
		assert visitor.read() == 5
	}
	resource = Resource{text: "updated".clone()}
	assert resource.text == "updated"
}
')
	assert result.exit_code == 0, result.output
}

fn test_ownership_interface_box_from_dispatched_factory_moves_ownership() {
	v3_bin := ownership_compiler
	name := 'dispatched_box_move'
	source := interface_box_factory_source.replace('struct Reader {', 'struct Reader implements Drop {')
	result := run_ownership_check_with_flags(v3_bin, name, source + r'
fn (mut reader Reader) drop() {
	println(reader.resource.text)
}

fn main() {
	mut resource := Resource{text: "first".clone()}
	replacement := Resource{text: "second".clone()}
	factory := Factory(Builder{})
	mut visitor := forward(factory, &resource)
	{
		moved := visitor
		visitor = forward(factory, &replacement)
		assert moved.read() == 5
	}
	resource = Resource{text: "updated".clone()}
	assert resource.text == "updated"
	assert visitor.read() == 6
}
', ['-ownership', '-gc', 'none'])
	assert result.exit_code == 0, result.output
	out := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([out])
	assert run.exit_code == 0, run.output
	assert run.output.split_into_lines() == ['first', 'second']
}

const generic_boxed_wrapper_source = r'
@[heap]
struct BoxData {
	text string
}

interface BoxReader[R] {
	read() R
}

struct BorrowingBoxReader implements Drop {
	data &BoxData
}

fn (r &BorrowingBoxReader) read() int { return r.data.text.len }
fn (mut r BorrowingBoxReader) drop() { println(r.data.text) }

struct ReaderWrapper[R] implements Drop {
mut:
	reader BoxReader[R]
}

fn (mut wrapper ReaderWrapper[R]) drop() {
	drop_owned(wrapper.reader)
}

fn wrap_reader[R, T](value T) ReaderWrapper[R] {
	return ReaderWrapper[R]{reader: BoxReader[R](value)}
}

fn wrap_borrow(data &BoxData) ReaderWrapper[int] {
	return wrap_reader[int, BorrowingBoxReader](BorrowingBoxReader{data: data})
}
'

fn test_ownership_generic_boxed_wrapper_rejects_local_return() {
	mut cases := []OwnershipModuleRejection{}
	for i, build in [
		'return wrap_reader[int, BorrowingBoxReader](BorrowingBoxReader{data: &data})',
		'reader := BorrowingBoxReader{data: &data}; return wrap_reader[int, BorrowingBoxReader](reader)',
		'return wrap_reader[int, BorrowingBoxReader](BorrowingBoxReader{data: if data.text.len == 5 { &data } else { &data }})',
		'return wrap_borrow(&data)',
	] {
		cases << OwnershipModuleRejection{
			name:      'generic_boxed_wrapper_return_${i}'
			source:    generic_boxed_wrapper_source + "
fn invalid() ReaderWrapper[int] {
	data := BoxData{text: 'local'.clone()}
	${build}
}
fn main() { assert invalid().reader.read() == 5 }
"
			statement: build
			expected:  'cannot return a reference to local storage `data`'
		}
	}
	check_ownership_rejections('generic_boxed_wrapper_return', cases)
}

fn test_ownership_generic_boxed_wrapper_retains_payload_loan() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'generic_boxed_wrapper_mutation', generic_boxed_wrapper_source + r'
fn main() {
	mut data := BoxData{text: "first".clone()}
	result := wrap_reader[int, BorrowingBoxReader](BorrowingBoxReader{data: &data})
	data = BoxData{text: "second".clone()}
	assert result.reader.read() == 5
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot assign to `data` because it is borrowed by `result.reader`'), result.output
}

fn test_ownership_generic_boxed_wrapper_rejects_shorter_lived_source() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'generic_boxed_wrapper_scope', generic_boxed_wrapper_source + r'
fn main() {
	data := BoxData{text: "first".clone()}
	mut result := wrap_reader[int, BorrowingBoxReader](BorrowingBoxReader{data: &data})
	{
		short := BoxData{text: "second".clone()}
		result = wrap_reader[int, BorrowingBoxReader](BorrowingBoxReader{data: &short})
	}
	assert result.reader.read() == 5
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('because it borrows `short`, which does not outlive `result`'), result.output
}

fn test_ownership_direct_interface_box_keeps_its_payload_loan() {
	mut accepted := []string{}
	mut calls := []string{}
	mut rejected := []OwnershipModuleRejection{}
	for i, boxed in [
		'reader',
		'BoxReader[int](reader)',
		'BorrowingBoxReader{data: &source}',
		'BoxReader[int](BorrowingBoxReader{data: &source})',
	] {
		for j, assignment in [
			'result = ReaderWrapper[int]{reader: ${boxed}}',
			'result.reader = ${boxed}',
			'result.reader, count = ${boxed}, 6',
		] {
			body := "{
	data := BoxData{text: 'first'.clone()}
	DESTINATION_SOURCE
	mut result := wrap_borrow(&data)
	mut count := 5
	{
		INNER_SOURCE
		reader := BorrowingBoxReader{data: &source}
		${assignment}
	}
	assert result.reader.read() == 6
	assert count >= 5
}
"
			binding := "source := BoxData{text: 'second'.clone()}"
			name := 'direct_box_${i}_${j}'
			outer := body.replace('DESTINATION_SOURCE', binding).replace('INNER_SOURCE', '')
			inner := body.replace('DESTINATION_SOURCE', '').replace('INNER_SOURCE', binding)
			accepted << 'fn ${name}() ${outer}'
			calls << '\t${name}()'
			rejected << OwnershipModuleRejection{
				name:      name
				source:    generic_boxed_wrapper_source + '\nfn main() ${inner}'
				statement: assignment
				expected:  'because it borrows `source`, which does not outlive `result`'
			}
		}
	}
	// Share the reader types, but keep each valid assignment in its own function.
	program := generic_boxed_wrapper_source + '\n' + accepted.join('\n') +
		'\nfn main() {\n${calls.join('\n')}\n}\n'
	valid := run_ownership_check_c_only(ownership_compiler, 'direct_interface_box_outlives', program)
	assert valid.exit_code == 0, valid.output
	check_ownership_rejections('direct_interface_box_short_borrow', rejected)
}

fn test_ownership_direct_interface_reference_still_passes_as_mut() {
	v3_bin := ownership_compiler
	result := run_ownership_check_c_only(v3_bin, 'direct_interface_ref_mut', generic_boxed_wrapper_source + r'
fn use_reader(mut reader BoxReader[int]) int {
	return reader.read()
}
fn main() {
	source := BoxData{text: "value".clone()}
	reader := BorrowingBoxReader{data: &source}
	mut boxed := BoxReader[int](&reader)
	assert use_reader(mut boxed) == 5
}
')
	assert result.exit_code == 0, result.output
}

fn test_ownership_generic_boxed_wrapper_moves_and_drops_payload() {
	v3_bin := ownership_compiler
	name := 'generic_boxed_wrapper_move'
	result := run_ownership_check_with_flags(v3_bin, name, generic_boxed_wrapper_source + r'
struct OwnedBoxReader { length int }
fn (r &OwnedBoxReader) read() int { return r.length }

fn owned_wrapper() ReaderWrapper[int] {
	reader := OwnedBoxReader{length: 6}
	return wrap_reader[int, OwnedBoxReader](reader)
}

fn main() {
	mut data := BoxData{text: "first".clone()}
	result := wrap_reader[int, BorrowingBoxReader](BorrowingBoxReader{data: &data})
	{
		moved := result
		assert moved.reader.read() == 5
	}
	data = BoxData{text: "second".clone()}
	wrapped := wrap_borrow(&data)
	assert wrapped.reader.read() == 6
	assert owned_wrapper().reader.read() == 6
}
', ['-ownership', '-gc', 'none'])
	assert result.exit_code == 0, result.output
	out := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([out])
	assert run.exit_code == 0, run.output
	assert run.output.split_into_lines() == ['first', 'second'], run.output
}

const named_factory_lifetime_source = "
@[heap]
struct FactoryData {
	text string
}

interface FactoryReader[R] {
	read() R
}

struct BorrowingFactoryReader['a] implements Drop {
	data &'a FactoryData
}

fn (r &BorrowingFactoryReader['a]) read() int { return r.data.text.len }
fn (mut r BorrowingFactoryReader['a]) drop() {}

struct FactoryResult['a, R] implements Drop {
mut:
	reader FactoryReader[R]
}

fn (mut result FactoryResult['a, R]) drop() {
	drop_owned(result.reader)
}

interface LifetimeFactory['a] {
mut:
	create() FactoryResult['a, int]
}

struct BorrowingFactory['a] {
	data &'a FactoryData
}

fn (mut factory BorrowingFactory['a]) create() FactoryResult['a, int] {
	return FactoryResult['a, int]{
		reader: FactoryReader[int](BorrowingFactoryReader['a]{data: factory.data})
	}
}

fn through_lifetime_factory['a](mut factory LifetimeFactory['a]) FactoryResult['a, int] {
	return factory.create()
}
"

fn test_ownership_named_interface_result_rejects_returning_a_local_borrow() {
	code := named_factory_lifetime_source + '
fn invalid_lifetime[\'a]() FactoryResult[\'a, int] {
	data := FactoryData{text: "local".clone()}
	mut factory := BorrowingFactory[\'a]{data: &data}
	return through_lifetime_factory(mut factory)
}

fn main() {
	result := invalid_lifetime()
	assert result.reader.read() == 5
}
'
	embedded := code.replace('interface LifetimeFactory', "interface LifetimeFactory['a] {\n\tBaseFactory['a]\n}\n\ninterface BaseFactory")
	mut cases := []OwnershipModuleRejection{}
	for i, source in [code, embedded] {
		cases << OwnershipModuleRejection{
			name:      'named_interface_result_escape_${i}'
			source:    source
			statement: 'return through_lifetime_factory(mut factory)'
			expected:  'cannot return a reference to local storage `data`'
		}
	}
	check_ownership_rejections('named_interface_result_escape', cases)
}

fn test_ownership_named_interface_result_retains_method_argument() {
	code := named_factory_lifetime_source + '
interface ArgumentFactory {
	build[\'a](data &\'a FactoryData) FactoryResult[\'a, int]
}

struct BorrowingArgumentFactory {}

fn (_ &BorrowingArgumentFactory) build[\'a](data &\'a FactoryData) FactoryResult[\'a, int] {
	return FactoryResult[\'a, int]{
		reader: FactoryReader[int](BorrowingFactoryReader[\'a]{data: data})
	}
}

fn invalid_argument[\'a](factory &ArgumentFactory) FactoryResult[\'a, int] {
	data := FactoryData{text: "local".clone()}
	return factory.build(&data)
}

fn main() {
	factory := ArgumentFactory(BorrowingArgumentFactory{})
	result := invalid_argument(&factory)
	assert result.reader.read() == 5
}
'
	embedded := code.replace('interface ArgumentFactory', 'interface ArgumentFactory {\n\tBaseArgument\n}\n\ninterface BaseArgument')
	mut cases := []OwnershipModuleRejection{}
	for i, source in [code, embedded] {
		cases << OwnershipModuleRejection{
			name:      'named_interface_argument_escape_${i}'
			source:    source
			statement: 'return factory.build(&data)'
			expected:  'cannot return a reference to local storage `data`'
		}
	}
	check_ownership_rejections('named_interface_argument_escape', cases)
}

fn test_ownership_named_interface_result_keeps_the_referent_borrowed() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'named_interface_result_mutation', named_factory_lifetime_source + '
fn main() {
	mut data := FactoryData{text: "first".clone()}
	standin := FactoryData{text: "second".clone()}
	mut factory := BorrowingFactory[\'a]{data: &data}
	result := through_lifetime_factory(mut factory)
	factory = BorrowingFactory[\'a]{data: &standin}
	data = FactoryData{text: "updated".clone()}
	assert result.reader.read() == 5
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot assign to `data` because it is borrowed by `result`'), result.output
}

fn test_ownership_named_interface_results_can_share_caller_storage() {
	v3_bin := ownership_compiler
	name := 'named_interface_result_live'
	result := run_ownership_check_with_flags(v3_bin, name, named_factory_lifetime_source + '
fn make_from_data[\'a](data &\'a FactoryData) FactoryResult[\'a, int] {
	mut factory := BorrowingFactory[\'a]{data: data}
	return through_lifetime_factory(mut factory)
}

fn read_twice[\'a](mut factory LifetimeFactory[\'a]) int {
	first := factory.create()
	second := factory.create()
	return first.reader.read() + second.reader.read()
}

fn main() {
	data := FactoryData{text: "caller".clone()}
	mut factory := BorrowingFactory[\'a]{data: &data}
	assert read_twice(mut factory) == 12
	result := make_from_data(&data)
	assert result.reader.read() == 6
}
', ['-ownership', '-gc', 'none'])
	assert result.exit_code == 0, result.output
	out := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([out])
	assert run.exit_code == 0, run.output
}

fn test_ownership_follow_boxed_reference_aliases_and_tuple_slots() {
	mut accepted := []OwnershipModuleCase{}
	mut rejected := []OwnershipModuleRejection{}
	for i, constructor in ['Visitor(BorrowedVisitor{data: alias})', 'boxed(alias)'] {
		program := boxed_visitor_source + '
fn pair(data &VisitorData) (int, Visitor) {
	alias := data
	view := ${constructor}
	return 1, view
}

fn main() {
	mut data := VisitorData{text: "first".clone()}
	{
		n, result := pair(&data)
		MUTATE
		assert n + result.visit() == 6
	}
	REPLACE
}'
		change := 'data = VisitorData{text: "other".clone()}'
		name := 'tuple_box_${i}'
		accepted << OwnershipModuleCase{
			name:   name
			source: program.replace('MUTATE', '').replace('REPLACE', change)
		}
		rejected << OwnershipModuleRejection{
			name:      name
			source:    program.replace('MUTATE', change).replace('REPLACE', '')
			statement: change
			expected:  'cannot assign to `data` because it is borrowed'
		}
	}
	check_ownership_c_only_acceptances('tuple_box_after', accepted)
	check_ownership_rejections('tuple_box_during', rejected)
}

fn test_ownership_boxed_reference_survives_other_aggregate_fields() {
	v_bin := ownership_compiler
	program := boxed_visitor_source + '
struct Packet {
	label string
	view Visitor
}

fn packet(data &VisitorData) Packet {
	alias := data
	return Packet{
		label: "first".clone()
		view: Visitor(BorrowedVisitor{data: alias})
	}
}

fn main() {
	mut data := VisitorData{text: "first".clone()}
	value := packet(&data)
	MUTATE
	assert value.view.visit() == value.label.len
}'
	ok := run_ownership_check_c_only(v_bin, 'packet_box_live', program.replace('MUTATE', ''))
	assert ok.exit_code == 0, ok.output
	bad := run_ownership_check_c_only(v_bin, 'packet_box_mutation',
		program.replace('MUTATE', 'data = VisitorData{text: "other".clone()}'))
	assert bad.exit_code != 0, bad.output
	assert bad.output.contains('cannot assign to `data` because it is borrowed'), bad.output
}

fn test_ownership_factory_field_requires_its_state_to_outlive_the_wrapper() {
	fixture := named_factory_lifetime_source + '
struct Wrapper[\'scope] {
mut:
	factory LifetimeFactory[\'scope]
}

fn main() {
	outer := FactoryData{text: "outer".clone()}
	initial := BorrowingFactory[\'scope]{data: &outer}
	mut wrapper := Wrapper[\'scope]{factory: initial}
	mut count := 0
	{
		inner := FactoryData{text: "inner".clone()}
		replacement := BorrowingFactory[\'scope]{data: &STATE}
		STORE
	}
	assert count >= 0
}
'
	mut accepted := []OwnershipModuleCase{}
	mut rejected := []OwnershipModuleRejection{}
	for i, assignment in ["wrapper = Wrapper['scope]{factory: replacement}",
		'wrapper.factory = replacement', 'wrapper.factory, count = replacement, count + 1'] {
		source := fixture.replace('STORE', assignment)
		name := 'factory_field_${i}'
		accepted << OwnershipModuleCase{
			name:   name
			source: source.replace('&STATE', '&outer')
		}
		rejected << OwnershipModuleRejection{
			name:      name
			source:    source.replace('&STATE', '&inner')
			statement: assignment
			expected:  'cannot store `wrapper.factory` because it borrows `inner`'
		}
	}
	check_ownership_c_only_acceptances('factory_field_valid', accepted)
	check_ownership_rejections('factory_field_too_short', rejected)
}

fn test_ownership_scoped_atomic_workers_join_before_releasing_borrows() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'scoped_worker_atomic', r'
import sync.arc

struct Job {
	counter &arc.Atomic[int]
	delta int
}

fn add(counter &arc.Atomic[int]) {
	counter.add(1)
}

fn add_job(job Job) {
	job.counter.add(job.delta)
}

fn main() {
	counter := arc.new_atomic(0)
	{
		mut workers := []thread{}
		defer { workers.wait() }
		for _ in 0 .. 2 {
			workers << spawn add(&counter)
			workers << spawn add_job(Job{counter: &counter, delta: 2})
		}
	}
	assert counter.load() == 6
}
')
	assert result.exit_code == 0, result.output
}

fn test_ownership_scoped_atomic_workers_reject_unverified_pointer_use() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'scoped_worker_atomic_escape', r'
import sync.arc

fn helper(counter &arc.Atomic[int]) {
	counter.add(1)
}

fn work(counter &arc.Atomic[int]) {
	helper(counter)
}

fn main() {
	counter := arc.new_atomic(0)
	handle := spawn work(&counter)
	defer { handle.wait() }
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot prove that the scoped thread borrow is used without escaping'), result.output
}

fn test_ownership_scoped_atomic_workers_reject_detached_or_shorter_lived_borrows() {
	v3_bin := ownership_compiler
	for body in ['counter := arc.new_atomic(0); spawn work(&counter)',
		'mut handles := []thread{}; defer { handles.wait() }; for _ in 0 .. 2 { counter := arc.new_atomic(0); handles << spawn work(&counter) }'] {
		result := run_ownership_check(v3_bin, 'scoped_worker_atomic_lifetime', '
import sync.arc

fn work(counter &arc.Atomic[int]) {
	counter.add(1)
}

fn main() {
	${body}
}
')
		assert result.exit_code != 0, result.output
		reason := if body.starts_with('counter') {
			'spawn argument requires Sync'
		} else {
			'outlives borrowed atomic `counter`'
		}
		assert result.output.contains(reason), result.output
	}
}

const scoped_mutex_worker_source = '
import sync.arc

struct Stats {
	count int
}

fn increment(stats Stats) arc.MutexUpdate[Stats, int] {
	return arc.MutexUpdate[Stats, int]{ value: Stats{count: stats.count + 1}, result: stats.count }
}

fn add(stats Stats, delta int) arc.MutexUpdate[Stats, int] {
	return arc.MutexUpdate[Stats, int]{ value: Stats{count: stats.count + delta}, result: stats.count }
}

fn work(stats &arc.Mutex[Stats]) {
	stats.update(increment)
}
'

fn test_ownership_scoped_mutex_workers_join_before_releasing_borrows() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'scoped_worker_mutex', scoped_mutex_worker_source + '
struct Job {
	stats &arc.Mutex[Stats]
	delta int
}

fn run_job(job Job) {
	job.stats.update_with[int, int](job.delta, add)
}

fn main() {
	stats := arc.new_mutex(Stats{})
	{
		mut handles := []thread{}
		defer { handles.wait() }
		for _ in 0 .. 2 {
			handles << spawn work(&stats)
			handles << spawn run_job(Job{stats: &stats, delta: 2})
		}
	}
	assert stats.update(increment) == 6
}
')
	assert result.exit_code == 0, result.output
}

const scoped_record_worker_source = scoped_mutex_worker_source + '
struct WorkerState {
	counter arc.Atomic[int]
	stats   arc.Mutex[Stats]
	delta   int
}

fn new_state() WorkerState {
	return WorkerState{counter: arc.new_atomic(0), stats: arc.new_mutex(Stats{}), delta: 2}
}

fn run_worker(state &WorkerState) {
	delta := state.delta
	state.counter.add(delta)
	state.stats.update_with[int, int](delta, add)
}
'

fn test_ownership_scoped_workers_borrow_a_record_of_synchronized_handles() {
	v3_bin := ownership_compiler
	name := 'scoped_worker_record'
	result := run_ownership_check_with_flags(v3_bin, name, scoped_record_worker_source + r'
fn main() {
	state := new_state()
	{
		mut handles := []thread{}
		defer { handles.wait() }
		for _ in 0 .. 3 {
			handles << spawn run_worker(&state)
		}
	}
	{
		handle := spawn run_worker(&state)
		defer { handle.wait() }
	}
	assert state.counter.load() == 8
	assert state.stats.update(increment) == 8
}
', ['-ownership', '-gc', 'none'])
	assert result.exit_code == 0, result.output
	out := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([out])
	assert run.exit_code == 0, run.output
}

fn test_ownership_scoped_worker_record_requires_a_join_within_its_lifetime() {
	v3_bin := ownership_compiler
	for body in [
		'state := new_state(); handle := spawn run_worker(&state); handle.wait()',
		'mut handles := []thread{}; defer { handles.wait() }; { state := new_state(); handles << spawn run_worker(&state) }',
	] {
		result := run_ownership_check(v3_bin, 'scoped_worker_record_lifetime',
			scoped_record_worker_source + '\nfn main() { ${body} }\n')
		assert result.exit_code != 0, result.output
		message := if body.starts_with('state') {
			'spawn argument requires Sync'
		} else {
			'outlives borrowed record `state`'
		}
		assert result.output.contains(message), result.output
	}
}

fn test_ownership_scoped_worker_record_disallows_borrowed_field_addresses() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'scoped_worker_record_field_address',
		scoped_record_worker_source + r'
fn read_delta(delta &int) int {
	return *delta
}

fn read_state(state &WorkerState) int {
	return read_delta(&state.delta)
}

fn main() {
	state := new_state()
	handle := spawn read_state(&state)
	defer { handle.wait() }
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot prove that the scoped thread borrow is used without escaping'), result.output
}

fn test_ownership_scoped_mutex_workers_reject_unverified_pointer_use() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'scoped_worker_mutex_escape', scoped_mutex_worker_source + '
fn forward(stats &arc.Mutex[Stats]) {
	work(stats)
}

fn main() {
	stats := arc.new_mutex(Stats{})
	handle := spawn forward(&stats)
	defer { handle.wait() }
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot prove that the scoped thread borrow is used without escaping'), result.output
}

fn test_ownership_scoped_mutex_workers_reject_invalid_lifetimes() {
	v3_bin := ownership_compiler
	for body, diagnostic in {
		'stats := arc.new_mutex(Stats{}); spawn work(&stats)':                                                                                     'spawn argument requires Sync'
		'mut handles := []thread{}; defer { handles.wait() }; for _ in 0 .. 2 { stats := arc.new_mutex(Stats{}); handles << spawn work(&stats) }': 'outlives borrowed mutex `stats`'
	} {
		result := run_ownership_check(v3_bin, 'scoped_worker_mutex_lifetime', scoped_mutex_worker_source + '
fn main() {
	${body}
}
')
		assert result.exit_code != 0, result.output
		assert result.output.contains(diagnostic), result.output
	}
}

fn test_ownership_scoped_mutex_workers_require_transferable_payloads() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'scoped_worker_mutex_payload', r'
import sync.arc

struct BorrowedStats {
	count &int
}

fn read(value BorrowedStats) arc.MutexUpdate[BorrowedStats, int] {
	return arc.MutexUpdate[BorrowedStats, int]{ value: value, result: *value.count }
}

fn work(stats &arc.Mutex[BorrowedStats]) {
	stats.update(read)
}

fn main() {
	count := 0
	stats := arc.new_mutex(BorrowedStats{count: &count})
	handle := spawn work(&stats)
	defer { handle.wait() }
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('spawn argument requires Sync'), result.output
}

fn test_ownership_scoped_thread_joins_before_leaving_scope() {
	v3_bin := ownership_compiler
	res := run_ownership_check(v3_bin, 'scoped_thread_join', r'
fn read_value(value &int, results chan int) {
	results <- *value
}

fn launch(results chan int, early bool) {
	value := 42
	{
		worker := spawn read_value(&value, results)
		defer { worker.wait() }
		if early {
			return
		}
	}
	assert value == 42
}

fn main() {
	results := chan int{cap: 2}
	launch(results, true)
	launch(results, false)
	assert <-results == 42
	assert <-results == 42
	for i in 1 .. 3 {
		value := i
		worker := spawn read_value(&value, results)
		defer { worker.wait() }
		if i == 1 {
			continue
		}
		break
	}
	assert <-results == 1
	assert <-results == 2
}
')
	assert res.exit_code == 0, res.output
}

fn test_ownership_scoped_thread_reserves_storage_until_join() {
	v3_bin := ownership_compiler
	res := run_ownership_check(v3_bin, 'scoped_thread_access', r'
fn read_value(value &int) int {
	return *value
}

fn main() {
	value := 42
	worker := spawn read_value(&value)
	defer { worker.wait() }
	println(value)
	worker.wait()
}
')
	assert res.exit_code != 0, res.output
	assert res.output.contains('cannot use `value` until scoped thread `worker` has joined'), res.output
	assert res.output.contains('cannot use scoped thread handle `worker` outside its deferred wait'), res.output
}

fn test_ownership_scoped_thread_cannot_return_or_capture_the_handle() {
	v3_bin := ownership_compiler
	res := run_ownership_check(v3_bin, 'scoped_thread_handle_escape', r'
fn read_value(value &int) int {
	return *value
}

fn launch() thread int {
	value := 42
	worker := spawn read_value(&value)
	defer { worker.wait() }
	callback := fn [worker] () { worker.wait() }
	callback()
	return worker
}

fn main() {
	_ := launch()
}
')
	assert res.exit_code != 0, res.output
	assert res.output.count('cannot use scoped thread handle `worker` outside its deferred wait') == 2, res.output
}

fn test_ownership_scoped_thread_requires_an_unconditional_lexical_join() {
	v3_bin := ownership_compiler
	for cleanup in ['defer(fn) { worker.wait() }', 'if flag { defer { worker.wait() } }'] {
		res := run_ownership_check(v3_bin, 'scoped_thread_invalid_join', '
fn read_value(value &int) int {
	return *value
}

fn launch(flag bool) {
	value := 42
	worker := spawn read_value(&value)
	${cleanup}
}

fn main() {
	launch(true)
}
')
		assert res.exit_code != 0, res.output
		assert res.output.contains('spawn argument requires Sync'), res.output
	}
}

fn test_ownership_scoped_thread_reserves_method_receiver() {
	v3_bin := ownership_compiler
	res := run_ownership_check(v3_bin, 'scoped_thread_receiver', r'
type Number = int

fn (number &Number) read() int {
	return int(*number)
}

fn main() {
	value := Number(42)
	worker := spawn (&value).read()
	defer { worker.wait() }
	assert value == Number(42)
	worker.wait()
}
')
	assert res.exit_code != 0, res.output
	assert res.output.contains('cannot use `value` until scoped thread `worker` has joined'), res.output
	assert res.output.contains('cannot use scoped thread handle `worker` outside its deferred wait'), res.output
}

fn test_ownership_scoped_thread_accepts_repeated_arguments_to_one_worker() {
	v3_bin := ownership_compiler
	res := run_ownership_check(v3_bin, 'scoped_thread_repeated_arguments', r'
fn sum(left &int, right &int, results chan int) {
	results <- *left + *right
}

fn main() {
	value := 21
	results := chan int{cap: 1}
	{
		worker := spawn sum(&value, &value, results)
		defer { worker.wait() }
	}
	assert <-results == 42
}
')
	assert res.exit_code == 0, res.output
}

fn test_ownership_scoped_worker_cannot_retain_borrowed_addresses() {
	v3_bin := ownership_compiler
	for statement in ['escaped = value', 'escaped = &(*value)', 'retain(value)', 'retain(*value)',
		'_ := fn [value] () int { return *value }', 'saved = (|| *value + 1)'] {
		result := run_ownership_check_with_flags(v3_bin, 'scoped_ref_escape', '
__global escaped &int
__global saved fn () int

fn retain(value &int) {
	escaped = value
}

fn worker(value &int) {
	${statement}
}

fn main() {
	value := 42
	handle := spawn worker(&value)
	defer { handle.wait() }
}
', ['-ownership', '-enable-globals'])
		assert result.exit_code != 0, result.output
		assert result.output.contains('scoped thread borrow is read without escaping'), result.output
	}
}

fn test_ownership_scoped_worker_can_pass_a_scalar_copy() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'scoped_copy', r'
fn double(value int) int {
	return value * 2
}

fn worker(value &int, results chan int) {
	copy := *value
	results <- double(copy)
}

fn main() {
	results := chan int{cap: 1}
	value := 21
	{
		handle := spawn worker(&value, results)
		defer { handle.wait() }
	}
	assert <-results == value * 2
}
')
	assert result.exit_code == 0, result.output
}

fn test_ownership_scoped_worker_borrows_scalar_fields_of_its_argument() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'scoped_struct_fields', r'
struct Job {
	value &int
	extra &int
	increment int
}

fn worker(job Job, results chan int) {
	results <- *job.value + *job.extra + job.increment
}

fn main() {
	value := 20
	extra := 21
	results := chan int{cap: 1}
	{
		handle := spawn worker(Job{value: &value, extra: &extra, increment: 1}, results)
		defer { handle.wait() }
	}
	assert <-results == value + extra + 1
}
')
	assert result.exit_code == 0, result.output
}

fn test_ownership_scoped_worker_captured_fields_cannot_escape() {
	v3_bin := ownership_compiler
	for statement in ['escaped = job.value', 'retain(job)', 'job.retain_it()'] {
		result := run_ownership_check_with_flags(v3_bin, 'scoped_struct_escape', '
__global escaped &int

struct Job {
	value &int
}

fn retain(job Job) {
	escaped = job.value
}

fn (job Job) retain_it() {
	escaped = job.value
}

fn worker(job Job) {
	${statement}
}

fn main() {
	value := 42
	handle := spawn worker(Job{value: &value})
	defer { handle.wait() }
}
', ['-ownership', '-enable-globals'])
		assert result.exit_code != 0, result.output
		assert result.output.contains('scoped thread borrow is read without escaping'), result.output
	}
}

fn test_ownership_scoped_worker_struct_loans_protect_caller_storage() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'scoped_struct_loan', r'
struct Job {
	value &int
}
fn worker(job Job) {
	assert *job.value == 42
}

fn main() {
	value := 42
	handle := spawn worker(Job{value: &value})
	defer { handle.wait() }
	assert value == 42
	handle.wait()
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot use `value` until scoped thread `handle` has joined'), result.output
	assert result.output.contains('cannot use scoped thread handle `handle` outside its deferred wait'), result.output
}

fn test_ownership_scoped_worker_rejects_custom_destructors_for_captured_fields() {
	v3_bin := ownership_compiler
	result := run_ownership_check_with_flags(v3_bin, 'scoped_struct_drop', r'
__global escaped &int

struct Job implements Drop {
	value &int
}

fn (mut job Job) drop() {
	escaped = job.value
}

fn worker(job Job) {
	assert *job.value == 42
}

fn main() {
	value := 42
	handle := spawn worker(Job{value: &value})
	defer { handle.wait() }
}
', ['-ownership', '-enable-globals'])
	assert result.exit_code != 0, result.output
	assert result.output.contains('spawn argument requires Send: Job.value'), result.output
}

fn test_ownership_scoped_worker_infers_generic_captured_fields() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'scoped_generic_fields', r'
struct Job[T] {
	value &T
}

fn run_job[T](job Job[T], results chan T) {
	results <- *job.value
}

fn main() {
	value := 42
	results := chan int{cap: 1}
	{
		worker := spawn run_job(Job[int]{value: &value}, results)
		defer { worker.wait() }
	}
	assert <-results == value
}
')
	assert result.exit_code == 0, result.output
}

fn test_ownership_scoped_workers_share_an_immutable_scalar() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'scoped_shared_scalar', r'
struct Job {
	weight &int
	number int
}

fn multiply(job Job, start chan bool, out chan int) {
	_ = <-start
	out <- *job.weight * job.number
}

fn read(weight &int, start chan bool, out chan int) {
	_ = <-start
	out <- *weight
}

fn main() {
	weight := 7
	start := chan bool{cap: 2}
	out := chan int{cap: 2}
	{
		first := spawn multiply(Job{weight: &weight, number: 2}, start, out)
		defer { first.wait() }
		second := spawn read(&weight, start, out)
		defer { second.wait() }
		start <- true
		start <- true
	}
	assert <-out + <-out == 21
	assert weight == 7
}
')
	assert result.exit_code == 0, result.output
}

fn test_ownership_scoped_shared_scalar_rejects_ordinary_aliases() {
	v3_bin := ownership_compiler
	for stmt in ['_ := &weight', 'third := spawn read(&weight); third.wait()',
		'third := spawn read(forward(&weight)); defer { third.wait() }'] {
		result := run_ownership_check(v3_bin, 'scoped_shared_bad_alias', '
fn read(weight &int) int {
	return *weight
}

fn forward(weight &int) &int {
	return weight
}

fn main() {
	weight := 7
	first := spawn read(&weight)
	defer { first.wait() }
	{
		second := spawn read(&weight)
		defer { second.wait() }
	}
	${stmt}
}
')
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot use `weight` until scoped thread `first` has joined'), result.output
	}
}

fn test_ownership_scoped_thread_array_joins_all_borrowers() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'scoped_thread_array', r'
struct Job {
	weight &int
	factor int
}

fn work(job Job, ready chan bool, results chan int) bool {
	_ = <-ready
	results <- *job.weight * job.factor
	return true
}

fn main() {
	weight := 7
	ready := chan bool{cap: 3}
	results := chan int{cap: 3}
	{
		mut workers := []thread bool{}
		defer { workers.wait() }
		for factor in 1 .. 4 {
			workers << spawn work(Job{weight: &weight, factor: factor}, ready, results)
		}
		for _ in 0 .. 3 {
			ready <- true
		}
	}
	assert <-results + <-results + <-results == 42
	assert weight == 7
}
')
	assert result.exit_code == 0, result.output
}

fn test_ownership_scoped_thread_array_keeps_caller_loans_across_branches() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'scoped_thread_array_caller_loan', r'
fn work(weight &int) {
	assert *weight == 7
}

fn run(launch bool) {
	weight := 7
	mut workers := []thread{}
	defer { workers.wait() }
	for i in 0 .. 2 {
		if launch {
			workers << spawn work(&weight)
			if i == 0 {
				continue
			}
			break
		}
	}
	assert weight == 7
}

fn main() {
	run(true)
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot use `weight` until scoped thread `workers` has joined'), result.output
}

fn test_ownership_scoped_thread_array_rejects_shorter_lived_storage() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'scoped_thread_array_local_escape', r'
fn work(weight &int) {
	assert *weight == 7
}

fn main() {
	mut workers := []thread{}
	defer { workers.wait() }
	for factor in 0 .. 3 {
		weight := factor + 7
		workers << spawn work(&weight)
	}
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('scoped thread group `workers` outlives borrowed scalar `weight`'), result.output
}

fn test_ownership_scoped_thread_array_rejects_extra_handle_uses() {
	v3_bin := ownership_compiler
	for statement in ['copy := workers; assert copy.len == 1', 'workers.wait()',
		'defer(fn) { workers << spawn work(&weight) }'] {
		result := run_ownership_check(v3_bin, 'scoped_thread_array_handle_escape', '
fn work(weight &int) {
	assert *weight == 7
}

fn main() {
	weight := 7
	{
		mut workers := []thread{}
		defer { workers.wait() }
		workers << spawn work(&weight)
		${statement}
	}
}
')
		assert result.exit_code != 0, result.output
		assert result.output.contains('spawn argument requires Sync'), result.output
	}
}

fn test_ownership_deferred_thread_wait_drops_results_and_handles() {
	v3_bin := ownership_compiler
	name := 'deferred_thread_array_cleanup'
	result := run_ownership_check_c_only(v3_bin, name, r'
fn work() int {
	return 7
}

fn run(early bool) {
	mut handles := []thread int{}
	defer { handles.wait() }
	handles << spawn work()
	if early {
		return
	}
}

fn main() {
	run(true)
	run(false)
}
')
	assert result.exit_code == 0, result.output
	path := os.join_path(ownership_work_dir, name, 'out.c')
	generated := os.read_file(path)!
	waits := generated.split('__v_thread_arr_wait_i64(handles);')
	assert waits.len == 3
	for tail in waits[1..] {
		results_drop := tail.index('array__free(&(__discarded_owned_') or { -1 }
		handles_drop := tail.index('array__free(&(handles));') or { -1 }
		assert results_drop >= 0
		assert handles_drop > results_drop
	}
}

fn write_ownership_module_fixture(name string, main_code string, module_name string, module_code string) string {
	tmp_dir := os.join_path(ownership_work_dir, name)
	os.rmdir_all(tmp_dir) or {}
	os.mkdir_all(tmp_dir) or { panic(err) }
	module_dir := os.join_path(tmp_dir, module_name)
	os.mkdir_all(module_dir) or { panic(err) }
	src := os.join_path(tmp_dir, 'main.v')
	mod_src := os.join_path(module_dir, '${module_name}.v')
	os.write_file(src, main_code) or { panic(err) }
	os.write_file(mod_src, module_code) or { panic(err) }
	return tmp_dir
}

fn test_ownership_deferred_thread_wait_drops_handles_in_imported_method() {
	v3_bin := ownership_compiler
	tmp := write_ownership_module_fixture('method_deferred_wait', r'
import worker

fn main() {
	work := worker.Worker{}
	work.run(true)
	work.run(false)
}
', 'worker', r'
module worker

pub struct Worker {}

fn perform() {}

pub fn (receiver Worker) run(early bool) {
	mut handles := []thread{}
	defer { handles.wait() }
	handles << spawn perform()
	if early {
		return
	}
}
')
	src := os.join_path(tmp, 'main.v')
	out := os.join_path(tmp, 'out.c')
	for mode in ['-ownership', '-autofree'] {
		result := os.exec([v3_bin, mode, '-b', 'c', '-o', out, src])
		assert result.exit_code == 0, result.output
		generated := os.read_file(out)!
		waits := generated.split('__v_thread_arr_wait_void(handles);')
		assert waits.len == 3
		assert generated.count('array__free(&(handles));') == 2
		for tail in waits[1..] {
			assert tail.contains('array__free(&(handles));')
		}
	}
}

fn test_ownership_scoped_worker_releases_discarded_owned_result() {
	name := 'scoped_thread_discard_result'
	result := run_ownership_check_c_only(ownership_compiler, name, r'
fn work(value &int) []int {
	count := *value
	return [count]
}

fn launch(early bool) {
	scoped_count := 3
	worker := spawn work(&scoped_count)
	defer { worker.wait() }
	if early {
		return
	}
}

fn main() {
	launch(true)
	launch(false)
}
')
	assert result.exit_code == 0, result.output
	generated := os.read_file(os.join_path(ownership_work_dir, name, 'out.c'))!
	assert !generated.contains('scoped_count = (i64*)(memdup(')
	waits := generated.split(' = __v_thread_join(__twthread')
	assert waits.len == 3
	for tail in waits[1..] {
		assert tail.contains('array__free(&(__discarded_owned_')
	}
}

fn test_ownership_scoped_worker_keeps_repeated_scalar_borrows_on_stack() {
	name := 'scoped_thread_scalar_stack'
	result := run_ownership_check_c_only(ownership_compiler, name, r'
struct Job {
	value &int
}

fn read(job Job, again &int) {
	assert *job.value == *again
}

fn main() {
	mut workers := []thread{}
	defer { workers.wait() }
	scoped_weight := 42
	workers << spawn read(Job{value: &scoped_weight}, &scoped_weight)
}
')
	assert result.exit_code == 0, result.output
	generated := os.read_file(os.join_path(ownership_work_dir, name, 'out.c'))!
	assert generated.contains('i64 scoped_weight = 42;')
}

fn test_ownership_scoped_worker_drops_single_result_exactly_once() {
	name := 'scoped_thread_single_result_drop'
	result := run_ownership_check(ownership_compiler, name, r'
struct ResultItem implements Drop {
	dropped chan int
	count int
}

fn (mut item ResultItem) drop() {
	item.dropped <- item.count
}

fn work(value &int, dropped chan int) ResultItem {
	count := *value
	return ResultItem{ dropped: dropped, count: count }
}

fn main() {
	dropped := chan int{cap: 2}
	{
		value := 3
		t := spawn work(&value, dropped)
		defer { t.wait() }
	}
	mut count := 0
	assert dropped.try_pop(mut count) == .success
	assert count == 3
	assert dropped.try_pop(mut count) == .not_ready
}
')
	assert result.exit_code == 0, result.output
	run := os.exec([os.join_path(ownership_work_dir, name, 'out')])
	assert run.exit_code == 0, run.output
}

fn test_ownership_scoped_worker_keeps_other_address_uses() {
	name := 'scoped_thread_separate_escape'
	result := run_ownership_check_c_only(ownership_compiler, name, r'
fn read(value &int) {
	assert *value == 42
}

fn borrow_after() &int {
	scoped_value := 42
	{
		task := spawn read(&scoped_value)
		defer { task.wait() }
	}
	return &scoped_value
}

fn main() {
	ptr := borrow_after()
	assert *ptr == 42
}
')
	assert result.exit_code == 0, result.output
	generated := os.read_file(os.join_path(ownership_work_dir, name, 'out.c'))!
	assert generated.contains('scoped_value = (i64*)(memdup(')
	assert generated.contains('return scoped_value;')
}

fn test_ownership_scoped_worker_array_joins_before_later_local_drops() {
	result := run_ownership_check_c_only(ownership_compiler, 'scoped_worker_later_local', r'
import sync.arc

fn work(counter &arc.Atomic[int]) {
	counter.add(1)
}

fn run(early bool) {
	mut handles := []thread{}
	defer { handles.wait() }
	counter := arc.new_atomic(0)
	handles << spawn work(&counter)
	if early {
		return
	}
}

fn main() {
	run(true)
	run(false)
}
')
	assert result.exit_code == 0, result.output
	path := os.join_path(ownership_work_dir, 'scoped_worker_later_local', 'out.c')
	generated := os.read_file(path)!
	waits := generated.split('__v_thread_arr_wait_void(handles);')
	assert waits.len == 3
	for tail in waits[1..] {
		free := tail.index('array__free(&(handles));') or { -1 }
		drop := tail.index('arc__Atomic_int__drop(&(') or { -1 }
		assert free >= 0
		assert drop > free
	}
}

fn test_ownership_checks_thread_capabilities_in_generic_bounds() {
	v3_bin := ownership_compiler
	good := run_ownership_check(v3_bin, 'thread_bounds_valid', r'
import sync.thread
import sync.arc
import cell

fn consume[T thread.Transferable](input T) T {
	return input
}

fn share[T thread.Shareable](input T) arc.Arc[T] {
	return arc.new(consume(input))
}

fn worker(value arc.Arc[string]) int {
	return value.get().len
}

fn main() {
	assert consume(7) == 7
	_ = consume(cell.RefCell[int]{})
	owner := share("hello".to_owned())
	handle := spawn worker(owner)
	assert handle.wait() == 5
}
')
	assert good.exit_code == 0, good.output

	bad := run_ownership_check(v3_bin, 'thread_bounds_invalid', r'
import sync.thread as transport
import cell

struct Borrowed {
	ptr &int
}

fn consume[T transport.Transferable](input T) T {
	return input
}

fn share[T transport.Shareable](input T) T {
	return input
}

fn main() {
	number := 7
	_ = consume(Borrowed{ptr: &number})
	_ = share(cell.RefCell[int]{})
	f := consume[Borrowed]
	_ = f(Borrowed{ptr: &number})
}
')
	assert bad.exit_code != 0, bad.output
	assert bad.output.count('does not satisfy `transport.Transferable`: Borrowed.ptr contains &int') == 2, bad.output
	assert bad.output.contains('does not satisfy `transport.Shareable`: cell.RefCell has unsynchronized borrow state'), bad.output

	forward := run_ownership_check(v3_bin, 'thread_bounds_forward', r'
import sync.thread

fn share[T thread.Shareable](input T) T {
	return input
}

fn forward[T thread.Transferable](input T) T {
	return share(input)
}

fn main() {}
')
	assert forward.exit_code != 0, forward.output
	assert forward.output.contains('needs `T` to satisfy `thread.Shareable`'), forward.output
}

const scoped_mut_callback_fixture = r'
import sync.arc
import sync.thread as transport

struct ScopedVisitor implements Drop {
	counter &arc.Atomic[int]
}

pub fn (mut visitor ScopedVisitor) call(delta int) int {
	return visitor.counter.add(delta)
}

fn (mut visitor ScopedVisitor) drop() {
	visitor.counter.add(1)
}
'

fn test_ownership_scoped_mut_callback_joins_before_releasing_owned_state() {
	v3_bin := ownership_compiler
	name := 'scoped_mut_callback_join'
	source := scoped_mut_callback_fixture + r'
fn main() {
	counter := arc.new_atomic(0)
	{
		callback := transport.new_scoped_mut_callback[int, int, ScopedVisitor](ScopedVisitor{
			counter: &counter
		})
		handle := spawn transport.invoke_scoped_mut_callback(callback, 2)
		defer { handle.wait() }
	}
	assert counter.load() == 3
	{
		mut handles := []thread int{}
		defer { handles.wait() }
		for _ in 0 .. 4 {
			handles << spawn transport.invoke_scoped_mut_callback(
				transport.new_scoped_mut_callback[int, int, ScopedVisitor](ScopedVisitor{
					counter: &counter
				}), 2)
		}
	}
	assert counter.load() == 15
}
'
	result := run_ownership_check_with_flags(v3_bin, name, source, ['-ownership', '-gc', 'none'])
	assert result.exit_code == 0, result.output
	out := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([out])
	assert run.exit_code == 0, run.output

	autofree := run_ownership_check_with_flags(v3_bin, name, source, ['-ownership', '-autofree'])
	assert autofree.exit_code != 0, autofree.output
	assert autofree.output.contains('scoped mutable callbacks require ownership moves'), autofree.output
}

fn test_ownership_scoped_mut_callback_requires_the_join_to_bound_its_payload() {
	v3_bin := ownership_compiler
	call := 'transport.invoke_scoped_mut_callback(transport.new_scoped_mut_callback[int, int, ScopedVisitor](ScopedVisitor{counter: &counter}), 2)'
	for body in [
		'counter := arc.new_atomic(0); spawn ${call}',
		'counter := arc.new_atomic(0); go ${call}',
		'mut handles := []thread int{}; defer { handles.wait() }; for _ in 0 .. 2 { counter := arc.new_atomic(0); handles << spawn ${call} }',
	] {
		result := run_ownership_check(v3_bin, 'scoped_mut_callback_lifetime',
			scoped_mut_callback_fixture + '\nfn main() { ${body} }\n')
		assert result.exit_code != 0, result.output
		reason := if body.starts_with('mut handles') {
			'outlives borrowed atomic `counter`'
		} else {
			'scoped callbacks require a checked invocation with a deferred join'
		}
		assert result.output.contains(reason), result.output
	}
}

fn test_ownership_scoped_mut_callbacks_reborrow_through_adjacent_bindings() {
	v3_bin := ownership_compiler
	name := 'scoped_mut_callback_named_reborrow'
	source := scoped_mut_callback_fixture + r'
fn main() {
	counter := arc.new_atomic(0)
	{
		first := spawn transport.invoke_scoped_mut_callback(
			transport.new_scoped_mut_callback[int, int, ScopedVisitor](ScopedVisitor{
				counter: &counter
			}), 2)
		defer { first.wait() }
		callback := (transport.new_scoped_mut_callback[int, int, ScopedVisitor](ScopedVisitor{
			counter: &counter
		}))
		second := spawn transport.invoke_scoped_mut_callback((callback), 3)
		defer { second.wait() }
	}
	assert counter.load() == 7
	{
		mut handles := []thread int{}
		defer { handles.wait() }
		handles << spawn transport.invoke_scoped_mut_callback(
			transport.new_scoped_mut_callback[int, int, ScopedVisitor](ScopedVisitor{
				counter: &counter
			}), 2)
		callback := transport.new_scoped_mut_callback[int, int, ScopedVisitor](ScopedVisitor{
			counter: &counter
		})
		handles << spawn transport.invoke_scoped_mut_callback(callback, 3)
	}
	assert counter.load() == 14
}
'
	result := run_ownership_check_with_flags(v3_bin, name, source, ['-ownership', '-gc', 'none'])
	assert result.exit_code == 0, result.output
	out := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([out])
	assert run.exit_code == 0, run.output
}

fn test_ownership_scoped_mut_callback_named_reborrow_requires_adjacent_joined_use() {
	v3_bin := ownership_compiler
	for body in [
		'second := spawn transport.invoke_scoped_mut_callback(callback, 3); second.wait()',
		'println(0); second := spawn transport.invoke_scoped_mut_callback(callback, 3); defer { second.wait() }',
		'_ = callback',
	] {
		result := run_ownership_check(v3_bin, 'scoped_mut_callback_named_reborrow_rejected',
			scoped_mut_callback_fixture + r'
fn main() {
	counter := arc.new_atomic(0)
	first := spawn transport.invoke_scoped_mut_callback(
		transport.new_scoped_mut_callback[int, int, ScopedVisitor](ScopedVisitor{counter: &counter}), 2)
	defer { first.wait() }
	callback := transport.new_scoped_mut_callback[int, int, ScopedVisitor](ScopedVisitor{counter: &counter})
' + body + '\n}\n')
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot use `counter` until scoped thread `first` has joined'), result.output
	}
}

fn test_ownership_scoped_mut_callback_cannot_move_to_an_unchecked_worker() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'scoped_mut_callback_unchecked_worker',
		scoped_mut_callback_fixture + "
fn other_worker['scope](callback transport.ScopedMutCallback['scope, int, int]) int {
	return transport.invoke_scoped_mut_callback(callback, 1)
}

fn main() {
	counter := arc.new_atomic(0)
	handle := spawn other_worker(
		transport.new_scoped_mut_callback[int, int, ScopedVisitor](ScopedVisitor{
			counter: &counter
		}))
	defer { handle.wait() }
}
")
	assert result.exit_code != 0, result.output
	assert result.output.contains('scoped callbacks require a checked invocation with a deferred join'), result.output
}

fn test_ownership_scoped_mut_callback_checks_the_call_and_destructor() {
	v3_bin := ownership_compiler
	for body in [
		scoped_mut_callback_fixture.replace('return visitor.counter.add(delta)',
			'return use_counter(visitor.counter, delta)'),
		scoped_mut_callback_fixture.replace('visitor.counter.add(1)',
			'use_counter(visitor.counter, 1)'),
	] {
		result := run_ownership_check(v3_bin, 'scoped_mut_callback_escape', body + r'
fn use_counter(counter &arc.Atomic[int], delta int) int {
	return counter.add(delta)
}

fn main() {
	counter := arc.new_atomic(0)
	handle := spawn transport.invoke_scoped_mut_callback(
		transport.new_scoped_mut_callback[int, int, ScopedVisitor](ScopedVisitor{
			counter: &counter
		}), 2)
	defer { handle.wait() }
}
')
		assert result.exit_code != 0, result.output
		assert result.output.contains('scoped callbacks require a checked invocation with a deferred join'), result.output
	}
}

fn test_ownership_scoped_mut_callback_move_keeps_the_active_loan() {
	v3_bin := ownership_compiler
	for access in ['counter.load()', 'transport.invoke_scoped_mut_callback(callback, 3)'] {
		source := scoped_mut_callback_fixture + "
fn main() {
	counter := arc.new_atomic(0)
	callback := transport.new_scoped_mut_callback[int, int, ScopedVisitor](ScopedVisitor{
		counter: &counter
	})
	handle := spawn transport.invoke_scoped_mut_callback(callback, 2)
	defer { handle.wait() }
	${access}
}
"
		result := run_ownership_check(v3_bin, 'scoped_mut_callback_move', source)
		assert result.exit_code != 0, result.output
		reason := if access.starts_with('counter') {
			'cannot use `counter` until scoped thread `handle` has joined'
		} else {
			'use of moved value: `callback`'
		}
		assert result.output.contains(reason), result.output
	}
}

const scoped_callback_factory_fixture = scoped_mut_callback_fixture + "
struct ConcreteVisitorFactory['scope] {
	counter &'scope arc.Atomic[int]
}

fn (mut factory ConcreteVisitorFactory['scope]) create() transport.ScopedMutCallback['scope, int, int] {
	return transport.new_scoped_mut_callback[int, int, ScopedVisitor](ScopedVisitor{
		counter: factory.counter
	})
}
"

fn test_ownership_scoped_callback_factory_joins_and_drops_fresh_boxes() {
	v3_bin := ownership_compiler
	name := 'scoped_callback_factory_join'
	source := scoped_callback_factory_fixture + "
fn run['scope](mut factory ConcreteVisitorFactory['scope]) {
	for _ in 0 .. 3 {
		visitor := factory.create()
		handle := spawn transport.invoke_scoped_mut_callback(visitor, 1)
		defer { handle.wait() }
	}
}

fn main() {
	counter := arc.new_atomic(0)
	mut first := ConcreteVisitorFactory['scope]{counter: &counter}
	run(mut first)
	assert counter.load() == 6
	{
		mut second := ConcreteVisitorFactory['scope]{counter: &counter}
		mut handles := []thread int{}
		defer { handles.wait() }
		handles << spawn transport.invoke_scoped_mut_callback(first.create(), 2)
		visitor := second.create()
		handles << spawn transport.invoke_scoped_mut_callback(visitor, 3)
	}
	assert counter.load() == 13
}
"
	result := run_ownership_check_with_flags(v3_bin, name, source, ['-ownership', '-gc', 'none'])
	assert result.exit_code == 0, result.output
	out := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([out])
	assert run.exit_code == 0, run.output
}

fn test_ownership_scoped_callback_factory_requires_a_visible_fresh_box_and_safe_methods() {
	v3_bin := ownership_compiler
	for fixture in [
		scoped_callback_factory_fixture.replace('counter: factory.counter',
			'counter: forward_counter(factory.counter)'),
		scoped_callback_factory_fixture.replace('visitor.counter.add(1)',
			'forward_counter(visitor.counter).add(1)'),
	] {
		source := fixture + "
fn forward_counter(counter &arc.Atomic[int]) &arc.Atomic[int] {
	return counter
}

fn main() {
	counter := arc.new_atomic(0)
	mut factory := ConcreteVisitorFactory['scope]{counter: &counter}
	handle := spawn transport.invoke_scoped_mut_callback(factory.create(), 1)
	defer { handle.wait() }
}
"
		result := run_ownership_check(v3_bin, 'scoped_callback_factory_unproven', source)
		assert result.exit_code != 0, result.output
		assert result.output.contains('scoped callbacks require a checked invocation with a deferred join'), result.output
	}
}

fn test_ownership_scoped_callback_factory_keeps_the_receiver_and_referent_live() {
	v3_bin := ownership_compiler
	for use in ['_ := factory.create()', 'drop_owned(counter)'] {
		source := scoped_callback_factory_fixture + "
fn main() {
	counter := arc.new_atomic(0)
	mut factory := ConcreteVisitorFactory['scope]{counter: &counter}
	visitor := factory.create()
	handle := spawn transport.invoke_scoped_mut_callback(visitor, 2)
	defer { handle.wait() }
	" + use + '\n}\n'
		result := run_ownership_check(v3_bin, 'scoped_callback_factory_live', source)
		assert result.exit_code != 0, result.output
		reason := if use.starts_with('_') {
			'cannot use `factory` until scoped thread `handle` has joined'
		} else {
			'because `counter` is borrowed by `factory.counter`'
		}
		assert result.output.contains(reason), result.output
	}
}

fn test_ownership_scoped_callback_factory_group_cannot_outlive_the_receiver() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'scoped_callback_factory_group_scope',
		scoped_callback_factory_fixture + "
fn main() {
	counter := arc.new_atomic(0)
	mut handles := []thread int{}
	defer { handles.wait() }
	for _ in 0 .. 2 {
		mut factory := ConcreteVisitorFactory['scope]{counter: &counter}
		handles << spawn transport.invoke_scoped_mut_callback(factory.create(), 1)
	}
}
")
	assert result.exit_code != 0, result.output
	assert result.output.contains('outlives borrowed atomic `factory`'), result.output
}

const abstract_scoped_callback_factory_fixture = scoped_callback_factory_fixture + "
interface VisitorFactory['scope] {
mut:
	create() transport.ScopedMutCallback['scope, int, int]
}
"

fn test_ownership_abstract_scoped_callback_factory_reborrows_through_join() {
	v3_bin := ownership_compiler
	name := 'abstract_scoped_callback_factory_join'
	source := abstract_scoped_callback_factory_fixture + "
struct OtherVisitorFactory['scope] {
	counter &'scope arc.Atomic[int]
}

fn (mut factory OtherVisitorFactory['scope]) create() transport.ScopedMutCallback['scope, int, int] {
	return transport.new_scoped_mut_callback[int, int, ScopedVisitor](ScopedVisitor{
		counter: factory.counter
	})
}

fn run['scope](mut factory VisitorFactory['scope], count int) {
	mut handles := []thread int{}
	defer { handles.wait() }
	for _ in 0 .. count {
		visitor := factory.create()
		handles << spawn transport.invoke_scoped_mut_callback(visitor, 1)
	}
	first := factory.create()
	handles << spawn transport.invoke_scoped_mut_callback(first, 2)
	handles << spawn transport.invoke_scoped_mut_callback(factory.create(), 3)
}

fn main() {
	counter := arc.new_atomic(0)
	mut first := ConcreteVisitorFactory['scope]{counter: &counter}
	mut second := OtherVisitorFactory['scope]{counter: &counter}
	run(mut first, 4)
	run(mut second, 2)
	assert counter.load() == 26
}
"
	result := run_ownership_check_with_flags(v3_bin, name, source, ['-ownership', '-gc', 'none'])
	assert result.exit_code == 0, result.output
	out := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([out])
	assert run.exit_code == 0, run.output
}

fn test_ownership_abstract_scoped_callback_factory_rejects_unverified_implementations() {
	v3_bin := ownership_compiler
	bad := abstract_scoped_callback_factory_fixture.replace('visitor.counter.add(1)',
		'forward_counter(visitor.counter).add(1)')
	for convert in ['run(mut concrete)', 'mut erased := VisitorFactory(concrete); run(mut erased)'] {
		source := bad + "
fn forward_counter(counter &arc.Atomic[int]) &arc.Atomic[int] {
	return counter
}
fn run['scope](mut factory VisitorFactory['scope]) {
	handle := spawn transport.invoke_scoped_mut_callback(factory.create(), 1)
	defer { handle.wait() }
}
fn main() {
	counter := arc.new_atomic(0)
	mut concrete := ConcreteVisitorFactory['scope]{counter: &counter}
" + convert + '\n}\n'
		result := run_ownership_check(v3_bin, 'abstract_scoped_callback_factory_bad_impl', source)
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot implement scoped callback factory method `create`'), result.output
	}
}

fn test_ownership_abstract_scoped_callback_factory_requires_contract_through_erasure() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'abstract_scoped_callback_factory_unchecked_interface',
		abstract_scoped_callback_factory_fixture + "
interface PlainFactory {
mut:
	create() transport.ScopedMutCallback[int, int]
}

fn use_checked['scope](mut factory VisitorFactory['scope]) {
	handle := spawn transport.invoke_scoped_mut_callback(factory.create(), 1)
	defer { handle.wait() }
}

fn forward(mut factory PlainFactory) {
	use_checked(mut factory)
}

fn main() {
	counter := arc.new_atomic(0)
	mut factory := ConcreteVisitorFactory['scope]{counter: &counter}
	forward(mut factory)
}
")
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot implement scoped callback factory method `create`'), result.output
}

fn test_ownership_abstract_scoped_callback_factory_reserves_other_receiver_access() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'abstract_scoped_callback_factory_receiver',
		abstract_scoped_callback_factory_fixture + "
fn run['scope](mut factory VisitorFactory['scope]) {
	handle := spawn transport.invoke_scoped_mut_callback(factory.create(), 1)
	defer { handle.wait() }
	_ := &factory
}

fn main() {
	counter := arc.new_atomic(0)
	mut factory := ConcreteVisitorFactory['scope]{counter: &counter}
	run(mut factory)
}
")
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot use `factory` until scoped thread `handle` has joined'), result.output
}

fn test_ownership_abstract_scoped_callback_factory_conflicts_with_an_existing_alias() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'abstract_scoped_callback_factory_alias',
		abstract_scoped_callback_factory_fixture + "
fn run['scope](mut factory VisitorFactory['scope]) {
	alias := &factory
	handle := spawn transport.invoke_scoped_mut_callback(factory.create(), 1)
	defer { handle.wait() }
	_ = alias
}

fn main() {
	counter := arc.new_atomic(0)
	mut factory := ConcreteVisitorFactory['scope]{counter: &counter}
	run(mut factory)
}
")
	assert result.exit_code != 0, result.output
	assert result.output.contains('previous borrow by `alias`'), result.output
}

fn test_ownership_abstract_scoped_callback_factory_rejects_raw_pointer_arguments() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'abstract_scoped_callback_factory_raw',
		abstract_scoped_callback_factory_fixture + "
fn need_factory['scope](_ &VisitorFactory['scope]) {}

fn forward(ptr voidptr) {
	need_factory(ptr)
}

fn main() {}
")
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot use a raw pointer as a scoped callback factory'), result.output
}

const scoped_callback_worker_fixture = abstract_scoped_callback_factory_fixture + "
fn visit_one['scope](mut visitor transport.ScopedMutCallback['scope, int, int], delta int) int {
	return visitor.call(delta)
}

struct Walker {
	delta int
}

fn (walker Walker) clone() Walker {
	return Walker{delta: walker.delta}
}

fn (walker Walker) visit['scope](mut visitor transport.ScopedMutCallback['scope, int, int], delta int) int {
	return visit_one(mut visitor, delta)
}

fn walk_worker['scope](walker Walker, visitor_in transport.ScopedMutCallback['scope, int, int], early bool) int {
	if early {
		return 0
	}
	mut visitor := visitor_in
	mut result := 0
	for _ in 0 .. 3 {
		result = walker.visit(mut visitor, walker.delta)
	}
	return result
}
"

fn test_ownership_scoped_callback_worker_calls_a_visitor_repeatedly() {
	v3_bin := ownership_compiler
	name := 'scoped_callback_worker_calls'
	result := run_ownership_check_with_flags(v3_bin, name, scoped_callback_worker_fixture + "
fn run['scope](mut factory VisitorFactory['scope], walker Walker) {
	mut first := factory.create()
	walker.visit(mut first, 1)
	mut handles := []thread int{}
	defer { handles.wait() }
	handles << spawn walk_worker(walker.clone(), first, false)
	for _ in 0 .. 2 {
		visitor := factory.create()
		handles << spawn walk_worker(walker.clone(), visitor, false)
	}
	handles << spawn walk_worker(walker.clone(), factory.create(), true)
}

fn main() {
	counter := arc.new_atomic(0)
	mut factory := ConcreteVisitorFactory['scope]{counter: &counter}
	run(mut factory, Walker{delta: 2})
	assert counter.load() == 23
}
", ['-ownership', '-gc', 'none'])
	assert result.exit_code == 0, result.output
	out := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([out])
	assert run.exit_code == 0, run.output
}

fn test_ownership_scoped_callback_worker_accepts_inline_boxes_in_a_group() {
	v3_bin := ownership_compiler
	name := 'scoped_callback_worker_inline'
	result := run_ownership_check_with_flags(v3_bin, name, scoped_callback_worker_fixture + r'
fn main() {
	counter := arc.new_atomic(0)
	{
		mut handles := []thread int{}
		defer { handles.wait() }
		handles << spawn walk_worker(Walker{delta: 2},
			transport.new_scoped_mut_callback[int, int, ScopedVisitor](ScopedVisitor{
				counter: &counter
			}), false)
		handles << spawn walk_worker(Walker{delta: 3},
			transport.new_scoped_mut_callback[int, int, ScopedVisitor](ScopedVisitor{
				counter: &counter
			}), false)
	}
	assert counter.load() == 17
}
', ['-ownership', '-gc', 'none'])
	assert result.exit_code == 0, result.output
	out := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([out])
	assert run.exit_code == 0, run.output
}

fn test_ownership_scoped_callback_worker_rejects_an_unchecked_helper_or_cleanup() {
	v3_bin := ownership_compiler
	for fixture in [
		scoped_callback_worker_fixture.replace('return visitor.call(delta)', '_ = &visitor; return visitor.call(delta)'),
		scoped_callback_worker_fixture.replace("fn walk_worker['scope]", "@[manualfree]\nfn walk_worker['scope]"),
	] {
		result := run_ownership_check(v3_bin, 'scoped_callback_worker_escape', fixture + "
fn run['scope](mut factory VisitorFactory['scope]) {
	handle := spawn walk_worker(Walker{delta: 1}, factory.create(), false)
	defer { handle.wait() }
}

fn main() {
	counter := arc.new_atomic(0)
	mut factory := ConcreteVisitorFactory['scope]{counter: &counter}
	run(mut factory)
}
")
		assert result.exit_code != 0, result.output
		assert result.output.contains('scoped callbacks require a checked invocation with a deferred join'), result.output
	}
}

fn test_ownership_scoped_callback_worker_requires_original_box_and_join() {
	v3_bin := ownership_compiler
	for schedule in [
		'first = factory.create(); handle := spawn walk_worker(Walker{delta: 1}, first, false); defer { handle.wait() }',
		'spawn walk_worker(Walker{delta: 1}, first, false)',
	] {
		result := run_ownership_check(v3_bin, 'scoped_callback_worker_move',
			scoped_callback_worker_fixture + "
fn run['scope](mut factory VisitorFactory['scope]) {
	mut first := factory.create()
" + schedule + '\n}\n' + "
fn main() {
	counter := arc.new_atomic(0)
	mut factory := ConcreteVisitorFactory['scope]{counter: &counter}
	run(mut factory)
}
")
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot move `first` because it borrows `factory`'), result.output
	}
}

const scoped_factory_pool_fixture = "
import sync.arc
import sync.thread as transport

struct PoolJob {
	label string
}

struct PoolVisitor implements Drop {
	counter &arc.Atomic[int]
	job PoolJob
}

pub fn (mut visitor PoolVisitor) call(delta int) int {
	return visitor.counter.add(delta + visitor.job.label.len)
}

fn (mut visitor PoolVisitor) drop() {
	visitor.counter.add(1)
}

interface PoolFactory['scope] {
mut:
	create() transport.ScopedMutCallback['scope, int, int]
}

struct JobFactory['scope] {
	counter &'scope arc.Atomic[int]
mut:
	jobs []PoolJob
}

fn (mut factory JobFactory['scope]) create() transport.ScopedMutCallback['scope, int, int] {
	return transport.new_scoped_mut_callback[int, int, PoolVisitor](PoolVisitor{
		counter: factory.counter
		job: factory.jobs.pop()
	})
}

fn visit_job['scope](visitor_in transport.ScopedMutCallback['scope, int, int]) {
	mut visitor := visitor_in
	for _ in 0 .. 2 {
		visitor.call(1)
	}
}

fn run['scope](mut factory PoolFactory['scope]) {
	mut handles := []thread{}
	defer { handles.wait() }
	for _ in 0 .. 3 {
		visitor := factory.create()
		handles << spawn visit_job(visitor)
	}
}
"

fn test_ownership_scoped_factory_pool_moves_disjoint_owned_jobs() {
	v3_bin := ownership_compiler
	name := 'scoped_factory_pool_jobs'
	result := run_ownership_check_with_flags(v3_bin, name, scoped_factory_pool_fixture + '
fn main() {
	counter := arc.new_atomic(0)
	mut factory := JobFactory[\'scope]{
		counter: &counter
		jobs: [
			PoolJob{label: "keep".clone()},
			PoolJob{label: "xy".clone()},
			PoolJob{label: "abc".clone()},
			PoolJob{label: "d".clone()},
		]
	}
	run(mut factory)
	assert counter.load() == 21
	assert factory.jobs.len == 1
	assert factory.jobs[0].label == "keep"
}
', ['-ownership', '-gc', 'none'])
	assert result.exit_code == 0, result.output
	out := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([out])
	assert run.exit_code == 0, run.output
}

fn test_ownership_scoped_factory_pool_rejects_overlapping_or_opaque_storage() {
	v3_bin := ownership_compiler
	for field in ['nested Nested', 'nested arc.Arc[Nested]', 'native voidptr'] {
		fixture := scoped_factory_pool_fixture.replace('struct PoolJob {',
			'struct Nested { value arc.Atomic[int] }\nstruct PoolJob {\n\t${field}')
		result := run_ownership_check(v3_bin, 'scoped_factory_pool_overlap', fixture + "
fn main() {
	counter := arc.new_atomic(0)
	mut factory := JobFactory['scope]{counter: &counter, jobs: []PoolJob{}}
	run(mut factory)
}
")
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot implement scoped callback factory method `create`'), result.output
	}
}

fn test_ownership_scoped_factory_pool_requires_builtin_pop_and_mutable_contract() {
	v3_bin := ownership_compiler
	for fixture in [
		scoped_factory_pool_fixture + r'
fn (mut jobs []PoolJob) pop() PoolJob {
	return PoolJob{label: "replacement"}
}
',
		scoped_factory_pool_fixture.replace("interface PoolFactory['scope] {\nmut:",
			"interface PoolFactory['scope] {"),
	] {
		result := run_ownership_check(v3_bin, 'scoped_factory_pool_contract', fixture + "
fn main() {
	counter := arc.new_atomic(0)
	mut factory := JobFactory['scope]{counter: &counter, jobs: []PoolJob{}}
	run(mut factory)
}
")
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot implement scoped callback factory method `create`'), result.output
	}
}

const scoped_callback_record_fixture = "
import sync.arc
import sync.thread as transport

struct VisitorState {
	count arc.Atomic[int]
	stats arc.Mutex[int]
	step int
}

struct RecordVisitor implements Drop {
	state &VisitorState
}

fn add_stats(total int, amount int) arc.MutexUpdate[int, int] {
	return arc.MutexUpdate[int, int]{value: total + amount, result: total + amount}
}

pub fn (mut visitor RecordVisitor) call(delta int) int {
	step := visitor.state.step
	visitor.state.stats.update_with(step * delta, add_stats)
	return visitor.state.count.add(1)
}

fn (mut visitor RecordVisitor) drop() {
	visitor.state.stats.update_with(1, add_stats)
	visitor.state.count.add(1)
}

interface RecordFactory['scope] {
mut:
	create() transport.ScopedMutCallback['scope, int, int]
}

struct VisitorFactory['scope] {
	state &'scope VisitorState
}

fn (mut factory VisitorFactory['scope]) create() transport.ScopedMutCallback['scope, int, int] {
	return transport.new_scoped_mut_callback[int, int, RecordVisitor](RecordVisitor{
		state: factory.state
	})
}

fn visit_record['scope](callback transport.ScopedMutCallback['scope, int, int]) {
	mut visitor := callback
	visitor.call(1)
	visitor.call(1)
}

fn run['scope](mut factory RecordFactory['scope]) {
	mut handles := []thread{}
	defer { handles.wait() }
	for _ in 0 .. 3 {
		handles << spawn visit_record(factory.create())
	}
}
"

fn test_ownership_scoped_callback_records_borrow_synchronized_state() {
	v3_bin := ownership_compiler
	name := 'scoped_callback_record'
	result := run_ownership_check_with_flags(v3_bin, name, scoped_callback_record_fixture + "
fn main() {
	state := VisitorState{count: arc.new_atomic(0), stats: arc.new_mutex(0), step: 2}
	{
		mut factory := VisitorFactory['scope]{state: &state}
		run(mut factory)
	}
	{
		callback := transport.new_scoped_mut_callback[int, int, RecordVisitor](RecordVisitor{
			state: &state
		})
		handle := spawn transport.invoke_scoped_mut_callback(callback, 1)
		defer { handle.wait() }
	}
	assert state.count.load() == 11
	assert state.stats.update_with(0, add_stats) == 18
}
", ['-ownership', '-gc', 'none'])
	assert result.exit_code == 0, result.output
	out := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([out])
	assert run.exit_code == 0, run.output
}

fn test_ownership_scoped_callback_records_reject_escaping_state() {
	v3_bin := ownership_compiler
	for use, escape in {
		'step := visitor.state.step':                    '_ = &visitor.state.step; step := visitor.state.step'
		'return visitor.state.count.add(1)':             '_ = visitor.state; return visitor.state.count.add(1)'
		'visitor.state.stats.update_with(1, add_stats)': '_ = &visitor.state.stats; visitor.state.stats.update_with(1, add_stats)'
	} {
		source := scoped_callback_record_fixture.replace(use, escape) + "
fn main() {
	state := VisitorState{count: arc.new_atomic(0), stats: arc.new_mutex(0), step: 2}
	mut factory := VisitorFactory['scope]{state: &state}
	run(mut factory)
}
"
		result := run_ownership_check(v3_bin, 'scoped_callback_record_escape', source)
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot implement scoped callback factory method `create`'), result.output
	}
}

const scoped_factory_record_pool_fixture = "
import sync.arc
import sync.thread as transport

struct RecordPoolState {
	calls arc.Atomic[int]
	stats arc.Mutex[int]
}

struct RecordPoolJob {
	label string
}

struct RecordPoolVisitor implements Drop {
	state &RecordPoolState
	job RecordPoolJob
}

fn add_record_pool_stats(total int, amount int) arc.MutexUpdate[int, int] {
	return arc.MutexUpdate[int, int]{ value: total + amount, result: total + amount }
}

pub fn (mut visitor RecordPoolVisitor) call(delta int) int {
	visitor.state.stats.update_with(delta + visitor.job.label.len, add_record_pool_stats)
	return visitor.state.calls.add(1)
}

fn (mut visitor RecordPoolVisitor) drop() {
	visitor.state.stats.update_with(1, add_record_pool_stats)
	visitor.state.calls.add(1)
}

interface RecordPoolFactory['scope] {
mut:
	create() transport.ScopedMutCallback['scope, int, int]
}

struct RecordJobFactory['scope] {
	state &'scope RecordPoolState
mut:
	jobs []RecordPoolJob
}

fn (mut factory RecordJobFactory['scope]) create() transport.ScopedMutCallback['scope, int, int] {
	return transport.new_scoped_mut_callback[int, int, RecordPoolVisitor](RecordPoolVisitor{
		state: factory.state
		job: factory.jobs.pop()
	})
}

fn run_record_pool['scope](mut factory RecordPoolFactory['scope]) {
	mut handles := []thread int{}
	defer { handles.wait() }
	for _ in 0 .. 3 {
		visitor := factory.create()
		handles << spawn transport.invoke_scoped_mut_callback(visitor, 1)
	}
}
"

const scoped_factory_record_pool_program = scoped_factory_record_pool_fixture + '
fn main() {
	state := RecordPoolState{calls: arc.new_atomic(0), stats: arc.new_mutex(0)}
	mut factory := RecordJobFactory[\'scope]{
		state: &state
		jobs: [
			RecordPoolJob{label: "keep".clone()},
			RecordPoolJob{label: "abc".clone()},
			RecordPoolJob{label: "xy".clone()},
			RecordPoolJob{label: "d".clone()},
		]
	}
	run_record_pool(mut factory)
	assert state.calls.load() == 6
	assert state.stats.update_with(0, add_record_pool_stats) == 12
	assert factory.jobs.len == 1
	assert factory.jobs[0].label == "keep"
}
'

fn test_ownership_scoped_factory_pool_borrows_synchronized_record() {
	v3_bin := ownership_compiler
	name := 'scoped_factory_synchronized_record_pool'
	result := run_ownership_check_with_flags(v3_bin, name, scoped_factory_record_pool_program,
		['-ownership', '-gc', 'none'])
	assert result.exit_code == 0, result.output
	out := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([out])
	assert run.exit_code == 0, run.output
}

fn test_ownership_scoped_factory_field_requires_its_state_to_outlive_the_wrapper() {
	v3_bin := ownership_compiler
	fixture := scoped_factory_record_pool_fixture + "
struct Wrapper['scope] {
mut:
	factory RecordPoolFactory['scope]
}

fn main() {
	outer := RecordPoolState{calls: arc.new_atomic(0), stats: arc.new_mutex(0)}
	initial := RecordJobFactory['scope]{state: &outer}
	mut wrapper := Wrapper['scope]{factory: initial}
	mut count := 0
	{
		inner := RecordPoolState{calls: arc.new_atomic(0), stats: arc.new_mutex(0)}
		replacement := RecordJobFactory['scope]{state: &STATE}
		STORE
	}
}
"
	for assignment in ["wrapper = Wrapper['scope]{factory: replacement}",
		'wrapper.factory = replacement', 'wrapper.factory, count = replacement, count + 1'] {
		source := fixture.replace('STORE', assignment)
		valid := run_ownership_check_c_only(v3_bin, 'scoped_factory_field_valid',
			source.replace('&STATE', '&outer'))
		assert valid.exit_code == 0, valid.output
		invalid := run_ownership_check_c_only(v3_bin, 'scoped_factory_field_too_short',
			source.replace('&STATE', '&inner'))
		assert invalid.exit_code != 0, '${assignment}: ${invalid.output}'
		assert invalid.output.contains('cannot store `wrapper.factory` because it borrows `inner`'), invalid.output
	}
}

fn test_ownership_scoped_factory_record_pool_rejects_reachable_sync_handles() {
	v3_bin := ownership_compiler
	for field in ['other arc.Mutex[int]', 'other arc.Arc[NestedPoolState]', 'other []RecordPoolState'] {
		source := scoped_factory_record_pool_fixture.replace('struct RecordPoolJob {',
			'struct NestedPoolState { handle arc.Mutex[int] }\nstruct RecordPoolJob {\n\t${field}') + "
fn main() {
	state := RecordPoolState{calls: arc.new_atomic(0), stats: arc.new_mutex(0)}
	mut factory := RecordJobFactory['scope]{state: &state, jobs: []RecordPoolJob{}}
	run_record_pool(mut factory)
}
"
		result := run_ownership_check(v3_bin, 'scoped_factory_synchronized_pool_overlap', source)
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot implement scoped callback factory method `create`'), result.output
	}
}

const scoped_factory_owned_input_fixture = '
import sync.arc
import sync.thread as transport

struct SearchJob {
	label string
}

struct InputVisitor implements Drop {
	counter &arc.Atomic[int]
	job SearchJob
}

pub fn (mut visitor InputVisitor) call(delta int) int {
	return visitor.counter.add(delta + visitor.job.label.len)
}

fn (mut visitor InputVisitor) drop() {
	visitor.counter.add(1)
}

interface InputFactory[\'scope] {
mut:
	create(job SearchJob) transport.ScopedMutCallback[\'scope, int, int]
}

struct JobInputFactory[\'scope] {
	counter &\'scope arc.Atomic[int]
}

fn (mut factory JobInputFactory[\'scope]) create(job SearchJob) transport.ScopedMutCallback[\'scope, int, int] {
	return transport.new_scoped_mut_callback[int, int, InputVisitor](InputVisitor{
		counter: factory.counter
		job: job
	})
}

fn run[\'scope](mut factory InputFactory[\'scope], mut jobs []SearchJob) {
	mut handles := []thread int{}
	defer { handles.wait() }
	for _ in 0 .. 3 {
		job := jobs.pop()
		visitor := factory.create(job)
		handles << spawn transport.invoke_scoped_mut_callback(visitor, 1)
	}
}

fn main() {
	counter := arc.new_atomic(0)
	mut factory := JobInputFactory[\'scope]{counter: &counter}
	mut jobs := [
		SearchJob{label: "stay".clone()},
		SearchJob{label: "a".clone()},
		SearchJob{label: "bb".clone()},
		SearchJob{label: "ccc".clone()},
	]
	run(mut factory, mut jobs)
	assert counter.load() == 12
	assert jobs.len == 1
	assert jobs[0].label == "stay"
}
'

fn test_ownership_scoped_factory_owned_input_moves_job_into_box() {
	v3_bin := ownership_compiler
	name := 'scoped_factory_owned_input'
	result := run_ownership_check_with_flags(v3_bin, name, scoped_factory_owned_input_fixture,
		['-ownership', '-gc', 'none'])
	assert result.exit_code == 0, result.output
	out := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([out])
	assert run.exit_code == 0, run.output
}

fn test_ownership_scoped_factory_owned_input_rejects_hidden_or_borrowed_inputs() {
	v3_bin := ownership_compiler
	diagnostics := [
		'cannot implement scoped callback factory method `create`',
		'spawn argument requires Send: scoped callbacks require a checked invocation with a deferred join',
	]
	for i, fixture in [
		scoped_factory_owned_input_fixture.replace('job: job', 'job: forward_job(job)') + r'
fn forward_job(job SearchJob) SearchJob {
	return job
}
',
		scoped_factory_owned_input_fixture.replace('create(job SearchJob)', 'create(job &SearchJob)')
			.replace('job: job', 'job: *job').replace('factory.create(job)', 'factory.create(&job)'),
	] {
		result := run_ownership_check(v3_bin, 'scoped_factory_owned_input_rejected', fixture)
		assert result.exit_code != 0, result.output
		assert result.output.contains(diagnostics[i]), result.output
	}
}

fn test_ownership_scoped_generic_factory_input_keeps_its_contract() {
	v3_bin := ownership_compiler
	name := 'scoped_factory_generic_input'
	source := scoped_factory_owned_input_fixture.replace("interface InputFactory['scope]",
		"interface InputFactory['scope, W]").replace_once('create(job SearchJob)', 'create(job W)')
		.replace("fn run['scope](mut factory InputFactory['scope], mut jobs []SearchJob)",
			"fn run['scope, W transport.Transferable](mut factory InputFactory['scope, W], mut jobs []W)")
		.replace('run(mut factory, mut jobs)', 'run[SearchJob](mut factory, mut jobs)')
	result := run_ownership_check_with_flags(v3_bin, name, source, ['-ownership', '-gc', 'none'])
	assert result.exit_code == 0, result.output
	out := os.join_path(ownership_work_dir, name, 'out')
	run := os.exec([out])
	assert run.exit_code == 0, run.output

	borrowed := run_ownership_check(v3_bin, 'scoped_factory_generic_borrowed',
		source.replace('W transport.Transferable]', 'W]')
			.replace('create(job SearchJob)', 'create(job &SearchJob)')
			.replace('job: job', 'job: *job')
			.replace('SearchJob{label:', '&SearchJob{label:')
			.replace('run[SearchJob]', 'run[&SearchJob]'))
	assert borrowed.exit_code != 0, borrowed.output
	assert borrowed.output.contains('scoped callback factory method `create`'), borrowed.output
}

fn test_ownership_checks_channel_close_error_payloads() {
	v3_bin := ownership_compiler
	borrowed := run_ownership_check(v3_bin, 'close_borrowed_error', r'
struct BorrowedError {
	data &int
}

fn (e BorrowedError) msg() string {
	return e.data.str()
}

fn (_ BorrowedError) code() int {
	return 1
}

fn main() {
	value := 1
	ch := chan int{cap: 1}
	ch.close(BorrowedError{data: &value})
}
')
	assert borrowed.exit_code != 0, borrowed.output
	assert borrowed.output.contains('channel close error requires Send: BorrowedError.data contains &int'), borrowed.output
	owned := run_ownership_check(v3_bin, 'close_owned_error', r'
struct StatusError {
	status int
}

fn (e StatusError) msg() string {
	return e.status.str()
}

fn (e StatusError) code() int {
	return e.status
}

fn main() {
	ch := chan int{cap: 1}
	ch.close(StatusError{status: 42})
	assert (<-ch or { err.code() }) == 42
	messages := chan int{cap: 1}
	messages.close(error("failed"))
	assert (<-messages or { err.msg().len }) == 6
}
')
	assert owned.exit_code == 0, owned.output
}

fn test_ownership_keeps_receiver_field_loans_from_returned_references() {
	v3_bin := ownership_compiler
	borrow_generic_mut := run_ownership_check(v3_bin, 'borrow_generic_mut', "
struct Value[T] {
mut:
	item T
}
fn (mut b 'a Value[T]) view['a]() &'a T {
	return &b.item
}
fn escape() &int {
	mut b := Value[int]{item: 7}
	return b.view()
}
fn main() {
	println(*escape())
}
")
	assert borrow_generic_mut.exit_code != 0, borrow_generic_mut.output
	assert borrow_generic_mut.output.contains('cannot return a reference to local storage `b`'), borrow_generic_mut.output

	borrow_generic_read := run_ownership_check(v3_bin, 'borrow_generic_read', "
struct Value[T] {
mut:
	item T
}
fn (b &'a Value[T]) view['a]() &'a T {
	return &b.item
}
fn escape() &int {
	b := Value[int]{item: 7}
	return b.view()
}
fn main() {
	println(*escape())
}
")
	assert borrow_generic_read.exit_code != 0, borrow_generic_read.output
	assert borrow_generic_read.output.contains('cannot return a reference to local storage `b`'), borrow_generic_read.output

	borrow_moved_owner := run_ownership_check(v3_bin, 'borrow_moved_owner', '
struct Value[T] implements Drop {
mut:
	item T
}
fn (mut b Value[T]) drop() {
	drop_owned(b.item)
}
fn (mut b \'a Value[T]) view[\'a]() &\'a T {
	return &b.item
}
fn consume(value Value[string]) {}
fn main() {
	mut b := Value[string]{item: "retained".to_owned()}
	item := b.view()
	consume(b)
	println(*item)
}
')
	assert borrow_moved_owner.exit_code != 0, borrow_moved_owner.output
	assert borrow_moved_owner.output.contains('cannot move `b` because `b.item` is borrowed by `item`'), borrow_moved_owner.output

	valid := run_ownership_check(v3_bin, 'borrow_sibling', '
struct Value[T] implements Drop {
mut:
	item T
	other int
}
fn (mut b Value[T]) drop() {
	drop_owned(b.item)
}
fn (mut b \'a Value[T]) view[\'a]() &\'a T {
	return &b.item
}

fn main() {
	mut b := Value[string]{item: "retained".to_owned()}
	item := b.view()
	b.other = 2
	assert *item == "retained"
	assert b.other == 2
}
')
	assert valid.exit_code == 0, valid.output
}

fn test_ownership_readonly_borrowed_field_can_be_rebound_but_not_written_through() {
	v3_bin := ownership_compiler
	rebind := run_ownership_check(v3_bin, 'readonly_borrow_field_rebind', r'
struct Item {
mut:
	count int
}

struct PointerBox {
mut:
	value &Item
}

fn (mut box PointerBox) set_then_reset(value &Item, replacement &Item) {
	box.value = value
	box.value = replacement
}

fn main() {
	mut first := Item{
		count: 1
	}
	mut second := Item{
		count: 2
	}
	mut box := PointerBox{
		value: &first
	}
	box.set_then_reset(&second, &first)
	assert box.value.count == 1
}
')
	assert rebind.exit_code == 0, rebind.output
	write := run_ownership_check(v3_bin, 'readonly_borrow_field_write', r'
struct Item {
mut:
	count int
}

struct PointerBox {
mut:
	value &Item
}

fn (mut box PointerBox) write_through(value &Item) {
	box.value = value
	box.value.count = 2
}

fn main() {
	mut first := Item{}
	mut box := PointerBox{
		value: &first
	}
	box.write_through(&first)
}
')
	assert write.exit_code != 0
	assert write.output.contains('main.v:14:2: error: cannot modify through an immutable borrow'), write.output
}

fn test_ownership_rebinding_a_copied_immutable_pointer_keeps_its_copies_valid() {
	v3_bin := ownership_compiler
	res := run_ownership_check(v3_bin, 'rebind_copied_immutable_pointer', r'
struct State {
mut:
	ptr &u8 = unsafe { nil }
}

fn advance(p &u8) {
	mut state := State{}
	x := unsafe { p + 1 }
	kept := x
	state.ptr = x
	unsafe {
		x += 1
	}
	assert unsafe { kept + 1 == x }
	assert *state.ptr == 2
}

fn main() {
	bytes := [u8(1), 2, 3]
	advance(bytes.data)
}
')
	assert res.exit_code == 0, res.output
}

fn test_ownership_returned_pointer_field_shares_the_field_loans() {
	v3_bin := ownership_compiler
	module_code := '
module holder

pub struct Root {
pub mut:
	n int
}

pub struct Holder {
mut:
	tokens []string
	inline Root
pub mut:
	root &Root = unsafe { nil }
}

pub fn new_holder() Holder {
	return Holder{
		root: &Root{
			n: 1
		}
	}
}

pub fn (mut h Holder) get() &Root {
	return h.root
}

pub fn (mut h Holder) inline_ref() &Root {
	return &h.inline
}
'
	accepted := run_ownership_check_with_module(v3_bin, 'returned_pointer_field_heap', r'
module main

import holder

struct Doc {
	root &holder.Root = unsafe { nil }
}

fn parse() Doc {
	mut h := holder.new_holder()
	root := h.get()
	return Doc{
		root: root
	}
}

fn main() {
	assert parse().root.n == 1
}
',
		'holder', module_code)
	assert accepted.exit_code == 0, accepted.output
	for name, body in {
		'returned_pointer_field_local':  'mut root := holder.Root{}
	mut h := holder.Holder{
		root: &root
	}
	r := h.get()
	return r'
		'returned_inline_field_address': 'mut h := holder.new_holder()
	r := h.inline_ref()
	return r'
	} {
		rejected := run_ownership_check_with_module(v3_bin, name, 'module main

import holder

fn escape() &holder.Root {
	${body}
}

fn main() {
	_ = escape()
}
',
			'holder', module_code)
		assert rejected.exit_code != 0, name
		assert rejected.output.contains('cannot return a reference to local storage'), rejected.output
	}
}

fn test_ownership_allows_mutation_of_a_map_in_a_moved_struct() {
	v3_bin := ownership_compiler
	res := run_ownership_check_with_flags(v3_bin, 'move_struct_map', r'
struct Cache {
mut:
	items map[string]string
}

fn insert(source Cache) Cache {
	mut cache := source
	cache.items["key"] = "value".to_owned()
	return cache
}

fn main() {
	cache := insert(Cache{})
	assert cache.items["key"] == "value"
}
', ['-ownership', '-gc', 'none'])
	assert res.exit_code == 0, res.output
}

fn test_ownership_moved_struct_does_not_make_borrowed_map_mutable() {
	v3_bin := ownership_compiler
	res := run_ownership_check(v3_bin, 'move_struct_borrowed_map', r'
struct Inner {
mut:
	items map[string]string
}

struct Outer {
mut:
	own map[string]string
	inner &Inner
}

fn update(source Outer) Outer {
	mut cache := source
	cache.inner.items["key"] = "changed".to_owned()
	return cache
}

fn main() {
	inner := Inner{}
	box := update(Outer{inner: &inner})
	println(box.inner.items.len)
}
')
	assert res.exit_code != 0, res.output
	assert res.output.contains('`cache.inner.items` aliases mutable data from an immutable value'), res.output
}

fn test_ownership_rejects_unchecked_thread_error_payloads() {
	v3_bin := ownership_compiler
	res := run_ownership_check(v3_bin, 'thread_unchecked_error', r'
fn work() !int {
	return error("failed")
}

fn main() {
	worker := spawn work()
	_ := worker.wait() or { 0 }
}
')
	assert res.exit_code != 0, res.output
	assert res.output.contains('spawn result requires Send: result error type does not guarantee thread-safe implementations'), res.output
}

fn test_ownership_thread_option_keeps_its_send_payload() {
	res := run_ownership_check(ownership_compiler, 'thread_option', r'
fn work(n int) ?int {
	if n < 0 {
		return none
	}
	return n
}

fn main() {
	worker := spawn work(42)
	n := worker.wait() or { -1 }
	assert n == 42
}
')
	assert res.exit_code == 0, res.output
}

fn test_ownership_checks_mutex_payload_transfers() {
	v3_bin := ownership_compiler
	res := run_ownership_check(v3_bin, 'thread_mutex_payload', r'
import sync.arc

struct Borrowed {
	ptr &int
}

fn worker(value arc.Mutex[Borrowed]) {}

fn main() {
	value := 42
	owned := arc.new_mutex(Borrowed{ptr: &value})
	task := spawn worker(owned)
	task.wait()
}
')
	assert res.exit_code != 0, res.output
	assert res.output.contains('spawn argument requires Send: Borrowed.ptr contains &int'), res.output
}

fn test_ownership_distinguishes_moving_and_sharing_a_ref_cell() {
	v3_bin := ownership_compiler
	moved := run_ownership_check(v3_bin, 'thread_move_ref_cell', r'
import cell

fn worker(value cell.RefCell[int]) int {
	return value.try_borrow() or { -1 }
}

fn main() {
	handle := spawn worker(cell.RefCell[int]{})
	assert handle.wait() == 0
}
')
	assert moved.exit_code == 0, moved.output
	shared_cell := run_ownership_check(v3_bin, 'thread_share_ref_cell', r'
import cell
import sync.arc

struct Job {
	local cell.RefCell[int]
	shared_cell arc.Arc[cell.RefCell[int]]
}

fn worker(job Job) u64 {
	return job.shared_cell.strong_count()
}

fn main() {
	handle := spawn worker(Job{
		local: cell.RefCell[int]{}
		shared_cell: arc.new(cell.RefCell[int]{})
	})
	handle.wait()
}
')
	assert shared_cell.exit_code != 0, shared_cell.output
	assert shared_cell.output.contains('Job.shared_cell contains cell.RefCell has unsynchronized borrow state'), shared_cell.output
}

fn test_ownership_rejects_unchecked_lambda_captures_in_spawn() {
	v3_bin := ownership_compiler
	res := run_ownership_check(v3_bin, 'thread_lambda_capture', r'
fn main() {
	value := 42
	ptr := &value
	worker := spawn (|| *ptr)()
	assert worker.wait() == 42
}
')
	assert res.exit_code != 0, res.output
	assert res.output.contains('thread capture requires Send: &int'), res.output
}

fn test_ownership_spawn_checks_explicit_generic_method_receivers() {
	v3_bin := ownership_compiler
	res := run_ownership_check(v3_bin, 'thread_generic_method', r'
struct Job {
	value int
}

fn (job Job) run[T](choice T) int {
	assert choice == choice
	return job.value
}

fn main() {
	job := Job{value: 7}
	task := spawn job.run[int](1)
	assert task.wait() == 7
}
')
	assert res.exit_code == 0, res.output
	borrowed := run_ownership_check(v3_bin, 'thread_generic_borrowed_receiver', r'
struct Job {
	value int
}

fn (job &Job) run[T](choice T) int {
	assert choice == choice
	return job.value
}

fn main() {
	job := Job{value: 7}
	task := spawn job.run[int](1)
	assert task.wait() == 7
}
')
	assert borrowed.exit_code != 0, borrowed.output
	assert borrowed.output.contains('spawn receiver requires Sync: &Job'), borrowed.output
}

fn test_ownership_thread_transfer_checks_nested_types_and_channel_sends() {
	v3_bin := ownership_compiler
	res := run_ownership_check(v3_bin, 'nested_thread_references', r'
struct Ref {
	ptr &int
}
type Entry = Ref | int

fn consume(entries []?Entry) {
	assert entries.len >= 0
}

fn main() {
	x := 42
	entry := Ref{ptr: &x}
	channel := chan Ref{cap: 1}
	channel <- entry
	channel.try_push(entry)
	handle := spawn consume([?Entry(Entry(entry))])
	handle.wait()
}
')
	assert res.exit_code != 0, res.output
	assert res.output.count('channel send requires Send: Ref.ptr contains &int') == 2, res.output
	assert res.output.contains('spawn argument requires Send: Ref.ptr contains &int'), res.output
}

fn test_ownership_thread_transfers_check_generic_instances() {
	v3_bin := ownership_compiler
	res := run_ownership_check(v3_bin, 'generic_thread_arguments', r'
fn worker[T](value T) {
	assert value == value
}

fn launch[T](value T) {
	task := spawn worker(value)
	task.wait()
}

fn main() {
	value := 42
	launch(value)
	launch(&value)
}
')
	assert res.exit_code != 0, res.output
	assert res.output.contains('spawn argument requires Send: &int'), res.output
}

fn test_ownership_threads_check_detached_calls_results_and_captures() {
	v3_bin := ownership_compiler
	res := run_ownership_check(v3_bin, 'thread_results', r'
fn consume(p &int) {
	assert *p == 42
}

fn integer_pointer() &int {
	return &int(unsafe { malloc(int(sizeof(int))) })
}

fn main() {
	n := 42
	go consume(&n)
	worker := spawn integer_pointer()
	worker.wait()
	ptr := &n
	capture := fn [ptr] () { assert *ptr == 42 }
	task := spawn capture()
	task.wait()
}
')
	assert res.exit_code != 0, res.output
	assert res.output.contains('spawn argument requires Sync: &int'), res.output
	assert res.output.contains('spawn result requires Send: &int'), res.output
	assert res.output.contains('thread capture requires Send: &int'), res.output
}

fn test_ownership_threads_reject_raw_references() {
	v3_bin := ownership_compiler
	source := r'
struct Counter {
mut:
	value int
}

fn increment(mut c Counter) {
	c.value++
}

fn main() {
	mut counter := &Counter{}
	first := spawn increment(mut counter)
	second := spawn increment(mut counter)
	first.wait()
	second.wait()
}
'
	res := run_ownership_check(v3_bin, 'thread_references', source)
	assert res.exit_code != 0, res.output
	assert res.output.count('mutable spawn argument requires shared storage') == 2, res.output
}

fn test_ownership_threads_transfer_values_and_synchronized_handles() {
	v3_bin := ownership_compiler
	res := run_ownership_check(v3_bin, 'thread_values', r'
import sync.arc

struct Job {
	names []string
}

fn worker(job Job, count chan int, state arc.Arc[int], shared sums []int) int {
	lock sums {
		sums[0] += *state.get()
	}
	count <- job.names.len
	return job.names.len
}

fn main() {
	count := chan int{cap: 1}
	shared sums := [0]
	state := arc.new(3)
	handle := spawn worker(Job{names: ["first".clone()]}, count, state, shared sums)
	assert handle.wait() == 1
	assert <-count == 1
}
')
	assert res.exit_code == 0, res.output
}

fn test_ownership_moved_struct_keeps_promoted_map_borrowed() {
	res := run_ownership_check(ownership_compiler, 'moved_struct_promoted_map', r'
struct Inner {
mut:
	items map[string]string
}

struct Outer {
	&Inner
mut:
	own map[string]string
}

fn update(source Outer) Outer {
	mut cache := source
	cache.items["key"] = "changed".to_owned()
	return cache
}

fn main() {
	inner := Inner{}
	box := update(Outer{Inner: &inner})
	println(box.items.len)
	assert inner.items.len == 0
}
')
	assert res.exit_code != 0, res.output
	assert res.output.contains('`cache.items` aliases mutable data from an immutable value'), res.output
}
