module ownership

import os
import v.tempname

const ownership_tests_dir = os.dir(@FILE)
const ownership_v3_dir = os.dir(os.dir(ownership_tests_dir))
const ownership_vlib_dir = os.dir(ownership_v3_dir)
const ownership_v3_src = os.join_path(ownership_v3_dir, 'v.v')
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
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(ownership_v3_src) {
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
			'-o', ownership_compiler, ownership_v3_src])
	assert build.exit_code == 0, build.output
}

fn testsuite_end() {
	os.rmdir_all(ownership_work_dir) or {}
}

fn run_ownership_check(v3_bin string, name string, code string) os.Result {
	return run_ownership_check_with_flags(v3_bin, name, code, ['-ownership'])
}

fn run_ownership_check_with_flags(v3_bin string, name string, code string, flags []string) os.Result {
	tmp_dir := os.join_path(ownership_work_dir, name)
	os.rmdir_all(tmp_dir) or {}
	os.mkdir_all(tmp_dir) or { panic(err) }
	src := os.join_path(tmp_dir, 'main.v')
	out := os.join_path(tmp_dir, 'out')
	os.write_file(src, code) or { panic(err) }
	return os.exec([v3_bin, ...flags, '-b', 'c', '-o', '${out}', '${src}'])
}

fn run_autofree_check(v3_bin string, name string, code string) os.Result {
	tmp_dir := os.join_path(ownership_work_dir, name)
	os.rmdir_all(tmp_dir) or {}
	os.mkdir_all(tmp_dir) or { panic(err) }
	src := os.join_path(tmp_dir, 'main.v')
	out := os.join_path(tmp_dir, 'out')
	os.write_file(src, code) or { panic(err) }
	return os.exec([v3_bin, '-ownership', '-autofree', '-b', 'c', '-o', '${out}', '${src}'])
}

fn run_ownership_check_c_only(v3_bin string, name string, code string) os.Result {
	tmp_dir := os.join_path(ownership_work_dir, name)
	os.rmdir_all(tmp_dir) or {}
	os.mkdir_all(tmp_dir) or { panic(err) }
	src := os.join_path(tmp_dir, 'main.v')
	out := os.join_path(tmp_dir, 'out.c')
	os.write_file(src, code) or { panic(err) }
	return os.exec([v3_bin, '-ownership', '-b', 'c', '-o', '${out}', '${src}'])
}

fn run_autofree_check_c_only(v3_bin string, name string, code string) os.Result {
	tmp_dir := os.join_path(ownership_work_dir, name)
	os.rmdir_all(tmp_dir) or {}
	os.mkdir_all(tmp_dir) or { panic(err) }
	src := os.join_path(tmp_dir, 'main.v')
	out := os.join_path(tmp_dir, 'out.c')
	os.write_file(src, code) or { panic(err) }
	return os.exec([v3_bin, '-ownership', '-autofree', '-b', 'c', '-o', '${out}', '${src}'])
}

fn run_ownership_check_with_module(v3_bin string, name string, main_code string, module_name string, module_code string) os.Result {
	tmp_dir := write_ownership_module_fixture(name, main_code, module_name, module_code)
	src := os.join_path(tmp_dir, 'main.v')
	out := os.join_path(tmp_dir, 'out')
	return os.exec([v3_bin, '-ownership', '-b', 'c', '-o', out, src])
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

fn test_ownership_build_define_is_isolated_and_mode_defines_target() {
	v3_bin := ownership_compiler
	plain := run_ownership_check_with_flags(v3_bin, 'build_define_not_forwarded', r'
$if ownership ? {
	$compile_error("compiler build define leaked into target")
}

fn main() {}
', [])
	assert plain.exit_code == 0, plain.output

	ownership := run_ownership_check(v3_bin, 'mode_defines_target', r'
$if !ownership ? {
	$compile_error("ownership mode did not define the target option")
}

fn main() {}
')
	assert ownership.exit_code == 0, ownership.output
}

fn test_ownership_prescan_converges_for_long_acyclic_call_chains() {
	v3_bin := ownership_compiler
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
		result := run_ownership_check(v3_bin, 'long_acyclic_chain_${reverse}',
			declarations.join('\n'))
		assert result.exit_code == 0, result.output
	}
}

fn test_autofree_main_enum_symbols_are_namespaced() {
	v3_bin := ownership_compiler
	name := 'main_enum_namespace'
	result := run_autofree_check_c_only(v3_bin, name, '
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

fn test_ownership_move_on_assign_and_clone_escape() {
	v3_bin := ownership_compiler

	fail_user_string_receiver := run_ownership_check(v3_bin, 'user_string_receiver_moves', '
fn (s string) consume() {
	_ = s
}

fn main() {
	s := "hello".to_owned()
	s.consume()
	println(s)
}
	')
	assert fail_user_string_receiver.exit_code != 0
	assert fail_user_string_receiver.output.contains('use of moved value: `s`'), fail_user_string_receiver.output

	fail_owned_global_value_receiver := run_ownership_check(v3_bin, 'owned_global_value_receiver', '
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
')
	assert fail_owned_global_value_receiver.exit_code != 0
	assert fail_owned_global_value_receiver.output.contains('cannot move owned global `g`'), fail_owned_global_value_receiver.output

	fail_module_owned_return_global := run_ownership_check_with_module(v3_bin, 'module_owned_return_global', '
import foo

fn main() {
	x := foo.s
	y := foo.s
	_ = x
	_ = y
}
', 'foo', '
module foo

pub __global s = make_owned()

fn make_owned() string {
	return "global".to_owned()
}
')
	assert fail_module_owned_return_global.exit_code != 0
	assert fail_module_owned_return_global.output.contains('cannot move owned global `foo.s`'), fail_module_owned_return_global.output

	fail_module_global_assoc_base := run_ownership_check_with_module(v3_bin, 'module_global_assoc_base_owned_descendant', '
import foo

fn main() {
	x := foo.copy.value
	y := foo.copy.value
	_ = x
	_ = y
}
', 'foo', '
module foo

pub struct Holder {
pub:
	value string
}

pub __global base = Holder{value: "global".to_owned()}
pub __global copy = Holder{...base}
')
	assert fail_module_global_assoc_base.exit_code != 0
	assert fail_module_global_assoc_base.output.contains('cannot move owned global `foo.copy.value`'), fail_module_global_assoc_base.output

	fail_qualified_owned_global := run_ownership_check_with_module(v3_bin, 'qualified_owned_global', '
import foo

fn main() {
	x := foo.g
	y := foo.g
	_ = x
	_ = y
}
', 'foo', '
module foo

pub struct Resource implements Owned {
	id int
}

pub __global g = Resource{id: 1}
')
	assert fail_qualified_owned_global.exit_code != 0
	assert fail_qualified_owned_global.output.contains('cannot move owned global `foo.g`'), fail_qualified_owned_global.output

	fail_aliased_owned_global := run_ownership_check_with_module(v3_bin, 'aliased_qualified_owned_global', '
import foo as f

fn main() {
	x := f.g
	y := f.g
	_ = x
	_ = y
}
', 'foo', '
module foo

pub struct Resource implements Owned {
	id int
}

pub __global g = Resource{id: 1}
')
	assert fail_aliased_owned_global.exit_code != 0
	assert fail_aliased_owned_global.output.contains('cannot move owned global `foo.g`'), fail_aliased_owned_global.output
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
	v3_bin := ownership_compiler

	ok_lambda_shadow_param := run_ownership_check_c_only(v3_bin, 'lambda_shadow_param_call', "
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
")
	assert ok_lambda_shadow_param.exit_code == 0, ok_lambda_shadow_param.output

	ok_lambda_if_guard_local := run_ownership_check_c_only(v3_bin, 'lambda_if_guard_local', "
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
")
	assert ok_lambda_if_guard_local.exit_code == 0, ok_lambda_if_guard_local.output

	ok_lambda_match_branch_local := run_ownership_check_c_only(v3_bin, 'lambda_match_branch_local', "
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
")
	assert ok_lambda_match_branch_local.exit_code == 0, ok_lambda_match_branch_local.output
}

fn test_ownership_rejects_local_shadowing() {
	v3_bin := ownership_compiler
	for i, body in [
		'if true { s := "inner".to_owned(); _ = s }',
		'if s := maybe_string() { _ = s }',
		'keep(|_| if s := maybe_string() { _ = s })',
	] {
		fail := run_ownership_check_c_only(v3_bin, 'local_shadow_${i}', '
fn maybe_string() ?string { return "inner" }
fn keep(f fn (int)) { _ = f }
fn main() {
	s := "outer".to_owned()
	${body}
	println(s)
}
')
		assert fail.exit_code != 0
		assert fail.output.contains('redefinition of `s`'), fail.output
	}
}

fn test_ownership_move_on_call_and_borrowed_call_ok() {
	v3_bin := ownership_compiler

	fail_imported_mut_receiver := run_ownership_check_with_module(v3_bin, 'imported_method_mut_receiver', '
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
	v3_bin := ownership_compiler

	// Owning calls copy literals, so their returned copies keep move tracking.

	fail_module_return := run_ownership_check_with_module(v3_bin, 'module_return_owned', '
import foo

fn main() {
	s1 := foo.make()
	s2 := s1
	println(s1)
	_ = s2
}
', 'foo', "
module foo

pub fn make() string {
	return 'hello'.to_owned()
}
")
	assert fail_module_return.exit_code != 0
	assert fail_module_return.output.contains('use of moved value: `s1`'), fail_module_return.output

	fail_module_param := run_ownership_check_with_module(v3_bin, 'module_return_param', "
import foo

fn main() {
	owned := 'hello'.to_owned()
	s1 := foo.pass(owned)
	s2 := s1
	println(s1)
	_ = s2
}
", 'foo', '
module foo

pub fn pass(s string) string {
	return s
}
')
	assert fail_module_param.exit_code != 0
	assert fail_module_param.output.contains('use of moved value: `s1`'), fail_module_param.output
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
	mut imports := []string{cap: cases.len}
	mut calls := []string{cap: cases.len}
	for case in cases {
		dir := os.join_path(root, case.name)
		os.mkdir_all(dir) or { panic(err) }
		os.write_file(os.join_path(dir, '${case.name}.v'), ownership_module_source(case.name,
			case.source)) or { panic(err) }
		imports << 'import ${case.name}'
		calls << '\t${case.name}.exercise()'
	}
	main_path := os.join_path(root, 'main.v')
	os.write_file(main_path, '${imports.join('\n')}\n\nfn main() {\n${calls.join('\n')}\n}\n') or {
		panic(err)
	}
	return main_path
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
	v3_bin := ownership_compiler
	name := 'array_pop_call_arguments'
	compiled := run_ownership_check(v3_bin, name, ownership_array_pop_runtime_fixture())
	assert compiled.exit_code == 0, compiled.output
	binary := os.join_path(ownership_work_dir, name, 'out')
	generated := os.read_file(binary + '.c') or { panic(err) }
	for method in ['pop', 'pop_left'] {
		assert generated.contains('sink_${method}_literal(string__clone('), 'missing literal clone for ${method}'
	}
	run := os.exec([binary])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '', run.output

	check_ownership_array_pop_rejections(v3_bin)
}

fn check_ownership_array_pop_rejections(v3_bin string) {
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
	result := run_ownership_check(v3_bin, 'array_pop_rejections', source)
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: use of moved value: `x`'))
	for line, case in rejected_lines {
		assert diagnostics.any(it.contains('main.v:${line}:')), '${case}: ${result.output}'
	}
}

fn test_ownership_defer_in_unsafe_block_stays_unsafe_at_scope_exits() {
	v3_bin := ownership_compiler
	ok := run_ownership_check(v3_bin, 'defer_in_unsafe_block', '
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

fn test_ownership_branch_moves_are_isolated_between_siblings() {
	v3_bin := ownership_compiler
	distinct_field_moves := run_ownership_check(v3_bin, 'branch_distinct_field_moves', '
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
	assert '2' in dropped_ids, distinct_field_run.output
	assert '3' in dropped_ids, distinct_field_run.output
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
	v3_bin := ownership_compiler
	fail := run_ownership_check_with_module(v3_bin, 'veb_implicit_ctx_arg_move', '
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
	v3_bin := ownership_compiler

	fail_qualified_marker := run_ownership_check_with_module(v3_bin, 'qualified_owned_marker_ignores_main_copy', '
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

fn test_autofree_literal_only_program_keeps_ierror_destructors() {
	v3_bin := ownership_compiler
	ok_multi := run_autofree_check(v3_bin, 'literal_only_mixed_output', "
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

fn test_ownership_and_autofree_build_every_program_shape() {
	v3_bin := ownership_compiler
	for name, code in shape_coverage_programs {
		dropped := run_ownership_check(v3_bin, 'shape_drop_${name}', code)
		assert dropped.exit_code == 0, '${name} under -ownership:\n${dropped.output}'
		freed := run_autofree_check(v3_bin, 'shape_free_${name}', code)
		assert freed.exit_code == 0, '${name} under -autofree:\n${freed.output}'
	}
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
	for flags in [['-ownership'], ['-autofree'], ['-ownership', '-autofree']] {
		res := run_ownership_check_with_flags(v3_bin, 'thread_references', source, flags)
		assert res.exit_code != 0, '${flags}: ${res.output}'
		assert res.output.count('cannot transfer mutable borrow') == 2, '${flags}: ${res.output}'
	}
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
	assert res.output.count('as channel send: field `ptr`') == 2, res.output
	assert res.output.contains('as thread argument: variant `Ref`: field `ptr`'), res.output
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
	capture := fn [n] () { assert n == 42 }
	task := spawn capture()
	task.wait()
}
')
	assert res.exit_code != 0, res.output
	assert res.output.contains('cannot transfer `&int` as thread argument'), res.output
	assert res.output.contains('cannot transfer `&int` as thread result'), res.output
	assert res.output.contains('whose captures are unknown'), res.output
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
	assert res.output.contains('cannot transfer `&int` as thread argument'), res.output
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
	assert borrowed.output.contains('cannot transfer `&Job` as thread receiver'), borrowed.output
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
		assert res.output.contains('cannot transfer `&int` as thread argument'), res.output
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
	assert shared_cell.output.contains('field `shared_cell`: cell.RefCell has unsynchronized borrow state'), shared_cell.output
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
	assert res.output.contains('whose captures are unknown'), res.output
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
	assert res.output.contains('the result can contain an error whose type does not guarantee thread-safe implementations'), res.output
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
	assert borrowed.output.contains('as channel close error: field `data`: references cannot be transferred'), borrowed.output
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
	thread := spawn worker(owned)
	thread.wait()
}
')
	assert res.exit_code != 0, res.output
	assert res.output.contains('field `ptr`: references cannot be transferred between threads'), res.output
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
	assert bad.output.count('does not satisfy `transport.Transferable`: field `ptr`') == 2, bad.output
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

fn test_ownership_retains_destructors_for_explicit_generic_drops() {
	v3_bin := ownership_compiler
	name := 'explicit_generic_drop'
	res := run_ownership_check(v3_bin, name, r'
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

fn test_ownership_keeps_receiver_field_loans_from_returned_references() {
	v3_bin := ownership_compiler
	borrow_generic_mut := run_ownership_check(v3_bin, 'borrow_generic_mut', r'
struct Value[T] {
mut:
	item T
}
fn (mut b ^a Value[T]) view[^a]() &^a T {
	return &b.item
}
fn escape() &int {
	mut b := Value[int]{item: 7}
	return b.view()
}
fn main() {
	println(*escape())
}
')
	assert borrow_generic_mut.exit_code != 0, borrow_generic_mut.output
	assert borrow_generic_mut.output.contains('cannot return a reference to local storage `b`'), borrow_generic_mut.output

	borrow_generic_read := run_ownership_check(v3_bin, 'borrow_generic_read', r'
struct Value[T] {
mut:
	item T
}
fn (b &^a Value[T]) view[^a]() &^a T {
	return &b.item
}
fn escape() &int {
	b := Value[int]{item: 7}
	return b.view()
}
fn main() {
	println(*escape())
}
')
	assert borrow_generic_read.exit_code != 0, borrow_generic_read.output
	assert borrow_generic_read.output.contains('cannot return a reference to local storage `b`'), borrow_generic_read.output

	borrow_moved_owner := run_ownership_check(v3_bin, 'borrow_moved_owner', r'
struct Value[T] implements Drop {
mut:
	item T
}
fn (mut b Value[T]) drop() {
	drop_owned(b.item)
}
fn (mut b ^a Value[T]) view[^a]() &^a T {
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

	valid := run_ownership_check(v3_bin, 'borrow_sibling', r'
struct Value[T] implements Drop {
mut:
	item T
	other int
}
fn (mut b Value[T]) drop() {
	drop_owned(b.item)
}
fn (mut b ^a Value[T]) view[^a]() &^a T {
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
	assert result.output.contains('references cannot be transferred between threads'), result.output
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
		assert result.output.contains('references cannot be transferred between threads'), result.output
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
	v3_bin := ownership_compiler
	for build in ['return forwarded(&data)',
		'mut factory := VisitorFactory{data: &data}; return factory.create()',
		'mut factory := VisitorFactory{data: &data}; return factory.create_named()'] {
		result := run_ownership_check(v3_bin, 'boxed_visitor_escape', boxed_visitor_source + "
fn dangling() Visitor {
	data := VisitorData{text: 'local'.clone()}
	${build}
}

fn main() {
	visitor := dangling()
	assert visitor.visit() == 5
}
")
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot return a reference to local storage `data`'), result.output
	}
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

const interface_reference_argument_source = r'
struct LoanValue {
	text string
}

interface Borrower {
	borrow[^a](value &^a LoanValue) &^a LoanValue
}

struct PassThrough {}

fn (_ PassThrough) borrow[^a](value &^a LoanValue) &^a LoanValue {
	return value
}

fn forward(borrower Borrower, value &LoanValue) &LoanValue {
	return borrower.borrow(value)
}
'

fn test_ownership_interface_reference_argument_cannot_escape() {
	v3_bin := ownership_compiler
	for expr in ['borrower.borrow(&value)', 'forward(borrower, &value)'] {
		result := run_ownership_check(v3_bin, 'interface_reference_argument_escape',
			interface_reference_argument_source + "
fn escape(borrower Borrower) &LoanValue {
	value := LoanValue{text: 'local'.clone()}
	return ${expr}
}

fn main() {
	value := escape(Borrower(PassThrough{}))
	assert value.text == 'local'
}
")
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot return a reference to local storage `value`'), result.output
	}
}

fn test_ownership_interface_reference_argument_through_embedded_and_generic_methods() {
	v3_bin := ownership_compiler
	embedded := interface_reference_argument_source.replace('interface Borrower {', 'interface BaseBorrower {').replace('struct PassThrough {}',
		'interface Borrower {\n\tBaseBorrower\n}\n\nstruct PassThrough {}')
	generic := interface_reference_argument_source.replace('interface Borrower {', 'interface Borrower[T] {').replace('borrow[^a](value &^a LoanValue) &^a LoanValue\n',
		'borrow[^a](value &^a T) &^a T\n').replace('forward(borrower Borrower,',
		'forward(borrower Borrower[LoanValue],')
	for source in [embedded, generic] {
		result := run_ownership_check(v3_bin, 'interface_reference_argument_signature', source + r'
fn escape() &LoanValue {
	value := LoanValue{text: "local".clone()}
	return forward(PassThrough{}, &value)
}

fn main() {
	value := escape()
	assert value.text == "local"
}
')
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot return a reference to local storage `value`'), result.output
	}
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
	v3_bin := ownership_compiler
	for build in [
		'return wrap_reader[int, BorrowingBoxReader](BorrowingBoxReader{data: &data})',
		'reader := BorrowingBoxReader{data: &data}; return wrap_reader[int, BorrowingBoxReader](reader)',
		'return wrap_reader[int, BorrowingBoxReader](BorrowingBoxReader{data: if data.text.len == 5 { &data } else { &data }})',
		'return wrap_borrow(&data)',
	] {
		result := run_ownership_check(v3_bin, 'generic_boxed_wrapper_return',
			generic_boxed_wrapper_source + "
fn invalid() ReaderWrapper[int] {
	data := BoxData{text: 'local'.clone()}
	${build}
}
fn main() { assert invalid().reader.read() == 5 }
")
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot return a reference to local storage `data`'), result.output
	}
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
	v3_bin := ownership_compiler
	for boxed in [
		'reader',
		'BoxReader[int](reader)',
		'BorrowingBoxReader{data: &source}',
		'BoxReader[int](BorrowingBoxReader{data: &source})',
	] {
		for assignment in [
			'result = ReaderWrapper[int]{reader: ${boxed}}',
			'result.reader = ${boxed}',
			'result.reader, count = ${boxed}, 6',
		] {
			program := generic_boxed_wrapper_source + "
fn main() {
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
			valid := run_ownership_check_c_only(v3_bin, 'direct_interface_box_outlives',
				program.replace('DESTINATION_SOURCE', binding).replace('INNER_SOURCE', ''))
			assert valid.exit_code == 0, valid.output
			invalid := run_ownership_check_c_only(v3_bin, 'direct_interface_box_short_borrow',
				program.replace('DESTINATION_SOURCE', '').replace('INNER_SOURCE', binding))
			assert invalid.exit_code != 0, invalid.output
			assert invalid.output.contains('because it borrows `source`, which does not outlive `result`'), invalid.output
		}
	}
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

const named_factory_lifetime_source = r'
@[heap]
struct FactoryData {
	text string
}

interface FactoryReader[R] {
	read() R
}

struct BorrowingFactoryReader[^a] implements Drop {
	data &^a FactoryData
}

fn (r &BorrowingFactoryReader[^a]) read() int { return r.data.text.len }
fn (mut r BorrowingFactoryReader[^a]) drop() {}

struct FactoryResult[^a, R] implements Drop {
mut:
	reader FactoryReader[R]
}

fn (mut result FactoryResult[^a, R]) drop() {
	drop_owned(result.reader)
}

interface LifetimeFactory[^a] {
mut:
	create() FactoryResult[^a, int]
}

struct BorrowingFactory[^a] {
	data &^a FactoryData
}

fn (mut factory BorrowingFactory[^a]) create() FactoryResult[^a, int] {
	return FactoryResult[^a, int]{
		reader: FactoryReader[int](BorrowingFactoryReader[^a]{data: factory.data})
	}
}

fn through_lifetime_factory[^a](mut factory LifetimeFactory[^a]) FactoryResult[^a, int] {
	return factory.create()
}
'

fn test_ownership_named_interface_result_rejects_returning_a_local_borrow() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'named_interface_result_escape', named_factory_lifetime_source + r'
fn invalid_lifetime[^a]() FactoryResult[^a, int] {
	data := FactoryData{text: "local".clone()}
	mut factory := BorrowingFactory[^a]{data: &data}
	return through_lifetime_factory(mut factory)
}

fn main() {
	result := invalid_lifetime()
	assert result.reader.read() == 5
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot return a reference to local storage `data`'), result.output
}

fn test_ownership_named_interface_result_retains_method_argument() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'named_interface_argument_escape', named_factory_lifetime_source + r'
interface ArgumentFactory {
	build[^a](data &^a FactoryData) FactoryResult[^a, int]
}

struct BorrowingArgumentFactory {}

fn (_ &BorrowingArgumentFactory) build[^a](data &^a FactoryData) FactoryResult[^a, int] {
	return FactoryResult[^a, int]{
		reader: FactoryReader[int](BorrowingFactoryReader[^a]{data: data})
	}
}

fn invalid_argument[^a](factory &ArgumentFactory) FactoryResult[^a, int] {
	data := FactoryData{text: "local".clone()}
	return factory.build(&data)
}

fn main() {
	factory := ArgumentFactory(BorrowingArgumentFactory{})
	result := invalid_argument(&factory)
	assert result.reader.read() == 5
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot return a reference to local storage `data`'), result.output
}

fn test_ownership_named_interface_result_keeps_the_referent_borrowed() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'named_interface_result_mutation', named_factory_lifetime_source + r'
fn main() {
	mut data := FactoryData{text: "first".clone()}
	standin := FactoryData{text: "second".clone()}
	mut factory := BorrowingFactory[^a]{data: &data}
	result := through_lifetime_factory(mut factory)
	factory = BorrowingFactory[^a]{data: &standin}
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
	result := run_ownership_check_with_flags(v3_bin, name, named_factory_lifetime_source + r'
fn make_from_data[^a](data &^a FactoryData) FactoryResult[^a, int] {
	mut factory := BorrowingFactory[^a]{data: data}
	return through_lifetime_factory(mut factory)
}

fn read_twice[^a](mut factory LifetimeFactory[^a]) int {
	first := factory.create()
	second := factory.create()
	return first.reader.read() + second.reader.read()
}

fn main() {
	data := FactoryData{text: "caller".clone()}
	mut factory := BorrowingFactory[^a]{data: &data}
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
			'references cannot be transferred between threads'
		} else {
			'outlives borrowed atomic `counter`'
		}
		assert result.output.contains(reason), result.output
	}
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
		scoped_mut_callback_fixture + r'
fn other_worker[^scope](callback transport.ScopedMutCallback[^scope, int, int]) int {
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
')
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

const scoped_callback_factory_fixture = scoped_mut_callback_fixture + r'
struct ConcreteVisitorFactory[^scope] {
	counter &^scope arc.Atomic[int]
}

fn (mut factory ConcreteVisitorFactory[^scope]) create() transport.ScopedMutCallback[^scope, int, int] {
	return transport.new_scoped_mut_callback[int, int, ScopedVisitor](ScopedVisitor{
		counter: factory.counter
	})
}
'

fn test_ownership_scoped_callback_factory_joins_and_drops_fresh_boxes() {
	v3_bin := ownership_compiler
	name := 'scoped_callback_factory_join'
	source := scoped_callback_factory_fixture + r'
fn run[^scope](mut factory ConcreteVisitorFactory[^scope]) {
	for _ in 0 .. 3 {
		visitor := factory.create()
		handle := spawn transport.invoke_scoped_mut_callback(visitor, 1)
		defer { handle.wait() }
	}
}

fn main() {
	counter := arc.new_atomic(0)
	mut first := ConcreteVisitorFactory[^scope]{counter: &counter}
	run(mut first)
	assert counter.load() == 6
	{
		mut second := ConcreteVisitorFactory[^scope]{counter: &counter}
		mut handles := []thread int{}
		defer { handles.wait() }
		handles << spawn transport.invoke_scoped_mut_callback(first.create(), 2)
		visitor := second.create()
		handles << spawn transport.invoke_scoped_mut_callback(visitor, 3)
	}
	assert counter.load() == 13
}
'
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
		source := fixture + r'
fn forward_counter(counter &arc.Atomic[int]) &arc.Atomic[int] {
	return counter
}

fn main() {
	counter := arc.new_atomic(0)
	mut factory := ConcreteVisitorFactory[^scope]{counter: &counter}
	handle := spawn transport.invoke_scoped_mut_callback(factory.create(), 1)
	defer { handle.wait() }
}
'
		result := run_ownership_check(v3_bin, 'scoped_callback_factory_unproven', source)
		assert result.exit_code != 0, result.output
		assert result.output.contains('scoped callbacks require a checked invocation with a deferred join'), result.output
	}
}

fn test_ownership_scoped_callback_factory_keeps_the_receiver_and_referent_live() {
	v3_bin := ownership_compiler
	for use in ['_ := factory.create()', 'drop_owned(counter)'] {
		source := scoped_callback_factory_fixture + r'
fn main() {
	counter := arc.new_atomic(0)
	mut factory := ConcreteVisitorFactory[^scope]{counter: &counter}
	visitor := factory.create()
	handle := spawn transport.invoke_scoped_mut_callback(visitor, 2)
	defer { handle.wait() }
	' + use + '\n}\n'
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
		scoped_callback_factory_fixture + r'
fn main() {
	counter := arc.new_atomic(0)
	mut handles := []thread int{}
	defer { handles.wait() }
	for _ in 0 .. 2 {
		mut factory := ConcreteVisitorFactory[^scope]{counter: &counter}
		handles << spawn transport.invoke_scoped_mut_callback(factory.create(), 1)
	}
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('outlives borrowed atomic `factory`'), result.output
}

const abstract_scoped_callback_factory_fixture = scoped_callback_factory_fixture + r'
interface VisitorFactory[^scope] {
mut:
	create() transport.ScopedMutCallback[^scope, int, int]
}
'

fn test_ownership_abstract_scoped_callback_factory_reborrows_through_join() {
	v3_bin := ownership_compiler
	name := 'abstract_scoped_callback_factory_join'
	source := abstract_scoped_callback_factory_fixture + r'
struct OtherVisitorFactory[^scope] {
	counter &^scope arc.Atomic[int]
}

fn (mut factory OtherVisitorFactory[^scope]) create() transport.ScopedMutCallback[^scope, int, int] {
	return transport.new_scoped_mut_callback[int, int, ScopedVisitor](ScopedVisitor{
		counter: factory.counter
	})
}

fn run[^scope](mut factory VisitorFactory[^scope], count int) {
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
	mut first := ConcreteVisitorFactory[^scope]{counter: &counter}
	mut second := OtherVisitorFactory[^scope]{counter: &counter}
	run(mut first, 4)
	run(mut second, 2)
	assert counter.load() == 26
}
'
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
		source := bad + r'
fn forward_counter(counter &arc.Atomic[int]) &arc.Atomic[int] {
	return counter
}
fn run[^scope](mut factory VisitorFactory[^scope]) {
	handle := spawn transport.invoke_scoped_mut_callback(factory.create(), 1)
	defer { handle.wait() }
}
fn main() {
	counter := arc.new_atomic(0)
	mut concrete := ConcreteVisitorFactory[^scope]{counter: &counter}
' + convert + '\n}\n'
		result := run_ownership_check(v3_bin, 'abstract_scoped_callback_factory_bad_impl', source)
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot implement scoped callback factory method `create`'), result.output
	}
}

fn test_ownership_abstract_scoped_callback_factory_requires_contract_through_erasure() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'abstract_scoped_callback_factory_unchecked_interface',
		abstract_scoped_callback_factory_fixture + r'
interface PlainFactory {
mut:
	create() transport.ScopedMutCallback[int, int]
}

fn use_checked[^scope](mut factory VisitorFactory[^scope]) {
	handle := spawn transport.invoke_scoped_mut_callback(factory.create(), 1)
	defer { handle.wait() }
}

fn forward(mut factory PlainFactory) {
	use_checked(mut factory)
}

fn main() {
	counter := arc.new_atomic(0)
	mut factory := ConcreteVisitorFactory[^scope]{counter: &counter}
	forward(mut factory)
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot implement scoped callback factory method `create`'), result.output
}

fn test_ownership_abstract_scoped_callback_factory_reserves_other_receiver_access() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'abstract_scoped_callback_factory_receiver',
		abstract_scoped_callback_factory_fixture + r'
fn run[^scope](mut factory VisitorFactory[^scope]) {
	handle := spawn transport.invoke_scoped_mut_callback(factory.create(), 1)
	defer { handle.wait() }
	_ := &factory
}

fn main() {
	counter := arc.new_atomic(0)
	mut factory := ConcreteVisitorFactory[^scope]{counter: &counter}
	run(mut factory)
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot use `factory` until scoped thread `handle` has joined'), result.output
}

fn test_ownership_abstract_scoped_callback_factory_conflicts_with_an_existing_alias() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'abstract_scoped_callback_factory_alias',
		abstract_scoped_callback_factory_fixture + r'
fn run[^scope](mut factory VisitorFactory[^scope]) {
	alias := &factory
	handle := spawn transport.invoke_scoped_mut_callback(factory.create(), 1)
	defer { handle.wait() }
	_ = alias
}

fn main() {
	counter := arc.new_atomic(0)
	mut factory := ConcreteVisitorFactory[^scope]{counter: &counter}
	run(mut factory)
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('previous borrow by `alias`'), result.output
}

fn test_ownership_abstract_scoped_callback_factory_rejects_raw_pointer_arguments() {
	v3_bin := ownership_compiler
	result := run_ownership_check(v3_bin, 'abstract_scoped_callback_factory_raw',
		abstract_scoped_callback_factory_fixture + r'
fn need_factory[^scope](_ &VisitorFactory[^scope]) {}

fn forward(ptr voidptr) {
	need_factory(ptr)
}

fn main() {}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot use a raw pointer as a scoped callback factory'), result.output
}

const scoped_callback_worker_fixture = abstract_scoped_callback_factory_fixture + r'
fn visit_one[^scope](mut visitor transport.ScopedMutCallback[^scope, int, int], delta int) int {
	return visitor.call(delta)
}

struct Walker {
	delta int
}

fn (walker Walker) clone() Walker {
	return Walker{delta: walker.delta}
}

fn (walker Walker) visit[^scope](mut visitor transport.ScopedMutCallback[^scope, int, int], delta int) int {
	return visit_one(mut visitor, delta)
}

fn walk_worker[^scope](walker Walker, visitor_in transport.ScopedMutCallback[^scope, int, int], early bool) int {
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
'

fn test_ownership_scoped_callback_worker_calls_a_visitor_repeatedly() {
	v3_bin := ownership_compiler
	name := 'scoped_callback_worker_calls'
	result := run_ownership_check_with_flags(v3_bin, name, scoped_callback_worker_fixture + r'
fn run[^scope](mut factory VisitorFactory[^scope], walker Walker) {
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
	mut factory := ConcreteVisitorFactory[^scope]{counter: &counter}
	run(mut factory, Walker{delta: 2})
	assert counter.load() == 23
}
', ['-ownership', '-gc', 'none'])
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
		scoped_callback_worker_fixture.replace('fn walk_worker[^scope]', '@[manualfree]\nfn walk_worker[^scope]'),
	] {
		result := run_ownership_check(v3_bin, 'scoped_callback_worker_escape', fixture + r'
fn run[^scope](mut factory VisitorFactory[^scope]) {
	handle := spawn walk_worker(Walker{delta: 1}, factory.create(), false)
	defer { handle.wait() }
}

fn main() {
	counter := arc.new_atomic(0)
	mut factory := ConcreteVisitorFactory[^scope]{counter: &counter}
	run(mut factory)
}
')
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
			scoped_callback_worker_fixture + r'
fn run[^scope](mut factory VisitorFactory[^scope]) {
	mut first := factory.create()
' + schedule + '\n}\n' + r'
fn main() {
	counter := arc.new_atomic(0)
	mut factory := ConcreteVisitorFactory[^scope]{counter: &counter}
	run(mut factory)
}
')
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot move `first` because it borrows `factory`'), result.output
	}
}

const scoped_factory_pool_fixture = r'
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

interface PoolFactory[^scope] {
mut:
	create() transport.ScopedMutCallback[^scope, int, int]
}

struct JobFactory[^scope] {
	counter &^scope arc.Atomic[int]
mut:
	jobs []PoolJob
}

fn (mut factory JobFactory[^scope]) create() transport.ScopedMutCallback[^scope, int, int] {
	return transport.new_scoped_mut_callback[int, int, PoolVisitor](PoolVisitor{
		counter: factory.counter
		job: factory.jobs.pop()
	})
}

fn visit_job[^scope](visitor_in transport.ScopedMutCallback[^scope, int, int]) {
	mut visitor := visitor_in
	for _ in 0 .. 2 {
		visitor.call(1)
	}
}

fn run[^scope](mut factory PoolFactory[^scope]) {
	mut handles := []thread{}
	defer { handles.wait() }
	for _ in 0 .. 3 {
		visitor := factory.create()
		handles << spawn visit_job(visitor)
	}
}
'

fn test_ownership_scoped_factory_pool_moves_disjoint_owned_jobs() {
	v3_bin := ownership_compiler
	name := 'scoped_factory_pool_jobs'
	result := run_ownership_check_with_flags(v3_bin, name, scoped_factory_pool_fixture + r'
fn main() {
	counter := arc.new_atomic(0)
	mut factory := JobFactory[^scope]{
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
		result := run_ownership_check(v3_bin, 'scoped_factory_pool_overlap', fixture + r'
fn main() {
	counter := arc.new_atomic(0)
	mut factory := JobFactory[^scope]{counter: &counter, jobs: []PoolJob{}}
	run(mut factory)
}
')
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
		scoped_factory_pool_fixture.replace('interface PoolFactory[^scope] {\nmut:',
			'interface PoolFactory[^scope] {'),
	] {
		result := run_ownership_check(v3_bin, 'scoped_factory_pool_contract', fixture + r'
fn main() {
	counter := arc.new_atomic(0)
	mut factory := JobFactory[^scope]{counter: &counter, jobs: []PoolJob{}}
	run(mut factory)
}
')
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot implement scoped callback factory method `create`'), result.output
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
			'references cannot be transferred between threads'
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
		'stats := arc.new_mutex(Stats{}); spawn work(&stats)':                                                                                     'references cannot be transferred between threads'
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
	assert result.output.contains('as thread argument: references cannot be transferred between threads'), result.output
}

const scoped_callback_record_fixture = r'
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

interface RecordFactory[^scope] {
mut:
	create() transport.ScopedMutCallback[^scope, int, int]
}

struct VisitorFactory[^scope] {
	state &^scope VisitorState
}

fn (mut factory VisitorFactory[^scope]) create() transport.ScopedMutCallback[^scope, int, int] {
	return transport.new_scoped_mut_callback[int, int, RecordVisitor](RecordVisitor{
		state: factory.state
	})
}

fn visit_record[^scope](callback transport.ScopedMutCallback[^scope, int, int]) {
	mut visitor := callback
	visitor.call(1)
	visitor.call(1)
}

fn run[^scope](mut factory RecordFactory[^scope]) {
	mut handles := []thread{}
	defer { handles.wait() }
	for _ in 0 .. 3 {
		handles << spawn visit_record(factory.create())
	}
}
'

fn test_ownership_scoped_callback_records_borrow_synchronized_state() {
	v3_bin := ownership_compiler
	name := 'scoped_callback_record'
	result := run_ownership_check_with_flags(v3_bin, name, scoped_callback_record_fixture + r'
fn main() {
	state := VisitorState{count: arc.new_atomic(0), stats: arc.new_mutex(0), step: 2}
	{
		mut factory := VisitorFactory[^scope]{state: &state}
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
', ['-ownership', '-gc', 'none'])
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
		source := scoped_callback_record_fixture.replace(use, escape) + r'
fn main() {
	state := VisitorState{count: arc.new_atomic(0), stats: arc.new_mutex(0), step: 2}
	mut factory := VisitorFactory[^scope]{state: &state}
	run(mut factory)
}
'
		result := run_ownership_check(v3_bin, 'scoped_callback_record_escape', source)
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot implement scoped callback factory method `create`'), result.output
	}
}

const scoped_factory_record_pool_fixture = r'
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

interface RecordPoolFactory[^scope] {
mut:
	create() transport.ScopedMutCallback[^scope, int, int]
}

struct RecordJobFactory[^scope] {
	state &^scope RecordPoolState
mut:
	jobs []RecordPoolJob
}

fn (mut factory RecordJobFactory[^scope]) create() transport.ScopedMutCallback[^scope, int, int] {
	return transport.new_scoped_mut_callback[int, int, RecordPoolVisitor](RecordPoolVisitor{
		state: factory.state
		job: factory.jobs.pop()
	})
}

fn run_record_pool[^scope](mut factory RecordPoolFactory[^scope]) {
	mut handles := []thread int{}
	defer { handles.wait() }
	for _ in 0 .. 3 {
		visitor := factory.create()
		handles << spawn transport.invoke_scoped_mut_callback(visitor, 1)
	}
}
'

const scoped_factory_record_pool_program = scoped_factory_record_pool_fixture + r'
fn main() {
	state := RecordPoolState{calls: arc.new_atomic(0), stats: arc.new_mutex(0)}
	mut factory := RecordJobFactory[^scope]{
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
	fixture := scoped_factory_record_pool_fixture + r'
struct Wrapper[^scope] {
mut:
	factory RecordPoolFactory[^scope]
}

fn main() {
	outer := RecordPoolState{calls: arc.new_atomic(0), stats: arc.new_mutex(0)}
	initial := RecordJobFactory[^scope]{state: &outer}
	mut wrapper := Wrapper[^scope]{factory: initial}
	mut count := 0
	{
		inner := RecordPoolState{calls: arc.new_atomic(0), stats: arc.new_mutex(0)}
		replacement := RecordJobFactory[^scope]{state: &STATE}
		STORE
	}
}
'
	for assignment in ['wrapper = Wrapper[^scope]{factory: replacement}',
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
			'struct NestedPoolState { handle arc.Mutex[int] }\nstruct RecordPoolJob {\n\t${field}') + r'
fn main() {
	state := RecordPoolState{calls: arc.new_atomic(0), stats: arc.new_mutex(0)}
	mut factory := RecordJobFactory[^scope]{state: &state, jobs: []RecordPoolJob{}}
	run_record_pool(mut factory)
}
'
		result := run_ownership_check(v3_bin, 'scoped_factory_synchronized_pool_overlap', source)
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot implement scoped callback factory method `create`'), result.output
	}
}

const scoped_factory_owned_input_fixture = r'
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

interface InputFactory[^scope] {
mut:
	create(job SearchJob) transport.ScopedMutCallback[^scope, int, int]
}

struct JobInputFactory[^scope] {
	counter &^scope arc.Atomic[int]
}

fn (mut factory JobInputFactory[^scope]) create(job SearchJob) transport.ScopedMutCallback[^scope, int, int] {
	return transport.new_scoped_mut_callback[int, int, InputVisitor](InputVisitor{
		counter: factory.counter
		job: job
	})
}

fn run[^scope](mut factory InputFactory[^scope], mut jobs []SearchJob) {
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
	mut factory := JobInputFactory[^scope]{counter: &counter}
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
		'cannot move `visitor` because it borrows `factory`',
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
	source := scoped_factory_owned_input_fixture.replace('interface InputFactory[^scope]',
		'interface InputFactory[^scope, W]').replace_once('create(job SearchJob)', 'create(job W)')
		.replace('fn run[^scope](mut factory InputFactory[^scope], mut jobs []SearchJob)',
			'fn run[^scope, W transport.Transferable](mut factory InputFactory[^scope, W], mut jobs []W)')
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
