import os
import strings
import v.tempname
import v.cmdexec
import v.pref

fn interface_eq_source(depth int) string {
	mut source := strings.new_builder(4096)
	source.writeln('module main\n')
	for level in 0 .. depth {
		source.writeln('interface Node${level} {\n\tm() int\n}\n')
		for implementer in 0 .. 4 {
			source.writeln('struct N${level}x${implementer} {')
			if level + 1 < depth {
				source.writeln('\tnext Node${level + 1} = Node${level + 1}(N${level + 1}x0{})')
			} else {
				source.writeln('\tv int')
			}
			source.writeln('}\n')
			source.writeln('fn (n N${level}x${implementer}) m() int {\n\treturn ${implementer}\n}\n')
		}
	}
	source.writeln('struct Wrap {\n\tv Node0\n}\n')
	source.writeln('fn main() {\n\tmut keep := []voidptr{}')
	for level in 0 .. depth {
		for implementer in 0 .. 4 {
			source.writeln('\tkeep << voidptr(&Node${level}(N${level}x${implementer}{}))')
		}
	}
	source.writeln('\tw1 := Wrap{Node0(N0x0{})}')
	source.writeln('\tw2 := Wrap{Node0(N0x1{})}')
	source.writeln('\tprintln(w1 == w2)\n\tprintln(keep.len)\n}')
	return source.str()
}

fn test_nested_interface_equality_codegen_grows_linearly() {
	root := os.join_path(os.vtmp_dir(), 'interface_eq_size_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut bases := []string{}
	for depth in [3, 5] {
		base := os.join_path(root, 'main_${depth}')
		os.write_file(base + '.v', interface_eq_source(depth))!
		bases << base
	}
	mut jobs := []thread os.Result{}
	for base in bases {
		jobs << spawn os.exec([@VEXE, '-nocache', '-o', base + '.c', base + '.v'])
	}
	results := jobs.wait()
	mut sizes := []int{}
	for i, compile in results {
		assert compile.exit_code == 0, compile.output
		c := os.read_file(bases[i] + '.c')!
		sizes << c.len
	}
	// Expanding all four implementers inline at each level added over 500 KB
	// between these depths. Shared helpers keep the extra two levels small.
	assert sizes[1] - sizes[0] < 200_000, 'generated C sizes at depths 3 and 5: ${sizes}'
}

const interface_eq_semantic_source = "module main

interface Outer {
	outer()
}

interface Inner {
	inner()
}

struct Leaf {
	text string
}

fn (l Leaf) inner() {}

struct OtherLeaf {
	text string
}

fn (l OtherLeaf) inner() {}

struct CustomLeaf {
	key     string
	ignored string
}

fn (l CustomLeaf) inner() {}

fn (left CustomLeaf) == (right CustomLeaf) bool {
	return left.key == right.key
}

struct Branch {
	value Inner
}

fn (b Branch) outer() {}

struct Wrap {
	value Outer
}

fn wrap(value Inner) Wrap {
	return Wrap{Branch{value}}
}

interface CycleValue {
	cycle()
}

struct CycleWrap {
	value CycleValue
}

struct CycleLeaf {
	text string
}

fn (l CycleLeaf) cycle() {}

struct CycleBranch {
	value CycleValue
}

fn (b CycleBranch) cycle() {}

struct CycleLink {
	value CycleValue
}

struct OptionalCycleBranch {
	next ?&CycleLink
}

fn (b OptionalCycleBranch) cycle() {}

fn main() {
	left := wrap(Leaf{'same'.clone()})
	right := wrap(Leaf{['sa', 'me'].join('')})
	assert left == right
	assert left != wrap(Leaf{'different'})
	assert left != wrap(OtherLeaf{'same'})
	assert wrap(CustomLeaf{'key', 'left'}) == wrap(CustomLeaf{'key', 'right'})
	assert Wrap{} == Wrap{}
	assert left != Wrap{}

	shared := CycleValue(CycleLeaf{'same'.clone()})
	distinct := CycleValue(CycleLeaf{'same'.clone()})
	cycle_left := CycleWrap{CycleValue(CycleBranch{shared})}
	cycle_same := CycleWrap{CycleValue(CycleBranch{shared})}
	cycle_distinct := CycleWrap{CycleValue(CycleBranch{distinct})}
	// Repeated interface types retain the existing comparison of their boxes.
	assert cycle_left == cycle_same
	assert cycle_left != cycle_distinct

	optional_left := CycleWrap{CycleValue(OptionalCycleBranch{next: &CycleLink{shared}})}
	optional_same := CycleWrap{CycleValue(OptionalCycleBranch{next: &CycleLink{shared}})}
	optional_distinct := CycleWrap{CycleValue(OptionalCycleBranch{next: &CycleLink{distinct}})}
	// Optional pointers compare their pointees and must retain the cycle guard.
	assert optional_left == optional_same
	assert optional_left != optional_distinct
	assert CycleWrap{CycleValue(OptionalCycleBranch{})} == CycleWrap{CycleValue(OptionalCycleBranch{})}
	println('ok')
}
"

fn test_interface_equality_helpers_preserve_values_and_cycles() {
	root := os.join_path(os.vtmp_dir(), 'interface_eq_semantics_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'main.v')
	bin := os.join_path(root, 'main')
	os.write_file(src, interface_eq_semantic_source)!
	compile := os.exec([@VEXE, '-nocache', '-o', bin, src])
	assert compile.exit_code == 0, compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

const struct_eq_dir = os.join_path(os.vtmp_dir(), 'struct_eq_helper_codegen_${tempname.unique_token()}')

const struct_eq_source = "module main

struct Leaf {
	name   string
	values []int
}

struct Branch {
	left  Leaf
	right ?&Leaf
	tags  map[string]int
}

struct Tree {
mut:
	root     Branch
	branches []Branch
	id       int
}

struct Point {
	x int
	y int
}

struct NeverCompared {
	inner Branch
}

// Big is larger than tcc's arm64 backend can pass by value.
struct Big {
mut:
	bytes [5000]u8
	leaf  Leaf
}

fn unused_compare(a NeverCompared, b NeverCompared) bool {
	return a == b
}

fn main() {
	leaf := Leaf{
		name:   'a'
		values: [1, 2]
	}
	other := Leaf{
		name:   'a'
		values: [1, 2]
	}
	t1 := Tree{
		root:     Branch{
			left:  leaf
			right: &other
			tags:  {
				'k': 1
			}
		}
		branches: [Branch{
			left: leaf
		}]
		id:       7
	}
	t2 := Tree{
		root:     Branch{
			left:  other
			right: &leaf
			tags:  {
				'k': 1
			}
		}
		branches: [Branch{
			left: other
		}]
		id:       7
	}
	mut t3 := t2
	t3.branches = [Branch{
		left: Leaf{
			name: 'b'
		}
	}]
	p1 := Point{1, 2}
	p2 := Point{1, 2}
	never := NeverCompared{}
	mut big1 := &Big{
		leaf: leaf
	}
	mut big2 := &Big{
		leaf: other
	}
	println(t1 == t2)
	println(t1 != t3)
	println(t1.root == t2.root)
	println(p1 == p2)
	println(never.inner.left.name.len)
	println(big1 == big2)
	big2.bytes[4999] = 1
	println(big1 == big2)
	big1.bytes[4999] = 1
	big1.leaf = Leaf{
		values: [3]
	}
	println(big1 == big2)
}
"

fn testsuite_end() {
	os.rmdir_all(struct_eq_dir) or {}
}

// Either equality test can run first or alone. Keep the C from the executable build for both.
fn struct_eq_binary() !string {
	bin := os.join_path(struct_eq_dir, 'main' + $if windows { '.exe' } $else { '' })
	if os.is_file(bin) {
		return bin
	}
	os.mkdir_all(struct_eq_dir)!
	src := os.join_path(struct_eq_dir, 'main.v')
	os.write_file(src, struct_eq_source)!
	compile := os.exec([@VEXE, '-nocache', '-b', 'c', '-o', bin, src])
	assert compile.exit_code == 0, compile.output
	assert os.is_file(bin), compile.output
	return bin
}

// struct_eq_c_function returns the body of a generated helper, skipping its prototype.
fn struct_eq_c_function(source string, name string) string {
	mut pos := 0
	for {
		start := source.index_after('bool ${name}(', pos) or { return '' }
		line_end := source.index_after('\n', start) or { return '' }
		if source[start..line_end].trim_space().ends_with('{') {
			end := source.index_after('\n}\n', line_end) or { return '' }
			return source[line_end..end]
		}
		pos = line_end
	}
	return ''
}

fn test_struct_equality_compares_nested_aggregates_through_helpers() {
	bin := struct_eq_binary()!
	c := os.read_file(bin + '.c')!
	tree := struct_eq_c_function(c, '__v_struct_eq_Tree__v_program')
	branch := struct_eq_c_function(c, '__v_struct_eq_Branch__v_program')
	leaf := struct_eq_c_function(c, '__v_struct_eq_Leaf__v_program')
	assert tree.len > 0, 'missing Tree helper'
	assert branch.len > 0, 'missing Branch helper'
	assert leaf.len > 0, 'missing Leaf helper'
	// Helpers take both structs by reference instead of copying them.
	assert c.contains('bool __v_struct_eq_Tree__v_program(main__Tree* __struct_eq_a, main__Tree* __struct_eq_b)')
	// Each helper compares its own fields and calls the helper of a nested struct
	// instead of expanding the nested fields again.
	assert tree.contains('__v_struct_eq_Branch__v_program(')
	assert !tree.contains('values') && !tree.contains('tags')
	assert branch.contains('__v_struct_eq_Leaf__v_program(')
	assert !branch.contains('values')
	assert leaf.contains('values')
	// A flat struct stays inline, and a struct compared only in an unused
	// function gets no helper.
	assert !c.contains('__v_struct_eq_Point')
	assert !c.contains('__v_struct_eq_NeverCompared')
}

fn test_struct_equality_through_helpers_keeps_deep_semantics() {
	bin := struct_eq_binary()!
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	// Different `right` pointers to equal leaves compare equal by value.
	assert run.output.trim_space().split_into_lines() == ['true', 'true', 'true', 'true', '0',
		'true', 'false', 'false']
}

// A call that returns scalars cannot return the address it was given, however many
// scalars, and whether or not they come in an Option: `n, err := read(mut &buf)` followed
// by `return n, err` leaves `buf` on the stack. One that returns a pointer among them
// still moves it, and so does one that returns a Result, whose error may keep the
// address; `mut &buf` is then the pointer the local is stored as. The Result
// producers retain it in an error branch so storage-borrow analysis cannot prove
// that their arguments never escape.
fn test_mut_address_arg_keeps_scalar_result_locals_on_the_stack() {
	root := os.join_path(os.vtmp_dir(), 'v_mut_address_arg_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_path := os.join_path(root, 'main.v')
	source := 'module main

struct Entry {
mut:
	ino  u64
	name [16]u8
}

struct EntryError {
	Error
	entry &Entry
}

fn fill(mut e Entry) (u64, u64) {
	e.ino = 7
	return 0, 0
}

fn fill_result(mut e Entry) !u64 {
	if e.ino == 42 {
		return EntryError{entry: unsafe { e }}
	}
	e.ino = 11
	return 1
}

fn fill_option(mut e Entry) ?u64 {
	e.ino = 13
	return 2
}

fn fill_option_pair(mut e Entry) ?(u64, u64) {
	e.ino = 19
	return 5, 6
}

fn fill_result_pair(mut e Entry) !(u64, u64) {
	if e.ino == 42 {
		return EntryError{entry: unsafe { e }}
	}
	e.ino = 17
	return 3, 4
}

fn fill_and_keep(mut e Entry) (u64, &Entry) {
	e.ino = 9
	return 0, unsafe { e }
}

fn scalars() (u64, u64) {
	mut on_stack := Entry{}
	ret, err := fill(mut &on_stack)
	if err != 0 {
		return ret, err
	}
	return on_stack.ino, 0
}

fn forwarded() (u64, u64) {
	mut forwarded_on_stack := Entry{}
	return fill(mut &forwarded_on_stack)
}

fn result() !u64 {
	mut result_on_heap := Entry{}
	n := fill_result(mut &result_on_heap)!
	return n
}

fn forwarded_result() !u64 {
	mut forwarded_result_on_heap := Entry{}
	return fill_result(mut &forwarded_result_on_heap)
}

fn option() ?u64 {
	mut option_on_stack := Entry{}
	n := fill_option(mut &option_on_stack) or { return none }
	return n
}

fn forwarded_option() ?u64 {
	mut forwarded_option_on_stack := Entry{}
	return fill_option(mut &forwarded_option_on_stack)
}

fn option_pair() ?(u64, u64) {
	mut option_pair_on_stack := Entry{}
	a, b := fill_option_pair(mut &option_pair_on_stack)?
	return a, b
}

fn result_pair() !(u64, u64) {
	mut pair_on_heap := Entry{}
	a, b := fill_result_pair(mut &pair_on_heap)!
	return a, b
}

fn pointer() (u64, &Entry) {
	mut on_heap := Entry{}
	ret, kept := fill_and_keep(mut &on_heap)
	return ret, kept
}

fn main() {
	a, _ := scalars()
	b, _ := forwarded()
	c := result() or { 0 }
	d := forwarded_result() or { 0 }
	e := option() or { 0 }
	f, _ := result_pair() or { 0, 0 }
	g := forwarded_option() or { 0 }
	h, _ := option_pair() or { u64(0), u64(0) }
	_, kept := pointer()
	println(a + b + c + d + e + f + g + h + kept.ino)
}
'
	os.write_file(main_path, source) or { panic(err) }
	out_path := os.join_path(root, 'out.c')
	result := os.exec([@VEXE, '-gc', 'none', '-nocache', '-warn-about-allocs', '-o', out_path,
		main_path])
	assert result.exit_code == 0, result.output
	moved := 'allocation (local moved to the heap: '
	escapes := 'its fixed array storage may escape)'
	// `Entry` holds a fixed array, so returning its pointer directly or inside
	// an error is reported as escaping fixed-array storage.
	on_heap := {
		'result_on_heap':           escapes
		'forwarded_result_on_heap': escapes
		'pair_on_heap':             escapes
		'on_heap':                  escapes
	}
	assert result.output.count(moved) == on_heap.len, result.output
	for name, reason in on_heap {
		line := source.all_before('mut ${name} := ').count('\n') + 1
		assert result.output.contains('main.v:${line}:6: warning: ${moved}${reason}'), '${name}\n${result.output}'
	}
	c_code := os.read_file(out_path) or { panic(err) }
	assert c_code.contains('main__Entry on_stack = '), 'on_stack was moved to the heap'
	assert c_code.contains('fill(&on_stack)')
	assert c_code.contains('main__Entry forwarded_on_stack = '), 'forwarded_on_stack was moved to the heap'
	assert c_code.contains('fill(&forwarded_on_stack)')
	for name in ['option_on_stack', 'forwarded_option_on_stack', 'option_pair_on_stack'] {
		assert c_code.contains('main__Entry ${name} = '), '${name} was moved to the heap'
		assert c_code.contains('(&${name})'), '${name} is not passed by its address'
	}
	for name, _ in on_heap {
		assert c_code.contains('main__Entry* ${name} = '), '${name} was left on the stack'
		assert c_code.contains('(${name})'), '${name} is not passed as its storage'
		assert !c_code.contains('(&${name})'), '${name} is passed as the address of its storage'
	}
}

// A method promoted through the embedded fields of a generic `mut ctrl T`
// parameter is reached with an `&` on the embedded field. The parameter's C
// storage is a pointer (it is a `mut` parameter), but the V type of the ident is
// the value type, so the receiver used to be emitted as `ctrl.field` and the
// generated C did not compile. The shape needs the embedding chain to cross
// modules: the controller embeds an app struct that embeds a generic middleware
// struct declared in a third module.
fn test_generic_mut_param_promoted_method_through_embedded_fields() {
	dir := os.join_path(os.vtmp_dir(), 'v_generic_mut_param_receiver_${tempname.unique_token()}')
	os.mkdir(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.mkdir(os.join_path(dir, 'veblite'))!
	os.mkdir(os.join_path(dir, 'model'))!
	os.mkdir(os.join_path(dir, 'route'))!
	os.write_file(os.join_path(dir, 'v.mod'), 'Module{\n\tname: "mut_param_receiver"\n}\n') or {
		panic(err)
	}
	os.write_file(os.join_path(dir, 'veblite', 'mw.v'), "module veblite

pub struct Mw[T] {
mut:
	used int
}

pub struct Opts[T] {
pub:
	handler fn (mut ctx T) bool
}

pub fn (mut m Mw[T]) use(o Opts[T]) {
	if o.handler != unsafe { nil } {
		m.used++
		println('use')
	}
}
") or { panic(err) }
	os.write_file(os.join_path(dir, 'model', 'app.v'), 'module model

import veblite

pub struct Ctx {}

pub struct App {
	veblite.Mw[Ctx]
}
') or { panic(err) }
	os.write_file(os.join_path(dir, 'route', 'route.v'), 'module route

import model
import veblite

pub struct App {
	model.App
}

pub struct Api {
	model.App
}

fn (mut app App) common_middleware[T](mut ctrl T, mut ctx model.Ctx) {
	ctrl.use(veblite.Opts[model.Ctx]{
		handler: fn (mut ctx model.Ctx) bool {
			return true
		}
	})
}

pub fn (mut app App) register_routes[T](mut ctrl T, path string, mut ctx model.Ctx) {
	app.common_middleware[T](mut ctrl, mut ctx)
	(ctrl).use(veblite.Opts[model.Ctx]{
		handler: fn (mut ctx model.Ctx) bool {
			return true
		}
	})
}
') or { panic(err) }
	os.write_file(os.join_path(dir, 'main.v'), "module main

import model
import route

fn main() {
	mut app := &route.App{}
	mut ctx := model.Ctx{}
	app.register_routes[route.Api](mut &route.Api{}, '/api', mut ctx)
	println('ok')
}
") or { panic(err) }
	out := os.join_path(dir, 'mut_param_receiver')
	compile := os.exec([@VEXE, '-nocache', '-o', out, dir])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output
	run := os.exec([out])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'use\nuse\nok', run.output
}

fn test_mssql_sqllen_out_parameters_preserve_native_storage() ! {
	root := os.join_path(os.vtmp_dir(), 'mssql_sqllen_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	main_v := os.join_path(root, 'main.v')
	out_c := os.join_path(root, 'out.c')
	os.write_file(main_v, 'import db.mssql\n\nfn main() {\n\t_ = mssql.Connection{}\n}\n')!
	generated := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-no-skip-unused', '-o',
		out_c, main_v])
	assert generated.exit_code == 0, generated.output
	c_source := os.read_file(out_c)!
	mut row_call := ''
	mut attribute_call := ''
	for line in c_source.split_into_lines() {
		if line.contains('SQLRowCount(') && line.contains('hstmt') {
			assert row_call == '', line
			row_call = line.trim_space()
		}
		if line.contains('SQLColAttribute(') && line.contains('hstmt') {
			assert attribute_call == '', line
			attribute_call = line.trim_space()
		}
	}
	assert row_call != '', 'SQLRowCount call was not generated'
	assert attribute_call != '', 'SQLColAttribute call was not generated'

	// Run the actual generated call statements against a native pointer-sized
	// writer. This needs neither ODBC headers/libraries nor a database server.
	// The high bits detect a 32-bit temporary on 64-bit targets; the surrounding
	// canaries also check that the native writes stay inside their output slots.
	row_probe := row_call.replace('h.hstmt', '(SQLHSTMT)0').replace('i16 retcode',
		'SQLRETURN retcode')
	attribute_probe := attribute_call.replace('h->hstmt', '(SQLHSTMT)0')
	header := '#include <stdint.h>
#include <stddef.h>
typedef intptr_t SQLLEN;
typedef void *SQLHSTMT;
typedef void *SQLPOINTER;
typedef int16_t SQLRETURN;
typedef int16_t SQLSMALLINT;
typedef uint16_t SQLUSMALLINT;
#define SQL_DESC_LENGTH 1003

static SQLLEN sqllen_probe_value(void) {
    return (SQLLEN)UINT64_C(0x1122334455667788);
}
static SQLRETURN SQLRowCount(SQLHSTMT statement, SQLLEN *value) {
    *value = sqllen_probe_value();
    return 0;
}
static SQLRETURN SQLColAttribute(SQLHSTMT statement, SQLUSMALLINT column,
    SQLUSMALLINT field, SQLPOINTER text, SQLSMALLINT text_size,
    SQLSMALLINT *text_length, SQLLEN *value) {
    *value = sqllen_probe_value();
    return 0;
}
static int mssql_sqllen_probe(void) {
    struct slot { uintptr_t before; SQLLEN value; uintptr_t after; };
    struct slot rows = { 0x13572468, 0, 0x24681357 };
    struct slot length = { 0x13572468, 0, 0x24681357 };
    SQLUSMALLINT i_col = 1;
    #define count_ret rows.value
    #define size_ret length.value
    ${row_probe}
    if (retcode != 0 || rows.value != sqllen_probe_value()
        || rows.before != 0x13572468 || rows.after != 0x24681357) return 1;
    ${attribute_probe}
    if (retcode != 0 || length.value != sqllen_probe_value()
        || length.before != 0x13572468 || length.after != 0x24681357) return 2;
    #undef count_ret
    #undef size_ret
    return 0;
}
'
	os.write_file(os.join_path(root, 'native.h'), header)!
	probe := os.join_path(root, 'probe.c.v')
	os.write_file(probe, '#include "@DIR/native.h"\nfn C.mssql_sqllen_probe() i32\nfn main() { assert C.mssql_sqllen_probe() == 0 }\n')!
	result := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-cc', @CCOMPILER, 'run', probe])
	assert result.exit_code == 0, result.output
	assert !row_call.contains('_cabi_out_val'), row_call
	assert !attribute_call.contains('_cabi_out_val'), attribute_call
}

fn test_orm_inline_insert_requires_a_variable() {
	root := os.join_path(os.vtmp_dir(), 'orm_inline_insert_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'into'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'orm_inline_insert' }\n")!
	os.write_file(os.join_path(root, 'into', 'product.v'), 'module into
pub struct Product {
 pub:
 id int @[primary; sql: serial]
 name string
}
')!
	os.write_file(os.join_path(root, 'main.v'), 'import imported_case

fn main() {
	insert_local()!
	imported_case.insert_imported()!
}
')!
	fixtures := {
		'local_insert.v':                  "import db.sqlite
struct Product {
	id int @[primary; sql: serial]
	name string
}
fn insert_local() ! {
	mut db := sqlite.connect(':memory:')!
	sql db { create table Product }!
	sql db { insert Product{name: 'b'} into Product }!
}
"
		'imported_case/imported_insert.v': "module imported_case

import db.sqlite
import into
pub fn insert_imported() ! {
	mut db := sqlite.connect(':memory:')!
	sql db { create table into.Product }!
	sql db { insert into.Product{name: 'b'} into into.Product }!
}
"
	}
	for name, source in fixtures {
		path := os.join_path(root, name)
		os.mkdir_all(os.dir(path))!
		os.write_file(path, source)!
	}

	mut flags := [][]string{}
	mut jobs := []thread os.Result{}
	for i, mode in [[]string{}, ['-no-parallel']] {
		for output in [['-check'], ['-o', os.join_path(root, 'main_${i}.c')]] {
			args := [...mode, ...output]
			flags << args
			jobs << spawn os.exec([@VEXE, '-nocache', '-nocolor', ...args, root])
		}
	}
	// Finish all diagnostic checks before rewriting the fixtures for the valid insert.
	results := jobs.wait()
	for i, result in results {
		assert result.exit_code != 0, result.output
		diagnostics := result.output.split_into_lines().filter(it.contains(': error: ORM insert requires a variable'))
		for name, _ in fixtures {
			filename := os.file_name(name)
			assert diagnostics.any(it.contains('${filename}:')), '${name}, flags=${flags[i]}: ${result.output}'
		}
	}

	for name, product_type in {
		'local_insert.v':                  'Product'
		'imported_case/imported_insert.v': 'into.Product'
	} {
		inline_insert := "sql db { insert ${product_type}{name: 'b'} into ${product_type} }!"
		variable_insert := "product := ${product_type}{name: 'b'}
	sql db { insert product into ${product_type} }!
	rows := sql db { select from ${product_type} }!
	assert rows.len == 1
	assert rows[0].name == 'b'"
		os.write_file(os.join_path(root, name), fixtures[name].replace_once(inline_insert,
			variable_insert))!
	}
	result := os.exec([@VEXE, '-nocache', '-gc', 'none', 'run', root])
	assert result.exit_code == 0, result.output
}

fn test_c_backend_only_runs_generic_and_c_backend_test_files() {
	assert pref.is_test_file_for_backend('/tmp/basic_test.v', 'c')
	assert pref.is_test_file_for_backend('/tmp/basic_test.c.v', 'c')
	assert !pref.is_test_file_for_backend('/tmp/basic_test.js.v', 'c')
	assert pref.is_test_file_for_backend('/tmp/basic_test.arm64.v', 'c')
	assert pref.is_test_file_for_backend('/tmp/basic_test.amd64.v', 'c')
	assert !pref.is_test_file_for_backend('/tmp/basic_test.arm64.v', 'wasm')
	assert !pref.is_test_file_for_backend('/tmp/basic_test.amd64.v', 'native')
}

fn test_c_flag_target_filter_keeps_host_linux_and_drops_wasm() {
	$if !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_c_flag_target_filter_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'v_c_flag_target_filter_input.v')
	os.write_file(src,
		"#flag linux -ldl\n#flag termux -L/data/data/com.termux/files/usr/lib -liconv\n#flag qnx qnx_should_not_leak\n#flag haiku haiku_should_not_leak\n#flag serenity serenity_should_not_leak\n#flag vinix vinix_should_not_leak\n#flag wasm32_emscripten --embed-file @VEXEROOT/README.md@/README.md\nfn main() {\n\tprintln('flag-filter-ok')\n}\n") or {
		panic(err)
	}
	bin := os.join_path(root, 'v_c_flag_target_filter_input')
	compile := os.exec([@VEXE, '-showcc', '${src}', '-b', 'c', '-o', bin])
	assert compile.exit_code == 0, compile.output
	assert compile.output.contains('-ldl'), compile.output
	assert !compile.output.contains('termux'), compile.output
	assert !compile.output.contains('/data/data/com.termux'), compile.output
	assert !compile.output.contains('qnx_should_not_leak'), compile.output
	assert !compile.output.contains('haiku_should_not_leak'), compile.output
	assert !compile.output.contains('serenity_should_not_leak'), compile.output
	assert !compile.output.contains('vinix_should_not_leak'), compile.output
	assert !compile.output.contains('wasm32_emscripten'), compile.output
	assert !compile.output.contains('--embed-file'), compile.output

	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'flag-filter-ok'
}

fn test_c_flag_target_filter_drops_termux_off_termux() {
	$if termux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_c_flag_termux_filter_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'v_c_flag_termux_filter_input.v')
	os.write_file(src,
		"#flag termux termux_should_not_leak_to_linker\nfn main() {\n\tprintln('termux-filter-ok')\n}\n") or {
		panic(err)
	}
	bin := os.join_path(root, 'v_c_flag_termux_filter_input')
	compile := os.exec([@VEXE, '-showcc', '${src}', '-b', 'c', '-o', bin])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('termux_should_not_leak_to_linker'), compile.output

	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'termux-filter-ok'
}

fn test_objective_c_flags_are_applied_to_standalone_build() {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_objective_c_flag_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'v_objective_c_flag_input.v')
	os.write_file(src,
		"#flag darwin -fobjc-arc\n#flag darwin -lobjc\n#include <objc/message.h>\ntype Msg = fn (voidptr, voidptr) voidptr\nfn C.objc_msgSend(obj voidptr, sel voidptr) voidptr\nfn main() {\n\t_ := unsafe { Msg(C.objc_msgSend) }\n\tprintln('objc-flag-ok')\n}\n") or {
		panic(err)
	}
	bin := os.join_path(root, 'v_objective_c_flag_input')
	compile := os.exec([@VEXE, '-no-memory-limit', '-showcc', '-b', 'c', '-o', bin, '${src}'])
	assert compile.exit_code == 0, compile.output
	cc_lines := compile.output.split_into_lines().filter(it.starts_with('  > ') && !it.starts_with('  > mv '))
	assert cc_lines.len == 1, compile.output
	cc_line := cc_lines[0]
	assert cc_line.contains('-fobjc-arc'), cc_line
	assert cc_line.contains('-x objective-c'), cc_line
	assert !compile.output.contains('C dylib cache'), compile.output

	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'objc-flag-ok'
}

fn test_direct_objective_c_source_flag_skips_tcc() {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_direct_objective_c_source_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'shim.m'), '@interface V3DirectObjectiveC
+ (int)answer;
@end
@implementation V3DirectObjectiveC
+ (int)answer { return 69; }
@end
int v_direct_objective_c_answer(void) { return [V3DirectObjectiveC answer]; }
') or {
		panic(err)
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main

#flag @DIR/shim.m
#flag darwin -lobjc

fn C.v_direct_objective_c_answer() int

fn main() {
	println(C.v_direct_objective_c_answer())
}
') or {
		panic(err)
	}
	output := os.join_path(root, 'direct_objective_c_source')
	compile := os.exec([@VEXE, '-nocache', '-o', output, source])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('tcc.exe'), compile.output
	run := os.exec([output])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '69'
}

fn test_bootstrap_preserves_the_legacy_x64_skip_define() {
	root := os.join_path(os.vtmp_dir(), 'bootstrap_backend_skips_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	// Older source snapshots guard their SSA references with skip_x64.
	os.write_file(source, r'fn main() {
	$if !skip_x64 ? {
		$if skip_ssa ? {
			$compile_error("legacy x64 dispatch still references disabled SSA")
		}
	}
	$if skip_x64 ? {
		$if !skip_amd64 ? {
			$compile_error("AMD64 skip aliases disagree")
		}
	}
	$if skip_amd64 ? {
		$if !skip_x64 ? {
			$compile_error("AMD64 skip aliases disagree")
		}
	}
}
')!
	for flags in [
		[]string{},
		['-compile-backend', 'amd64'],
		['-compile-backend', 'x64'],
		['-all-backends'],
	] {
		result := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-check', ...flags, source], root, {
			'VFLAGS': ''
		})
		assert result.exit_code == 0, '${flags}: ${result.output}'
	}
}

// first_fastc_build compiles `source` to C with `compiler`, and then for FastC: the first use
// of an optional backend.
fn first_fastc_build(compiler string, root string, source string, fastc_output string, cache string, environment map[string]string, target_environment map[string]string) os.Result {
	// C compilation must not create an optional compiler at all.
	c_output := os.join_path(root, 'default.c')
	c_build := cmdexec.run_in_merged_with_env(compiler, ['-nocache', '-o', c_output, source], root, environment)
	assert c_build.exit_code == 0, c_build.output
	$if windows {
		// The setup created only the empty temporary work folder.
		assert os.ls(cache) or { panic(err) } == ['tmp'], c_build.output
	} $else {
		assert !os.exists(cache), c_build.output
	}
	mut merged := environment.clone()
	for name, value in target_environment {
		merged[name] = value
	}
	return cmdexec.run_in_merged_with_env(compiler, ['-b', 'fastc', '-o', fastc_output, source], root, merged)
}

fn test_c_only_compiler_builds_and_reuses_full_backend_compiler() {
	root := os.join_path(os.vtmp_dir(), 'c_only_dispatch_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println(42) }\n')!
	mut cache := os.join_path(root, 'tools')
	$if windows {
		// Elevated Windows runners can create child folders owned by Administrators.
		// The tool cache rightly rejects those. Create an isolated, user-owned root
		// with the same ACL preparation that the Windows CI jobs use.
		configured := os.getenv('VTOOLS_CACHE_DIR')
		mut cache_parent := root
		if configured != '' {
			cache_parent = os.dir(configured)
		}
		env_file := os.join_path(root, 'private-cache-env.txt')
		os.write_file(env_file, '')!
		cache_script := os.join_path(@VMODROOT, '.github', 'workflows', 'setup_windows_tool_cache.ps1')
		mut cache_args := ['-NoProfile', '-NonInteractive', '-File', cache_script]
		cache_args << '-CacheParent'
		cache_args << cache_parent
		setup_env := {
			'GITHUB_ENV': env_file
		}
		setup := cmdexec.run_in_merged_with_env('pwsh', cache_args, root, setup_env)
		assert setup.exit_code == 0, setup.output
		assignments := os.read_file(env_file)!
		paths := assignments.split_into_lines().filter(it.starts_with('VTOOLS_CACHE_DIR='))
		assert paths.len == 1, setup.output
		cache = paths[0].all_after('VTOOLS_CACHE_DIR=')
		assert os.is_dir(cache), setup.output
		// The cache must survive until the assertions after this Windows-only scope.
		defer(fn) {
			os.rmdir_all(cache) or {}
		}
	}
	mut environment := {
		'VFLAGS':               ''
		'CFLAGS':               ''
		'LDFLAGS':              ''
		'VTOOLS_CACHE_DIR':     cache
		'VTOOLS_NO_CACHE':      ''
		'VTOOLS_CACHE_VERBOSE': '1'
	}
	// Forwarding VFLAGS and CLI flags must select the last backend exactly once.
	// The requested C output needs no C compilation or linking. These flags
	// fail if the launcher applies them to the host compiler helper instead.
	target_header := os.join_path(root, 'target-only.h')
	os.write_file(target_header, '#error target flags reached the host compiler\n')!
	target_cflags := '-include ${os.quoted_path(target_header)}'
	target_ldflags := os.quoted_path(os.join_path(root, 'target-only.o'))
	target_environment := {
		'VFLAGS':  '-b wasm'
		'CFLAGS':  target_cflags
		'LDFLAGS': target_ldflags
	}
	fastc_output := os.join_path(root, 'fastc.c')
	// The compiler under test is a C-only one, as `v self` builds it, unless someone built it
	// with the optional backends: then it does not build the full compiler for FastC, and the
	// test builds a C-only one, which takes longer.
	mut compiler := @VEXE
	mut first := first_fastc_build(compiler, root, source, fastc_output, cache, environment, target_environment)
	if !first.output.contains('recompiling `v3_full`') {
		compiler = os.join_path(root, 'v_c_only' + $if windows { '.exe' } $else { '' })
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-gc', 'none', '-prealloc',
			'-o', compiler, os.join_path(@VMODROOT, 'cmd', 'v')], root, environment)
		assert build.exit_code == 0, build.output
		first = first_fastc_build(compiler, root, source, fastc_output, cache, environment, target_environment)
	}
	for name, value in target_environment {
		environment[name] = value
	}
	assert first.exit_code == 0, first.output
	assert os.is_file(fastc_output), first.output
	assert first.output.contains('recompiling `v3_full`'), first.output
	environment['CFLAGS'] = '${target_cflags} -DV_TARGET_TEST=1'
	environment['LDFLAGS'] = ''
	second := cmdexec.run_in_merged_with_env(compiler, ['-b', 'fastc', '-o', fastc_output, source], root, environment)
	assert second.exit_code == 0, second.output
	assert !second.output.contains('recompiling `v3_full`'), second.output
	environment['CFLAGS'] = ''
	// The cached compiler includes other backends as well.
	wasm_source := os.join_path(root, 'empty.v')
	os.write_file(wasm_source, 'fn main() {}\n')!
	wasm_output := os.join_path(root, 'empty.wasm')
	wasm := cmdexec.run_in_merged_with_env(compiler, ['-b', 'wasm', '-o', wasm_output, wasm_source], root, environment)
	assert wasm.exit_code == 0, wasm.output
	assert !wasm.output.contains('recompiling `v3_full`'), wasm.output
	assert os.read_bytes(wasm_output)![..4] == [u8(0), `a`, `s`, `m`]
	// Native compilation must run through the same full compiler.
	$if macos && arm64 {
		native := cmdexec.run_in_merged_with_env(compiler, ['-b', 'arm64', 'run', source], root, environment)
		assert native.exit_code == 0, native.output
		assert native.output.trim_space().split_into_lines().last() == '42', native.output
		assert !native.output.contains('recompiling `v3_full`'), native.output
	}
	// Disabling tool caching builds a disposable full compiler and cleans its stage.
	uncached_tmp := os.join_path(root, 'uncached')
	os.mkdir(uncached_tmp)!
	environment['VTMP'] = uncached_tmp
	environment['VTOOLS_NO_CACHE'] = '1'
	environment['CFLAGS'] = target_cflags
	environment['LDFLAGS'] = target_ldflags
	uncached := cmdexec.run_in_merged_with_env(compiler, ['-b', 'fastc', '-o', fastc_output, source], root, environment)
	assert uncached.exit_code == 0, uncached.output
	assert uncached.output.contains('building `v3_full`'), uncached.output
	assert os.ls(uncached_tmp)!.filter(it.starts_with('.v-toolcache-stage-')) == []
}
