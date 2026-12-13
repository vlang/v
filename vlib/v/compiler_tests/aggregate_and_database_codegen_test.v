import os
import strings
import v.tempname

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
	src := os.join_path(root, 'main.v')
	c_file := os.join_path(root, 'main.c')
	mut sizes := []int{}
	for depth in [3, 5] {
		os.write_file(src, interface_eq_source(depth))!
		compile := os.exec([@VEXE, '-nocache', '-o', c_file, src])
		assert compile.exit_code == 0, compile.output
		c := os.read_file(c_file)!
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

const struct_eq_vexe = @VEXE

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

fn struct_eq_paths() (string, string, string) {
	dir := os.join_path(os.vtmp_dir(), 'struct_eq_helper_codegen_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	return os.join_path(dir, 'main.v'), os.join_path(dir, 'main.c'), os.join_path(dir, 'main')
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
	src, c_file, _ := struct_eq_paths()
	os.write_file(src, struct_eq_source) or { panic(err) }
	compile := os.exec([struct_eq_vexe, '-nocache', '-o', c_file, src])
	assert compile.exit_code == 0, compile.output
	c := os.read_file(c_file) or { panic(err) }
	tree := struct_eq_c_function(c, '__v3_struct_eq_Tree__v3_program')
	branch := struct_eq_c_function(c, '__v3_struct_eq_Branch__v3_program')
	leaf := struct_eq_c_function(c, '__v3_struct_eq_Leaf__v3_program')
	assert tree.len > 0, 'missing Tree helper'
	assert branch.len > 0, 'missing Branch helper'
	assert leaf.len > 0, 'missing Leaf helper'
	// Helpers take both structs by reference instead of copying them.
	assert c.contains('bool __v3_struct_eq_Tree__v3_program(main__Tree* __struct_eq_a, main__Tree* __struct_eq_b)')
	// Each helper compares its own fields and calls the helper of a nested struct
	// instead of expanding the nested fields again.
	assert tree.contains('__v3_struct_eq_Branch__v3_program(')
	assert !tree.contains('values') && !tree.contains('tags')
	assert branch.contains('__v3_struct_eq_Leaf__v3_program(')
	assert !branch.contains('values')
	assert leaf.contains('values')
	// A flat struct stays inline, and a struct compared only in an unused
	// function gets no helper.
	assert !c.contains('__v3_struct_eq_Point')
	assert !c.contains('__v3_struct_eq_NeverCompared')
}

fn test_struct_equality_through_helpers_keeps_deep_semantics() {
	src, _, bin := struct_eq_paths()
	os.write_file(src, struct_eq_source) or { panic(err) }
	compile := os.exec([struct_eq_vexe, '-nocache', '-o', bin, src])
	assert compile.exit_code == 0, compile.output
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
	root := os.join_path(os.vtmp_dir(), 'v3_mut_address_arg_${os.getpid()}')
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
	dir := os.join_path(os.vtmp_dir(), 'v3_generic_mut_param_receiver_${tempname.unique_token()}')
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

	for mode in [[]string{}, ['-no-parallel']] {
		for output in [['-check'], ['-o', os.join_path(root, 'main.c')]] {
			result := os.exec([@VEXE, '-nocache', '-nocolor', ...mode, ...output, root])
			assert result.exit_code != 0, result.output
			diagnostics := result.output.split_into_lines().filter(it.contains(': error: ORM insert requires a variable'))
			for name, _ in fixtures {
				filename := os.file_name(name)
				assert diagnostics.any(it.contains('${filename}:')), '${name}, flags=${mode} ${output}: ${result.output}'
			}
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
