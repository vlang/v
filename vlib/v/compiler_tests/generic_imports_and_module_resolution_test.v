import arrays.parallel
import os
import v.tempname

fn test_generic_struct_literal_with_qualified_type_argument() {
	root := os.join_path(os.vtmp_dir(), 'v_generic_struct_literal_qualified_type_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'record')) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'record', 'record.v'), 'module record

pub struct Collection {}
') or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), 'module main

import record

struct List[T] {
	items []T
}

fn collection_list() !List[record.Collection] {
	return List[record.Collection]{}
}

fn main() {
	list := collection_list()!
	assert list.items.len == 0
}
') or { panic(err) }
	result := os.exec([@VEXE, '-nocache', 'run', root])
	assert result.exit_code == 0, result.output
}

fn test_selective_import_generic_argument_resolution() {
	dir := os.join_path(os.vtmp_dir(), 'v_selective_generic_args_${tempname.unique_token()}')
	os.mkdir(dir)!
	defer { os.rmdir_all(dir) or {} }
	files := {
		// A generic call resolves its type arguments in the file that writes the call.
		// In route.v, the selectively imported iam.Token wins over json2.Token. In
		// generic_args.v, bbb.Token wins over aaa.Token in both Token{} and take[Token].
		// Resolving the homonym during rewriting used to select an undefined
		// specialization (vlang/v#28489).
		'generic_args.v':    "module main

import aaa
import bbb { Token }
import route

fn case_generic_args() {
	assert route.bump_token() == 1
	mut t := Token{}
	bbb.take[Token](mut t)
	_ := aaa.Token{}
	println('ok')
}
"
		// Import aliases decide which enum an `<Enum>__autostr` call belongs to as well.
		// `import toml.token` names that module `toml.token` once the program also
		// declares a module called `token`, and the writing file still spells the enum
		// `token.Kind`. The helper lookup used to fall back to the bare `Kind` and emit
		// `Kind__autostr(...)`, which cgen never defines, so formatting `[]token.Kind`
		// failed the C compilation with `incompatible type for argument 2 of
		// 'string__plus'` (the veb/orm RuoQi build hit this through vlib's toml parser).
		'enum_autostr.v':    "module main

import toml
import token

fn case_enum_autostr() {
	toml.parse_text('a = 1') or { panic(err) }
	t := token.Token{
		id: 7
	}
	println(t.id)
}
"
		// The reverse case: an enum type that the checker already resolved keeps its module. With
		// `import a as real_a` and `import b as a`, `real_a.make()` returns `a.Kind`, which must
		// be formatted by module a's helper even though this file spells module b as `a`. A
		// parameter declared as `[]a.Kind` in the same file still means module b's enum.
		'enum_alias.v':      "module main

import a as real_a
import b as a

fn format_declared(kinds []a.Kind) string {
	return '\${kinds}'
}

fn case_enum_alias() {
	value := real_a.make()
	other := a.Kind.from_b
	println('\${value.str()} \${value} \${[value]} \${other} \${format_declared([other])}')
}
"
		// A generic sum spelled with a selectively imported argument (`maybe.Maybe[Token]` with
		// `import sum_arg.iam { Token }` next to another imported `Token`) is one specialization,
		// `maybe.Maybe[sum_arg.iam.Token]`, in parameter types, casts and variant literals alike.
		'sum_arg.v':         'module main

import other
import sum_arg.iam { Token }
import maybe

fn get(m maybe.Maybe[Token]) int {
	return match m {
		maybe.Some[Token] { m.value.id }
		maybe.None { -1 }
	}
}

fn case_sum_arg() {
	m := maybe.Maybe[Token](maybe.Some[Token]{
		value: Token{
			id: 7
		}
	})
	println(get(m))
	println(get(maybe.Maybe[Token](maybe.None{})))
	_ := other.Token{}
}
'
		// A selective import can name a type alias (`type Alias = Real`). The literal
		// `Alias{}` and the type argument in `take_id[Alias]` then mean `iam.Real`, not a
		// same-named struct in another imported module.
		'struct_alias.v':    'module main

import aaa
import iam { Alias }

fn take_id[T](value T) {
	println(value.id)
}

fn case_struct_alias() {
	value := Alias{
		id: 5
	}
	println(value.id)
	take_id[Alias](value)
	_ := aaa.Alias{}
}
'
		'route.v':           'module route

import json2
import iam { Token }

pub fn bump_ctrl[T](mut ctrl T) {
	ctrl.bump()
}

pub fn bump_token() int {
	mut t := Token{}
	bump_ctrl[Token](mut t)
	return t.id
}
'
		'v.mod':             'Module { name: "selective_import_generic_args" }
'
		'aaa/a.v':           'module aaa

pub struct Token {
pub mut:
	lit  []u8
	kind int = 3
}
'
		'bbb/b.v':           'module bbb

pub struct Token {
pub mut:
	id int
}

pub fn take[T](mut ctrl T) {
	println(T.name)
}
'
		'iam/token.v':       'module iam

pub struct Token {
pub mut:
	id int
}

pub fn (mut t Token) bump() {
	t.id++
}
'
		'json2/token.v':     'module json2

pub struct Token {
	kind int
}
'
		'token/token.v':     'module token

pub struct Token {
pub mut:
	id int
}
'
		'a/a.v':             'module a

pub enum Kind {
	from_a
}

pub fn make() Kind {
	return .from_a
}
'
		'b/b.v':             'module b

pub enum Kind {
	from_b
}
'
		'sum_arg/iam/iam.v': 'module iam

pub struct Token {
pub:
	id int
}
'
		'maybe/maybe.v':     'module maybe

pub struct None {}

pub struct Some[T] {
pub:
	value T
}

pub type Maybe[T] = None | Some[T]
'
		'other/other.v':     'module other

pub struct Token {
pub:
	kind string
	lit  []u8
}
'
		'aaa/alias.v':       'module aaa

pub struct Alias {
pub:
	name string
}
'
		'iam/alias.v':       'module iam

pub struct Real {
pub mut:
	id int
}

pub type Alias = Real
'
		'main.v':            "module main

fn main() {
	match arguments()[1] {
		'generic_args' { case_generic_args() }
		'enum_autostr' { case_enum_autostr() }
		'enum_alias' { case_enum_alias() }
		'sum_arg' { case_sum_arg() }
		'struct_alias' { case_struct_alias() }
		else { panic('unknown fixture') }
	}
}
"
	}
	for relative, source in files {
		path := os.join_path(dir, relative)
		os.mkdir_all(os.dir(path))!
		os.write_file(path, source)!
	}
	out := os.join_path(dir, 'app')
	compile := os.exec([@VEXE, '-nocache', '-o', out, dir])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output
	for name, expected in {
		'generic_args': 'bbb.Token\nok'
		'enum_autostr': '7'
		'enum_alias':   'from_a from_a [from_a] from_b [from_b]'
		'sum_arg':      '7\n-1'
		'struct_alias': '5\n5'
	} {
		run := os.exec([out, name])
		assert run.exit_code == 0, '${name}: ${run.output}'
		assert run.output.trim_space() == expected, '${name}: ${run.output}'
	}
}

// This fixture has its own build because its imported T can collide with generic types in TOML.
//
// A generic parameter is lexical: inside `fn outer[T]`, the `T` in
// `inner[T](...)` is the parameter even when the file that writes the call also
// does `import pkg { T }`. The checker resolves the parameter first, so the
// transform must not rewrite the argument through the file's selective imports:
// that used to request a specialization of `inner` for `pkg.T` and fail the C
// compilation on the generic addition.
//
// A captured generic function value (`f := add[T]`) must also substitute the
// caller's type. That path uses a separate generic callee so neither case can
// supply the other's specialization.
fn test_generic_parameter_wins_over_same_named_selective_import() {
	dir := os.join_path(os.vtmp_dir(), 'v_generic_param_shadow_${tempname.unique_token()}')
	os.mkdir(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	os.mkdir_all(os.join_path(dir, 'pkg')) or { panic(err) }
	os.write_file(os.join_path(dir, 'v.mod'), 'Module{\n\tname: "generic_param_shadow"\n}\n') or {
		panic(err)
	}
	os.write_file(os.join_path(dir, 'pkg', 't.v'), 'module pkg

pub struct T {
pub mut:
	id int
}
') or { panic(err) }
	os.write_file(os.join_path(dir, 'main.v'), 'module main

import pkg { T }

fn inner[X](a X, b X) X {
	return a + b
}

fn outer[T](a T, b T) T {
	return inner[T](a, b)
}

fn add[X](a X, b X) X {
	return a + b
}

fn outer_fn_value[T](a T, b T) T {
	f := add[T]
	return f(a, b)
}

fn main() {
	println(outer[int](2, 3))
	println(outer_fn_value[int](4, 5))
}
') or { panic(err) }
	out := os.join_path(dir, 'app')
	compile := os.exec([@VEXE, '-nocache', '-o', '${out}', dir])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output
	run := os.exec([out])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '5\n9', run.output
}

fn test_each_unresolved_module_import_is_reported() {
	root := os.join_path(os.vtmp_dir(), 'v_missing_import_project_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	output := os.join_path(root, 'program')
	module_name := 'definitely_missing_v_review_module'
	empty_module_name := 'empty_target_v_review_module'
	empty_module_dir := os.join_path(root, empty_module_name)
	os.mkdir_all(empty_module_dir) or { panic(err) }
	os.write_file(os.join_path(empty_module_dir, 'only_d_v_review_never.v'),
		'module ${empty_module_name}\n') or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), 'module main

import ${module_name}
import ${empty_module_name}

fn main() {}
') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'second.v'), 'module main

import ${module_name}
import ${empty_module_name}

fn helper() {}
') or {
		panic(err)
	}

	results := parallel.amap(['-no-parallel', '-building-v'], fn [root, output] (flag string) os.Result {
		return os.exec([@VEXE, '-nocache', flag, '-o', output + flag, root])
	}, workers: 2)
	for result in results {
		assert result.exit_code != 0, result.output
		for unresolved in [module_name, empty_module_name] {
			message := 'cannot import module "${unresolved}" (not found)'
			assert result.output.count(message) == 2, result.output
		}
		assert result.output.contains('main.v'), result.output
		assert result.output.contains('second.v'), result.output
	}
}

// The virtual `modules/` directory is no longer searched, so an import that it
// would have satisfied has to report the move instead of a bare "not found".
// The command has to be runnable as printed, and it may only be printed when the
// directory really holds a module this build could have used.
fn test_removed_modules_directory_reports_the_move_it_needs() {
	root := os.join_path(os.vtmp_dir(), 'v_modules_layout_project_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	hint := 'the virtual `modules/` directory is no longer searched for modules.'

	// A plain import moves the module directory itself. The project directory
	// holds a space, so the printed command is only runnable when it is quoted.
	plain_root := os.join_path(root, 'plain project')
	write_modules_layout_module(plain_root, os.join_path('modules', 'helper'), 'helper')
	write_modules_layout_main(plain_root, 'helper')

	// A source file buried in the project does not reach the directory either:
	// the walk up from it looks for the module's path under each level, not for a
	// `modules/` directory on the way, so the project reports the move as well.
	nested_root := os.join_path(root, 'nested')
	write_modules_layout_module(nested_root, os.join_path('modules', 'helper'), 'helper')
	os.write_file(os.join_path(nested_root, 'v.mod'), "Module { name: 'nested_app' }\n") or {
		panic(err)
	}
	write_modules_layout_main(os.join_path(nested_root, 'src'), 'helper')

	// A directory whose only source is disabled for this build is not a module
	// the move would recover, so it must not be advertised as one.
	disabled_root := os.join_path(root, 'disabled')
	disabled_dir := os.join_path(disabled_root, 'modules', 'disabled_helper')
	os.mkdir_all(disabled_dir) or { panic(err) }
	os.write_file(os.join_path(disabled_dir, 'helper_d_v_layout_never.v'), 'module disabled_helper\n') or {
		panic(err)
	}
	write_modules_layout_main(disabled_root, 'disabled_helper')

	// A `modules/` directory above the importer's own project belongs to whatever
	// lives there, not to the importer. Resolution would not have taken it, so the
	// hint may not tell anyone to move another project's source either.
	foreign_root := os.join_path(root, 'foreign')
	write_modules_layout_module(foreign_root, os.join_path('modules', 'stranger'), 'stranger')
	foreign_app := os.join_path(foreign_root, 'app')
	os.mkdir_all(foreign_app) or { panic(err) }
	os.write_file(os.join_path(foreign_app, 'v.mod'), "Module { name: 'foreign_app' }\n") or {
		panic(err)
	}
	write_modules_layout_main(foreign_app, 'stranger')

	projects := [plain_root, os.join_path(nested_root, 'src'), disabled_root, foreign_app]
	results := parallel.amap(projects, fn (project string) os.Result {
		return os.exec([@VEXE, '-nocache', '-o', os.join_path(project, 'program'),
			os.join_path(project, 'main.v')])
	}, workers: 4)

	plain := results[0]
	assert plain.exit_code != 0, plain.output
	assert plain.output.contains('cannot import module "helper" (not found)'), plain.output
	assert plain.output.contains(hint), plain.output
	plain_real := os.real_path(plain_root)
	plain_source := os.join_path(plain_real, 'modules', 'helper')
	plain_target := os.join_path(plain_real, 'helper')
	assert plain.output.contains(modules_layout_expected_move(plain_source, plain_target)), plain.output

	nested := results[1]
	assert nested.exit_code != 0, nested.output
	assert nested.output.contains('cannot import module "helper" (not found)'), nested.output
	assert nested.output.contains(hint), nested.output
	nested_real := os.real_path(nested_root)
	assert nested.output.contains(modules_layout_expected_move(os.join_path(nested_real,
		'modules', 'helper'), os.join_path(nested_real, 'helper'))), nested.output

	disabled := results[2]
	assert disabled.exit_code != 0, disabled.output
	assert disabled.output.contains('cannot import module "disabled_helper" (not found)'), disabled.output
	assert !disabled.output.contains(hint), disabled.output

	foreign := results[3]
	assert foreign.exit_code != 0, foreign.output
	assert foreign.output.contains('cannot import module "stranger" (not found)'), foreign.output
	assert !foreign.output.contains(hint), foreign.output
}

// The hint quotes the paths it prints and names the tool the host actually has,
// so the expectations here have to be built the same way.
fn modules_layout_expected_move(source string, target string) string {
	$if windows {
		return 'move ${os.quoted_path(source)} ${os.quoted_path(target)}'
	} $else {
		return 'mv ${os.quoted_path(source)} ${os.quoted_path(target)}'
	}
}

fn write_modules_layout_module(root string, relative string, name string) {
	dir := os.join_path(root, relative)
	os.mkdir_all(dir) or { panic(err) }
	os.write_file(os.join_path(dir, '${name}.v'), 'module ${name}\n') or { panic(err) }
}

fn write_modules_layout_main(root string, import_path string) {
	os.mkdir_all(root) or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), 'module main\n\nimport ${import_path}\n\nfn main() {}\n') or {
		panic(err)
	}
}

fn test_eager_import_resolution_matches_authoritative_resolution() {
	root := os.join_path(os.vtmp_dir(), 'v_eager_import_project_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	mut expected := map[string]string{}
	precedence_root := os.join_path(root, 'precedence')
	local_arrays_dir := os.join_path(precedence_root, 'arrays')
	os.mkdir_all(local_arrays_dir) or { panic(err) }
	os.write_file(os.join_path(local_arrays_dir, 'arrays.v'), "module arrays

pub fn eager_local_marker() string {
	return 'local arrays'
}
") or {
		panic(err)
	}
	os.write_file(os.join_path(precedence_root, 'main.v'), 'module main

import arrays

fn main() {
	println(arrays.eager_local_marker())
}
') or {
		panic(err)
	}
	expected[precedence_root] = 'local arrays'

	string_root := os.join_path(root, 'string_literal')
	bridge_dir := os.join_path(string_root, 'eager_string_bridge')
	trap_dir := os.join_path(string_root, 'eager_string_literal_trap')
	os.mkdir_all(bridge_dir) or { panic(err) }
	os.mkdir_all(trap_dir) or { panic(err) }
	os.write_file(os.join_path(bridge_dir, 'bridge.v'), "module eager_string_bridge

pub const text = 'before
import eager_string_literal_trap
after'
") or {
		panic(err)
	}
	os.write_file(os.join_path(trap_dir, 'trap.v'), 'module eager_string_literal_trap

this source must never be parsed
') or {
		panic(err)
	}
	os.write_file(os.join_path(string_root, 'main.v'), 'module main

import eager_string_bridge

fn main() {
	println(eager_string_bridge.text)
}
') or {
		panic(err)
	}
	expected[string_root] = 'before\nimport eager_string_literal_trap\nafter'

	collision_root := os.join_path(root, 'suffix_collision')
	plain_bar_dir := os.join_path(collision_root, 'bar')
	dotted_bar_dir := os.join_path(collision_root, 'foo', 'bar')
	user_dir := os.join_path(collision_root, 'user')
	os.mkdir_all(plain_bar_dir) or { panic(err) }
	os.mkdir_all(dotted_bar_dir) or { panic(err) }
	os.mkdir_all(user_dir) or { panic(err) }
	os.write_file(os.join_path(plain_bar_dir, 'bar.v'), "module bar

pub fn value() string {
	return 'plain bar'
}
") or {
		panic(err)
	}
	os.write_file(os.join_path(dotted_bar_dir, 'bar.v'), "module bar

pub fn value() string {
	return 'dotted bar'
}
") or {
		panic(err)
	}
	os.write_file(os.join_path(user_dir, 'user.v'), 'module user

import foo.bar

pub fn value() string {
	return bar.value()
}
') or {
		panic(err)
	}
	os.write_file(os.join_path(collision_root, 'main.v'), 'module main

import bar
import user

fn main() {
	println(bar.value())
	println(user.value())
}
') or {
		panic(err)
	}
	expected[collision_root] = 'plain bar\ndotted bar'

	alias_root := os.join_path(root, 'module_alias')
	legacy_dir := os.join_path(alias_root, 'legacy')
	canonical_dir := os.join_path(alias_root, 'canonical')
	os.mkdir_all(legacy_dir) or { panic(err) }
	os.mkdir_all(canonical_dir) or { panic(err) }
	os.write_file(os.join_path(alias_root, 'v.mod'), "Module {
	name: 'eager_alias_identity'
}
") or {
		panic(err)
	}
	os.write_file(os.join_path(legacy_dir, 'alias.v'),
		"@[alias: '@VMODROOT/canonical'] module legacy\n") or { panic(err) }
	os.write_file(os.join_path(canonical_dir, 'canonical.v'), 'module canonical

pub struct Value {
pub:
	n int
}

pub fn make() Value {
	return Value{
		n: 42
	}
}

pub fn read(value Value) int {
	return value.n
}
') or {
		panic(err)
	}
	os.write_file(os.join_path(alias_root, 'main.v'), 'module main

import legacy
import canonical

fn main() {
	println(canonical.read(legacy.make()))
}
') or {
		panic(err)
	}
	expected[alias_root] = '42'

	dotted_root := os.join_path(root, 'dotted_suffix_collision')
	a_bar_dir := os.join_path(dotted_root, 'a', 'bar')
	b_bar_dir := os.join_path(dotted_root, 'b', 'bar')
	left_dir := os.join_path(dotted_root, 'left')
	right_dir := os.join_path(dotted_root, 'right')
	os.mkdir_all(a_bar_dir) or { panic(err) }
	os.mkdir_all(b_bar_dir) or { panic(err) }
	os.mkdir_all(left_dir) or { panic(err) }
	os.mkdir_all(right_dir) or { panic(err) }
	os.write_file(os.join_path(a_bar_dir, 'bar.v'), "module bar

pub fn value() string {
	return 'a.bar'
}
") or {
		panic(err)
	}
	os.write_file(os.join_path(b_bar_dir, 'bar.v'), "module bar

pub fn value() string {
	return 'b.bar'
}
") or {
		panic(err)
	}
	os.write_file(os.join_path(left_dir, 'left.v'), 'module left

import a.bar

pub fn value() string {
	return bar.value()
}
') or {
		panic(err)
	}
	os.write_file(os.join_path(right_dir, 'right.v'), 'module right

import b.bar

pub fn value() string {
	return bar.value()
}
') or {
		panic(err)
	}
	os.write_file(os.join_path(dotted_root, 'main.v'), 'module main

import left
import right

fn main() {
	println(left.value())
	println(right.value())
}
') or {
		panic(err)
	}
	expected[dotted_root] = 'a.bar\nb.bar'

	projects := expected.keys()
	builds := parallel.amap(projects, fn (project string) os.Result {
		return os.exec([@VEXE, '-nocache', '-building-v', '-o', os.join_path(project, 'program'),
			os.join_path(project, 'main.v')])
	}, workers: 4)
	for i, project in projects {
		build := builds[i]
		assert build.exit_code == 0, build.output
		result := os.exec([os.join_path(project, 'program')])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == expected[project], result.output
	}
}

// A dotted import binds its last segment in the importing file, so `import
// x.bench` makes `bench` mean `x.bench` there. When the same file also reaches
// the real `bench` module under another name, a type annotation the checker
// recorded as `bench.Thing` used to be alias-expanded a second time on its way
// to C and landed on the same-named struct in `x.bench`.

const alias_shadow_root = os.join_path(os.vtmp_dir(), 'v_alias_shadow_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(alias_shadow_root) or {}
}

// Build each project on first use, then run each case in its own process.
fn alias_shadow_build_and_run(name string, files map[string]string, input string, args ...string) os.Result {
	root := os.join_path(alias_shadow_root, name)
	exe := os.join_path(root, 'prog' + $if windows { '.exe' } $else { '' })
	if !os.is_file(exe) {
		for path, content in files {
			full := os.join_path(root, path)
			os.mkdir_all(os.dir(full)) or { panic(err) }
			os.write_file(full, content) or { panic(err) }
		}
		path := os.join_path(root, input)
		compile := os.exec([@VEXE, '-nocache', path, '-b', 'c', '-o', exe])
		if compile.exit_code != 0 {
			return compile
		}
	}
	return os.exec([exe, ...args])
}

fn run_direct_alias_shadow_case(name string) os.Result {
	return alias_shadow_build_and_run('direct', {
		'bench/bench.v':   'module bench

pub struct Thing {
pub mut:
	n int
}

pub type Alias = Thing

pub fn start() Thing {
	return Thing{n: 1}
}

pub fn start_ptr() &Thing {
	return &Thing{n: 5}
}

pub fn start_alias() Alias {
	return Alias(Thing{n: 23})
}
'
		'x/bench/bench.v': 'module bench

pub struct Thing {
pub mut:
	m int
}

pub type Alias = Thing
'
		'main.v':          "module main

import x.bench
import bench as jj

fn main() {
	match arguments()[1] {
		'value' {
			b := jj.start()
			println(b.n)
		}
		'pointer' {
			b := jj.start_ptr()
			println(b.n)
		}
		'alias' {
			b := jj.start_alias()
			println(b.n)
		}
		else { panic('unknown shadowed import case') }
	}
}
"
	}, 'main.v', name)
}

fn test_a_shadowed_module_keeps_its_own_type() {
	res := run_direct_alias_shadow_case('value')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '1', res.output
}

// A pointer annotation carries a wrapper, so the module check has to look at the
// bare leaf: `&bench.Thing` otherwise yields the alias `&bench` and a
// whole-wrapper lookup, neither of which is registered, and the pointer keeps
// being rebased onto the shadowing module.
fn test_a_shadowed_module_keeps_its_own_type_through_a_pointer() {
	res := run_direct_alias_shadow_case('pointer')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '5', res.output
}

// The module that owns the canonical annotation need not be imported by the
// current file. A public signature can carry it across a transitive dependency.
fn test_a_transitive_shadowed_module_keeps_its_own_type() {
	res := alias_shadow_build_and_run('transitive', {
		'bench/bench.v':   'module bench\n\npub struct Thing {\npub mut:\n\tn int\n}\n'
		'bridge/bridge.v': 'module bridge\n\nimport bench\n\npub fn start() bench.Thing {\n\treturn bench.Thing{\n\t\tn: 17\n\t}\n}\n'
		'x/bench/bench.v': 'module bench\n\npub struct Thing {\npub mut:\n\tm int\n}\n'
		'main.v':          'module main\n\nimport bridge\nimport x.bench\n\nfn main() {\n\tb := bridge.start()\n\tprintln(b.n)\n\tprintln(bench.Thing{\n\t\tm: 3\n\t}.m)\n}\n'
	}, 'main.v')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split('\n').map(it.trim_space()) == ['17', '3'], res.output
}

fn test_a_shadowed_module_keeps_its_declared_alias() {
	res := run_direct_alias_shadow_case('alias')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '23', res.output
}

fn test_shadowed_imports() {
	res := alias_shadow_build_and_run('shadowed_imports', {
		'foo/bar/bar.v':   'module bar\n\npub struct Thing {\npub mut:\n\tn int\n}\n\npub fn start() Thing {\n\treturn Thing{\n\t\tn: 42\n\t}\n}\n'
		'x/foo/foo.v':     'module foo\n\npub fn ping() int {\n\treturn 0\n}\n'
		'x/foo/bar/bar.v': 'module bar\n\npub struct Thing {\npub mut:\n\tm int\n}\n'
		'foo/foo.v':       'module foo\n\npub struct Box[T] {\npub mut:\n\tvalue T\n}\n\npub fn start() Box[int] {\n\treturn Box[int]{\n\t\tvalue: 31\n\t}\n}\n'
		'foo/casts.v':     'module foo\n\npub type Value = int\n'
		'x/foo/casts.v':   'module foo\n\npub type Value = u8\n'
		'x/foo/generic.v': 'module foo\n\npub struct Box[T] {\npub mut:\n\tother T\n}\n'
		// The canonical name can live in a nested module, so the check has to compare
		// whole module paths: with `import x.foo` the first segment alone (`foo`) never
		// matches the real module `foo.bar`, and `foo.bar.Thing` would be rebased onto
		// `x.foo` and resolve to `x.foo.bar.Thing`.
		'nested.v':        'module main\n\nimport x.foo\nimport x.foo.bar\nimport foo.bar as jj\n\nfn check_nested() {\n\tb := jj.start()\n\tprintln(b.n)\n\tc := bar.Thing{\n\t\tm: 7\n\t}\n\tprintln(c.m)\n\tprintln(foo.ping())\n}\n'
		// A cast's checker sidecar records the canonical target even though its
		// `node.value` still has the import spelling used in source.
		'source_cast.v':   'module main\n\nimport x.foo\nimport foo as jj\n\nfn check_source_cast() {\n\t_ = jj.Value(1)\n\tmut value := foo.Value(200)\n\tvalue += foo.Value(100)\n\tprintln(value)\n}\n'
		// Generic checker annotations retain the canonical module on their base and
		// arguments. Re-entering the source parser for `foo.Box[int]` would otherwise
		// bind `foo` to the colliding `x.foo` import.
		'generic.v':       'module main\n\nimport x.foo\nimport foo as jj\n\nfn check_generic() {\n\tb := jj.start()\n\tprintln(b.value)\n}\n'
		'main.v':          'module main\n\nfn main() {\n\tcheck_nested()\n\tcheck_source_cast()\n\tcheck_generic()\n}\n'
	}, '.')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split('\n').map(it.trim_space()) == ['42', '7', '0', '44', '31'], res.output
}

fn module_fn_collision_write_project(root string) string {
	os.mkdir_all(os.join_path(root, 'collisionmod')) or { panic(err) }
	os.mkdir_all(os.join_path(root, 'localmod')) or { panic(err) }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'module_fn_collision' }\n") or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'collisionmod/collisionmod.v'), 'module collisionmod

struct Node[T] {
	value T
}

pub struct Holder[T] {
	node &Node[T]
}

fn new_map_data[T](value T) &Node[T] {
	return &Node[T]{
		value: value
	}
}

pub fn make[T](value T) Holder[T] {
	return Holder[T]{
		node: new_map_data(value)
	}
}

pub fn value[T](holder Holder[T]) T {
	return holder.node.value
}
') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'localmod/localmod.v'), 'module localmod

fn helper() int {
	return 41
}

pub fn use_helper() int {
	return helper() + 1
}

pub fn run(command string, args []string) string {
	return command + args.join("")
}

struct Item {
	value string
}

fn load_item() !Item {
	return Item{
		value: "module"
	}
}

pub fn read_item() !string {
	item := load_item()!
	return item.value
}
') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'main.v'), "module main

import collisionmod
import encoding.base64
import localmod

struct Runner {}

struct Item {
	value string
}

struct Author {
	first  string
	middle string
	last   string
}

fn load_item() !Item {
	return Item{
		value: 'main'
	}
}

fn encoded_authors(authors []Author) []string {
	mut values := []string{}
	for author in authors {
		values << [author.first, author.middle, author.last].map(base64.encode(it.bytes())).join(',')
	}
	return values
}

fn load_pair(fail bool) !(string, bool) {
	if fail {
		return error('no pair')
	}
	return 'pair', true
}

fn (mut r Runner) run() {
	_ = r
}

fn main() {
	holder := collisionmod.make(7)
	assert collisionmod.value(holder) == 7
	assert localmod.use_helper() == 42
	command := 'module-'
	args := ['call']
	assert localmod.run(command, args) == 'module-call'
	assert (localmod.read_item() or { panic(err) }) == 'module'
	assert (load_item() or { panic(err) }) == Item{
		value: 'main'
	}
	assert encoded_authors([Author{
		first: 'Ada'
		last: 'Lovelace'
	}]) == ['QWRh,,TG92ZWxhY2U=']
	value, _ := load_pair(false) or {
		eprintln(err.msg())
		exit(1)
	}
	assert value == 'pair'
	mut values := map[string]int{}
	values['answer'] = 42
	assert values['answer'] == 42
	println('ok')
}
") or {
		panic(err)
	}
	return os.join_path(root, 'main.v')
}

fn test_imported_module_fn_short_name_does_not_pollute_builtin_return_type() {
	root := os.join_path(os.vtmp_dir(), 'v_module_fn_collision_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	main_path := module_fn_collision_write_project(root)
	out := os.join_path(root, 'v_module_fn_collision_out')
	compile := os.exec([@VEXE, '-nocache', main_path, '-b', 'c', '-o', '${out}'])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output

	run := os.exec([out])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok'

	generated := os.read_file(out + '.c') or { panic(err) }
	signature := 'VMapData* new_map_data(i64 key_bytes, i64 value_bytes, '
	storage := '.key_values = (DenseArray){' +
		'.key_bytes = key_bytes, .value_bytes = value_bytes'
	assert generated.contains(signature), generated
	assert generated.contains(storage), generated
	assert generated.contains('collisionmod__new_map_data_T_v_int'), generated
	assert generated.contains('localmod__helper()'), generated
	assert generated.contains('localmod__run(command, args)'), generated
	assert generated.contains('__Vr_localmod__Item localmod__load_item(void);'), generated
	assert !generated.contains('localmod__run(&command, args)'), generated
	assert !generated.contains('collisionmod__Node_int* new_map_data('), generated
	assert !generated.contains('Array_fixed_collisionmod__Node_int* new_map_data('), generated
}

// A module that is neither in vlib nor in a module directory nor beside the importing
// file can still be a project checked out next to the one being built. The legacy
// builder finds it by walking up from the importing file; V3 stopped at the project
// root, so two sibling checkouts could not build against each other and every import
// of the neighbour failed with `cannot import module "..." (not found)`.

// Lay out two projects side by side, each with its own manifest, the way a checkout
// of a library next to the program that uses it looks on disk.
fn sibling_module_write_projects(root string, dependency_name string, importer_source string) string {
	dependency_dir := os.join_path(root, dependency_name)
	os.mkdir_all(dependency_dir) or { panic(err) }
	os.write_file(os.join_path(dependency_dir, 'v.mod'), "Module {\n\tname: '${dependency_name}'\n\tversion: '0.0.1'\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path(dependency_dir, 'lib.v'), 'module ${dependency_name}

pub fn greeting() string {
	return "from ${dependency_name}"
}
') or { panic(err) }

	importer_dir := os.join_path(root, 'app')
	os.mkdir_all(importer_dir) or { panic(err) }
	os.write_file(os.join_path(importer_dir, 'v.mod'), "Module {\n\tname: 'app'\n\tversion: '0.0.1'\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path(importer_dir, 'main.v'), importer_source) or { panic(err) }
	return importer_dir
}

fn test_a_module_checked_out_beside_the_project_is_found() {
	root := os.join_path(os.vtmp_dir(), 'v_sibling_module_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	importer_dir := sibling_module_write_projects(root, 'neighbourlib', 'module main

import neighbourlib

fn main() {
	println(neighbourlib.greeting())
}
')
	// A module directory that carries the name but holds no sources -- an install that
	// was removed, or a symlink whose target is gone -- is what the project really has
	// to get past: it is searched before any neighbour, and finding nothing usable
	// there is not the end of the search.
	empty_modules := os.join_path(root, 'emptymodules')
	os.mkdir_all(os.join_path(empty_modules, 'neighbourlib')) or { panic(err) }
	exe := os.join_path(root, 'app_prog')
	compile := os.exec([@VEXE, '-nocache', '-path', '${empty_modules}' + '|@vlib|@vmodules',
		importer_dir, '-b', 'c', '-o', exe])
	assert compile.exit_code == 0, compile.output
	res := os.exec([exe])
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == 'from neighbourlib', res.output
}

// The walk goes all the way up, not one level: a file deep inside the project still
// reaches a module sitting beside the project root.
fn test_the_walk_reaches_past_more_than_one_level() {
	root := os.join_path(os.vtmp_dir(), 'v_sibling_module_deep_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	sibling_module_write_projects(root, 'neighbourlib', 'module main

fn main() {
}
')
	// Move the program into a subdirectory of its own project, several levels down.
	deep_dir := os.join_path(root, 'app', 'cmd', 'tool')
	os.mkdir_all(deep_dir) or { panic(err) }
	os.rm(os.join_path(root, 'app', 'main.v')) or {}
	os.write_file(os.join_path(deep_dir, 'main.v'), 'module main

import neighbourlib

fn main() {
	println(neighbourlib.greeting())
}
') or { panic(err) }
	exe := os.join_path(root, 'deep_prog')
	compile := os.exec([@VEXE, '-nocache', deep_dir, '-b', 'c', '-o', exe])
	assert compile.exit_code == 0, compile.output
	res := os.exec([exe])
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == 'from neighbourlib', res.output
}

// An import written `foo.bar` is the directory `foo/bar`, and the manifest naming the
// project sits above it in `foo`. Asking only the leaf directory for a manifest finds
// none, which would make a submodule of a neighbour look like a stranger.
fn test_a_dotted_submodule_of_a_neighbour_is_found() {
	root := os.join_path(os.vtmp_dir(), 'v_sibling_module_dotted_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	dependency_dir := os.join_path(root, 'neighbourlib')
	submodule_dir := os.join_path(dependency_dir, 'inner')
	os.mkdir_all(submodule_dir) or { panic(err) }
	os.write_file(os.join_path(dependency_dir, 'v.mod'), "Module {\n\tname: 'neighbourlib'\n\tversion: '0.0.1'\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path(submodule_dir, 'inner.v'), 'module inner

pub fn deeper() string {
	return "from the submodule"
}
') or { panic(err) }

	importer_dir := os.join_path(root, 'app')
	os.mkdir_all(importer_dir) or { panic(err) }
	os.write_file(os.join_path(importer_dir, 'v.mod'), "Module {\n\tname: 'app'\n\tversion: '0.0.1'\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path(importer_dir, 'main.v'), 'module main

import neighbourlib.inner

fn main() {
	println(inner.deeper())
}
') or { panic(err) }

	empty_modules := os.join_path(root, 'emptymodules')
	os.mkdir_all(empty_modules) or { panic(err) }
	exe := os.join_path(root, 'dotted_prog')
	compile := os.exec([@VEXE, '-nocache', '-path', '${empty_modules}' + '|@vlib|@vmodules',
		importer_dir, '-b', 'c', '-o', exe])
	assert compile.exit_code == 0, compile.output
	res := os.exec([exe])
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == 'from the submodule', res.output
}

// A project's own dependency wins over a neighbour of the project that happens to
// carry the same name. The walk reaches the project root, where the project's own
// copy sits, before it reaches what is beside the project, so a source file buried
// in the project still gets the project's own copy.
fn test_the_projects_own_modules_beat_a_neighbour_of_the_same_name() {
	root := os.join_path(os.vtmp_dir(), 'v_sibling_module_own_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}

	// A neighbour of the project, carrying the name.
	neighbour_dir := os.join_path(root, 'shared')
	os.mkdir_all(neighbour_dir) or { panic(err) }
	os.write_file(os.join_path(neighbour_dir, 'v.mod'), "Module {\n\tname: 'shared'\n\tversion: '0.0.1'\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path(neighbour_dir, 'lib.v'), 'module shared

pub fn who() string {
	return "the neighbour"
}
') or { panic(err) }

	// The project, with its own copy in its lookup root, and its source a level down.
	app_dir := os.join_path(root, 'app')
	own_dir := os.join_path(app_dir, 'shared')
	src_dir := os.join_path(app_dir, 'src')
	os.mkdir_all(own_dir) or { panic(err) }
	os.mkdir_all(src_dir) or { panic(err) }
	os.write_file(os.join_path(app_dir, 'v.mod'), "Module {\n\tname: 'app'\n\tversion: '0.0.1'\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path(own_dir, 'lib.v'), 'module shared

pub fn who() string {
	return "the project own copy"
}
') or { panic(err) }
	os.write_file(os.join_path(src_dir, 'main.v'), 'module main

import shared

fn main() {
	println(shared.who())
}
') or { panic(err) }

	empty_modules := os.join_path(root, 'emptymodules')
	os.mkdir_all(empty_modules) or { panic(err) }
	exe := os.join_path(root, 'own_prog')
	compile := os.exec([@VEXE, '-nocache', '-path', '${empty_modules}' + '|@vlib|@vmodules', src_dir,
		'-b', 'c', '-o', exe])
	assert compile.exit_code == 0, compile.output
	res := os.exec([exe])
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == 'the project own copy', res.output
}

// A `modules` directory is a lookup root for nobody, its own files included. What
// it holds is `modules.<name>`, so a file in one looks past it for a bare name --
// out to the project and its neighbours, as any other file would. The old layout
// does not survive between the very modules that have to move out of it.
fn test_a_modules_directory_is_not_a_lookup_root_for_the_files_in_it() {
	root := os.join_path(os.vtmp_dir(), 'v_modules_not_a_root_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	// A bare import reaches the neighbouring project. Only the dotted name
	// reaches the module alongside foo in the modules directory.
	imports := ['bar', 'modules.bar']
	expected := ['from the neighbour project', 'from the modules directory']
	mut roots := []string{}
	for name in imports {
		dir := os.join_path(root, 'case_${name}')
		write_modules_lookup_project(dir, name)
		roots << dir
	}
	builds := parallel.amap(roots, fn (dir string) os.Result {
		empty_modules := os.join_path(dir, 'emptymodules')
		return os.exec([@VEXE, '-nocache', '-path', '${empty_modules}' + '|@vlib|@vmodules',
			os.join_path(dir, 'app'), '-b', 'c', '-o', os.join_path(dir, 'modules_root_prog')])
	})
	for i, build in builds {
		assert build.exit_code == 0, build.output
		run := os.exec([os.join_path(roots[i], 'modules_root_prog')])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == expected[i], '${imports[i]}: ${run.output}'
	}
}

fn write_modules_lookup_project(root string, name string) {
	project_dir := os.join_path(root, 'app')
	foo_dir := os.join_path(project_dir, 'modules', 'foo')
	nested_bar_dir := os.join_path(project_dir, 'modules', 'bar')
	neighbour_bar_dir := os.join_path(root, 'bar')
	os.mkdir_all(foo_dir) or { panic(err) }
	os.mkdir_all(nested_bar_dir) or { panic(err) }
	os.mkdir_all(neighbour_bar_dir) or { panic(err) }
	os.write_file(os.join_path(project_dir, 'v.mod'), "Module {\n\tname: 'app'\n\tversion: '0.0.1'\n}\n") or {
		panic(err)
	}
	// Two modules a file in `modules/foo` could mean by `bar`: its neighbour in
	// that directory, and the project checked out beside the one being built.
	os.write_file(os.join_path(nested_bar_dir, 'bar.v'), 'module bar

pub fn value() string {
	return "from the modules directory"
}
') or { panic(err) }
	os.write_file(os.join_path(neighbour_bar_dir, 'v.mod'), "Module {\n\tname: 'bar'\n\tversion: '0.0.1'\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path(neighbour_bar_dir, 'bar.v'), 'module bar

pub fn value() string {
	return "from the neighbour project"
}
') or { panic(err) }
	os.write_file(os.join_path(project_dir, 'main.v'), 'module main

import modules.foo

fn main() {
	println(foo.value())
}
') or { panic(err) }

	empty_modules := os.join_path(root, 'emptymodules')
	os.mkdir_all(empty_modules) or { panic(err) }
	os.write_file(os.join_path(foo_dir, 'foo.v'), 'module foo

import ${name}

pub fn value() string {
	return bar.value()
}
') or { panic(err) }
}

// A generic struct field spelled through a dotted submodule or an import alias
// must still materialize its concrete C specialization when the field is its
// only use; the qualifier is local to the file, while the declaration is keyed
// by its full module path (#35422).
fn test_generic_struct_field_through_dotted_and_aliased_imports() {
	root := os.join_path(os.vtmp_dir(), 'v_generic_struct_field_import_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	// Keep the qualifiers file-local and use distinct keys so neither field
	// can supply the other's specialization.
	files := {
		'v.mod':             "Module {\n\tname: 'repro'\n}\n"
		'ext/cache/cache.v': 'module cache\n\npub struct Cache[T] {\npub mut:\n\tval T\n}\n'
		'ext/ext.v':         'module ext\n\npub struct Cache[T] {\npub mut:\n\tval T\n}\n'
		'main.v':            "module main

import ext.cache

struct Key {
	id u64
}

struct Holder {
	l0 cache.Cache[Key]
}

fn main() {
	println('ok')
}
"
		'aliased.v':         'module main

import ext as e

struct AliasKey {
	id u64
}

struct AliasHolder {
	l0 e.Cache[AliasKey]
}
'
	}
	for relative, source in files {
		path := os.join_path(root, relative)
		os.mkdir_all(os.dir(path))!
		os.write_file(path, source)!
	}
	exe := os.join_path(root, 'repro')
	compile := os.exec([@VEXE, '-nocache', '-b', 'c', '-o', exe, root])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output
	generated := os.read_file(exe + '.c')!
	for specialization in ['ext__cache__Cache_Key', 'ext__Cache_AliasKey'] {
		assert generated.contains('struct ${specialization} {'), 'missing definition of ${specialization}'
		assert generated.contains('${specialization} l0;'), 'missing field of type ${specialization}'
	}
	run := os.exec([exe])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}
