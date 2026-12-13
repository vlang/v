import os
import v.tempname

fn test_generic_struct_literal_with_qualified_type_argument() {
	root := os.join_path(os.vtmp_dir(), 'v3_generic_struct_literal_qualified_type_${os.getpid()}')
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
	dir := os.join_path(os.vtmp_dir(), 'v3_selective_generic_args_${tempname.unique_token()}')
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
	dir := os.join_path(os.vtmp_dir(), 'v3_generic_param_shadow_${tempname.unique_token()}')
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
	root := os.join_path(os.vtmp_dir(), 'v3_missing_import_project_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	output := os.join_path(root, 'program')
	module_name := 'definitely_missing_v3_review_module'
	empty_module_name := 'empty_target_v3_review_module'
	empty_module_dir := os.join_path(root, empty_module_name)
	os.mkdir_all(empty_module_dir) or { panic(err) }
	os.write_file(os.join_path(empty_module_dir, 'only_d_v3_review_never.v'),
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

	for flags in ['-no-parallel', '-building-v'] {
		result := os.exec([@VEXE, '-nocache', ...(os.split_args(flags) or { panic(err) }), '-o',
			output, root])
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
	root := os.join_path(os.vtmp_dir(), 'v3_modules_layout_project_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	output := os.join_path(root, 'program')
	hint := 'the virtual `modules/` directory is no longer searched for modules.'

	// A plain import moves the module directory itself. The project directory
	// holds a space, so the printed command is only runnable when it is quoted.
	plain_root := os.join_path(root, 'plain project')
	write_modules_layout_module(plain_root, os.join_path('modules', 'helper'), 'helper')
	write_modules_layout_main(plain_root, 'helper')
	plain := os.exec([@VEXE, '-nocache', '-o', output, os.join_path(plain_root, 'main.v')])
	assert plain.exit_code != 0, plain.output
	assert plain.output.contains('cannot import module "helper" (not found)'), plain.output
	assert plain.output.contains(hint), plain.output
	plain_real := os.real_path(plain_root)
	plain_source := os.join_path(plain_real, 'modules', 'helper')
	plain_target := os.join_path(plain_real, 'helper')
	assert plain.output.contains(modules_layout_expected_move(plain_source, plain_target)), plain.output

	// A source file buried in the project does not reach the directory either:
	// the walk up from it looks for the module's path under each level, not for a
	// `modules/` directory on the way, so the project reports the move as well.
	nested_root := os.join_path(root, 'nested')
	write_modules_layout_module(nested_root, os.join_path('modules', 'helper'), 'helper')
	os.write_file(os.join_path(nested_root, 'v.mod'), "Module { name: 'nested_app' }\n") or {
		panic(err)
	}
	write_modules_layout_main(os.join_path(nested_root, 'src'), 'helper')
	nested := os.exec([@VEXE, '-nocache', '-o', output, '${nested_root}' + '/src/main.v'])
	assert nested.exit_code != 0, nested.output
	assert nested.output.contains('cannot import module "helper" (not found)'), nested.output
	assert nested.output.contains(hint), nested.output
	nested_real := os.real_path(nested_root)
	assert nested.output.contains(modules_layout_expected_move(os.join_path(nested_real,
		'modules', 'helper'), os.join_path(nested_real, 'helper'))), nested.output

	// A directory whose only source is disabled for this build is not a module
	// the move would recover, so it must not be advertised as one.
	disabled_root := os.join_path(root, 'disabled')
	disabled_dir := os.join_path(disabled_root, 'modules', 'disabled_helper')
	os.mkdir_all(disabled_dir) or { panic(err) }
	os.write_file(os.join_path(disabled_dir, 'helper_d_v3_layout_never.v'), 'module disabled_helper\n') or {
		panic(err)
	}
	write_modules_layout_main(disabled_root, 'disabled_helper')
	disabled := os.exec([@VEXE, '-nocache', '-o', output, '${disabled_root}' + '/main.v'])
	assert disabled.exit_code != 0, disabled.output
	assert disabled.output.contains('cannot import module "disabled_helper" (not found)'), disabled.output
	assert !disabled.output.contains(hint), disabled.output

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
	foreign := os.exec([@VEXE, '-nocache', '-o', output, '${foreign_app}' + '/main.v'])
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
	root := os.join_path(os.vtmp_dir(), 'v3_eager_import_project_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	output := os.join_path(root, 'program')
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
	precedence_build :=
		os.exec([@VEXE, '-nocache', '-building-v', '-o', output, '${precedence_root}' + '/main.v'])
	assert precedence_build.exit_code == 0, precedence_build.output
	precedence_run := os.exec([output])
	assert precedence_run.exit_code == 0, precedence_run.output
	assert precedence_run.output.trim_space() == 'local arrays', precedence_run.output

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
	string_build := os.exec([@VEXE, '-nocache', '-building-v', '-o', output,
		'${string_root}' + '/main.v'])
	assert string_build.exit_code == 0, string_build.output
	string_run := os.exec([output])
	assert string_run.exit_code == 0, string_run.output
	assert string_run.output.trim_space() == 'before\nimport eager_string_literal_trap\nafter', string_run.output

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
	collision_build :=
		os.exec([@VEXE, '-nocache', '-building-v', '-o', output, '${collision_root}' + '/main.v'])
	assert collision_build.exit_code == 0, collision_build.output
	collision_run := os.exec([output])
	assert collision_run.exit_code == 0, collision_run.output
	assert collision_run.output.trim_space() == 'plain bar\ndotted bar', collision_run.output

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
	alias_build := os.exec([@VEXE, '-nocache', '-building-v', '-o', output,
		'${alias_root}' + '/main.v'])
	assert alias_build.exit_code == 0, alias_build.output
	alias_run := os.exec([output])
	assert alias_run.exit_code == 0, alias_run.output
	assert alias_run.output.trim_space() == '42', alias_run.output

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
	dotted_build := os.exec([@VEXE, '-nocache', '-building-v', '-o', output,
		'${dotted_root}' + '/main.v'])
	assert dotted_build.exit_code == 0, dotted_build.output
	dotted_run := os.exec([output])
	assert dotted_run.exit_code == 0, dotted_run.output
	assert dotted_run.output.trim_space() == 'a.bar\nb.bar', dotted_run.output
}
