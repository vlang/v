import os
import v.cmdexec
import v.tempname
import v.util.vtest

const interface_visibility_module = 'module holder

pub interface Downloader {
 read() int
mut:
 change() int
}

pub interface Base {
 read() int
mut:
 change() int
}

pub interface InheritedDownloader {
 Base
}

interface Hidden {
 read() int
}

pub struct Record {
pub mut:
 value int
}

fn (r &Record) read() int { return r.value }
fn (mut r Record) change() int { r.value++; return r.value }
fn (r Downloader) hidden_default() int { return r.read() }
fn (r Base) hidden_default() int { return r.read() }

pub fn exercise() int {
 mut record := Record{value: 2}
 mut reader := Downloader(&record)
 pointer := &reader
 before := reader.read() + pointer.read()
 changed := reader.change()
 mut mutable_pointer := &reader
 // Private concrete methods remain callable in their own module too.
 assert record.read() == changed
 return before + changed + mutable_pointer.change()
}

pub fn consume_hidden(r Hidden) int { return r.read() }

pub fn exercise_inherited() int {
 mut record := Record{value: 2}
 mut reader := InheritedDownloader(&record)
 pointer := &reader
 before := reader.read() + pointer.read()
 changed := reader.change()
 mut mutable_pointer := &reader
 return before + changed + mutable_pointer.change()
}
'

fn write_interface_visibility_case(root string, source string) !string {
	os.mkdir_all(os.join_path(root, 'holder'))!
	os.write_file(os.join_path(root, 'holder', 'holder.v'), interface_visibility_module)!
	file := os.join_path(root, 'main.v')
	os.write_file(file, 'import holder\n' + source)!
	return file
}

fn check_interface_visibility_case(name string, source string) !os.Result {
	root := os.join_path(os.vtmp_dir(), 'interface_method_visibility_${name}_${os.getpid()}')
	defer {
		os.rmdir_all(root) or {}
	}
	file := write_interface_visibility_case(root, source)!
	return cmdexec.run(@VEXE, ['-nocache', '-check', file])
}

const interface_collision_dir = os.join_path(os.vtmp_dir(), 'v_interface_collision_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(interface_collision_dir) or {}
}

// Build on first use so either collision test can also run on its own.
fn run_interface_collision_case(name string) !os.Result {
	exe := os.join_path(interface_collision_dir, 'collision' + $if windows { '.exe' } $else { '' })
	if !os.is_file(exe) {
		file := write_interface_visibility_case(interface_collision_dir, "struct Downloader {}
fn (d &Downloader) read() int { return 7 }
fn (mut d Downloader) change() int { return 8 }
fn direct() {
 assert holder.exercise() == 11
 mut own := Downloader{}
 assert own.read() == 7
 assert own.change() == 8
}

struct InheritedDownloader {}
fn (d &InheritedDownloader) read() int { return 7 }
fn (mut d InheritedDownloader) change() int { return 8 }
fn inherited() {
 assert holder.exercise_inherited() == 11
 mut own := InheritedDownloader{}
 assert own.read() == 7
 assert own.change() == 8
}

fn main() {
 match arguments()[1] {
  'direct' { direct() }
  'inherited' { inherited() }
  else { panic('unknown interface collision case') }
 }
}
")!
		build := cmdexec.run(@VEXE, ['-nocache', '-o', exe, file])
		if build.exit_code != 0 {
			return build
		}
	}
	return cmdexec.run(exe, [name])
}

fn test_interface_methods_ignore_private_concrete_short_name_collisions() {
	result := run_interface_collision_case('direct')!
	assert result.exit_code == 0, result.output
}

fn test_inherited_interface_methods_ignore_private_concrete_short_name_collisions() {
	result := run_interface_collision_case('inherited')!
	assert result.exit_code == 0, result.output
}

const private_concrete_methods = {
	'holder.Record.read':    'pub fn read_value() { r := holder.Record{}; println(r.read()) }'
	'&holder.Record.read':   'pub fn read_pointer() { r := &holder.Record{}; println(r.read()) }'
	'holder.Record.change':  'pub fn change_value() { mut r := holder.Record{}; println(r.change()) }'
	'&holder.Record.change': 'pub fn change_pointer() { mut r := &holder.Record{}; println(r.change()) }'
}

const private_default_methods = {
	'holder.Downloader.hidden_default':          'pub fn inspect(r holder.Downloader) int { return r.hidden_default() }'
	'holder.InheritedDownloader.hidden_default': 'pub fn inspect_inherited(r holder.InheritedDownloader) int { return r.hidden_default() }'
}

const private_interface_program = 'struct Reader {}
fn (r Reader) read() int { return 1 }
fn main() { println(holder.consume_hidden(Reader{})) }
'

struct InterfaceVisibilityDiagnostics {
mut:
	output string
}

const interface_visibility_diagnostics = &InterfaceVisibilityDiagnostics{}

fn visibility_messages_limited() bool {
	flags := os.getenv('VFLAGS')
	return flags.contains('-message-limit') || flags.contains('-Wfatal-errors')
}

// Each receiver has a distinct diagnostic. Share the check on first use unless
// compiler flags limit messages, in which case the methods are checked separately.
fn private_interface_diagnostics() !string {
	mut diagnostics := interface_visibility_diagnostics
	if diagnostics.output == '' {
		mut source := private_interface_program
		if !visibility_messages_limited() {
			mut cases := private_concrete_methods.values()
			cases << private_default_methods.values()
			cases << private_interface_program
			source = cases.join('\n')
		}
		result := check_interface_visibility_case('private_interface', source)!
		assert result.exit_code != 0, result.output
		diagnostics.output = result.output
	}
	return diagnostics.output
}

fn check_private_methods(name string, cases map[string]string) ! {
	if visibility_messages_limited() {
		mut jobs := []thread !os.Result{}
		for i, source in cases.values() {
			jobs << spawn check_interface_visibility_case('${name}_${i}', source + '\nfn main() {}')
		}
		methods := cases.keys()
		for i, result in jobs.wait()! {
			assert result.exit_code != 0, result.output
			assert result.output.contains('method `${methods[i]}` is private'), result.output
		}
		return
	}
	output := private_interface_diagnostics()!
	for method, _ in cases {
		expected := 'method `${method}` is private'
		assert output.contains(expected), 'expected ${expected}\n${output}'
	}
}

fn test_concrete_private_methods_remain_private_through_values_and_pointers() {
	check_private_methods('private', private_concrete_methods)!
}

fn test_private_interface_type_remains_private() {
	output := private_interface_diagnostics()!
	assert output.contains('cannot implement private interface'), 'expected private interface rejection\n${output}'
}

fn test_private_interface_default_methods_remain_private() {
	check_private_methods('private_default', private_default_methods)!
}

fn test_interface_dispatch_uses_promoted_receivers() {
	root := os.join_path(os.vtmp_dir(), 'v_promoted_receiver_dispatch_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'main.v')
	os.write_file(src, "struct BaseErr {
	text string
}

fn helper_msg(s string) string {
	return s
}

fn (err BaseErr) msg() string {
	return helper_msg(err.text)
}

fn (err BaseErr) code() int {
	return 42
}

struct WrapErr {
	BaseErr
}

fn fail_value() !int {
	return WrapErr{
		BaseErr: BaseErr{
			text: 'promoted'
		}
	}
}

struct PtrErr {
	text string
}

fn (err &PtrErr) msg() string {
	return err.text
}

fn (err &PtrErr) code() int {
	return 7
}

struct PointerWrapErr {
	&PtrErr
}

fn fail_pointer() !int {
	return PointerWrapErr{
		PtrErr: &PtrErr{
			text: 'pointer'
		}
	}
}

struct InnerErr {
	text string
}

fn (err InnerErr) msg() string {
	return err.text
}

fn (err InnerErr) code() int {
	return 8
}

struct PointerInner {
	&InnerErr
}

struct NestedWrapErr {
	PointerInner
}

fn fail_nested() !int {
	return NestedWrapErr{
		PointerInner: PointerInner{
			InnerErr: &InnerErr{
				text: 'nested'
			}
		}
	}
}

struct FallbackBaseErr {
	text string
}

fn (err FallbackBaseErr) msg() string {
	return err.text
}

fn (err FallbackBaseErr) code() int {
	return 7
}

struct FallbackWrapErr {
	FallbackBaseErr
}

fn (err FallbackWrapErr) msg(extra int) string {
	return err.FallbackBaseErr.text + ':' + extra.str()
}

fn (err FallbackWrapErr) code(extra int) int {
	return extra
}

fn fail_fallback() !int {
	return FallbackWrapErr{
		FallbackBaseErr: FallbackBaseErr{
			text: 'embedded'
		}
	}
}

interface HasNumber {
	m() int
}

struct Inner {
	n int
}

fn (inner Inner) m() int {
	return inner.n
}

// Embedded structs must come first in a struct body.
struct Mid {
	Inner
	pad int
}

struct Outer {
	Mid
	tag int
}

fn use(item HasNumber) int {
	return item.m()
}

fn main() {
	fail_value() or {
		println(err.msg() + ':' + err.code().str())
	}
	fail_pointer() or {
		println(err.msg() + ':' + err.code().str())
	}
	fail_nested() or {
		println(err.msg() + ':' + err.code().str())
	}
	fail_fallback() or {
		println(err.msg() + ':' + err.code().str())
	}

	item := Outer{
		tag: 100
		Mid: Mid{
			pad: 200
			Inner: Inner{
				n: 42
			}
		}
	}
	println(int_str(use(item)))
}
") or {
		panic(err)
	}

	bin := os.join_path(root, 'app')
	compile := os.exec([@VEXE, '${src}', '-b', 'c', '-o', bin])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output

	c_code := os.read_file('${bin}.c') or { '' }
	assert c_code.contains('BaseErr__msg(((main__WrapErr*)i->_object)->BaseErr)'), c_code
	assert c_code.contains('helper_msg'), c_code
	assert c_code.contains('PtrErr__msg(&(((main__PointerWrapErr*)i->_object)->PtrErr))'), c_code
	assert c_code.contains('InnerErr__msg((((main__NestedWrapErr*)i->_object)->PointerInner).InnerErr)'), c_code
	assert c_code.contains('FallbackBaseErr__msg(((main__FallbackWrapErr*)i->_object)->FallbackBaseErr)'), c_code
	assert c_code.contains('FallbackBaseErr__code(((main__FallbackWrapErr*)i->_object)->FallbackBaseErr)'), c_code
	assert !c_code.contains('return FallbackWrapErr__msg(*(main__FallbackWrapErr*)i->_object)'), c_code
	assert !c_code.contains('return FallbackWrapErr__code(*(main__FallbackWrapErr*)i->_object)'), c_code
	assert c_code.contains('Inner__m((((main__Outer*)i->_object)->Mid).Inner)'), c_code

	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'promoted:42\npointer:7\nnested:8\nembedded:7\n42', run.output
}

fn test_ierror_embed_compatible_method_dependencies_are_marked_used() {
	root := os.join_path(os.vtmp_dir(), 'v_ierror_embed_method_deps_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'main.v')
	os.write_file(src, "struct GhostError {
	Error
	text string
}

fn ghost_msg_part(text string) string {
	return text
}

fn (err GhostError) msg() string {
	return ghost_msg_part(err.text)
}

fn fail() !int {
	return GhostError{
		text: 'ghost'
	}
}

fn main() {
	fail() or {
		println('ok')
		return
	}
	println('bad')
}
") or {
		panic(err)
	}

	bin := os.join_path(root, 'app')
	// The assertions below inspect implementation bodies in monolithic C output.
	compile := os.exec([@VEXE, '-nocache', '${src}', '-b', 'c', '-o', bin])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output

	c_code := os.read_file('${bin}.c') or { '' }
	assert c_code.contains('GhostError__msg'), c_code
	assert c_code.contains('string ghost_msg_part('), c_code

	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok'
}

fn test_unused_ierror_compatible_method_dependencies_are_marked_used_without_unpruning_dead_fns() {
	root := os.join_path(os.vtmp_dir(), 'v_ierror_unused_method_deps_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	dead_dir := os.join_path(root, 'dead')
	os.mkdir(dead_dir)!
	os.write_file(os.join_path(dead_dir, 'dead.v'), "module dead

pub struct Helper {}

pub fn (h Helper) text() string {
	return 'dead'
}

pub struct DeadErr {}

pub fn (err DeadErr) msg() string {
	return Helper{}.text()
}

pub fn (err DeadErr) code() int {
	return 17
}

pub fn unrelated_dead_fn() string {
	return 'pruned'
}
") or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'main.v'), "module main

import dead

fn main() {
	println('ok')
}
") or {
		panic(err)
	}

	bin := os.join_path(root, 'app')
	// The assertions below inspect implementation bodies in monolithic C output.
	compile := os.exec([@VEXE, '-nocache', root, '-b', 'c', '-o', bin])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output

	c_code := os.read_file('${bin}.c') or { '' }
	assert c_code.contains('string dead__DeadErr__msg(dead__DeadErr err)'), c_code
	assert c_code.contains('string dead__Helper__text(dead__Helper h)'), c_code
	// An empty struct literal is `{E_STRUCT}` since empty structs are zero-sized.
	assert c_code.contains('return dead__Helper__text((dead__Helper){E_STRUCT});'), c_code
	assert !c_code.contains('dead__unrelated_dead_fn'), c_code

	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok'
}

const scoped_monomorph_tests_dir = os.dir(@FILE)
const scoped_monomorph_v_dir = os.dir(scoped_monomorph_tests_dir)
const scoped_monomorph_vlib_dir = os.dir(scoped_monomorph_v_dir)
const scoped_monomorph_v_src = os.join_path(scoped_monomorph_v_dir, 'v.v')

$if windows {
	const scoped_monomorph_bin_suffix = '.exe'
} $else {
	const scoped_monomorph_bin_suffix = ''
}

fn scoped_monomorph_cc() string {
	// TinyCC-built compilers disable parallel specialization even when opted in.
	for cc in ['clang', 'gcc'] {
		if path := os.find_abs_path_of_executable(cc) {
			return path
		}
	}
	panic('the scoped monomorphize regression needs clang or gcc')
}

fn scoped_monomorph_compiler(dir string) string {
	// The runner may already have a production compiler that supports scoped specialization.
	shared_v3 := os.getenv('V3_TEST_UNIT_SHARED_V3')
	if os.getenv('V3_TEST_PROD_COMPILER') == '1' && os.is_file(shared_v3) && os.is_executable(shared_v3)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(scoped_monomorph_v_src) {
		return os.real_path(shared_v3)
	}
	if vtest.compiler_is_optimized(@VEXE, dir) {
		return @VEXE
	}
	bin := os.join_path(dir, 'compiler' + scoped_monomorph_bin_suffix)
	// `-prealloc` enables memory-bounded specialization. Use Clang or GCC so the
	// compiler can enter the parallel specializer on targets where TinyCC cannot.
	build := os.exec([@VEXE, '-gc', 'none', '-cc', scoped_monomorph_cc(), '-parallel-cc', '-prealloc',
		'-path', '${scoped_monomorph_vlib_dir}' + '|@vlib|@vmodules', '-o', bin,
		scoped_monomorph_v_src])
	assert build.exit_code == 0, build.output
	return bin
}

// Compiler builds use `-prealloc`, and the memory-bounded monomorphize path (the
// fix for vlang/v#28564) runs for every non-empty specialization batch there.
// That path used to give two different lifted closures the same `__anon_fn_N`
// name - the module-keyed signature table then mixed their signatures up and the
// generated C did not compile - and merged specialization arguments as shallow
// `[]string` copies that still pointed into the released worker arena, so a later
// pass read freed arguments (bogus `unknown function` diagnostics or a crash).
// This is the small `veb` program from vlang/v#28489, which exercises closures
// lifted while specializing a generic helper.
fn test_scoped_monomorphize_keeps_closure_signatures_and_args() {
	$if linux && arm64 {
		// The scoped specializer is deliberately disabled on this target.
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'v_scoped_monomorphize_closure_${tempname.unique_token()}')
	os.mkdir(dir)!
	defer { os.rmdir_all(dir) or {} }
	v_bin := scoped_monomorph_compiler(dir)
	os.write_file(os.join_path(dir, 'main.v'), "module main

import veb

pub struct Ctx {
	veb.Context
}

pub struct ModelApp {
	veb.Middleware[Ctx]
	veb.Controller
}

pub struct Item {
	ModelApp
}

pub struct MainApp {
	veb.Middleware[Ctx]
	veb.Controller
}

fn mw() veb.MiddlewareOptions[Ctx] {
	return veb.MiddlewareOptions[Ctx]{
		handler: fn (mut ctx Ctx) bool {
			return true
		}
	}
}

fn (mut app MainApp) common_middleware[T](mut ctrl T) {
	ctrl.use(mw())
}

fn (mut app MainApp) register_routes_no_auth[T, U](mut ctrl T, url_path string) {
	app.common_middleware[T](mut ctrl)
	app.register_controller[T, U](url_path, mut ctrl) or { panic(err) }
	ctrl.route_use('/item/*', veb.encode_auto[Ctx]())
}

fn main() {
	mut app := &MainApp{}
	app.register_routes_no_auth[Item, Ctx](mut &Item{}, '/item')
	veb.run_at[MainApp, Ctx](mut app, port: 9001) or { panic(err) }
}
") or { panic(err) }
	out := os.join_path(dir, 'app${scoped_monomorph_bin_suffix}')
	// Run V3 directly without C-compiler retries, so a failed scoped merge
	// cannot be hidden by a successful retry with another compiler.
	compile := cmdexec.run_in_merged_with_env(v_bin, ['-no-retry-compilation', '-gc', 'none', '-cc',
		scoped_monomorph_cc(), '-nocache', '-o', out, dir], '', {
		'V3_PARALLEL_MONOMORPHIZE': '1'
	})
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output
	assert os.is_file(out), 'the compile produced no binary'
}

// A parallel check runs the top-level signature checks on a fork beside the body
// workers. Besides adding diagnostics they can replace earlier ones: the unknown
// types of a nongeneric declaration give way to its missing generic parameters.
fn test_parallel_signature_checks_merge_the_diagnostics_they_replace() {
	root := os.join_path(os.vtmp_dir(), 'v_scoped_signature_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	mut source := 'module main\n\nstruct Box {\n\ta T = T{}\n\tb T = T{}\n}\n'
	// Enough functions for the checker to use the worker pool.
	for i in 0 .. 64 {
		source += '\nfn pad_${i}() int {\n\treturn ${i}\n}\n'
	}
	source += '\nfn main() {}\n'
	source_path := os.join_path(root, 'signature.v')
	os.write_file(source_path, source)!
	output_path := os.join_path(root, 'signature.c')
	res := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-o', output_path, source_path], '', {
		'VJOBS': '4'
	})
	assert res.exit_code != 0, res.output
	assert !res.output.contains('V panic'), res.output
	errors := res.output.split_into_lines().filter(it.contains(': error: ')).map(it.all_after(': error: '))
	assert errors == ['cannot initialize field `a` with `void`; expected `T`',
		'cannot initialize field `b` with `void`; expected `T`',
		'generic struct `Box` declaration must specify the generic type names, e.g. Box[T]'], res.output
}

// https://github.com/vlang/v/issues/28042
fn test_interface_method_fn_parameter_uses_c_typedef() {
	root := os.join_path(os.vtmp_dir(), 'v_interface_fn_project_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	os.mkdir(os.join_path(root, 'core'))!
	os.write_file(os.join_path(root, 'core', 'core.v'),
		'module core\n\npub interface EventData {}\n\npub interface Connector {\n\tconnect(handler fn (EventData))\n}\n\npub fn use_connector(connector Connector) {\n\tconnector.connect(fn (event EventData) {})\n}\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'main.v'),
		'module main\n\nimport core\n\nstruct App {}\n\nfn (app App) connect(handler fn (core.EventData)) {}\n\nfn main() {\n\tcore.use_connector(App{})\n\tprint("ok")\n}\n') or {
		panic(err)
	}
	output := os.join_path(root, 'interface_fn_parameter')
	compile := os.exec([@VEXE, '-nocache', '-b', 'c', '-o', output, os.join_path(root, 'main.v')])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output
	run := os.exec([output])
	assert run.exit_code == 0, run.output
	assert run.output == 'ok'
}

struct InterfaceReturnCase {
	name     string
	source   string
	expected string
}

fn compile_interface_return_batch(output_path string, cases []InterfaceReturnCase) os.Result {
	root := os.dir(output_path)
	mut imports := []string{cap: cases.len}
	mut calls := []string{cap: cases.len}
	for case in cases {
		module_dir := os.join_path(root, case.name)
		os.mkdir_all(module_dir) or { panic(err) }
		imports << 'import ${case.name}'
		calls << "\t\t'${case.name}' { ${case.name}.exercise() }"
		fixture := 'module ${case.name}\n\n' + case.source
		os.write_file(os.join_path(module_dir, '${case.name}.v'), fixture.replace_once('\nfn main()',
			'\npub fn exercise()')) or { panic(err) }
	}
	os.write_file(os.join_path(root, 'main.v'), "module main\n\nimport os\n${imports.join('\n')}\n\nfn main() {\n\tmatch os.args[1] {\n${calls.join('\n')}\n\t\telse { panic('unknown fixture') }\n\t}\n}\n") or {
		panic(err)
	}
	return os.exec([@VEXE, '-nocache', '-b', 'c', '-nocolor', '-o', output_path, root])
}

fn run_interface_return_batch(output_path string, cases []InterfaceReturnCase) {
	for case in cases {
		run := os.exec([output_path, case.name])
		assert run.exit_code == 0, '${case.name}: ${run.output}'
		assert run.output.trim_space() == case.expected, '${case.name}: expected `${case.expected}` in\n${run.output}'
	}
}

fn check_interface_return_rejections(compile os.Result, cases []InterfaceReturnCase) {
	assert compile.exit_code != 0, compile.output
	mut errors := map[string][]string{}
	for line in compile.output.split_into_lines() {
		location, message := line.split_once(': error: ') or { continue }
		// Drop the line and column from the right to preserve any colon in the path.
		file := location.all_before_last(':').all_before_last(':')
		errors[os.file_name(file)] << message
	}
	for case in cases {
		assert errors['${case.name}.v'].any(it.contains(case.expected)), '${case.name}: expected `${case.expected}` in\n${compile.output}'
	}
}

fn test_interface_method_return_only_accepts_alias_equivalence() {
	root := os.join_path(os.vtmp_dir(), 'v_interface_return_alias_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }

	accepted := [
		InterfaceReturnCase{
			name:     'chained_alias'
			source:   'type Value = int\n\ntype ChainedValue = Value\n\ninterface Provider {\n\tvalue() int\n}\n\nstruct AliasedValue {}\n\nfn (a AliasedValue) value() ChainedValue {\n\treturn 42\n}\n\nfn main() {\n\tprovider := Provider(AliasedValue{})\n\tprintln(provider.value())\n}\n'
			expected: '42'
		},
		InterfaceReturnCase{
			name:     'wrapped_fn_alias'
			source:   'type MathOp = fn (int, int) int\n\ntype EquivalentMathOp = fn (int, int) int\n\ninterface Calculator {\n\tget_operation() ?MathOp\n}\n\nstruct SimpleCalc {}\n\nfn (s SimpleCalc) get_operation() ?EquivalentMathOp {\n\treturn fn (a int, b int) int {\n\t\treturn a + b\n\t}\n}\n\nfn main() {\n\tcalc := Calculator(SimpleCalc{})\n\toperation := calc.get_operation() or { panic("missing operation") }\n\tprintln(operation(2, 3))\n}\n'
			expected: '5'
		},
		InterfaceReturnCase{
			name:     'multi_return_wrapped_fn_alias'
			source:   'type Msg = string\n\ntype Cmd = fn () ?Msg\n\ntype EquivalentCmd = fn () ?Msg\n\ninterface Model {\n\tupdate(msg Msg) (Model, ?Cmd)\n}\n\nstruct ExampleModel {}\n\nfn (_ ExampleModel) update(msg Msg) (Model, ?EquivalentCmd) {\n\t_ = msg\n\tpanic("not implemented")\n}\n\nfn main() {\n\t_ := Model(ExampleModel{})\n\tprintln("ok")\n}\n'
			expected: 'ok'
		},
		InterfaceReturnCase{
			name:     'option_multi_return_wrapped_fn_alias'
			source:   'type Msg = string\n\ntype Cmd = fn () ?Msg\n\ntype EquivalentCmd = fn () ?Msg\n\ninterface Model {\n\tupdate(msg Msg) ?(Model, ?Cmd)\n}\n\nstruct ExampleModel {}\n\nfn (_ ExampleModel) update(msg Msg) ?(Model, ?EquivalentCmd) {\n\t_ = msg\n\tpanic("not implemented")\n}\n\nfn main() {\n\t_ := Model(ExampleModel{})\n\tprintln("ok")\n}\n'
			expected: 'ok'
		},
		InterfaceReturnCase{
			name:     'result_multi_return_wrapped_fn_alias'
			source:   'type Msg = string\n\ntype Cmd = fn () ?Msg\n\ntype EquivalentCmd = fn () ?Msg\n\ninterface Model {\n\tupdate(msg Msg) !(Model, ?Cmd)\n}\n\nstruct ExampleModel {}\n\nfn (_ ExampleModel) update(msg Msg) !(Model, ?EquivalentCmd) {\n\t_ = msg\n\tpanic("not implemented")\n}\n\nfn main() {\n\t_ := Model(ExampleModel{})\n\tprintln("ok")\n}\n'
			expected: 'ok'
		},
	]
	rejected := [
		InterfaceReturnCase{
			name:     'wrapped_fn_component_alias'
			source:   'type MyInt = int\n\ntype MathOp = fn (int, int) int\n\ntype AliasedMathOp = fn (MyInt, MyInt) MyInt\n\ninterface Calculator {\n\tget_operation() ?AliasedMathOp\n}\n\nstruct SimpleCalc {}\n\nfn (s SimpleCalc) get_operation() ?MathOp {\n\treturn fn (a int, b int) int {\n\t\treturn a + b\n\t}\n}\n\nfn main() {\n\t_ := Calculator(SimpleCalc{})\n}\n'
			expected: 'expected return type `?wrapped_fn_component_alias.AliasedMathOp`'
		},
		InterfaceReturnCase{
			name:     'multi_return_wrapped_fn_component_alias'
			source:   'type MyInt = int\n\ntype MathOp = fn (int, int) int\n\ntype AliasedMathOp = fn (MyInt, MyInt) MyInt\n\ninterface Calculator {\n\tget_operation() (int, ?AliasedMathOp)\n}\n\nstruct SimpleCalc {}\n\nfn (_ SimpleCalc) get_operation() (int, ?MathOp) {\n\tpanic("not implemented")\n}\n\nfn main() {\n\t_ := Calculator(SimpleCalc{})\n}\n'
			expected: 'expected return type `(int, ?multi_return_wrapped_fn_component_alias.AliasedMathOp)`'
		},
		InterfaceReturnCase{
			name:     'integer_conversion'
			source:   'interface Provider {\n\tvalue() int\n}\n\nstruct WideValue {}\n\nfn (w WideValue) value() i64 {\n\treturn 42\n}\n\nfn main() {\n\t_ := Provider(WideValue{})\n}\n'
			expected: 'expected return type `int`'
		},
		InterfaceReturnCase{
			name:     'float_conversion'
			source:   'interface Provider {\n\tvalue() f32\n}\n\nstruct WideValue {}\n\nfn (w WideValue) value() f64 {\n\treturn 42.0\n}\n\nfn main() {\n\t_ := Provider(WideValue{})\n}\n'
			expected: 'expected return type `f32`'
		},
	]
	program := os.join_path(root, 'accepted', 'program')
	accepted_job := spawn compile_interface_return_batch(program, accepted)
	rejected_result := compile_interface_return_batch(os.join_path(root, 'rejected', 'program'), rejected)
	accepted_result := accepted_job.wait()
	assert accepted_result.exit_code == 0, accepted_result.output
	run_interface_return_batch(program, accepted)
	check_interface_return_rejections(rejected_result, rejected)
}
