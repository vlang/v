// vtest batch: allowed
module c

import encoding.utf8.validate
import os
import strings
import time
import v.cmdexec
import v.flat
import v.markused
import v.parser
import v.pref
import v.transform
import v.types

fn test_indexed_interface_boxes_copy_from_array_storage() {
	root := os.join_path(os.vtmp_dir(), 'interface_array_box_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	c_path := os.join_path(root, 'output.c')
	source := os.join_path(@VEXEROOT, 'vlib', 'v', 'tests', 'interfaces',
		'interface_value_semantics_test.v')
	shared_v3 := os.getenv('V3_TEST_UNIT_SHARED_V3')
	compiler := if shared_v3 != '' { shared_v3 } else { @VEXE }
	compiled := os.exec([compiler, '-nocache', '-gc', 'none', '-o', c_path, source])
	assert compiled.exit_code == 0, compiled.output
	code := os.read_file(c_path)!
	for name in ['box_dynamic_element', 'box_fixed_element'] {
		start := code.last_index('IndexedReader ${name}(') or {
			panic('missing definition of ${name}')
		}
		body := code[start..].all_before('\n}')
		assert body.count('memdup(') == 1, body
		assert body.count('next_box_index(') == 1, body
		assert !body.contains('IndexedPayload __iface_src_'), body
		assert body.contains('._object_is_boxed = true'), body
	}
}

fn test_source_interface_dispatch_stays_available_to_cached_callers() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	used := {
		'main': true
	}
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.used_fns = &used
	g.set_cache_split(true)
	g.set_cache_const_modules(['net', 'proxy'], ['net'])
	// The cached proxy body may call any net interface method even when net
	// itself is rebuilt from source and that call is absent from markused.
	assert g.should_emit_interface_dispatch(flat.source_type_id('net.Dialer'), 'dial')
	assert g.should_emit_interface_dispatch(flat.source_type_id('net.Connection'), 'close')
	assert !g.should_emit_interface_dispatch(flat.source_type_id('LocalReader'), 'read')
	g.set_cache_split(false)
	assert !g.should_emit_interface_dispatch(flat.source_type_id('net.Dialer'), 'dial')
}

fn test_collect_interface_impls_includes_boxed_maps() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.interfaces[flat.source_type_id('Any')] = []string{}
	g.interface_boxed_types[interface_dispatch_boxed_type_key(flat.source_type_id('Any'), flat.source_type_id('map[string]int'))] = true
	g.interface_boxed_types_done = true

	g.collect_interface_impls()

	assert flat.source_type_id('map[string]int') in g.iface_impls[flat.source_type_id('Any')]
	assert g.iface_type_ids[interface_dispatch_boxed_type_key(flat.source_type_id('Any'), flat.source_type_id('map[string]int'))] > 0
}

fn test_interface_impls_preserves_qualified_identity_and_worker_lists() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	alpha_id := flat.source_type_id('alpha.Any')
	beta_id := flat.source_type_id('beta.Any')
	alpha_map_id := flat.source_type_id('map[string]int')
	beta_map_id := flat.source_type_id('map[string]bool')
	g.interfaces[flat.source_type_id('alpha.Any')] = []string{}
	g.interfaces[flat.source_type_id('beta.Any')] = []string{}
	g.interface_boxed_types[interface_dispatch_boxed_type_key(alpha_id, alpha_map_id)] = true
	g.interface_boxed_types[interface_dispatch_boxed_type_key(beta_id, beta_map_id)] = true
	g.interface_boxed_types_done = true

	// Empty interfaces also accept the builtin implementers discovered by the checker.
	mut alpha_impls := tc.interface_impl_names(alpha_id)
	mut beta_impls := tc.interface_impl_names(beta_id)
	alpha_impls << alpha_map_id
	beta_impls << beta_map_id
	assert beta_map_id !in alpha_impls
	assert alpha_map_id !in beta_impls
	alpha_map_index := alpha_impls.index(alpha_map_id)

	g.collect_interface_impls()

	assert g.iface_impls[alpha_id] == alpha_impls
	assert g.iface_impls[beta_id] == beta_impls
	$if !v3_no_parallel ? {
		mut published := clone_cgen_source_type_list_map(g.iface_impls)
		mut changed := published[alpha_id] or { panic('missing alpha implementation') }
		changed[alpha_map_index] = beta_map_id
		published[alpha_id] = changed
		mut expected_changed := alpha_impls.clone()
		expected_changed[alpha_map_index] = beta_map_id
		assert g.iface_impls[alpha_id] == alpha_impls
		assert published[alpha_id] == expected_changed
		assert published[beta_id] == beta_impls
	}
}

fn test_interface_init_typ_id_uses_canonical_source_value() {
	mut a := flat.FlatAst.new()
	iface_id := flat.source_type_id('Speaker')
	concrete_id := flat.source_type_id('Cat')
	obj := a.add_val(.ident, 'cat')
	object_start := a.children.len
	a.children << obj
	field := a.add_node(flat.Node{
		kind:           .field_init
		value:          '_object'
		children_start: i32(object_start)
		children_count: 1
	})
	init_start := a.children.len
	a.children << field
	init := a.add_node(flat.Node{
		kind:           .struct_init
		value:          'Speaker'
		children_start: i32(init_start)
		children_count: 1
	})
	// Canonical type operands retain their spelling only as a source ID.
	assert a.node(init).value == ''
	assert a.node(init).source_value_id() == iface_id
	mut tc := types.TypeChecker.new(&a)
	tc.cur_scope.insert_id(flat.source_type_id('cat'), 'cat', types.Type(types.Struct{ name_id: concrete_id }))
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.interfaces[flat.source_type_id('Speaker')] = []string{}
	g.iface_type_ids[interface_dispatch_boxed_type_key(iface_id, concrete_id)] = 7

	assert (g.interface_init_typ_id(*a.node(init)) or { 0 }) == 7
}

fn test_incremental_cgen_collects_interface_type_ids() {
	source_path := os.join_path(os.temp_dir(), 'v_incremental_cgen_interface_ids.v')
	os.write_file(source_path, 'module main

interface Speaker {
	speak() string
}

struct Cat {}

fn (cat Cat) speak() string {
	_ = cat
	return "cat"
}

fn selected_speaker() Speaker {
	return Cat{}
}

fn main() {
	println(selected_speaker().speak())
}
') or {
		panic(err)
	}
	defer {
		os.rm(source_path) or {}
	}
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_file(source_path)
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.diagnose_unknown_calls = true
	tc.diagnostic_files[source_path] = true
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, &tc)
	tc.annotate_types()
	used_fns := markused.mark_used(a, tc)
	mut g := FlatGen.new()
	g.set_cache_split(true)
	g.set_program_body_only(true)
	g.set_incremental_fn_names({
		'selected_speaker': true
	})
	c_source := g.gen_with_used_options(a, used_fns, &tc, true)
	assert g.iface_type_ids[interface_dispatch_boxed_type_key(flat.source_type_id('Speaker'), flat.source_type_id('Cat'))] > 0
	assert c_source.contains('selected_speaker'), c_source
	assert !c_source.contains('._typ = 0'), c_source
}

fn test_incremental_cgen_populates_shared_parameter_index() {
	source_path := os.join_path(os.temp_dir(), 'v_incremental_cgen_shared_params.v')
	os.write_file(source_path, 'module main

struct State {
	value int
}

fn read(shared state State) int {
	rlock state {
		return state.value
	}
}

fn selected_read(shared state State) int {
	return read(shared state)
}

fn main() {
	shared state := State{}
	println(selected_read(shared state))
}
') or {
		panic(err)
	}
	defer {
		os.rm(source_path) or {}
	}
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_file(source_path)
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.diagnose_unknown_calls = true
	tc.diagnostic_files[source_path] = true
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, &tc)
	tc.annotate_types()
	used_fns := markused.mark_used(a, tc)
	mut g := FlatGen.new()
	g.set_cache_split(true)
	g.set_program_body_only(true)
	g.set_incremental_fn_names({
		'selected_read': true
	})
	c_source := g.gen_with_used_options(a, used_fns, &tc, true)
	assert g.fn_param_is_shared('read', 0)
	assert c_source.contains('selected_read'), c_source
}

fn test_shared_library_exports_its_interface_dispatchers() {
	source_path := os.join_path(os.temp_dir(), 'v_shared_interface_exports.v')
	os.write_file(source_path, 'module main

interface Speaker {
	speak() string
}

struct Cat {}

fn (cat Cat) speak() string {
	_ = cat
	return "cat"
}

@[export: "make_speaker"]
fn make_speaker() Speaker {
	return Cat{}
}
') or {
		panic(err)
	}
	defer {
		os.rm(source_path) or {}
	}
	mut prefs := pref.new_preferences()
	prefs.is_shared = true
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_file(source_path)
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.diagnose_unknown_calls = true
	tc.diagnostic_files[source_path] = true
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, &tc)
	tc.annotate_types()
	used_fns := markused.mark_used(a, tc)
	mut g := FlatGen.new()
	g.set_shared(true)
	c_source := g.gen_with_used_options(a, used_fns, &tc, true)
	// A program that loads this library cannot dispatch `Cat` itself, so the
	// library exports its dispatcher, keyed by the type tag it boxed `Cat` with.
	id := g.iface_type_id(flat.source_type_id('Speaker'), flat.source_type_id('Cat'))
	assert id > 0
	assert c_source.contains('_v_interface_exports[] = {'), c_source
	assert c_source.contains('{"Speaker", "speak", ${id}u, (void*)Speaker__speak},'), c_source
}

// Literal-output tests must not inherit CI's VFLAGS: C flags disable the
// allocation-free code-generation path these tests are asserting.
fn run_literal_output_v(args []string, root string) os.Result {
	return cmdexec.run_in_merged_with_env(@VEXE, args, '', {
		'VEXE':   @VEXE
		'VFLAGS': ''
		'VTMP':   root
	})
}

fn retained_literal_output_c(root string, name string) !string {
	retained := os.ls(root)!.filter(it.starts_with('${name}.') && it.ends_with('.tmp.c'))
	assert retained.len == 1, retained.str()
	return os.join_path(root, retained[0])
}

fn windows_literal_output_source(program string) ?string {
	return platform_literal_output_source(program, 'windows')
}

fn platform_literal_output_source(program string, target_os string) ?string {
	target := pref.target_from(target_os, 'amd64') or { panic(err) }
	return literal_output_source_for_target(program, target, 'msvc')
}

const literal_output_bindings = 'module builtin
fn C.puts(const_msg &char) i32
fn C.write(fd i32, const_buf voidptr, count u32) i32
fn C._setmode(int, int) int
fn C.__android_log_print(priority i32, const_tag &char, const_format &char, opt ...voidptr) i32
fn C.WrappedNSLog(const_format &char, opt ...voidptr)
'

fn literal_output_source_for_target(program string, target pref.Target, cc string) ?string {
	root := os.join_path(os.vtmp_dir(), '${target.os}_literal_gen_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	bindings := os.join_path(root, 'bindings.c.v')
	source := os.join_path(root, 'main.v')
	os.write_file(bindings, literal_output_bindings) or { panic(err) }
	os.write_file(source, program) or { panic(err) }
	mut prefs := pref.new_preferences()
	prefs.target = target
	mut p := parser.Parser.new(prefs)
	p.parse_file(bindings)
	p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	return literal_output_from_ast(p.a, source, target, cc)
}

fn literal_output_from_ast(a &flat.FlatAst, source string, target pref.Target, cc string) ?string {
	mut tc := types.TypeChecker.new(a)
	tc.diagnostic_files[source] = true
	mut g := FlatGen.new()
	g.a = a
	g.tc = &tc
	g.set_target(target)
	g.set_ccompiler(cc)
	g.set_skip_enum_autostr(true)
	return g.literal_output_program()
}

fn test_posix_target_literal_output_has_no_includes() {
	$if windows || freestanding || vinix {
		return
	}
	// The bindings and the program contain no target-dependent V syntax.
	mut p := parser.Parser.new(pref.new_preferences())
	p.parse_text('bindings.c.v', literal_output_bindings)
	source := 'main.v'
	a := p.parse_text(source, 'println("Hello, World!")')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	for target_os in ['macos', 'freebsd', 'openbsd', 'netbsd', 'dragonfly', 'solaris', 'haiku',
		'qnx', 'serenity', 'termux'] {
		target := pref.target_from(target_os, 'amd64') or { panic(err) }
		code := literal_output_from_ast(a, source, target, 'clang') or {
			panic('${target_os} must use minimal literal output')
		}
		assert !code.contains('#include'), target_os
		assert code.contains('int main(void) {'), target_os
		assert code.contains('puts("Hello, World!");'), target_os
	}
}

fn test_empty_program_uses_minimal_output_like_a_literal() {
	for target_os in ['windows', 'linux', 'macos'] {
		target := pref.target_from(target_os, 'amd64') or { panic(err) }
		code := literal_output_source_for_target('// empty program\n', target, 'gcc') or {
			panic('${target_os} must use minimal output for an empty program')
		}
		assert code.len < 1000, code
		assert !code.contains('_vinit') && !code.contains('GC_') && !code.contains('#include'), code
		if target_os == 'windows' {
			assert code.contains('int wmain(void) {'), code
		} else {
			assert code.contains('int main(void) {'), code
		}
		assert code.contains('return 0;'), code
	}
}

fn test_empty_infinite_loop_uses_minimal_output() {
	for target_os in ['windows', 'linux', 'macos'] {
		target := pref.target_from(target_os, 'amd64') or { panic(err) }
		code := literal_output_source_for_target('fn main() {\n\tfor {}\n}\n', target, 'gcc') or {
			panic('${target_os} must use minimal output for an empty infinite loop')
		}
		assert code.len < 1000, code
		assert !code.contains('_vinit') && !code.contains('GC_') && !code.contains('#include'), code
		assert code.contains('for (;;) {'), code
		assert !code.contains('return 0;'), code
	}
}

fn test_discarded_literal_uses_minimal_output() {
	for target_os in ['windows', 'linux', 'macos'] {
		target := pref.target_from(target_os, 'amd64') or { panic(err) }
		code := literal_output_source_for_target('fn main() {\n\t_ := 123\n}\n', target, 'gcc') or {
			panic('${target_os} must use minimal output for a discarded literal')
		}
		assert code.len < 1000, code
		assert !code.contains('_vinit') && !code.contains('GC_') && !code.contains('#include'), code
		assert code.contains('return 0;'), code
	}
}

fn test_output_ordered_with_an_infinite_loop_keeps_the_runtime() {
	target := pref.target_from('linux', 'amd64') or { panic(err) }
	if _ := literal_output_source_for_target('fn main() {\n\tprintln("before")\n\tfor {}\n}\n',
		target, 'gcc') {
		assert false, 'output before an infinite loop must keep the runtime'
	}
	if _ := literal_output_source_for_target('fn main() {\n\tfor {}\n\tprintln("after")\n}\n',
		target, 'gcc') {
		assert false, 'output after an infinite loop must keep the runtime'
	}
	if _ := literal_output_source_for_target('fn main() {\n\tfor {\n\t\tprintln("x")\n\t}\n}\n',
		target, 'gcc') {
		assert false, 'a loop with a body is not an empty infinite loop'
	}
}

fn test_windows_literal_hello_has_no_headers_or_gc() {
	code := windows_literal_output_source('fn main() { println("hello world") }') or {
		panic('Windows ASCII hello must use minimal output')
	}
	assert code.len < 256, code
	// The driver links Windows executables with -municode, so the CRT calls wmain.
	assert code.contains('int wmain(void) {'), code
	assert !code.contains('int main('), code
	assert code.contains('int puts(const char* const_msg);'), code
	assert code.contains('_setmode(1, 0x8000);'), code
	assert !code.contains('#include') && !code.contains('GC_') && !code.contains('malloc'), code
	assert !code.contains('__SIZE_TYPE__') && !code.contains('__PTRDIFF_TYPE__'), code
	if _ := windows_literal_output_source('fn main() { println("привет") }') {
		assert false, 'Unicode console output needs the ordinary Windows runtime'
	}
}

const literal_native_stub_root = os.join_path(os.vtmp_dir(),
	'literal_native_stub_${os.getpid()}_${time.now().unix_nano()}')

struct LiteralNativeStub {
	name    string
	code    string
	sink    string
	symbols []string
	defines string
}

fn testsuite_end() {
	os.rmdir_all(literal_native_stub_root) or {}
}

fn test_windows_literal_output_retries_writes_and_preserves_bytes_and_order() ! {
	run_literal_native_stub('ordered')!
}

fn windows_literal_ordered_stub() LiteralNativeStub {
	code := windows_literal_output_source('fn main() { print("a\\x00b"); eprintln("c"); print("d") }') or {
		panic('Windows ASCII stream output must use minimal output')
	}
	assert code.contains('int _write(int fd, const void* const_buf, unsigned int count);'), code
	assert code.contains('int wmain(void) {'), code
	assert !code.contains('#include') && !code.contains('GC_'), code
	assert !code.contains('__SIZE_TYPE__') && !code.contains('__PTRDIFF_TYPE__'), code
	stub := '#include <assert.h>
#include <string.h>
int literal_main(void);
static int modes;
static int calls;
static const unsigned char expected[] = {97, 0, 98, 99, 10, 100};
static const int fds[] = {1, 1, 2, 1};
static const unsigned int counts[] = {3, 1, 2, 1};
static unsigned int consumed;
int _setmode(int fd, int mode) { assert(fd == ++modes && mode == 0x8000); return 0; }
int _write(int fd, const void* data, unsigned int count) {
 assert(calls < 4 && fd == fds[calls] && count == counts[calls]);
 unsigned int size = count > 2 ? 2 : count;
 assert(memcmp(data, expected + consumed, size) == 0);
 consumed += size;
 calls++;
 return (int)size;
}
int main(void) {
 assert(literal_main() == 0);
 assert(modes == 2 && calls == 4 && consumed == sizeof(expected));
 return 0;
}
'
	return LiteralNativeStub{
		name:    'ordered'
		code:    code
		sink:    stub
		symbols: ['_setmode', '_write']
	}
}

fn test_windows_literal_output_caps_crt_count_at_int_max() ! {
	run_literal_native_stub('large')!
}

fn windows_literal_large_stub() LiteralNativeStub {
	code := windows_literal_output_source('print("x")') or { panic('missing minimal output') }
	// Inject a large remaining length without allocating a multi-gigabyte literal.
	// The failing sink must see the bounded CRT count before the loop exits.
	large := code.replace('unsigned long long n = 1;', 'unsigned long long n = 2147483648ULL;')
	assert large != code
	stub := '#include <assert.h>
int literal_main(void);
static int calls;
int _setmode(int fd, int mode) { assert(fd == 1 && mode == 0x8000); return 0; }
int _write(int fd, const void* data, unsigned int count) {
 assert(fd == 1 && data && count == 2147483647U);
 calls++;
 return -1;
}
int main(void) { assert(literal_main() == 0 && calls == 1); return 0; }
'
	return LiteralNativeStub{
		name:    'large'
		code:    large
		sink:    stub
		symbols: ['_setmode', '_write']
	}
}

fn run_literal_native_stub(name string) ! {
	root := literal_native_stub_root
	binary := os.join_path(root, 'probe' + $if windows { '.exe' } $else { '' })
	if !os.is_file(binary) {
		build_literal_native_stubs(root, binary)!
	}
	batch := os.getenv('VTEST_ONLY_FN') == ''
	completion := os.join_path(root, 'stubs.passed')
	if batch && os.is_file(completion) {
		return
	}
	run := cmdexec.run(binary, [if batch { 'all' } else { name }])
	assert run.exit_code == 0, run.output
	if batch {
		os.write_file(completion, '')!
	}
}

fn build_literal_native_stubs(root string, binary string) ! {
	os.mkdir_all(root)!
	stubs := [windows_literal_ordered_stub(), windows_literal_large_stub(), ...android_literal_stubs(),
		ios_literal_stub()]
	mut sources := []string{}
	mut declarations := []string{}
	mut cases := []string{}
	mut checks := []string{}
	for stub in stubs {
		name := stub.name
		entry := 'test_${name}'
		literal := 'literal_${name}'
		// Only the fixture's entry point and sinks need distinct external names.
		// Separate translation units keep each logger's macros and state local.
		mut aliases := []string{}
		for i, symbol in stub.symbols {
			aliases << symbol + '('
			aliases << '${name}_sink${i}('
		}
		generated := os.join_path(root, '${name}_generated.c')
		sink := os.join_path(root, '${name}_sink.c')
		code := stub.code.replace_each(['int wmain(void)', 'int ${literal}(void)', 'int main(void)',
			'int ${literal}(void)', ...aliases])
		harness := stub.sink.replace_each(['literal_main(', '${literal}(', 'int main(void)',
			'int ${entry}(void)', ...aliases])
		os.write_file(generated, stub.defines + code)!
		os.write_file(sink, stub.defines + harness)!
		sources << [generated, sink]
		declarations << 'int ${entry}(void);'
		cases << ' if (strcmp(argv[1], "${name}") == 0) return ${entry}();'
		checks << '  if (${entry}() != 0) return 1;'
	}
	dispatch := os.join_path(root, 'main.c')
	os.write_file(dispatch, '#include <string.h>
${declarations.join('\n')}
int main(int argc, char **argv) {
 if (argc != 2) return 1;
 if (strcmp(argv[1], "all") == 0) {
${checks.join('\n')}
  return 0;
 }
${cases.join('\n')}
 return 1;
}
')!
	compiler := $if windows { 'gcc' } $else { 'cc' }
	compiled := cmdexec.run(compiler, ['-std=c11', '-Werror', '-Wall', '-Wextra', '-o', binary,
		...sources, dispatch])
	assert compiled.exit_code == 0, compiled.output
}

fn test_android_literal_output_preserves_log_priority_format_tag_and_order() ! {
	for name in ['android_default', 'android_appname', 'android_custom'] {
		run_literal_native_stub(name)!
	}
}

fn android_literal_stubs() []LiteralNativeStub {
	code := platform_literal_output_source('fn main() { print("100%"); println("a\\x00b"); eprint("c"); eprintln("d") }', 'android') or {
		panic('Android literals must use the native logger')
	}
	assert code.contains('int __android_log_print('), code
	assert !code.contains('#include') && !code.contains('GC_') && !code.contains('puts('), code
	stub := '#include <assert.h>
#include <stdarg.h>
#include <stdio.h>
#include <string.h>
#ifndef EXPECTED_TAG
#define EXPECTED_TAG "\\\"V\\\""
#endif
int literal_main(void);
static int calls;
static const int priorities[] = {4, 4, 6, 6};
static const char* formats[] = {"%.*s\\n", "%.*s\\n", "%.*s", "%.*s\\n"};
static const char* messages[] = {"100%\\n", "a\\n", "c", "d\\n"};
int __android_log_print(int priority, const char* tag, const char* format, ...) {
 assert(calls < 4 && priority == priorities[calls]);
 assert(strcmp(tag, EXPECTED_TAG) == 0 && strcmp(format, formats[calls]) == 0);
 char output[32];
 va_list args;
 va_start(args, format);
 int result = vsnprintf(output, sizeof(output), format, args);
 va_end(args);
 assert(strcmp(output, messages[calls]) == 0);
 calls++;
 return result;
}
int main(void) { assert(literal_main() == 0 && calls == 4); return 0; }
'
	mut stubs := []LiteralNativeStub{}
	for name, defines in {
		'android_default': ''
		'android_appname': '#define APPNAME sample\n#define EXPECTED_TAG "sample"\n'
		'android_custom':  '#define V_ANDROID_LOG_TAG chosen\n#define EXPECTED_TAG "chosen"\n'
	} {
		stubs << LiteralNativeStub{
			name:    name
			code:    code
			sink:    stub
			symbols: ['__android_log_print']
			defines: defines
		}
	}
	return stubs
}

fn test_ios_literal_output_preserves_native_logger_and_order() ! {
	run_literal_native_stub('ios')!
}

fn ios_literal_stub() LiteralNativeStub {
	code := platform_literal_output_source('fn main() { print("a"); eprint("b"); println("c"); eprintln("привет") }', 'ios') or {
		panic('iOS literals must use the native logger')
	}
	assert code.contains('void WrappedNSLog(const char* const_format, ...);'), code
	assert !code.contains('#include') && !code.contains('GC_') && !code.contains('puts('), code
	if _ := platform_literal_output_source('println("100%")', 'ios') {
		assert false, 'format directives need the ordinary iOS runtime'
	}
	stub := '#include <assert.h>
#include <string.h>
int literal_main(void);
static int calls;
static const char* messages[] = {"a", "b", "c", "привет"};
void WrappedNSLog(const char* format, ...) {
 assert(calls < 4 && strcmp(format, messages[calls]) == 0);
 calls++;
}
int main(void) { assert(literal_main() == 0 && calls == 4); return 0; }
'
	return LiteralNativeStub{
		name:    'ios'
		code:    code
		sink:    stub
		symbols: ['WrappedNSLog']
	}
}

fn test_literal_platform_loggers_link_only_their_native_dependencies() {
	mut g := FlatGen.new()
	g.compiler_vroot = @VEXEROOT
	g.set_target(pref.target_from('android', 'arm64')!)
	assert g.literal_output_c_flags() == ['-llog']
	g.set_target(pref.target_from('ios', 'arm64')!)
	assert g.literal_output_c_flags() == [
		os.join_path(@VEXEROOT, 'thirdparty', 'ios', 'ios.o'),
		'-framework',
		'Foundation',
	]
	for source in [os.join_path(@VEXEROOT, 'vlib', 'builtin', 'cfns.c.v'), '/cache/builtin.vh'] {
		mut a := flat.FlatAst.new()
		a.add_node(flat.Node{ kind: .file, value: source })
		a.add_node(flat.Node{ kind: .c_fn_decl, value: 'WrappedNSLog' })
		if source.ends_with('.vh') {
			a.cached_header_sources[source] = os.join_path(@VEXEROOT, 'vlib', 'builtin', 'array.v')
		}
		g.a = &a
		g.compiler_vroot = ''
		assert g.literal_output_c_flags()[0] == os.join_path(@VEXEROOT, 'thirdparty', 'ios', 'ios.o')
	}
}

fn test_windows_literal_cli_output_matches_native_crt_declarations() ! {
	root := os.join_path(os.vtmp_dir(), 'windows_literal_cli_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	c_file := os.join_path(root, 'main.c')
	oracle := os.join_path(root, 'oracle.c')
	object := os.join_path(root, 'main.o')
	mingw := os.find_abs_path_of_executable('x86_64-w64-mingw32-gcc') or { '' }
	for program in ['fn main() { println("hello world") }',
		'fn main() { print("a\\x00b"); eprintln("c"); print("d") }'] {
		os.write_file(source, program)!
		for cc in ['clang', 'msvc'] {
			generated := run_literal_output_v(['-nocache', '-os', 'windows', '-arch', 'amd64',
				'-cc', cc, '-o', c_file, source], root)
			assert generated.exit_code == 0, generated.output
			code := os.read_file(c_file)!
			assert code.len < 2048, code
			assert !code.contains('#include') && !code.contains('GC_') && !code.contains('malloc'), code
			assert !code.contains('__SIZE_TYPE__') && !code.contains('__PTRDIFF_TYPE__'), code
			if mingw.len > 0 {
				// Rename only the oracle's declarations: SDK dllimport attributes concern
				// linkage, while typed pointer assignments check the generated ABI.
				renamed := code.replace_each(['_setmode(', 'oracle_setmode(', '_write(', 'oracle_write(',
					'puts(', 'oracle_puts('])
				mut checks := '\n__typeof__(&oracle_setmode) abi_setmode = &_setmode;\n'
				if code.contains('_write(') {
					checks += '__typeof__(&oracle_write) abi_write = &_write;\n'
				}
				if code.contains('puts(') {
					checks += '__typeof__(&oracle_puts) abi_puts = &puts;\n'
				}
				os.write_file(oracle, '#include <stdio.h>\n#include <io.h>\n#include <fcntl.h>\n#if _O_BINARY != 0x8000\n#error unexpected binary mode\n#endif\n' + renamed + checks)!
				for file in [c_file, oracle] {
					compiled := cmdexec.run(mingw, ['-std=c11', '-Werror', '-Wall', '-Wextra',
						'-c', file, '-o', object])
					assert compiled.exit_code == 0, compiled.output
				}
			}
		}
	}
	os.write_file(source, 'fn main() { println("привет") }')!
	generated := run_literal_output_v(['-nocache', '-gc', 'none', '-os', 'windows', '-arch', 'amd64',
		'-o', c_file, source], root)
	assert generated.exit_code == 0, generated.output
	assert os.read_file(c_file)!.contains('MultiByteToWideChar'), 'Unicode console support must remain reachable'
}

fn test_portable_literal_output_retains_snapshot_runtime_and_metadata() {
	$if !macos && !linux && !freebsd && !openbsd {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'literal_cross_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	code_file := os.join_path(root, 'main.c')
	os.write_file(source, "fn main() { println('portable literal') }\n")!
	for flags in [['-os', 'cross'], ['-cross']] {
		mut args := flags.clone()
		args << ['-o', code_file, source]
		generated := run_literal_output_v(args, root)
		assert generated.exit_code == 0, generated.output
		code := os.read_file(code_file)!
		// The C compiler's target decides the width of `int`.
		assert !code.contains('#error "this C was generated by `v -os cross`'), flags.str()
		assert code.contains('typedef i32 __v_int;'), flags.str()
		assert code.contains('#define CUSTOM_DEFINE_cross'), flags.str()
		assert code.contains('#define CUSTOM_DEFINE_no_backtrace'), flags.str()
		assert code.contains('static inline byte atomic_fetch_add_byte('), flags.str()
		assert code.contains('portable literal'), flags.str()
	}
	// Ordinary host output remains allocation-free after snapshot generation.
	generated := run_literal_output_v(['-o', code_file, source], root)
	assert generated.exit_code == 0, generated.output
	code := os.read_file(code_file)!
	assert code.len < 256 && code.contains('puts("portable literal")'), code
	assert !code.contains('atomic_') && !code.contains('GC_'), code
}

fn test_literal_output_keeps_bytes_streams_and_call_order() {
	$if !macos && !linux && !freebsd && !openbsd {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'literal_output_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	binary := os.join_path(root, 'main')
	os.write_file(source, 'fn main() {
	print("100% ")
	println("one\\x00two")
	println(r"\\n\\t")
	eprint("error ")
	eprintln("привет")
	println("quoted \\"text\\" \\\\")
}
')!
	for cc in ['clang', 'tcc'] {
		mut flags := ['-cc', cc, '-showcc', '-no-retry-compilation']
		if cc == 'clang' {
			flags << '-keepc'
		}
		compiled := run_literal_output_v([...flags, '-o', binary, source], root)
		assert compiled.exit_code == 0, compiled.output
		assert !compiled.output.contains('atomic_') && !compiled.output.contains('libgc'), compiled.output
		mut process := os.new_process(binary)
		process.set_redirect_stdio()
		process.run()
		stdout := process.stdout_slurp()
		stderr := process.stderr_slurp()
		process.wait()
		assert process.code == 0, process.err
		process.close()
		assert stdout == '100% one\x00two\n\\n\\t\nquoted "text" \\\n', stdout.bytes().str()
		assert stderr == 'error привет\n', stderr
	}
	// The emitted C needs no runtime objects, collector, or extra library flags.
	code_file := retained_literal_output_c(root, 'main')!
	code := os.read_file(code_file)!
	assert code.contains('__PTRDIFF_TYPE__ write('), code
	assert !code.contains('GC_') && !code.contains('malloc') && !code.contains('#include'), code
	compiled_c := cmdexec.run('clang', ['-Werror', '-Wall', '-Wextra', '-o', binary, code_file])
	assert compiled_c.exit_code == 0, compiled_c.output
}

fn test_literal_output_with_empty_strings_and_explicit_main() {
	$if !macos && !linux && !freebsd && !openbsd {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'literal_empty_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	for index, program in ['fn main() { println("") }', 'print("")\neprint("")'] {
		os.write_file(source, program)!
		name := 'empty_${index}'
		binary := os.join_path(root, name)
		run := run_literal_output_v(['-no-retry-compilation', '-keepc', '-o', binary, 'run', source], root)
		assert run.exit_code == 0, run.output
		assert run.output == if program.contains('println') { '\n' } else { '' }, run.output
		code := os.read_file(retained_literal_output_c(root, name)!)!
		assert code.len < 256 && !code.contains('gc_'), code
	}
}

fn test_literal_output_with_file_list_preserves_closure_initialization() {
	$if !macos && !linux && !freebsd && !openbsd {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'literal_file_list_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	listed_source := os.join_path(root, 'extra.v')
	os.write_file(source, 'println("main literal")\n')!
	os.write_file(listed_source, 'module main
fn init() {
	value := "closure init"
	captured := fn [value] () { println(value) }
	captured()
}
')!
	run := run_literal_output_v(['-nocache', '-cc', 'clang', '-gc', 'none', '-no-retry-compilation',
		'-file-list', listed_source, 'run', source], root)
	assert run.exit_code == 0, run.output
	assert run.output == 'closure init\nmain literal\n', run.output
}

fn test_literal_output_preserves_freestanding_runtime() {
	$if !macos && !linux && !freebsd && !openbsd {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'literal_freestanding_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	code_file := os.join_path(root, 'main.c')
	os.write_file(source, 'fn main() { println("freestanding literal") }\n')!
	for flags in [['-freestanding'], ['-d', 'freestanding']] {
		mut args := ['-nocache', '-gc', 'none']
		args << flags
		args << ['-o', code_file, source]
		generated := run_literal_output_v(args, root)
		assert generated.exit_code == 0, generated.output
		code := os.read_file(code_file)!
		assert code.contains('void println(string s) {'), code
		assert code.contains('bare_print(s.str,'), code
	}
}

fn test_nonliteral_program_preserves_gc_and_initialization() {
	$if !macos && !linux && !freebsd && !openbsd {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'literal_gc_guard_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	binary := os.join_path(root, 'main')
	os.write_file(source, 'fn init() { println("init") }
fn cleanup() { println("cleanup") }
fn main() {
	mut values := []string{}
	values << "hello"
	gc_collect()
	println(values.join(" "))
}
')!
	run := run_literal_output_v(['-gc', 'boehm', '-no-retry-compilation', '-keepc', '-o', binary,
		'run', source], root)
	assert run.exit_code == 0, run.output
	assert run.output == 'init\nhello\ncleanup\n', run.output
	code := os.read_file(retained_literal_output_c(root, 'main')!)!
	assert code.contains('gc_runtime_init'), code
	assert code.contains('v_gc_malloc'), code
}

fn test_literal_output_retries_partial_writes() {
	$if !macos && !linux && !freebsd && !openbsd {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'literal_partial_write_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	code_file := os.join_path(root, 'main.c')
	stub_file := os.join_path(root, 'partial.c')
	binary := os.join_path(root, 'main')
	code := literal_output_source_for_target('println("abcd\\x00e")', pref.host_target(), 'clang') or {
		panic('POSIX literals must use minimal output')
	}
	os.write_file(code_file, code)!
	// A short-writing sink independently checks every byte and the remaining
	// length on each call, including the NUL byte and appended newline.
	os.write_file(stub_file, '#include <assert.h>
#include <stddef.h>
#include <string.h>
static const unsigned char expected[] = {97, 98, 99, 100, 0, 101, 10};
static size_t consumed;
static int calls;
long write(int fd, const void* buffer, size_t count) {
 assert(fd == 1 && count == sizeof(expected) - consumed);
 size_t size = count > 2 ? 2 : count;
 assert(memcmp(buffer, expected + consumed, size) == 0);
 consumed += size;
 calls++;
 return (long)size;
}
__attribute__((destructor)) static void verify(void) {
 assert(consumed == sizeof(expected) && calls == 4);
}
')!
	compiled := cmdexec.run('clang', ['-Werror', '-Wall', '-Wextra', '-o', binary, code_file,
		stub_file])
	assert compiled.exit_code == 0, compiled.output
	run := cmdexec.run(binary, [])
	assert run.exit_code == 0, run.output
}

fn formatted_enum_interp_c_expr(format string) string {
	mut a := flat.FlatAst.new()
	value_id := a.add_val(.int_literal, '5')
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	assert g.gen_formatted_string_interp_child_expr(value_id, types.Enum{
		name_id: flat.source_type_id('Color')
	}, format)
	return g.sb.str()
}

fn formatted_u8_interp_c_expr(format string) string {
	mut a := flat.FlatAst.new()
	value_id := a.add_val(.int_literal, '102')
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	assert g.gen_formatted_string_interp_child_expr(value_id, types.Type(types.u8_), format)
	return g.sb.str()
}

fn test_voidptr_function_value_detection_prefers_explicit_node_type() {
	mut a := flat.FlatAst.new()
	stale_id := a.add_node(flat.Node{
		kind:  .ident
		value: 'callback'
		typ:   flat.source_type_id('fn ()')
	})
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('gg.WindowReadbackId')] = []types.StructField{}
	tc.struct_modules[flat.source_type_id('gg.WindowReadbackId')] = 'gg'
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	value_node := flat.Node{
		kind:  .ident
		value: 'request'
		typ:   flat.source_type_id('gg.WindowReadbackId')
	}
	assert type_is_fn_value(g.usable_expr_type(stale_id))
	assert !g.node_is_fn_value_for_voidptr(stale_id, value_node)
}

fn test_cached_string_literal_table_preserves_explicit_initializers() {
	mut g := FlatGen.new()
	g.cache_stable_symbols = true
	g.intern_string('literal')
	g.string_literals()
	assert g.sb.str() == 'static const string _s0 = {(u8*)"literal", 7, 1};\n\n'
}

// regular_string_literal_table returns a noncached literal table holding `entries`.
fn regular_string_literal_table(entries string) string {
	return '#pragma push_macro("_SL")\n#undef _SL\n#define _SL(id, s, n) static const string id = {(u8*)s, n, 1}\n${entries}#undef _SL\n#pragma pop_macro("_SL")\n\n'
}

fn test_string_literal_table_uses_declaration_macros_in_regular_and_split_c_output() {
	for split in [false, true] {
		mut g := FlatGen.new()
		g.cache_split = split
		g.intern_string('literal')
		g.string_literals()
		assert g.sb.str() == regular_string_literal_table('_SL(_s0, "literal", 7);\n')
	}
}

fn test_cross_string_literal_declarations_preserve_byte_lengths() {
	for ccompiler in ['clang', 'gcc', 'tcc', 'msvc'] {
		mut g := FlatGen.new()
		g.ccompiler = ccompiler
		g.set_output_cross_c(true)
		g.intern_string('a\x00b')
		g.string_literals()
		assert g.sb.str() == regular_string_literal_table('_SL(_s0, "a\\000b", 3);\n')
	}
}

fn test_long_string_literal_table_entries_split_without_changing_bytes() {
	// The compiler's embedded C prelude exceeds MSVC's per-literal limit.
	value := ('prelude\\\"\n\t\r\x00\x7f' + 'x'.repeat(501)).repeat(40)
	for stable in [false, true] {
		for split in [false, true] {
			mut g := FlatGen.new()
			g.cache_stable_symbols = stable
			g.cache_split = split
			g.ccompiler = 'msvc'
			g.intern_string(value)
			g.string_literals()
			output := g.sb.str()
			assert output.contains('"\n"')
			for line in output.split_into_lines() {
				assert line.len < 4095
			}
			joined := output.replace('"\n"', '')
			if stable {
				assert joined == 'static const string _s0 = {(u8*)"${c_escape(value)}", ${value.len}, 1};\n\n'
			} else {
				assert joined == regular_string_literal_table('_SL(_s0, "${c_escape(value)}", ${value.len});\n')
			}
		}
	}
}

fn test_string_literal_macros_preserve_c_names() {
	root := os.join_path(os.vtmp_dir(), 'string_literal_c_names_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	header := os.join_path(root, 'binding.h')
	// The function must not expand the helper, and the header's own `_SL` macro
	// must still be defined after the literal table: without it the call returns 40.
	os.write_file(header, 'static inline int _SL(void) { return 40; }\n#define _SL() (_SL() + 2)\n')!
	os.write_file(source, 'module main
#include "${header.replace('\\', '/')}"
#include "@VEXEROOT/vlib/v/gen/c/testdata/string_literal_members.h"
fn C._SL() int
@[typedef]
struct C.LiteralMembers {
mut:
	_s0 int
	_s1 int
}
fn main() {
	mut value := C.LiteralMembers{_s0: 7, _s1: 11}
	value._s0 += 1
	println("member \${value._s0}, \${value._s1}")
	result := C._SL()
	println("binding: \${result}")
}
')!
	mut modes := [['-keepc'], ['-nocache'], ['-nocache', '-no-parallel']]
	$if bsd || linux {
		modes << ['-nocache', '-parallel-cc']
	}
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	cc := $if windows { 'gcc' } $else { 'clang' }
	mut compiler_flags := ['-gc', 'none', '-cc', cc, '-no-retry-compilation', '-showcc']
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			// Keep the inferred define order to share the module cache.
			compiler_flags << '-glibc'
		}
	}
	mut jobs := []thread os.Result{}
	mut binaries := []string{}
	for i, mode in modes {
		binary := os.join_path(root, 'main_${i}')
		binaries << binary
		mut flags := [...compiler_flags, '-o', binary, ...mode]
		$if linux {
			if '-nocache' in mode && os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
				flags << ['-d', 'no_segfault_handler']
			}
		}
		jobs << spawn cmdexec.run(@VEXE, [...flags, source])
	}
	builds := jobs.wait()
	for i, compiled in builds {
		mode := modes[i]
		assert compiled.exit_code == 0, '${mode}: ${compiled.output}'
		if '-parallel-cc' in mode {
			// Opaque header ownership requires the single-unit fallback.
			assert compiled.output.contains('src.c'), compiled.output
			assert !compiled.output.contains('unit_0.c'), compiled.output
			assert !compiled.output.contains('unit_1.c'), compiled.output
		}
		run := cmdexec.run(binaries[i], [])
		assert run.exit_code == 0, run.output
		assert run.output == 'member 8, 11\nbinding: 42\n', run.output
	}
}

fn test_character_interpolation_uses_rune_text() {
	assert formatted_u8_interp_c_expr('1c') == 'rune__str((u32)(102))'
	assert formatted_u8_interp_c_expr('3c') == 'v_string_pad(rune__str((u32)(102)), 3, 0)'
}

fn test_character_interpolation_unwraps_integer_alias() {
	mut a := flat.FlatAst.new()
	value_id := a.add_val(.int_literal, '65')
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	assert g.gen_formatted_string_interp_child_expr(value_id, types.Alias{
		name_id:   flat.source_type_id('Code')
		base_type: &types.Type(types.u8_)
	}, 'c')
	assert g.sb.str() == 'rune__str((u32)(65))'
}

fn test_width_only_enum_interpolation_uses_enum_text() {
	assert formatted_enum_interp_c_expr('8') == 'v_string_pad(Color__autostr(5), 8, 0)'
	assert formatted_enum_interp_c_expr('-8') == 'v_string_pad(Color__autostr(5), 8, 1)'
	assert formatted_enum_interp_c_expr('08') == 'v_string_zpad(Color__autostr(5), 8)'
	assert formatted_enum_interp_c_expr('8d') == 'v_string_pad(i64__str((i64)(5)), 8, 0)'
}

fn test_ierror_interpolation_uses_dynamic_message_dispatch() {
	mut a := flat.FlatAst.new()
	err_id := a.add_node(flat.Node{
		kind:  .ident
		value: 'err'
		typ:   flat.source_type_id('IError')
	})
	a.children << err_id
	interp_id := a.add_node(flat.Node{
		kind:           .string_interp
		children_start: 0
		children_count: 1
	})
	mut tc := types.TypeChecker.new(&a)
	tc.register_synth_type(err_id, types.Type(types.Interface{
		name_id: flat.source_type_id('IError')
	}))
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.gen_string_interp(a.nodes[int(interp_id)])
	assert g.sb.str() == 'string_plus_many(1, (string[1]){({ IError _ierror_msg0 = err; IError__msg(&_ierror_msg0); })})'
}

fn test_lowered_string_join_keeps_source_identifiers_out_of_its_temporary_namespace() {
	mut a := flat.FlatAst.new()
	name := '__j0'
	part := a.add_node(flat.Node{
		kind:  .ident
		value: name
		typ:   flat.source_type_string
	})
	a.children << part
	a.children << part
	mut tc := types.TypeChecker.new(&a)
	tc.cur_scope.insert_id(flat.source_type_id(name), name, types.Type(types.string_))
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.gen_string_interp(flat.Node{
		kind:           .string_interp
		value:          '__v_string_join'
		typ:            flat.source_type_string
		children_count: 2
	})
	output := g.sb.str()
	assert output.contains('string ${name}[2];')
	assert output.contains('${name}[0] = ${g.cname(name)};')
	assert output.contains('${name}[1] = ${g.cname(name)};')
	assert g.cname(name) != name
	assert output.contains('string_plus_many(2, ${name})')
}

fn test_string_literal_tables_escape_non_ascii_bytes() {
	assert c_segmented_string_literal('\xc3\x80\xc0\xaf\xf0\x9f\xff7') == '"\\303\\200\\300\\257\\360\\237\\3777"'
	for stable in [false, true] {
		mut g := FlatGen.new()
		g.cache_stable_symbols = stable
		g.intern_string('\xc3\x80\xc0\xaf\xf0\x9f\xff7')
		g.string_literals()
		output := g.sb.str()
		assert output.contains('"\\303\\200\\300\\257\\360\\237\\3777", 8')
		assert output.bytes().all(it < 128)
	}
	// Header filenames retain their original UTF-8 spelling.
	assert c_escape('résumé.h') == 'résumé.h'
}

fn test_string_literal_byte_escapes_respect_chunk_bounds() {
	mut raw := []u8{cap: 2048}
	for _ in 0 .. 8 {
		for byte in 0 .. 256 {
			raw << u8(byte)
		}
	}
	mut escaped := strings.new_builder(raw.len * 4)
	c_literal_escape_into(mut escaped, raw.bytestr())
	output := escaped.str()
	assert output.contains('"\n"')
	assert output.bytes().all(it < 128)
	for line in output.split_into_lines() {
		assert line.len <= c_string_literal_chunk_len + 2
	}
}

fn test_string_literal_bytes_round_trip_through_native_c() ! {
	dir := os.join_path(os.vtmp_dir(), 'string_literal_bytes_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	mut literal := strings.new_builder(1024)
	for byte in 0 .. 256 {
		literal.write_string('\\x${byte:02x}')
	}
	literal_text := literal.str().repeat(4)
	source := os.join_path(dir, 'main.v')
	os.write_file(source, "const constant_bytes = '${literal_text}'
const constant_adjacency = '\\xff7'
const aggregate_bytes = ['\\xff7', '\\x80']!

fn main() {
	bytes := '${literal_text}'
	assert bytes.len == 1024
	assert constant_bytes.len == 1024
	for i in 0 .. 1024 {
		assert bytes[i] == u8(i % 256)
		assert constant_bytes[i] == u8(i % 256)
	}
	assert constant_adjacency.bytes() == [u8(255), 55]
	assert aggregate_bytes[0].bytes() == [u8(255), 55]
	assert aggregate_bytes[1].bytes() == [u8(128)]
	assert '\\xff7'.bytes() == [u8(255), 55]
	assert '\\x007'.bytes() == [u8(0), 55]
	assert 'é🍀'.bytes() == [u8(195), 169, 240, 159, 141, 128]
	boundary := '${'a'.repeat(511)}é🍀'
	assert boundary[511..].bytes() == [u8(195), 169, 240, 159, 141, 128]
}
")!
	c_file := os.join_path(dir, 'windows.c')
	generation := spawn cmdexec.run(@VEXE, ['-no-retry-compilation', '-os', 'windows', '-cc', 'msvc',
		'-o', c_file, source])
	binary := os.join_path(dir, 'program' + $if windows { '.exe' } $else { '' })
	compiled := cmdexec.run(@VEXE, ['-no-retry-compilation', '-nocache', '-gc', 'none', '-cc',
		@CCOMPILER, '-o', binary, source])
	generated := generation.wait()
	assert generated.exit_code == 0, generated.output
	c_source := os.read_file(c_file)!
	assert validate.utf8_string(c_source)
	assert c_source.contains('\\3777')
	assert compiled.exit_code == 0, compiled.output
	ran := cmdexec.run(binary, [])
	assert ran.exit_code == 0, ran.output
}

fn test_byte_global_object_and_callback_compile_and_run() {
	test_dir := os.join_path(os.vtmp_dir(), 'cgen_byte_global_${os.getpid()}')
	os.mkdir_all(test_dir) or { panic(err) }
	defer {
		os.rmdir_all(test_dir) or {}
	}
	// V's own Windows clang command passes -municode, which the generated `wmain` entry needs.
	municode := $if windows { ['-municode'] } $else { []string{} }
	// A Windows `clang` usually targets the MSVC ABI, which has neither -municode
	// nor libm and libpthread, so use the MinGW gcc there.
	cc := $if windows { 'gcc' } $else { 'clang' }
	// The Windows builtin calls helpers of its native object (`#flag .../core_windows.o`),
	// which a direct C compile has to link as well.
	native_sources := $if windows {
		[os.join_path(@VEXEROOT, 'vlib', 'builtin', 'core_windows.c')]
	} $else {
		[]string{}
	}
	for fixture, source in {
		'scalar':   'module main
__global byte int
fn update() { byte = 8; byte += 2; byte++; byte-- }
fn read() int { return byte }
fn main() {
	println(byte)
	update()
	println(read())
	byte = 12
	println(byte)
	println(read())
}
'
		'function': 'module main
__global byte fn (int) int
fn increment(value int) int { return value + 1 }
fn main() { byte = increment; println(byte(8)) }
'
	} {
		v_file := os.join_path(test_dir, '${fixture}.v')
		c_file := os.join_path(test_dir, '${fixture}.c')
		bin_file := os.join_path(test_dir, fixture)
		os.write_file(v_file, source) or { panic(err) }
		// This fixture links C directly and tests global initializers, independently
		// of the native signal helper that ordinary V builds link automatically.
		generated := cmdexec.run(@VEXE, ['-d', 'no_segfault_handler', '-gc', 'none', '-enable-globals',
			'-cc', cc, '-o', c_file, v_file])
		assert generated.exit_code == 0, generated.output
		compiled := cmdexec.run(cc, ['-std=gnu11', ...municode, '-o', bin_file, c_file,
			...native_sources, '-lm', '-lpthread'])
		assert compiled.exit_code == 0, compiled.output
		executed := cmdexec.run(bin_file, [])
		assert executed.exit_code == 0, executed.output
		assert executed.output == if fixture == 'scalar' { '0\n10\n12\n12\n' } else { '9\n' }
	}
}

fn test_byte_global_symbol_mapping_preserves_external_names() {
	mut g := FlatGen.new()
	assert g.global_c_name('byte') != 'byte'
	assert g.global_c_name('main.byte') == g.global_c_name('byte')
	assert g.global_c_name('worker.byte') == 'worker__byte'
	assert g.global_c_name('C.byte') == 'byte'
	g.export_global_names['byte'] = 'external_byte'
	assert g.global_c_name('byte') == 'external_byte'
	g.export_global_names.clear()
	g.c_extern_global_names['byte'] = 'external_byte'
	assert g.global_c_name('byte') == 'external_byte'
}
