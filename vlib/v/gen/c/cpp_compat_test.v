module c

import os
import time
import v.cmdexec
import v.flat
import v.types

fn cpp_test_compiler() ?string {
	return os.find_abs_path_of_executable(os.getenv_opt('CXX') or { 'g++' }) or { return none }
}

fn cpp_test_standards() []string {
	if standard := os.getenv_opt('V_CPP_TEST_STANDARD') {
		return [standard]
	}
	return ['c++11', 'c++20']
}

fn cpp_test_gen() &FlatGen {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	tc.structs[flat.source_type_id('Pair')] = [
		types.StructField{ name: 'first', typ: types.Type(types.int_) },
		types.StructField{ name: 'second', typ: types.Type(types.int_) },
	]
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc
	g.ccompiler = 'cplusplus'
	return &g
}

fn test_cpp_initializer_keeps_source_evaluation_order() {
	mut g := cpp_test_gen()
	g.write('(Pair){.second = next(2), .first = next(1)}')
	g.cpp_order_struct_initializer(0, 'Pair', flat.source_type_id('Pair'))
	source := g.sb.str()
	second_evaluation := source.index('next(2)') or { panic(source) }
	first_evaluation := source.index('next(1)') or { panic(source) }
	first_field := source.index('.first =') or { panic(source) }
	second_field := source.index('.second =') or { panic(source) }
	assert second_evaluation < first_evaluation
	assert first_field < second_field
	assert source.count('next(2)') == 1
	assert source.count('next(1)') == 1
	assert !source.contains('auto ')

	mut c := cpp_test_gen()
	c.ccompiler = 'gcc'
	original := '(Pair){.second = next(2), .first = next(1)}'
	c.write(original)
	c.cpp_order_struct_initializer(0, 'Pair', flat.source_type_id('Pair'))
	assert c.sb.str() == original
}

fn cpp_lifetime_source() string {
	mut helpers := cpp_test_gen()
	helpers.cpp_runtime_helpers()
	mut direct := cpp_test_gen()
	direct.write('(Pair){.second = &(Watched){&alive}, .first = next(2)}')
	direct.cpp_order_struct_initializer(0, 'Pair', flat.source_type_id('Pair'))
	mut nested := cpp_test_gen()
	nested.write('(Pair){.second = (Holder){.ptr = &(Watched){&alive}}, .first = next(3)}')
	nested.cpp_order_struct_initializer(0, 'Pair', flat.source_type_id('Pair'))
	copy_source := direct.cpp_copy_source('(int[2]){next(4), next(5)}')
	return '#include <cassert>
namespace {
${helpers.sb.str()}
static int effects;
static int next(int value) { effects = effects * 10 + value; return value; }
struct Watched { int* alive; ~Watched() { --*alive; } };
namespace direct_case {
struct Pair { int first; const Watched* second; };
static int consume(Pair pair) { assert(*pair.second->alive == 1); return pair.first; }
static void run() {
    int alive = 1;
    assert(consume(${direct.sb.str()}) == 2);
    assert(alive == 0);
}
}
namespace nested_case {
struct Holder { const Watched* ptr; };
struct Pair { int first; Holder second; };
static int consume(Pair pair) { assert(*pair.second.ptr->alive == 1); return pair.first; }
static void run() {
    int alive = 1;
    assert(consume(${nested.sb.str()}) == 3);
    assert(alive == 0);
}
}
static int consume_array(const int* values) { return values[0] + values[1]; }
}
int check_lifetime() {
    direct_case::run();
    nested_case::run();
    assert(consume_array(${copy_source}) == 9);
    assert(effects == 2345);
	return 0;
}
'
}

fn test_cpp_reordered_fields_keep_temporaries_alive_through_the_consumer() ! {
	$if linux {
		run_cpp_native_probes(['c++11'])!
	}
}

const cpp_runtime_batch_root = os.join_path(os.vtmp_dir(),
	'cgen_cpp_runtime_batch_${os.getpid()}_${time.now().unix_nano()}')

const cpp_native_batch_root = os.join_path(os.vtmp_dir(),
	'cgen_cpp_native_batch_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(cpp_runtime_batch_root) or {}
	os.rmdir_all(cpp_native_batch_root) or {}
}

fn run_cpp_native_probes(standards []string) ! {
	cpp := cpp_test_compiler() or { return }
	configured_standards := cpp_test_standards()
	for standard in standards {
		mode := configured_standards.index(standard)
		root := os.join_path(cpp_native_batch_root, 'mode_${mode}')
		passed := os.join_path(root, 'passed')
		if os.is_file(passed) {
			continue
		}
		os.mkdir_all(root)!
		mut sources := map[string]string{}
		mut permissive := map[string]string{}
		flags := ['-std=${standard}']
		if standard in configured_standards {
			sources['atomic_storage'] = cpp_atomic_storage_source()
			$if !windows {
				sources['native_cache'] = cpp_native_cache_source()
			}
			$if linux {
				permissive['interface_metadata'] = cpp_interface_metadata_source()
			}
		}
		$if linux {
			if standard == 'c++11' {
				permissive['lifetime'] = cpp_lifetime_source()
			}
		}
		mut inputs := []string{cap: sources.len + permissive.len + 1}
		mut declarations := ['#include <cstdio>']
		mut calls := ['int main(int argc, char **argv) {', ' if (argc != 3) return 1;', ' (void)argv;']
		if permissive.len > 0 {
			mut units := []string{cap: permissive.len}
			for name, source in permissive {
				os.write_file(os.join_path(root, '${name}.cpp'), source)!
				units << '${name}.cpp'
				inputs << os.join_path(root, '${name}.o')
				declarations << 'int check_${name}();'
				calls << ' if (check_${name}()) return 1;'
			}
			// GCC needs -fpermissive for the generated address-of-temporary expressions.
			// Keep it local to these translation units and link them into the strict build.
			compiled := cmdexec.run_in_merged(cpp, [...flags, '-fpermissive', '-w', '-c', ...units],
				root)
			assert compiled.exit_code == 0, '${standard}: ${compiled.output}'
		}
		for name, source in sources {
			if name != 'atomic_storage' {
				path := os.join_path(root, '${name}.cpp')
				os.write_file(path, source)!
				inputs << path
			}
			has_paths := name == 'native_cache'
			declarations << 'int check_${name}(${if has_paths {
				'const char*, const char*'
			} else {
				''
			}});'
			args := if has_paths { 'argv[1], argv[2]' } else { '' }
			calls << ' if (int code = check_${name}(${args})) { std::fprintf(stderr, "${name}: %d\\n", code); return code; }'
		}
		calls << [' return 0;', '}']
		// Put the dispatcher in the atomic probe to avoid compiling another unit.
		dispatch := os.join_path(root, 'main.cpp')
		os.write_file(dispatch, sources['atomic_storage'] + '\n' + declarations.join('\n') + '\n' +
			calls.join('\n') + '\n')!
		inputs << dispatch
		binary := os.join_path(root, 'program' + $if windows { '.exe' } $else { '' })
		thread_flags := if 'atomic_storage' in sources { ['-pthread'] } else { []string{} }
		built := cmdexec.run(cpp, [...flags, ...thread_flags, ...inputs, '-o', binary])
		assert built.exit_code == 0, '${standard}: ${built.output}'
		ran := cmdexec.run(binary, [os.join_path(root, 'missing'), os.join_path(root, 'destination')])
		assert ran.exit_code == 0, '${standard}: ${ran.output}'
		os.write_file(passed, '')!
	}
}

const cpp_runtime_dispatch = 'module main

fn C.getenv(const_name &char) &char

fn main() {
	selected := unsafe { C.getenv(c"V_CPP_RUNTIME_CASE") }
	if selected == unsafe { nil } { panic("missing C++ runtime case") }
	match unsafe { cstring_to_vstring(selected) } {
		"compat" { check_compat() }
		"nested_sum" { check_nested_sum() }
		"both" { check_compat(); check_nested_sum() }
		else { panic("unknown C++ runtime case") }
	}
}
'

fn run_cpp_runtime_case(cpp string, name string) ! {
	root := cpp_runtime_batch_root
	main := os.join_path(root, 'main.v')
	if !os.is_file(main) {
		os.mkdir_all(root)!
		for case, file in {
			'compat':     'cpp_compat_runtime.vv'
			'nested_sum': 'cpp_nested_sum_runtime.vv'
		} {
			text := os.read_file(os.join_path(@VMODROOT, 'vlib/v/gen/c/testdata', file))!
			os.write_file(os.join_path(root, '${case}.v'),
				text.replace_once('fn main() {', 'fn check_${case}() {'))!
		}
		os.write_file(main, cpp_runtime_dispatch)!
	}
	standards := cpp_test_standards()
	mut modes := [][]string{}
	for standard in standards {
		modes << ['-cc', cpp, '-no-std', '-cflags', '-std=${standard}']
	}
	if gcc := os.find_abs_path_of_executable('gcc') {
		modes << ['-cc', gcc]
	}
	for index, flags in modes {
		program := os.join_path(root, 'program_${index}')
		if !os.is_executable(program) {
			args := ['-no-retry-compilation', '-gc', 'none', ...flags, '-o', program, root]
			built := cmdexec.run(@VEXE, args)
			assert built.exit_code == 0, '${flags}: ${built.output}'
		}
		// The C++ cases are standalone functions with side effects confined to
		// their own fixtures. Keep the GCC runs independent.
		is_cpp := index < standards.len
		passed := '${program}.passed'
		if is_cpp && os.is_file(passed) {
			continue
		}
		run := cmdexec.run_in_merged_with_env(program, [], '', {
			'V_CPP_RUNTIME_CASE': if is_cpp { 'both' } else { name }
		})
		assert run.exit_code == 0, '${flags}: ${run.output}'
		if is_cpp {
			os.write_file(passed, '')!
		}
	}
}

fn test_cpp_runtime_copy_order_names_and_thread_local_storage() {
	$if !linux {
		return
	}
	cpp := cpp_test_compiler() or { return }
	run_cpp_runtime_case(cpp, 'compat')!
	root := os.join_path(os.vtmp_dir(), 'cgen_cpp_compat_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/gen/c/testdata/cpp_compat_runtime.vv'), source)!
	result := cmdexec.run(@VEXE, ['-no-retry-compilation', '-gc', 'none', '-cc', cpp, '-prealloc',
		'run', source])
	assert result.exit_code == 0, result.output
}

fn test_cpp_keyword_escaping_preserves_explicit_c_export_name() {
	root := os.join_path(os.vtmp_dir(), 'cgen_cpp_export_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	c_path := os.join_path(root, 'main.c')
	os.write_file(source, "@[export: 'operator']
fn exported_value() int { return 41 }
fn main() { assert exported_value() == 41 }
")!
	result := cmdexec.run(@VEXE, ['-no-retry-compilation', '-gc', 'none', '-cc', 'gcc', '-o', c_path,
		source])
	assert result.exit_code == 0, result.output
	generated := os.read_file(c_path)!
	// Exported names retain their C spelling and avoid function-like SDK macros.
	assert generated.contains(' (operator)(void) {')
	assert !generated.contains('__v3_internal_symbol_cpp_operator')
	run := cmdexec.run(@VEXE, ['-new-compiler', '-no-retry-compilation', '-gc', 'none', '-cc',
		'gcc', 'run', source])
	assert run.exit_code == 0, run.output
}

fn test_cpp_nested_sum_initializers_preserve_values() {
	$if !linux {
		return
	}
	cpp := cpp_test_compiler() or { return }
	run_cpp_runtime_case(cpp, 'nested_sum')!
}

fn test_cpp_interface_metadata_keeps_layout_lifetime_and_constant_initialization() ! {
	$if linux {
		run_cpp_native_probes(cpp_test_standards())!
	}
}

fn cpp_interface_metadata_source() string {
	owner := flat.source_type_id('IError')
	mut declarations := cpp_test_gen()
	declarations.interfaces[owner] = []string{}
	declarations.cpp_runtime_helpers()
	declarations.emit_interface_struct(owner)
	mut runtime := cpp_test_gen()
	runtime.interfaces[owner] = []string{}
	runtime.write('(IError){._typ = next(3), ._object = &(Watched){&alive, next(4)}, ._object_is_boxed = next(1)}')
	runtime.cpp_order_struct_initializer(0, 'IError', owner)
	mut constant := cpp_test_gen()
	constant.interfaces[owner] = []string{}
	constant.static_c_initializer = true
	constant.write('(IError){._typ = 7, ._object = &global_object, ._object_is_boxed = false}')
	constant.cpp_order_struct_initializer(0, 'IError', owner)
	static_error := constant.cpp_ierror_initializer('&global_object', 9, false)
	boxed_error := runtime.cpp_ierror_initializer('&global_object', 0x7fffffff, true)
	return '#include <cassert>
#include <cstddef>
namespace {
typedef unsigned int u32;
${declarations.sb.str()}
static int global_object;
constexpr IError permanent = ${constant.sb.str()};
constexpr IError permanent_error = ${static_error};
static_assert(permanent._object == &global_object, "constant object address");
static_assert(permanent_error._object == &global_object, "constant error address");
static_assert(sizeof(IError) == 2 * sizeof(void*), "interface size");
static_assert(alignof(IError) == alignof(void*), "interface alignment");
static_assert(offsetof(IError, _interface_meta) == sizeof(void*), "metadata offset");
// constexpr above enforces constant initialization. GCC 10 cannot read these
// anonymous bitfields in a constant expression, so observe them before main.
static bool observed_static_metadata;
struct ObserveStaticMetadata {
    ObserveStaticMetadata() {
        assert(permanent._typ == 7 && !permanent._object_is_boxed);
        assert(permanent_error._typ == 9 && !permanent_error._object_is_boxed);
        observed_static_metadata = true;
    }
};
static ObserveStaticMetadata observer;
static int effects;
static int next(int value) { effects = effects * 10 + value; return value; }
struct Watched { int* alive; int value; ~Watched() { --*alive; } };
static void consume(IError value) {
    const Watched* object = (const Watched*)value._object;
    assert(*object->alive == 1 && object->value == 4);
    assert(value._typ == 3 && value._object_is_boxed);
}
}
int check_interface_metadata() {
    assert(observed_static_metadata);
    int alive = 1;
    consume(${runtime.sb.str()});
    assert(alive == 0 && effects == 341);
    IError boxed = ${boxed_error};
    assert(boxed._object == &global_object);
    assert(boxed._typ == 0x7fffffff && boxed._object_is_boxed);
    return 0;
}
'
}

fn test_cpp_atomic_storage_and_pthread_c_linkage() ! {
	run_cpp_native_probes(cpp_test_standards())!
}

fn cpp_atomic_storage_source() string {
	header := os.join_path(@VEXEROOT, 'vlib', 'v', 'pthread_helper.h').replace('\\', '/')
	mut g := cpp_test_gen()
	g.gnu_objc_compatible_stdatomic_header()
	return '#include <stdint.h>
${g.sb.str()}
#include "${header}"
extern "C" {
pthread_t v3_pthread_zero(void);
int v3_pthread_create(pthread_t*, size_t, void* (*)(void*), void*);
int v3_pthread_is_current(pthread_t);
}
struct ChannelStorage { atomic_uintptr_t adr; };
static_assert(sizeof(atomic_uintptr_t) == sizeof(uintptr_t), "pointer storage ABI");
int check_atomic_storage() {
 ChannelStorage channel = {};
 __atomic_store_n(&channel.adr, uintptr_t(42), __ATOMIC_SEQ_CST);
 if (__atomic_load_n(&channel.adr, __ATOMIC_SEQ_CST) != 42) return 1;
 return v3_pthread_is_current(pthread_self()) ? 0 : 1;
}
'
}

fn test_cpp_headerless_native_cache_libc_linkage() ! {
	$if !windows {
		run_cpp_native_probes(cpp_test_standards())!
	}
}

fn cpp_native_cache_source() string {
	mut g := cpp_test_gen()
	g.compiler_vroot = @VEXEROOT
	g.core_header_directives << DeferredCoreHeader{
		source_file: os.join_path(@VEXEROOT, 'vlib/v/driver/native_object_cache.c.v')
		directive:   CDirective{ module: 'driver', text: '#include "' + @VEXEROOT + '/vlib/v/driver/native_object_cache.h"' }
	}
	g.headerless_native_object_cache_helper()
	return '#include <errno.h>
${g.sb.str()}
// Match the later gettid compatibility declaration in a compiler translation unit.
#ifdef __linux__
extern "C" { long syscall(long, ...); }
#endif
int check_native_cache(const char* source, const char* destination) {
 if (v_native_object_cache_publish(source, destination) != ENOENT) return 2;
#ifdef __linux__
 if (v_native_object_cache_rename_noreplace(source, destination) != ENOENT) return 3;
#endif
 return 0;
}
'
}
