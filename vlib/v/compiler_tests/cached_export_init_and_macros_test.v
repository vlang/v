import crypto.sha256
import os
import v.cmdexec
import v.compiler_tests.module_cache_fixture { write_module_cache_file }

fn test_cached_builtin_exports_link_without_exports_in_main() {
	$if !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'cached_builtin_export_init_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	cache := os.join_path(root, 'cache')
	environment := {
		'VFLAGS':                              ''
		'VOSARGS':                             ''
		'CFLAGS':                              ''
		'LDFLAGS':                             ''
		'V3CACHE':                             cache
		'V3_INTERNAL_CACHE_FORCE_SOURCE':      ''
		'V3_CACHE_FORCE_SOURCE':               ''
		'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE': '1'
		'V3_DISABLE_UNCHANGED_BUILD_CACHE':    '1'
	}
	mut first_objects := map[string]string{}
	for phase in ['cold', 'warm'] {
		source := os.join_path(root, '${phase}.v')
		// Distinct entry sources require new C generation on the warm build.
		os.write_file(source, "import os

fn main() {
	assert os.args[1..] == ['alpha', 'beta']
	println(os.args[1..].join(','))
}
// ${phase}
")!
		executable := os.join_path(root, phase)
		// Debug builds retain musl's exported backtrace stubs, whose cached
		// wrappers call the initializer. This also reproduces on glibc hosts.
		compiled := cmdexec.run_in_merged_with_env(@VEXE, ['-no-retry-compilation', '-cc', 'cc',
			'-gc', 'none', '-d', 'musl', '-cg', '-show-timings', '-o', executable, source], os.dir(@VEXE), environment)
		assert compiled.exit_code == 0, '${phase}: ${compiled.output}'
		mut objects := map[string]string{}
		for path in os.walk_ext(cache, '.o') {
			if os.file_name(path).starts_with('builtin_') {
				objects[path] = sha256.hexhash(os.read_file(path)!)
			}
		}
		assert objects.len > 0, 'no cached builtin module in ${cache}'
		if phase == 'cold' {
			first_objects = objects.clone()
		} else {
			headers := os.walk_ext(cache, '.vh').filter(os.file_name(it).starts_with('builtin_'))
			assert headers.len > 0, compiled.output
			// Timing reports shorten paths below HOME; the cache filename still
			// identifies the exact builtin declaration header that was reused.
			assert compiled.output.contains(os.file_name(headers[0])), compiled.output
			assert !compiled.output.contains('Caching module builtin...'), compiled.output
			assert objects == first_objects, 'cached builtin objects changed'
		}
		run := cmdexec.run_with_timeout(executable, ['alpha', 'beta'], 10_000)
		assert run.exit_code == 0, '${phase}: ${run.output}'
		assert run.output.trim_space() == 'alpha,beta', run.output
	}
}

const cached_export_environment_variables = ['V3CACHE', 'V3_INTERNAL_CACHE_FORCE_SOURCE',
	'V3_CACHE_FORCE_SOURCE', 'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE', 'VFLAGS', 'VOSARGS', 'CFLAGS',
	'LDFLAGS']

fn prepare_cached_export_environment() map[string]string {
	mut previous := map[string]string{}
	for name in cached_export_environment_variables {
		if value := os.getenv_opt(name) {
			previous[name] = value
		}
		os.unsetenv(name)
	}
	os.setenv('V3_CACHE_DISABLE_PROGRAM_EXECUTABLE', '1', true)
	return previous
}

fn restore_cached_export_environment(previous map[string]string) {
	for name in cached_export_environment_variables {
		if value := previous[name] {
			os.setenv(name, value, true)
		} else {
			os.unsetenv(name)
		}
	}
}

fn cached_export_objects(cache string) map[string]string {
	mut objects := map[string]string{}
	for path in os.walk_ext(cache, '.o') {
		if os.file_name(path).starts_with('exportprobe_') {
			objects[path] = sha256.hexhash(os.read_file(path) or { panic(err) })
		}
	}
	return objects
}

fn write_cached_export_fixture(path string, content string) ! {
	os.write_file(path, content)!
	// The immutable cache inputs must predate the compiler's build-start marker.
	mtime := os.file_last_mod_unix(path) - 5
	os.utime(path, mtime, mtime)!
}

fn test_cached_export_initialization_is_independent_of_main_shape() {
	// These hosts support the module object cache with both their default
	// TinyCC backend and GCC/Clang. MSVC and Windows TinyCC do not use it.
	$if !linux && !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'cached_export_init_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'exportprobe'))!
	defer { os.rmdir_all(root) or {} }
	write_cached_export_fixture(os.join_path(root, 'v.mod'), "Module { name: 'cached_export_init' }\n")!
	write_cached_export_fixture(os.join_path(root, 'exportprobe', 'probe.v'), "module exportprobe
import os

fn init() {
	assert os.args.len == 3
	assert os.args[1..] == ['alpha', 'beta']
	println('module initialized')
}

@[export: 'cached_export_argc']
pub fn argc() int {
	return os.args.len
}
")!
	prefix := "import os
import exportprobe
fn C.cached_export_argc() int
fn C.puts(&char) int

@[export: 'before_main'; _constructor]
fn before_main() {
	C.cached_export_argc()
	C.puts(c'constructor')
}
"
	body := "assert os.args.len == 3
assert os.args[1..] == ['alpha', 'beta']
assert exportprobe.argc() == 3
assert C.cached_export_argc() == 3
assert C.cached_export_argc() == 3
println(os.args[1..].join(','))
"
	write_cached_export_fixture(os.join_path(root, 'implicit.c.v'), prefix + body)!
	write_cached_export_fixture(os.join_path(root, 'explicit.c.v'), prefix + 'fn main() {\n' + body + '}\n')!

	// Exercise actual module objects with the caller's compiler. Inherited
	// source-only flags and raw C flags would disable this cache configuration.
	previous := prepare_cached_export_environment()
	defer { restore_cached_export_environment(previous) }
	orders := [['implicit', 'explicit'], ['explicit', 'implicit']]
	caches := orders.map(os.join_path(root, it.join('_to_')))
	mut first_objects := []map[string]string{len: orders.len}
	// Both orders can build in parallel, but each cache must be populated before reuse.
	for index in 0 .. orders[0].len {
		mut jobs := []thread os.Result{}
		mut executables := []string{}
		for i, order in orders {
			shape := order[index]
			source := os.join_path(root, '${shape}.c.v')
			executable := os.join_path(root, '${order[0]}_${shape}')
			executables << executable
			jobs << spawn cmdexec.run_in_merged_with_env(@VEXE, [
				'-no-retry-compilation',
				'-cc',
				@CCOMPILER,
				'-gc',
				'none',
				'-show-timings',
				'-o',
				executable,
				source,
			], '', {
				'V3CACHE': caches[i]
			})
		}
		for i, compiled in jobs.wait() {
			order := orders[i]
			cache := caches[i]
			assert compiled.exit_code == 0, '${order}: ${compiled.output}'
			objects := cached_export_objects(cache)
			assert objects.len > 0, 'no cached export module in ${cache}'
			if index == 0 {
				first_objects[i] = objects.clone()
			} else {
				assert compiled.output.contains('parsed .vh files'), compiled.output
				assert !compiled.output.contains('Caching module exportprobe'), compiled.output
				assert objects == first_objects[i], 'export objects changed across ${order}'
			}
			run := os.exec([executables[i], 'alpha', 'beta'])
			assert run.exit_code == 0, '${order}: ${run.output}'
			// Constructors must leave initialization for main, including when
			// they call another exported symbol before arguments are available.
			assert run.output.trim_space() == 'constructor\nmodule initialized\nalpha,beta', run.output
		}
	}
}

fn test_cached_naked_export_has_no_runtime_initialization_call() {
	$if !linux && !macos {
		return
	}
	$if !amd64 {
		return
	}
	// Clang rejects ordinary statements in naked bodies. Inspect the retained
	// C as well, so GCC still catches the regression when Clang is unavailable.
	cc := os.find_abs_path_of_executable('clang') or {
		os.find_abs_path_of_executable('gcc') or { return }
	}
	root := os.join_path(os.vtmp_dir(), 'cached_naked_export_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'exportprobe'))!
	defer { os.rmdir_all(root) or {} }
	write_cached_export_fixture(os.join_path(root, 'v.mod'), "Module { name: 'cached_naked_export' }\n")!
	write_cached_export_fixture(os.join_path(root, 'exportprobe', 'probe.v'), "module exportprobe

@[export: 'cached_naked_value']
pub fn value() int {
	return 42
}
")!
	source := os.join_path(root, 'main.v')
	write_cached_export_fixture(source, "import exportprobe

@[_naked; export: 'naked_probe']
fn naked_probe() {
	asm amd64 {
		ret
	}
}

fn main() {
	naked_probe()
	assert exportprobe.value() == 42
	println('ok')
}
")!
	previous := prepare_cached_export_environment()
	defer { restore_cached_export_environment(previous) }
	cache := os.join_path(root, 'cache')
	os.setenv('V3CACHE', cache, true)
	executable := os.join_path(root, 'naked')
	// Unlike -keepc and -o file.c, -cg retains C without disabling module caching.
	compiled := os.exec([@VEXE, '-no-retry-compilation', '-cc', cc, '-gc', 'none', '-cg', '-o',
		executable, source])
	assert compiled.exit_code == 0, compiled.output
	assert cached_export_objects(cache).len > 0, 'no cached export module in ${cache}'
	signature := '__attribute__((naked)) void (naked_probe)(void) {'
	mut inspected := false
	for path in os.walk_ext(root, '.c', hidden: true) {
		c_source := os.read_file(path)!
		if !c_source.contains(signature) {
			continue
		}
		body := c_source.all_after(signature).all_before('\n}')
		assert body.contains('__asm__'), body
		assert !body.contains('_vno_main_init_caller'), body
		inspected = true
	}
	assert inspected, 'no retained naked export definition in ${root}'
	run := os.exec([executable])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

fn test_export_function_declarators_preserve_sdk_macros() ! {
	$if windows {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	work := os.join_path(os.vtmp_dir(), 'export_function_macros_${os.getpid()}')
	os.mkdir_all(work)!
	defer { os.rmdir_all(work) or {} }
	fixtures := os.join_path(@VEXEROOT, 'vlib', 'v', 'compiler_tests', 'testdata', 'export_function_macros')
	source := os.join_path(fixtures, 'main.c.v')
	host_source := os.join_path(work, 'host.c')
	os.write_file(host_source, '#include <stdint.h>
#include "sdk.h"
extern int32_t (v_macro_probe)(void);
extern int32_t (v_macro_init_count)(void);
int main(void) {
 if (v_macro_probe() != 3) return 1;
 if (sdk_consume_exports() != 2) return 2;
 if (v_macro_init_count() != 1) return 3;
 if (sdk_macro_calls() != 2) return 4;
 return 0;
}
')!

	modes := ['debug', 'prod']
	binaries := modes.map(os.join_path(work, 'program_${it}'))
	objects := modes.map(os.join_path(work, 'library_${it}.o'))
	mut executable_jobs := []thread os.Result{}
	mut object_jobs := []thread os.Result{}
	for i, mode in modes {
		mut command := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-cc', cc]
		if mode == 'prod' { command << '-prod' }
		executable_jobs << spawn os.exec([...command, '-o', binaries[i], source])
		object_jobs << spawn os.exec([...command, '-is_o', '-d', 'export_macro_object', '-o',
			objects[i], source])
	}
	builds := executable_jobs.wait()
	object_builds := object_jobs.wait()
	for i, mode in modes {
		assert builds[i].exit_code == 0, '${mode}: ${builds[i].output}'
		run := os.exec([binaries[i]])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'macro-safe C exports passed'

		assert object_builds[i].exit_code == 0, '${mode}: ${object_builds[i].output}'
		host := os.join_path(work, 'host_${mode}')
		linked := os.exec([cc, '-Wall', '-Wextra', '-Werror',
			if mode == 'prod' { '-O3' } else { '-O0' }, '-I', fixtures, host_source, objects[i],
			'-lm', '-lpthread', '-o', host])
		assert linked.exit_code == 0, linked.output
		consumed := os.exec([host])
		assert consumed.exit_code == 0, consumed.output
	}
}

fn test_live_export_declarators_preserve_sdk_macros() ! {
	$if !linux && !macos {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	work := os.join_path(os.vtmp_dir(), 'live_function_macros_${os.getpid()}')
	os.mkdir_all(work)!
	defer { os.rmdir_all(work) or {} }
	source := os.join_path(@VEXEROOT, 'vlib', 'v', 'compiler_tests', 'testdata', 'export_function_macros', 'live', 'main.c.v')
	mut binaries := []string{}
	mut jobs := []thread os.Result{}
	for optimized in [false, true] {
		binary := os.join_path(work, if optimized { 'prod' } else { 'debug' })
		binaries << binary
		mut command := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-cc', cc, '-live', '-o',
			binary, source]
		if optimized { command << '-prod' }
		jobs << spawn os.exec(command)
	}
	for i, build in jobs.wait() {
		assert build.exit_code == 0, '${binaries[i]}: ${build.output}'
		run := os.exec([binaries[i]])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'macro-safe live export passed', run.output
	}
}

fn test_cached_exports_keep_macros_in_c_clients_and_bypass_them_in_v() ! {
	$if !linux && !macos {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	work := os.join_path(os.vtmp_dir(), 'cached_function_macros_${os.getpid()}')
	defer { os.rmdir_all(work) or {} }
	write_module_cache_file(work, 'v.mod', "Module { name: 'cached_function_macros' }\n")
	write_module_cache_file(work, 'macroapi/api.v', "@[has_globals]
module macroapi
fn C.macroapi__natural(value f64) f64
fn C.sdk_cached_renamed(value f64) f64
__global checked_calls i32
@[export: 'sdk_cached_tick']
pub fn tick() { checked_calls++ }
pub fn macro_calls() i32 { return checked_calls }
pub fn through_v() f64 { return natural(3) + implementation(4) }
pub fn consume() f64 { return C.macroapi__natural(1) + C.sdk_cached_renamed(2) }
@[export: 'macroapi__natural']
pub fn natural(value f64) f64 { return value + 30 }
@[export: 'sdk_cached_renamed']
pub fn implementation(value f64) f64 { return value + 40 }
")
	source := os.join_path(work, 'main.c.v')
	write_module_cache_file(work, 'main.c.v', 'import macroapi
fn main() {
 assert macroapi.through_v() == 77
 assert macroapi.macro_calls() == 0
 assert macroapi.consume() == 73
 assert macroapi.macro_calls() == 2
 println("cached macro-safe exports passed")
}
')
	// Header-native inputs intentionally disable the Clang module cache. These
	// equivalent function-like defines are tracked in its compiler-flag key.
	macros := '-Dmacroapi__natural(x)=(sdk_cached_tick(),(macroapi__natural)(x)) -Dsdk_cached_renamed(x)=(sdk_cached_tick(),(sdk_cached_renamed)(x))'
	previous := prepare_cached_export_environment()
	defer { restore_cached_export_environment(previous) }
	modes := ['debug', 'prod']
	caches := modes.map(os.join_path(work, '${it}_cache'))
	binaries := modes.map(os.join_path(work, 'cached_program_${it}'))
	mut objects := map[string]string{}
	// Keep the cold and warm passes ordered within each independent cache.
	for warm in [false, true] {
		mut jobs := []thread os.Result{}
		for i, mode in modes {
			mut args := ['-no-retry-compilation', '-gc', 'none', '-cc', cc, '-show-timings', '-cflags',
				macros, '-o', binaries[i], source]
			if mode == 'prod' { args << '-prod' }
			jobs << spawn cmdexec.run_in_merged_with_env(@VEXE, args, '', {
				'V3CACHE': caches[i]
			})
		}
		for i, build in jobs.wait() {
			cache := caches[i]
			assert build.exit_code == 0, '${modes[i]} warm=${warm}: ${build.output}'
			mut current := map[string]string{}
			for path in os.walk_ext(cache, '.o') {
				if os.file_name(path).starts_with('macroapi_') {
					current[path] = sha256.hexhash(os.read_file(path)!)
				}
			}
			if modes[i] == 'prod' {
				// Production builds bypass the module cache: the exports and their
				// macros are compiled with the program, cold and warm alike.
				assert current.len == 0, 'module objects in ${cache}: ${build.output}'
				assert !build.output.contains('Caching module macroapi'), build.output
			} else {
				assert current.len > 0, 'no module objects in ${cache}: ${build.output}'
				if warm {
					assert build.output.contains('parsed .vh files'), build.output
					assert !build.output.contains('Caching module macroapi'), build.output
					assert current == objects, 'module objects changed in warm build'
				} else {
					objects = current.clone()
				}
			}
			run := os.exec([binaries[i]])
			assert run.exit_code == 0, run.output
			assert run.output.trim_space() == 'cached macro-safe exports passed'
		}
	}
}
