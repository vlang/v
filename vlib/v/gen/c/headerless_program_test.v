module c

import os
import v.cmdexec

// run_headerless_v keeps CI's inherited VFLAGS out of the literal-output probe.
fn run_headerless_v(args []string) os.Result {
	return cmdexec.run_in_merged_with_env(@VEXE, args, '', {
		'VEXE':   @VEXE
		'VFLAGS': ''
	})
}

fn run_headerless_target_v(args []string) os.Result {
	// Some targets in this file need C from a compiler other than MSVC.
	environment := if os.getenv('VFLAGS').contains('msvc') {
		{
			'VFLAGS': ''
		}
	} else {
		map[string]string{}
	}
	return cmdexec.run_in_merged_with_env(@VEXE, args, '', environment)
}

fn run_headerless_host_v(args []string) os.Result {
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			// Keep the inferred define order to share the module cache.
			return run_headerless_target_v(['-glibc', ...args])
		}
	}
	return run_headerless_target_v(args)
}

fn headerless_linux_bootstrap_path() string {
	return os.join_path(os.vtmp_dir(), 'headerless_linux_bootstrap_${os.getpid()}.c')
}

fn testsuite_begin() {
	os.rm(headerless_linux_bootstrap_path()) or {}
}

fn testsuite_end() {
	os.rm(headerless_linux_bootstrap_path()) or {}
}

fn generate_headerless_self_c(c_file string, flags []string) ! {
	mut args := ['-nocache']
	args << flags
	args << ['-o', c_file, os.join_path(@VEXEROOT, 'cmd', 'v')]
	generated := run_headerless_target_v(args)
	if generated.exit_code != 0 {
		os.rm(c_file) or {}
		return error('${flags.join(' ')}: ${generated.output}')
	}
}

fn headerless_linux_bootstrap_c() !string {
	c_file := headerless_linux_bootstrap_path()
	if !os.is_file(c_file) {
		generate_headerless_self_c(c_file, ['-os', 'linux', '-cross'])!
	}
	return c_file
}

fn test_brotli_binding_retains_its_native_headers() {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'brotli_native_headers_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	c_file := os.join_path(root, 'main.c')
	os.write_file(source, 'import compress.brotli
fn main() {
	encoded := brotli.compress("hello".bytes(), brotli.CompressParams{}) or { panic(err) }
	decoded := brotli.decompress(encoded, brotli.DecompressParams{}) or { panic(err) }
	assert decoded.bytestr() == "hello"
}
')!
	generated := run_headerless_target_v(['-nocache', '-o', c_file, source])
	assert generated.exit_code == 0, generated.output
	code := os.read_file(c_file)!
	assert code.contains('#include <dlfcn.h>'), 'Brotli must retain its native loader header'
}

fn test_headerless_test_statistics_without_importing_time() {
	$if windows || freestanding || vinix {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'headerless_test_statistics_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'statistics_test.v')
	os.write_file(source, 'fn test_statistics() { assert 6 * 7 == 42 }\n')!
	run := run_headerless_target_v(['-nocache', '-cc', 'clang', '-stats', source])
	assert run.exit_code == 0, run.output
	assert run.output.contains('1 passed'), run.output
}

fn test_headerless_os_declarations_pass_clang_diagnostics() {
	$if !linux || freestanding {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'headerless_os_decls_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	c_file := os.join_path(root, 'main.c')
	// The first function calls the second through its forward declaration.
	os.write_file(source, 'import os

@[noreturn]
fn fail_walk() {
	stop_walk()
}

@[noreturn]
fn stop_walk() {
	panic("missing path")
}

fn main() {
	if os.args.len < 2 { fail_walk() }
	os.walk(os.args[1], fn (path string) { println(path) })
}
')!
	generated := run_headerless_v(['-b', 'c', '-nocache', '-gc', 'none', '-o', c_file, source])
	assert generated.exit_code == 0, generated.output
	checked := cmdexec.run(clang, ['-fsyntax-only', '-Werror=format', '-Werror=invalid-noreturn',
		'-Werror=macro-redefined', '-Werror=incompatible-library-redeclaration',
		'-Werror=incompatible-pointer-types-discards-qualifiers', c_file])
	assert checked.exit_code == 0, checked.output
}

fn test_posix_hello_world_c_has_no_includes() {
	$if windows || freestanding || vinix {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'headerless_hello_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'hello_world.v')
	os.write_file(source, "println('Hello, World!')\n")!
	collectors := ['none', 'boehm', 'boehm_leak']
	mut runs := []thread os.Result{}
	for gc in collectors {
		program := os.join_path(root, 'hello_world_${gc}')
		// An explicit C backend keeps the source file used by this build.
		runs << spawn run_headerless_v(['-b', 'c', '-nocache', '-no-retry-compilation', '-gc',
			gc, '-o', program, 'run', source])
	}
	for i, run in runs.wait() {
		gc := collectors[i]
		program := os.join_path(root, 'hello_world_${gc}')
		assert run.exit_code == 0, run.output
		assert run.output == 'Hello, World!\n', run.output
		code := os.read_file('${program}.c')!
		assert !code.contains('#include'), gc
		assert code.len < 256, '${gc}: ${code.len} bytes'
		assert code.contains('int puts(const char*'), gc
		assert !code.contains('malloc') && !code.contains('GC_') && !code.contains('gc_'), gc
	}
	// These exercise the driver with a host, WebAssembly, and Windows target.
	// The ordinary POSIX target matrix is checked by the literal-output generator tests.
	targets := ['linux', 'wasm32_emscripten', 'windows']
	mut builds := []thread os.Result{}
	for target in targets {
		c_file := os.join_path(root, 'hello_world_${target}.c')
		builds << spawn run_headerless_v(['-nocache', '-os', target, '-o', c_file, source])
	}
	for i, generated in builds.wait() {
		target := targets[i]
		c_file := os.join_path(root, 'hello_world_${target}.c')
		assert generated.exit_code == 0, generated.output
		assert !os.read_file(c_file)!.contains('#include'), target
	}
}

fn test_bodyless_libc_bindings_compile_without_headers() {
	$if windows || freestanding || vinix {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'headerless_libc_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, 'fn C.strlen(const_s &char) uint
fn C.puts(const_s &char) i32

fn main() {
	assert C.strlen(c"hello") == 5
	mut values := [3, 1, 2]
	values.sort()
	assert values == [1, 2, 3]
	C.puts(c"OK")
}
')!
	run := run_headerless_target_v(['-nocache', '-gc', 'none', 'run', source])
	assert run.exit_code == 0, run.output
	assert run.output == 'OK\n', run.output
}

fn test_bsd_executable_uses_native_sysctl_ownership() {
	$if windows || freestanding || vinix {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'bsd_executable_headers_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	targets := ['freebsd', 'openbsd']
	program := 'import os\nfn main() {\n executable := os.executable()\n assert os.is_file(executable)\n assert os.real_path(executable) == os.real_path(os.args[0])\n}\n'
	for with_explicit_header in [false, true] {
		os.write_file(source, if with_explicit_header {
			'#include <time.h>\n' + program
		} else {
			program
		})!
		mut builds := []thread os.Result{}
		for target in targets {
			c_file := os.join_path(root, '${target}.c')
			builds << spawn run_headerless_target_v(['-nocache', '-gc', 'none', '-os', target,
				'-o', c_file, source])
		}
		for i, generated in builds.wait() {
			target := targets[i]
			c_file := os.join_path(root, '${target}.c')
			assert generated.exit_code == 0, generated.output
			code := os.read_file(c_file)!
			assert code.contains('sysctl('), target
			if with_explicit_header {
				assert code.contains('#include <sys/sysctl.h>'), '${target}: native headers own sysctl declarations'
			} else {
				assert !code.contains('#include <sys/sysctl.h>'), '${target}: standalone builds provide the core ABI'
				assert code.contains('i32 sysctl('), '${target}: standalone builds need the sysctl prototype'
				assert code.contains('#define CTL_KERN 1'), target
				assert code.contains('#define KERN_PROC_PATHNAME 12'), target
				assert code.contains('#define KERN_PROC_ARGS 55'), target
			}
		}
		$if freebsd || openbsd {
			mut compilers := ['cc']
			$if freebsd {
				compilers << 'tcc'
			}
			for cc in compilers {
				run := run_headerless_target_v(['-nocache', '-gc', 'none', '-cc', cc,
					'-no-retry-compilation', 'run', source])
				assert run.exit_code == 0, run.output
			}
		}
	}
}

fn test_headerless_boehm_registers_spawned_threads() {
	$if windows || freestanding || vinix {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'headerless_gc_threads_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn churn() {
	for i in 0 .. 8 {
		values := []int{len: 1024, init: i}
		gc_collect()
		assert values[100] == i
	}
}

fn main() {
	mut threads := []thread{}
	for _ in 0 .. 4 {
		threads << spawn churn()
	}
	threads.wait()
	println("OK")
}
')!
	run := run_headerless_host_v(['-nocache', '-gc', 'boehm', 'run', source])
	assert run.exit_code == 0, run.output
	assert run.output == 'OK\n', run.output
}

fn test_headerless_runtime_prototypes_survive_warm_module_cache() {
	$if windows || freestanding || vinix {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'headerless_cached_runtime_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	// Different bodies reuse builtin interfaces while rebuilding the program prefix.
	for message in ['first', 'second'] {
		os.write_file(source, 'fn main() { println("${message}") }\nfn cleanup() { println("cleanup") }\n')!
		run := run_headerless_host_v(['-cc', 'clang', '-gc', 'none', '-no-retry-compilation', 'run',
			source])
		assert run.exit_code == 0, run.output
		assert run.output == '${message}\ncleanup\n', run.output
	}
}

fn test_boehm_dlopen_uses_platform_gc_redirects() {
	$if windows || freestanding || vinix {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'headerless_gc_dlopen_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, '#include <dlfcn.h>
fn C.dlopen(filename &char, flags i32) voidptr
fn C.dlsym(handle voidptr, symbol &char) voidptr
fn C.dlclose(handle voidptr) i32
fn main() {
 handle := C.dlopen(unsafe { nil }, 2)
 assert handle != unsafe { nil }
 assert C.dlsym(handle, c"printf") != unsafe { nil }
 assert C.dlclose(handle) == 0
 println("OK")
}
')!
	run := run_headerless_host_v(['-nocache', '-gc', 'boehm', '-no-retry-compilation', 'run', source])
	assert run.exit_code == 0, run.output
	assert run.output == 'OK\n', run.output
}

fn assert_self_c_directory_bindings(code string) {
	assert code.starts_with('DIR* fdopendir(') || code.contains('\nDIR* fdopendir('), 'the CLI needs the pointer-returning POSIX fdopendir binding'
	assert code.starts_with('DIR* opendir(') || code.contains('\nDIR* opendir('), 'the CLI needs the pointer-returning POSIX opendir binding'
}

fn assert_self_c_compiler_owned_includes(code string) {
	allowed := '#include "${os.join_path(@VEXEROOT, 'vlib', 'builtin', 'track_heap_checks.h').replace('\\', '/')}"'
	// Only slice lines containing an include marker. Compiler string literals can
	// also contain that text, so check that it starts the trimmed line.
	mut next := 0
	for {
		include := code.index_after('#include', next) or { break }
		mut start := include
		for start > 0 && code[start - 1] !in [`\n`, `\r`] {
			start--
		}
		mut end := include + '#include'.len
		for end < code.len && code[end] !in [`\n`, `\r`] {
			end++
		}
		line := code[start..end]
		trimmed := line.trim_space()
		if trimmed.starts_with('#include') {
			assert trimmed == allowed, line
		}
		next = end + 1
	}
}

fn headerless_portable_self_c(root string) !string {
	// Windows checks the Linux snapshot because its native C needs SDK headers.
	// On Linux the target syntax checks also use this snapshot.
	$if linux || windows {
		return headerless_linux_bootstrap_c()
	} $else {
		portable := os.join_path(root, 'portable.c')
		generate_headerless_self_c(portable, ['-cross'])!
		return portable
	}
}

fn test_self_c_keeps_only_the_compiler_owned_guard_include() {
	$if !(macos || linux || windows || freebsd || openbsd || dragonfly || android || termux || ios) || freestanding {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'headerless_self_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	c_file := os.join_path(root, 'v.c')
	native_job := spawn generate_headerless_self_c(c_file, ['-gc', 'none', '-prealloc',
		'-compile-backend', 'fastc'])
	portable_file := headerless_portable_self_c(root) or {
		// Join the writer before the temporary directory is removed.
		native_job.wait()!
		panic(err)
	}
	native_job.wait()!
	native := os.read_file(c_file)!
	assert native.len > 0
	// Windows host C is not headerless: builtin_windows.c.v and other Windows modules
	// include CRT and SDK headers (io.h, fcntl.h, windows.h, ...), even with
	// `-d no_segfault_handler`.
	$if !windows {
		assert_self_c_directory_bindings(native)
		assert_self_c_compiler_owned_includes(native)
	}

	portable := os.read_file(portable_file)!
	assert_self_c_directory_bindings(portable)
	// Portable snapshots also carry a header-based variant for 32-bit hosts.
	headerless := libc_variant_source(portable, true)
	headers := libc_variant_source(portable, false)
	assert headerless.contains('#define CUSTOM_DEFINE_v3_headerless_bootstrap')
	assert !headers.contains('#define CUSTOM_DEFINE_v3_headerless_bootstrap')
	assert headers.contains('\n#include <stdint.h>\n')
	assert_self_c_compiler_owned_includes(headerless)
}

fn test_windows_self_c_compiles_to_object_with_native_headers() {
	$if !windows || freestanding {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'windows_native_self_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	object_file := os.join_path(root, 'v.o')
	// Keep the host compiler selection (including MSVC) from VFLAGS. The native
	// CRT/SDK headers must compile; object output avoids unrelated link failures.
	compiled := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'c', '-nocache', '-gc', 'none', '-prealloc',
		'-compile-backend', 'fastc', '-no-retry-compilation', '-o', object_file,
		os.join_path(@VEXEROOT, 'cmd', 'v')], '', map[string]string{})
	assert compiled.exit_code == 0, compiled.output
	assert os.is_file(object_file), compiled.output
}

struct HeaderlessSyntaxCheck {
	args   []string
	result os.Result
}

fn run_headerless_syntax_checks(queue chan []string) []HeaderlessSyntaxCheck {
	mut checks := []HeaderlessSyntaxCheck{}
	for {
		args := <-queue or { break }
		checks << HeaderlessSyntaxCheck{args, os.exec(args)}
	}
	return checks
}

// vc/v.c is generated on Linux (gen_vc_ci.yml), and every non-Windows `make` compiles
// it. On 64-bit targets it includes no headers, so clang can check it for each target
// without a sysroot. 32-bit targets use its header-based variant, which needs the
// target's headers; forcing V's own declarations there still checks that every use
// of `int` agrees with the 32-bit `__v_int`.
fn test_linux_generated_self_c_compiles_for_bootstrap_targets() {
	$if !(macos || linux) || freestanding {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	c_file := headerless_linux_bootstrap_c()!
	probe := os.join_path(os.vtmp_dir(), 'macos_min_version_probe_${os.getpid()}.c')
	os.write_file(probe, '_Thread_local int v_probe;\n')!
	defer { os.rm(probe) or {} }

	common_flags := ['-std=c99', '-fsyntax-only', '-Wno-everything',
		'-Werror=implicit-function-declaration']
	bootstrap_flags := ['-DCUSTOM_DEFINE_v1_fallback', c_file]
	mut checks := [][]string{}
	for target in ['x86_64-unknown-linux-gnu', 'aarch64-unknown-linux-gnu', 'aarch64-linux-android24',
		'x86_64-unknown-freebsd14', 'x86_64-unknown-openbsd7', 'x86_64-unknown-netbsd10',
		'x86_64-unknown-dragonfly6'] {
		checks << [clang, '-target', target, ...common_flags, ...bootstrap_flags]
	}
	for target in ['armv7-unknown-linux-gnueabihf', 'i686-unknown-linux-gnu', 'x86_64-unknown-linux-gnu'] {
		checks << [clang, '-target', target, ...common_flags, '-Werror=incompatible-pointer-types',
			'-Wno-error=incompatible-pointer-types-discards-qualifiers', '-Werror=int-conversion',
			'-D${headerless_libc_macro}=1', ...bootstrap_flags]
	}
	// Each full check parses the compiler (~300 MB). Keep four workers busy while
	// the small Darwin probe determines whether its two checks can also run.
	queue := chan []string{cap: checks.len + 2}
	mut workers := []thread []HeaderlessSyntaxCheck{cap: 4}
	for _ in 0 .. 4 {
		workers << spawn run_headerless_syntax_checks(queue)
	}
	for args in checks {
		queue <- args
	}

	// The macOS targets are spelled as Darwin versions with a minimum macOS version, which
	// gives the same predefined macros: older clangs (the musl image's) reject `macos13`
	// in a target triple.
	// Older clangs reject a minimum macOS version they do not know ("invalid version
	// number in '-mmacosx-version-min=13.0'"), and without one they assume a macOS
	// too old for thread-local storage. Use the newest minimum this clang accepts with
	// _Thread_local, and leave the Darwin targets out if it accepts none.
	for version in ['13.0', '10.15'] {
		if os.exec([clang, '-target', 'arm64-apple-darwin22', '-mmacosx-version-min=${version}',
			'-std=c99', '-Wno-everything', '-fsyntax-only', probe]).exit_code == 0 {
			intel_min := if version == '13.0' { '12.0' } else { version }
			queue <- [clang, '-target', 'arm64-apple-darwin22', '-mmacosx-version-min=${version}',
				...common_flags, ...bootstrap_flags]
			queue <- [clang, '-target', 'x86_64-apple-darwin21', '-mmacosx-version-min=${intel_min}',
				...common_flags, ...bootstrap_flags]
			break
		}
	}
	queue.close()
	for completed in workers.wait() {
		for check in completed {
			assert check.result.exit_code == 0, '${check.args[2..check.args.len - 1].join(' ')}: ${check.result.output}'
		}
	}
}

fn test_compiler_source_checks_for_32_bit_hosts() {
	// A 32-bit host builds cmd/v with every backend, so an `int` literal that only
	// fits 64 bits stops its `make` at v1 -> v2.
	source := os.join_path(@VEXEROOT, 'cmd', 'v')
	linux_job := spawn run_headerless_target_v(['-nocache', '-os', 'linux', '-arch', 'arm32', '-check',
		source])
	freebsd := run_headerless_target_v(['-nocache', '-os', 'freebsd', '-arch', 'x86', '-check',
		source])
	linux := linux_job.wait()
	assert linux.exit_code == 0, 'linux/arm32: ${linux.output}'
	assert freebsd.exit_code == 0, 'freebsd/x86: ${freebsd.output}'
}

fn test_headerless_standard_modules_and_native_helpers() {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'headerless_modules_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import os\nimport time\nimport math\nimport runtime\nimport sync\nfn main() {\n assert os.exec(["printf", "OK"]).output == "OK"\n assert time.now().year > 1970\n assert math.sqrt(9) == 3\n assert runtime.free_memory()! > 0\n assert runtime.used_memory()! > 0\n mut wg := sync.new_waitgroup()\n wg.go(fn () {})\n wg.wait()\n println("OK")\n}\n')!
	c_file := os.join_path(root, 'main.c')
	mut runs := []thread os.Result{}
	for cc in ['tcc', 'clang'] {
		program := os.join_path(root, 'main_${cc}')
		runs << spawn run_headerless_target_v(['-nocache', '-cc', cc, '-thread-stack-size', '65536',
			'-no-retry-compilation', '-o', program, 'run', source])
	}
	generated := run_headerless_target_v(['-nocache', '-o', c_file, source])
	results := runs.wait()
	assert generated.exit_code == 0, generated.output
	assert os.read_file(c_file)!.split_into_lines().all(!it.starts_with('#include') || it == '#include "${os.join_path(@VEXEROOT, 'vlib', 'builtin', 'track_heap_checks.h').replace('\\', '/')}"')
	for run in results {
		assert run.exit_code == 0, run.output
		assert run.output == 'OK\n', run.output
	}
}

fn test_headerless_cached_os_objects_link_closure_cleanup() {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'headerless_cached_os_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	for message in ['first', 'second'] {
		os.write_file(source, 'import os\nfn main() { assert os.getpid() > 0; println("${message}") }\n')!
		run := run_headerless_target_v(['-cc', 'clang', '-gc', 'boehm', '-no-retry-compilation',
			'run', source])
		assert run.exit_code == 0, run.output
		assert run.output == '${message}\n', run.output
	}
}

fn test_runtime_bindings_survive_unrelated_system_headers() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'runtime_headers_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, '#include <time.h>\nimport os\nimport os.filelock\nimport v.bench\nimport v.gen.fastc\nfn main() {\n _ = fastc.fastc_compile_c_units\n mut b := bench.new()\n b.disable_memory_limit()\n b.start_memory_monitor()\n b.stop_memory_monitor()\n mut file_lock := filelock.new(os.join_path(os.temp_dir(), "runtime_headers_${os.getpid()}"))\n assert file_lock.try_acquire()\n assert file_lock.release()\n println("OK")\n}\n')!
	run := run_headerless_target_v(['-nocache', '-gc', 'none', '-cc', 'clang', '-no-retry-compilation',
		'run', source])
	assert run.exit_code == 0, run.output
	assert run.output == 'OK\n', run.output
}

fn test_cached_member_name_does_not_register_a_program_cleanup_hook() {
	$if windows || freestanding || vinix {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'cached_cleanup_member_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	// Keep a stable source path per GC and finish both runs before each rewrite.
	modes := ['none', 'boehm']
	for message in ['first', 'second', 'second'] {
		for gc in modes {
			source := os.join_path(root, 'main_${gc}.v')
			os.write_file(source, '@[translated]\nmodule main\nstruct Holder { _vcleanup int }\nfn main() { value := Holder{_vcleanup: 42}; println(value._vcleanup); println("${message}") }\n')!
		}
		mut runs := []thread os.Result{}
		for gc in modes {
			source := os.join_path(root, 'main_${gc}.v')
			runs << spawn run_headerless_host_v(['-cc', 'clang', '-gc', gc, '-no-retry-compilation',
				'run', source])
		}
		for run in runs.wait() {
			assert run.exit_code == 0, run.output
			assert run.output == '42\n${message}\n', run.output
		}
	}
}
