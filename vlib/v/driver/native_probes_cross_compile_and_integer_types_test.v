module main

import os
import time
import v.cmdexec

fn test_uncached_c_output_does_not_probe_native_headers() {
	$if windows {
		// The compiler probe is a shell script.
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v c only native inputs ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	probe_log := os.join_path(root, 'compiler_probes')
	c_compiler := os.join_path(root, 'cc')
	// Toolchain selection may query its identity. Preprocessing and compiling
	// are the expensive operations this C-emission regression guards against.
	os.write_file(c_compiler, '#!/bin/sh\nif [ "$1" = "--version" ]; then\n  echo "clang version test"\n  exit 0\nfi\necho called >> ${os.quoted_path(probe_log)}\nexit 1\n')!
	os.chmod(c_compiler, 0o755)!
	// Distinct input paths let one output prove that each directive was emitted.
	mut directives := []string{}
	mut headers := []string{}
	for directive in ['include', 'insert', 'preinclude', 'postinclude'] {
		name := 'native_${directive}.h'
		header := os.join_path(root, name)
		os.write_file(header, '#define V_TEST_NATIVE_${directive.to_upper()} 7\n')!
		headers << os.real_path(header)
		directives << '#${directive} "@DIR/${name}"'
	}
	source := os.join_path(root, 'main.c.v')
	outputs := [os.join_path(root, 'main.c'), os.join_path(root, 'serial.c')]
	os.write_file(source, 'module main
import crypto.sha3
${directives.join('\n')}
fn main() { println(sha3.sum512([]u8{})) }
')!
	args := ['-nocache', '-cc', c_compiler]
	parallel_job := spawn cmdexec.run(@VEXE, [...args, '-o', outputs[0], source])
	serial := cmdexec.run(@VEXE, [...args, '-o', outputs[1], '-no-parallel', source])
	parallel_result := parallel_job.wait()
	for i, result in [parallel_result, serial] {
		assert result.exit_code == 0, result.output
		assert !os.exists(probe_log), 'C emission unexpectedly invoked the native compiler'
		generated := os.read_file(outputs[i])!
		assert generated.contains('v_')
		assert generated.contains('sha3__sum512')
		for header in headers {
			assert generated.contains(header), 'missing ${header} from C output'
		}
	}
}

fn test_native_typedef_binding_is_explicit_in_cached_and_uncached_builds() {
	root := os.join_path(os.vtmp_dir(), 'v explicit native typedef ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or { panic(err) } }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'native_typedef' }")!
	os.write_file(os.join_path(root, 'included.h'), 'typedef struct { int x; } IncludedFoo;
static int get_included_foo(IncludedFoo *f) { return f->x; }
')!
	os.write_file(os.join_path(root, 'inserted.h'), 'typedef struct { int x; } InsertedFoo;
static int get_inserted_foo(InsertedFoo *f) { return f->x; }
')!
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, 'module main

#include "@VMODROOT/included.h"
#insert "@VMODROOT/inserted.h"

@[typedef]
struct C.IncludedFoo { x int }
@[typedef]
struct C.InsertedFoo { x int }

fn C.get_included_foo(&C.IncludedFoo) int
fn C.get_inserted_foo(&C.InsertedFoo) int

fn main() {
	included := C.IncludedFoo{x: 3}
	inserted := C.InsertedFoo{x: 5}
	println(C.get_included_foo(&included))
	println(C.get_inserted_foo(&inserted))
}
')!
	outputs := [os.join_path(root, 'cached'), os.join_path(root, 'uncached')]
	mut compilers := [[]string{}]
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	explicit_cc := $if windows { 'gcc' } $else { 'clang' }
	if (os.find_abs_path_of_executable(explicit_cc) or { '' }) != '' {
		compilers << ['-cc', explicit_cc]
	}
	mut build_flags := []string{}
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			build_flags << '-glibc'
		}
	}
	for cc_flags in compilers {
		args := [...build_flags, ...cc_flags, source]
		cached_job := spawn cmdexec.run(@VEXE, ['-o', outputs[0], ...args])
		uncached := cmdexec.run(@VEXE, ['-o', outputs[1], '-nocache', ...args])
		cached := cached_job.wait()
		for i, compiled in [cached, uncached] {
			assert compiled.exit_code == 0, compiled.output
			run := cmdexec.run(outputs[i], []string{})
			assert run.exit_code == 0, run.output
			assert run.output.split_into_lines() == ['3', '5'], run.output
		}
	}
}

fn test_missing_bundled_gc_library_reports_setup_failure() {
	$if windows {
		return
	}
	// Each subprocess selects its own compiler and GC mode. Inherited C flags
	// can disable the literal-output path that does not need the collector.
	compiler_env := {
		'VFLAGS':  ''
		'VOSARGS': ''
	}
	root := os.join_path(os.vtmp_dir(), 'v missing gc ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(os.join_path(root, 'thirdparty', 'tcc', 'lib'))!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	compiler := os.join_path(root, 'v')
	os.cp(os.join_path(@VMODROOT, 'v'), compiler)!
	os.mkdir(os.join_path(root, 'vlib'))!
	for name in os.ls(os.join_path(@VMODROOT, 'vlib'))! {
		if name == 'builtin' {
			// Copy builtin sources so @VEXEROOT stays in the incomplete installation.
			// Resolving symlinked sources would select the complete source checkout.
			os.cp_all(os.join_path(@VMODROOT, 'vlib', name), os.join_path(root, 'vlib', name), false)!
		} else {
			os.symlink(os.join_path(@VMODROOT, 'vlib', name), os.join_path(root, 'vlib', name))!
		}
	}
	for name in os.ls(os.join_path(@VMODROOT, 'thirdparty'))! {
		if name != 'tcc' {
			os.symlink(os.join_path(@VMODROOT, 'thirdparty', name), os.join_path(root,
				'thirdparty', name))!
		}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {
	mut messages := []string{}
	messages << "hello"
	println(messages[0])
}
')!
	result := cmdexec.run_in_merged_with_env(compiler, ['-nocache', '-cc', 'cc', '-gc', 'boehm',
		'-no-retry-compilation', source], root, compiler_env)
	assert result.exit_code != 0
	assert result.output.contains('Boehm GC library `'), result.output
	assert result.output.contains('libgc.a` was not found.'), result.output
	assert result.output.contains('-d use_bundled_libgc'), result.output
	assert result.output.contains('-gc none'), result.output
	assert !result.output.contains('This is a V compiler bug'), result.output
	assert !result.output.contains('retrying with'), result.output
	// Allocation-free literal output does not need the missing collector.
	literal_source := os.join_path(root, 'literal.v')
	os.write_file(literal_source, "fn main() { println('hello') }\n")!
	assert !os.exists(os.join_path(root, 'thirdparty', 'tcc', 'lib', 'libgc.a'))

	without_gc_job := spawn cmdexec.run_in_merged_with_env(compiler, ['-nocache', '-cc', 'cc',
		'-gc', 'none', '-no-retry-compilation', 'run', source], root, compiler_env)
	generated_c_job := spawn cmdexec.run_in_merged_with_env(compiler, ['-nocache', '-gc', 'boehm',
		'-o', os.join_path(root, 'main.c'), source], root, compiler_env)
	object_job := spawn cmdexec.run_in_merged_with_env(compiler, ['-nocache', '-gc', 'boehm', '-cc',
		'cc', '-o', os.join_path(root, 'main.o'), source], root, compiler_env)
	literal := cmdexec.run_in_merged_with_env(compiler, ['-nocache', '-cc', 'cc', '-gc', 'boehm',
		'-no-retry-compilation', 'run', literal_source], root, compiler_env)
	without_gc := without_gc_job.wait()
	generated_c := generated_c_job.wait()
	object := object_job.wait()

	assert without_gc.exit_code == 0, without_gc.output
	assert without_gc.output.trim_space() == 'hello', without_gc.output
	assert generated_c.exit_code == 0, generated_c.output
	assert object.exit_code == 0, object.output
	assert os.is_file(os.join_path(root, 'main.c'))
	assert os.is_file(os.join_path(root, 'main.o'))
	assert literal.exit_code == 0, literal.output
	assert literal.output == 'hello\n', literal.output
}

const windows_cross_source = 'import os\n\nfn main() {\n\tprintln(os.args.len)\n}\n'

fn windows_cross_test_dir(name string) string {
	dir := os.join_path(os.vtmp_dir(), 'v_windows_cross_${name}_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir) or { panic(err) }
	return dir
}

// run_windows_cross_build builds `source` like a user without VFLAGS would: a
// `-cc` from VFLAGS selects another compiler and target architecture.
fn run_windows_cross_build(args []string) os.Result {
	return cmdexec.run_in_merged_with_env(@VEXE, args, '', {
		'VFLAGS': ''
	})
}

fn test_unsupported_windows_target_exits_with_its_error() {
	$if windows {
		return
	}
	dir := windows_cross_test_dir('unsupported')
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, windows_cross_source)!
	// The link step rejects the target after C generation, while helper threads
	// still release its arenas. The process used to crash at exit with a
	// segmentation fault in most runs, so try a few times.
	mut builds := []thread os.Result{}
	for i in 0 .. 3 {
		builds << spawn run_windows_cross_build(['-nocache', '-os', 'windows', '-arch', 'arm64',
			'-o', os.join_path(dir, 'main_${i}.exe'), source])
	}
	for res in builds.wait() {
		assert res.exit_code == 1, res.output
		assert res.output.contains('linking target windows/arm64 from host'), res.output
		assert !res.output.contains('signal'), res.output
	}
}

fn test_windows_target_builds_an_amd64_executable_with_mingw() {
	$if windows {
		return
	}
	os.find_abs_path_of_executable('x86_64-w64-mingw32-gcc') or {
		eprintln('skipping: x86_64-w64-mingw32-gcc is not installed')
		return
	}
	dir := windows_cross_test_dir('mingw')
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	output := os.join_path(dir, 'main.exe')
	os.write_file(source, windows_cross_source)!
	res := run_windows_cross_build(['-nocache', '-os', 'windows', '-o', output, source])
	assert res.exit_code == 0, res.output
	exe := os.read_bytes(output)!
	assert exe.len > 0x40 && exe[0] == `M` && exe[1] == `Z`
	pe := int(u32(exe[0x3c]) | (u32(exe[0x3d]) << 8) | (u32(exe[0x3e]) << 16) | (u32(exe[0x3f]) << 24))
	assert pe + 6 <= exe.len
	assert exe[pe..pe + 4] == [u8(`P`), `E`, 0, 0]
	// IMAGE_FILE_MACHINE_AMD64, also on an arm64 host.
	assert u16(exe[pe + 4]) | (u16(exe[pe + 5]) << 8) == 0x8664
}

fn deprecated_integer_runtime_flags() []string {
	mut flags := []string{}
	$if linux {
		job := os.getenv('GITHUB_JOB')
		if job == 'sanitize-memory-clang' {
			flags << ['-gc', 'none']
		}
		$if glibc ? {
			if job in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
				flags << ['-d', 'glibc']
			}
		}
	}
	return flags
}

fn deprecated_integer_backend_args(backend string) []string {
	if backend != 'fastc' {
		return ['-b', backend]
	}
	// GCC CI sets VFLAGS for the C backend. FastC needs its own supported C compiler.
	$if !windows {
		if os.exists_in_system_path('clang') {
			return ['-b', backend, '-cc', 'clang']
		}
	}
	return ['-b', backend, '-cc', 'tcc']
}

fn test_platform_signed_c_binding_preserves_values_above_32_bits() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'platform_signed_c_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'count.h'), 'static inline __PTRDIFF_TYPE__ platform_signed_count(__PTRDIFF_TYPE__ value) { return value; }\n') or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), 'module main
#insert "count.h"
fn C.platform_signed_count(value C.ptrdiff_t) C.ptrdiff_t
fn main() {
	value := if sizeof(int) == 8 { int(i64(1) << 40) } else { int(1234567) }
	assert int(C.platform_signed_count(C.ptrdiff_t(value))) == value
	assert int(C.platform_signed_count(C.ptrdiff_t(-value))) == -value
}
') or { panic(err) }
	for backend in ['c', 'fastc'] {
		program := os.join_path(root, backend)
		built := cmdexec.run(@VEXE, [...deprecated_integer_backend_args(backend), '-o', program,
			root])
		assert built.exit_code == 0, built.output
		ran := cmdexec.run(program, [])
		assert ran.exit_code == 0, ran.output
	}
}

fn test_c_backend_deprecated_integer_types_warn_and_respect_warnings_as_errors() {
	root := os.join_path(os.vtmp_dir(), 'deprecated_integer_types_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main
fn main() {
	x := isize(-1)
	y := usize(1)
	assert x < 0
	assert y > 0
	assert x.str() == "-1"
	assert y.str() == "1"
}
') or { panic(err) }
	strict_output := os.join_path(root, 'strict.c')
	strict_job := spawn cmdexec.run(@VEXE, ['-W', '-b', 'c', '-o', strict_output, root])
	program := os.join_path(root, 'program')
	built := $if macos || linux {
		cmdexec.run(@VEXE, [...deprecated_integer_runtime_flags(), '-b', 'c', '-o', program, root])
	} $else {
		cmdexec.run(@VEXE, ['-b', 'c', '-o', os.join_path(root, 'out.c'), root])
	}
	strict := strict_job.wait()
	assert built.exit_code == 0, built.output
	assert built.output.contains('`isize` is deprecated; use `int` instead'), built.output
	assert built.output.contains('`usize` is deprecated; use `uint` instead'), built.output
	assert built.output.contains('main.v:3:'), built.output
	assert built.output.contains('main.v:4:'), built.output
	$if macos || linux {
		ran := cmdexec.run(program, [])
		assert ran.exit_code == 0, ran.output
	}
	assert strict.exit_code != 0, strict.output
	assert strict.output.contains('error: `isize` is deprecated; use `int` instead'), strict.output
	assert strict.output.contains('error: `usize` is deprecated; use `uint` instead'), strict.output
}

fn test_fastc_cli_reports_replacement_for_deprecated_integer_types() {
	root := os.join_path(os.vtmp_dir(), 'unsupported_integer_forms_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	output := os.join_path(root, 'out.c')
	for spelling, replacement in {
		'isize': 'int'
		'usize': 'uint'
	} {
		os.write_file(source, 'fn main() { _ = ${spelling}(1) }\n') or { panic(err) }
		built := cmdexec.run(@VEXE, [...deprecated_integer_backend_args('fastc'), '-o', output,
			root])
		assert built.exit_code != 0, built.output
		assert built.output.contains('type `${spelling}`; use `${replacement}` instead'), built.output
	}
}

fn test_fastc_does_not_warn_about_a_mention_in_a_comment_or_string() {
	root := os.join_path(os.vtmp_dir(), 'deprecated_integer_mentions_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), "// usize and isize\nfn main() {\n\tprintln('usize isize')\n}\n") or {
		panic(err)
	}
	built := cmdexec.run(@VEXE, [...deprecated_integer_backend_args('fastc'), '-o',
		os.join_path(root, 'out.c'), root])
	assert built.exit_code == 0, built.output
	assert !built.output.contains('is deprecated; use'), built.output
}

fn test_legacy_generic_arguments_and_modern_integer_library_calls() {
	root := os.join_path(os.vtmp_dir(), 'integer_calls_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	legacy := os.join_path(root, 'legacy')
	modern := os.join_path(root, 'modern')
	os.mkdir_all(legacy) or { panic(err) }
	os.mkdir_all(modern) or { panic(err) }
	os.write_file(os.join_path(legacy, 'main.v'), 'module main
struct Box[T] { value T }
fn identity[T](value T) T { return value }
fn main() {
	box := identity[Box[usize]](Box[usize]{value: 123})
	assert box.value == 123
	nested := identity[Box[Box[usize]]](Box[Box[usize]]{value: Box[usize]{value: 456}})
	assert nested.value.value == 456
}
') or { panic(err) }
	os.write_file(os.join_path(modern, 'main.v'), 'module main
import strconv
import sync
import encoding.binary
fn main() {
	assert strconv.format_thousands(1234567, ",") == "1,234,567"
	mut local := sync.new_tls(int(-42))!
	assert local.get()! == -42
	local.destroy()!
	assert binary.encode_binary(int(-42))!.len == 8
}
') or { panic(err) }

	flags := deprecated_integer_runtime_flags()
	legacy_program := os.join_path(legacy, 'program')
	modern_program := os.join_path(modern, 'program')
	legacy_job := spawn cmdexec.run(@VEXE, [...flags, '-o', legacy_program, legacy])
	modern_build := cmdexec.run(@VEXE, [...flags, '-nocache', '-o', modern_program, modern])
	legacy_build := legacy_job.wait()
	assert legacy_build.exit_code == 0, legacy_build.output
	assert modern_build.exit_code == 0, modern_build.output
	assert !modern_build.output.contains('is deprecated; use'), modern_build.output
	for program in [legacy_program, modern_program] {
		ran := cmdexec.run(program, [])
		assert ran.exit_code == 0, ran.output
	}
}
