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
	output := os.join_path(root, 'main.c')
	os.write_file(source, 'module main
import crypto.sha3
${directives.join('\n')}
fn main() { println(sha3.sum512([]u8{})) }
')!
	for serial in [false, true] {
		mut args := ['-nocache', '-cc', c_compiler, '-o', output]
		if serial {
			args << '-no-parallel'
		}
		args << source
		result := cmdexec.run(@VEXE, args)
		assert result.exit_code == 0, result.output
		assert !os.exists(probe_log), 'C emission unexpectedly invoked the native compiler'
		generated := os.read_file(output)!
		assert generated.contains('v3_')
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
	output := os.join_path(root, 'main')
	mut compilers := [[]string{}]
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	explicit_cc := $if windows { 'gcc' } $else { 'clang' }
	if (os.find_abs_path_of_executable(explicit_cc) or { '' }) != '' {
		compilers << ['-cc', explicit_cc]
	}
	mut build_flags := ['-o', output]
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			build_flags << '-glibc'
		}
	}
	for uncached in [false, true] {
		for cc_flags in compilers {
			mut args := build_flags.clone()
			if uncached {
				args << '-nocache'
			}
			args << cc_flags
			args << source
			compiled := cmdexec.run(@VEXE, args)
			assert compiled.exit_code == 0, compiled.output
			run := cmdexec.run(output, []string{})
			assert run.exit_code == 0, run.output
			assert run.output.split_into_lines() == ['3', '5'], run.output
		}
	}
}
