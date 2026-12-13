import os

struct MacosStartupCSignature {
	name          string
	direct        string
	parenthesized string
}

// Compile the production V helpers for Darwin, then execute those exact helper
// definitions against an independent Linux ABI oracle. This checks portable
// startup logic without claiming to execute Darwin's syscall or Mach-O loader.
fn test_macos_v_startup_helpers_on_linux() ! {
	$if !linux || !amd64 {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'macos_v_startup_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	generated_path := os.join_path(root, 'main.c')
	os.write_file(source, 'fn finish() {}\nfn main() { at_exit(finish) or { panic(err) } }\n')!
	vexe := os.getenv_opt('VEXE') or { @VEXE }
	msan_job := os.getenv('GITHUB_JOB') == 'sanitize-memory-clang'
	// The startup helpers exclude instrumentation, so the MSan shard can use
	// the instrumented build for both the early call checks and the C oracle.
	instrumentation := ['-profile', '-trace-calls']
	generation_flags := if msan_job { instrumentation } else { []string{} }
	generated := os.exec([vexe, '-os', 'macos', '-arch', 'amd64', '-freestanding', '-gc', 'none',
		...generation_flags, '-o', generated_path, source])
	assert generated.exit_code == 0, generated.output
	c_source := os.read_file(generated_path)!
	assert macos_public_at_exit_body(c_source).contains('atexit(')
	// The complete runtime also has memory/thread helpers with this prefix.
	// Select declarations owned by the startup source, not an entire namespace.
	mut startup_names := []string{}
	for file in ['startup_d_freestanding.c.v', 'atexit_d_freestanding.c.v'] {
		startup_path := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'macos_bare', file)
		for raw_line in os.read_file(startup_path)!.split_into_lines() {
			line := raw_line.trim_space()
			if line.starts_with('fn bare_macos_') {
				startup_names << line.all_after('fn ').all_before('(')
			}
		}
	}
	assert startup_names.len > 0
	oracle_names := [...startup_names, '_NSGetArgc', '_NSGetArgv', '_NSGetEnviron', '_NSGetProgname',
		'_NSGetMachExecuteHeader', 'atexit']
	oracle_signatures := oracle_names.map(MacosStartupCSignature{
		name:          it
		direct:        ' ${it}('
		parenthesized: ' (${it})('
	})
	startup_signatures := oracle_signatures[..startup_names.len]
	// Exclusions on a caller do not propagate to the syscall transport that
	// runs before GS is installed. Check the actual instrumented leaf chain.
	instrumented_c := if msan_job {
		c_source
	} else {
		instrumented_path := os.join_path(root, 'instrumented.c')
		instrumented := os.exec([vexe, '-os', 'macos', '-arch', 'amd64', '-freestanding', '-gc',
			'none', ...instrumentation, '-o', instrumented_path, source])
		assert instrumented.exit_code == 0, instrumented.output
		os.read_file(instrumented_path)!
	}
	mut early_functions := []string{}
	for line in instrumented_c.split_into_lines() {
		if !line.starts_with('\t') && line.ends_with(' {')
			&& (line.contains(' sys_call') || startup_signatures.any(line.contains(it.direct))) {
			early_functions << line
			body := macos_startup_c_section(instrumented_c, line, '\n}\n')
			assert !body.contains('_PROF_FN_START'), line
			assert !body.contains('trace_calls__on_call'), line
		}
	}
	assert early_functions.any(it.contains('sys_call2('))
	assert early_functions.any(it.contains('sys_call6('))
	// ARM64 and host-loaded libraries must retain their existing startup.
	for control in ['arm64', 'shared', 'object', 'hosted'] {
		control_path := os.join_path(root, '${control}.c')
		mut args := [vexe, '-os', 'macos', '-arch', if control == 'arm64' {
			'arm64'
		} else {
			'amd64'
		}, '-gc', 'none', '-o', control_path]
		if control != 'hosted' { args << '-freestanding' }
		if control == 'shared' { args << '-shared' }
		if control == 'object' { args << '-is_o' }
		args << source
		build := os.exec(args)
		assert build.exit_code == 0, build.output
		control_source := os.read_file(control_path)!
		assert !control_source.contains('bare_macos_prepare_start('), control
		assert !control_source.contains('"_start:'), control
		assert !control_source.contains('bare_macos_atexit('), control
		assert macos_public_at_exit_body(control_source).contains('atexit(') == (control == 'hosted'), control
	}
	assert_macos_startup_oracle(c_source, oracle_signatures, root, clang)!
	// Escaping registry nodes must survive compiler-managed local cleanup too.
	autofree_path := os.join_path(root, 'autofree.c')
	autofree := os.exec([vexe, '-os', 'macos', '-arch', 'amd64', '-freestanding', '-gc', 'none',
		'-autofree', '-o', autofree_path, source])
	assert autofree.exit_code == 0, autofree.output
	assert_macos_startup_oracle(os.read_file(autofree_path)!, oracle_signatures, root, clang)!
	// Assemble the actual entry/thunk templates for the Mach-O target. No SDK
	// or Mac host is needed for this syntax/relocation check.
	asm_marker := '__asm__ (\n\t".section __TEXT,__text,regular,pure_instructions'
	assert c_source.contains(asm_marker)
	asm_definition := asm_marker + macos_startup_c_section(c_source, asm_marker, '\n);') + '\n);\n'
	asm_path := os.join_path(root, 'entry.c')
	os.write_file(asm_path, asm_definition)!
	assembly := os.exec([clang, '-target', 'x86_64-apple-macos10.13', '-c', asm_path, '-o',
		os.join_path(root, 'entry.o')])
	assert assembly.exit_code == 0, assembly.output
}

fn assert_macos_startup_oracle(c_source string, signatures []MacosStartupCSignature, root string, clang string) ! {
	lines := c_source.split_into_lines()
	// Generated bodies use the preamble's null pointer constant; carry over its
	// exact definition instead of redefining it in the oracle.
	null_marker := '#if !defined(V_NULL)\n'
	assert c_source.contains(null_marker)
	mut declarations := null_marker + macos_startup_c_section(c_source, null_marker,
		'\n#endif\n#endif\n') + '\n#endif\n#endif\n'
	struct_names := ['BareMacProgramVars', 'BareMacTlsImage', 'BareMacTlvDescriptor', 'BareMacExitEntry']
	for name in struct_names { declarations += 'typedef struct ${name} ${name};\n' }
	for line in lines {
		if line.starts_with('typedef void (*_fn_ptr_')
			&& (line.contains('BareMacProgramVars*') || line.ends_with('(void*);') || line.ends_with('(void);')) {
			declarations += line + '\n'
		}
	}
	for name in struct_names {
		marker := 'struct ${name} {'
		assert c_source.contains(marker)
		declarations += marker + macos_startup_c_section(c_source, marker, '\n};') + '\n};\n'
	}
	for line in lines {
		if !line.starts_with('\t') && line.contains(' g_bare_macos_') && line.ends_with(';') {
			declarations += line + '\n'
		}
		if line == 'i32 NXArgc;' || line == 'char** NXArgv;' || line == 'char** environ;'
			|| line == 'char* __progname;' {
			declarations += line + '\n'
		}
	}
	mut bodies := ''
	mut names := []string{}
	for line in lines {
		name := macos_startup_c_definition_name(line, signatures)
		if name.len > 0 {
			names << name
			declarations += line.trim_string_right(' {') + ';\n'
			body := macos_startup_c_section(c_source, line, '\n}\n')
			if name != 'bare_macos_atexit' {
				assert !body.contains('malloc('), name
			}
			assert !body.contains('trace_call('), name
			bodies += line + body + '\n}\n'
		}
	}
	assert 'bare_macos_tls_prepare' in names && 'bare_macos_prepare_start' in names
	assert 'bare_macos_run_initializers' in names && 'bare_macos_run_finalizers' in names
	assert 'bare_macos_normal_exit' in names, names.str()
	message_symbol := macos_startup_c_section(bodies, 'string message = ', ';')
	mut literal := ''
	for line in lines {
		if line.starts_with('_SL(${message_symbol},') { literal = line + '\n' }
	}
	assert literal.len > 0, message_symbol
	os.write_file(os.join_path(root, 'generated_startup.h'), declarations + literal + bodies)!
	oracle := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'testdata', 'macos_v_startup', 'oracle.c')
	for optimization in ['-O0', '-O3'] {
		executable := os.join_path(root, 'oracle')
		build := os.exec([clang, '-std=gnu11', optimization, '-Wall', '-Wextra', '-Werror', '-fno-pie',
			'-no-pie', '-pthread', '-Wl,--section-start=.oracle_header=0x200000', '-I', root, oracle,
			'-o', executable])
		assert build.exit_code == 0, build.output
		run := os.exec([executable])
		assert run.exit_code == 0, run.output
	}
}

fn test_at_exit_hosted_api_keeps_callbacks_and_captured_values() ! {
	$if !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'public_at_exit_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	vexe := os.getenv_opt('VEXE') or { @VEXE }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import os
fn first() { println("first") }
fn second() { println("second") }
fn third() { println("third") }
fn register(value int) {
	at_exit(fn [value] () { println(value) }) or { panic(err) }
}
fn main() {
	if os.args.len > 1 && os.args[1] == "capture" {
		register(11)
		register(22)
		println("main")
		return
	}
	at_exit(first) or { panic(err) }
	at_exit(second) or { panic(err) }
	at_exit(third) or { panic(err) }
	at_exit(first) or { panic(err) }
	println("main")
	if os.args.len > 1 { exit(7) }
}
')!
	binary := os.join_path(root, 'main')
	built := os.exec([vexe, '-gc', 'none', '-cc', 'clang', '-o', binary, source])
	assert built.exit_code == 0, built.output
	for args in [[binary], [binary, 'explicit_exit']] {
		run := os.exec(args)
		assert run.exit_code == if args.len == 1 { 0 } else { 7 }, run.output
		assert run.output == 'main\nfirst\nthird\nsecond\nfirst\n', run.output
	}
	run := os.exec([binary, 'capture'])
	assert run.exit_code == 0, run.output
	assert run.output == 'main\n22\n11\n', run.output
}

fn macos_startup_c_section(source string, opening string, closing string) string {
	offset := source.index(opening) or { return source.all_before(closing) }
	start := offset + opening.len
	end := source.index_after(closing, start) or { source.len }
	return source[start..end]
}

fn macos_public_at_exit_body(source string) string {
	for line in source.split_into_lines() {
		if !line.starts_with('\t') && line.contains(' at_exit(') && line.ends_with(' {') {
			return macos_startup_c_section(source, line, '\n}\n')
		}
	}
	assert false, 'missing public V at_exit implementation'
	return ''
}

// Exported declarators may be parenthesized to avoid SDK function-like macros.
fn macos_startup_c_definition_name(line string, signatures []MacosStartupCSignature) string {
	if line.starts_with('\t') || !line.ends_with(' {') { return '' }
	for signature in signatures {
		if line.contains(signature.direct) || line.contains(signature.parenthesized) {
			return signature.name
		}
	}
	return ''
}
