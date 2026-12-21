import arrays
import os
import v.cmdexec

const vexe = os.getenv_opt('VEXE') or { @VEXE }

// `-no-skip-unused` keeps every concrete function, `recover` itself among them,
// so the used functions cannot say whether the program calls `recover()`. A
// panic must run the pending deferred blocks when a function the build keeps
// calls the builtin `recover()` or uses it as a value. A name that a function
// binds itself (a parameter, a capture, a `recover :=` local) is not the builtin;
// any other name the checker leaves unresolved counts as the builtin.
struct Case {
	name    string
	files   map[string]string
	cleanup bool // the deferred `println('cleanup')` runs with -nocache
	// ... and with -no-skip-unused, which also keeps the functions nothing calls
	kept_cleanup bool
	code         int    // exit code
	output       string // the exact output, where it matters
}

const panic_tail = "
	defer {
		println('cleanup')
	}
	panic('boom')
}
"

const recover_guard = 'module guard\n\npub fn stop() {\n\tdefer {\n\t\trecover()\n\t}\n}\n\npub fn other() int {\n\treturn 2\n}\n'

const own_recover_module = 'module own

pub fn recover() int {
	return 1
}

pub fn use() int {
	return recover()
}
'
const own_uninstantiated_generic = '
fn keep[T](x T) int {
	_ = x
	return recover()
}
'
const own_recover_call = 'fn main() {\n\tprintln(own.use())'

const unused_recover_call = 'fn stop() {\n\tdefer {\n\t\trecover()\n\t}\n}\n\nfn main() {'
const unused_recover_value = 'fn keep() {\n\tf := recover\n\t_ = f\n}\n\nfn main() {'
const unused_module_recover = 'fn main() {\n\tprintln(guard.other())'
const unused_generic_recover = 'fn uninstantiated_recover[T](x T) {\n\trecover()\n\t_ = x\n}\n\nfn main() {'

// These functions are unreachable with -nocache. Under -no-skip-unused,
// each still gets its own build so it must enable panic frames on its own.
const unused_recover_cases = {
	'function_nothing_calls':                      unused_recover_call
	'function_value_nothing_calls':                unused_recover_value
	'module_recover_nothing_calls':                unused_module_recover
	'call_in_an_uninstantiated_generic':           unused_generic_recover
	'module_recover_in_an_uninstantiated_generic': own_recover_call
}

const cases = [
	Case{
		name:         'without_recover'
		files:        {
			'main.v': 'fn main() {' + panic_tail
		}
		cleanup:      false
		kept_cleanup: false
		code:         1
	},
	Case{
		name:         'guarded_call'
		files:        {
			'main.v':        'import guard\n\nfn main() {\n\tif arguments().len > 1 {\n\t\tguard.stop()\n\t}' +
				panic_tail
			'guard/guard.v': recover_guard
		}
		cleanup:      true
		kept_cleanup: true
		code:         1
	},
	Case{
		name:         'call_inside_if_false'
		files:        {
			'main.v':        'import guard\n\nfn main() {\n\tif false {\n\t\tguard.stop()\n\t}' + panic_tail
			'guard/guard.v': recover_guard
		}
		cleanup:      true
		kept_cleanup: true
		code:         1
	},
	Case{
		name:         'markused_function'
		files:        {
			'main.v': '@[markused]\nfn stop() {\n\tdefer {\n\t\trecover()\n\t}\n}\n\nfn main() {' + panic_tail
		}
		cleanup:      true
		kept_cleanup: true
		code:         1
	},
	Case{
		name:         'function_nothing_calls'
		files:        {
			'main.v': unused_recover_call + panic_tail
		}
		cleanup:      false
		kept_cleanup: true
		code:         1
	},
	Case{
		name:         'function_value'
		files:        {
			'main.v': 'fn main() {\n\tf := recover\n\t_ = f' + panic_tail
		}
		cleanup:      true
		kept_cleanup: true
		code:         1
	},
	Case{
		name:         'function_value_nothing_calls'
		files:        {
			'main.v': unused_recover_value + panic_tail
		}
		cleanup:      false
		kept_cleanup: true
		code:         1
	},
	Case{
		name:         'function_value_in_a_generic_function'
		files:        {
			'main.v': 'fn keep[T](x T) {\n\tf := recover\n\t_ = f\n\t_ = x\n}\n\nfn main() {\n\tkeep(1)' +
				panic_tail
		}
		cleanup:      true
		kept_cleanup: true
		code:         1
	},
	Case{
		name:         'module_recover_nothing_calls'
		files:        {
			'guard/guard.v': recover_guard
			'main.v':        'import guard\n\n' + unused_module_recover + panic_tail
		}
		cleanup:      false
		kept_cleanup: true
		code:         1
	},
	Case{
		name:         'recovered'
		files:        {
			'main.v': "fn risky() {\n\tdefer {\n\t\tif msg := recover() {\n\t\t\tprintln('cleanup \${msg}')\n\t\t}\n\t}\n\tpanic('boom')\n}\n\nfn main() {\n\trisky()\n\tprintln('after')\n}\n"
		}
		cleanup:      true
		kept_cleanup: true
		code:         0
		output:       'cleanup boom\nafter\n'
	},
	Case{
		name:         'recovered_in_an_imported_module'
		files:        {
			'guard/guard.v': "module guard\n\npub fn attempt(f fn ()) {\n\tdefer {\n\t\tif msg := recover() {\n\t\t\tprintln('recovered \${msg}')\n\t\t}\n\t}\n\tf()\n}\n"
			'main.v':        "import guard\n\nfn inner() {\n\tdefer {\n\t\tprintln('inner cleanup')\n\t}\n\tpanic('boom')\n}\n\nfn outer() {\n\tdefer {\n\t\tprintln('outer cleanup')\n\t}\n\tinner()\n}\n\nfn main() {\n\tguard.attempt(outer)\n\tprintln('after')\n}\n"
		}
		cleanup:      true
		kept_cleanup: true
		code:         0
		output:       'inner cleanup\nouter cleanup\nrecovered boom\nafter\n'
	},
	Case{
		name:         'closure_with_the_builtin_inside_a_generic_that_binds_recover'
		files:        {
			'main.v': 'fn fnval() ?string {\n\treturn none\n}\n\nfn keep[T](x T) {\n\trecover := fnval\n\t_ = recover()\n\tg := fn () {\n\t\tdefer {\n\t\t\trecover()\n\t\t}\n\t}\n\tg()\n\t_ = x\n}\n\nfn main() {\n\tkeep(1)' +
				panic_tail
		}
		cleanup:      true
		kept_cleanup: true
		code:         1
	},
	// A local ends with its block; the builtin is back after it. In a generic
	// function the checker leaves the call unresolved.
	Case{
		name:         'builtin_after_a_block_with_a_local_named_recover'
		files:        {
			'main.v': 'fn keep[T](x T) {\n\tif arguments().len > 0 {\n\t\trecover := x\n\t\t_ = recover\n\t}\n\tdefer {\n\t\trecover()\n\t}\n}\n\nfn main() {\n\tkeep(1)' +
				panic_tail
		}
		cleanup:      true
		kept_cleanup: true
		code:         1
	},
	// An if-guard binds its name in the guarded block only; the builtin is back in the `else`.
	Case{
		name:         'builtin_in_the_else_of_an_if_guard_named_recover'
		files:        {
			'main.v': 'fn opt() ?int {\n\treturn none\n}\n\nfn keep[T](x T) {\n\tdefer {\n\t\tif recover := opt() {\n\t\t\t_ = recover\n\t\t} else {\n\t\t\trecover()\n\t\t}\n\t}\n\t_ = x\n}\n\nfn main() {\n\tkeep(1)' +
				panic_tail
		}
		cleanup:      true
		kept_cleanup: true
		code:         1
	},
	// Known limitation: these two cases assert current conservative behavior, not
	// required behavior. The checker leaves generic bodies unresolved. A scan
	// that follows generic instantiations would turn `kept_cleanup` to false.
	Case{
		name:         'call_in_an_uninstantiated_generic'
		files:        {
			'main.v': unused_generic_recover + panic_tail
		}
		cleanup:      false
		kept_cleanup: true
		code:         1
	},
	Case{
		name:         'module_recover_in_an_uninstantiated_generic'
		files:        {
			'own/own.v': own_recover_module + own_uninstantiated_generic
			'main.v':    'import own\n\n' + own_recover_call + panic_tail
		}
		cleanup:      false
		kept_cleanup: true
		code:         1
	},
]

// These probes resolve recover to a local binding or a module function. They can
// share a binary because any use of the builtin would enable panic frames for it.
const shadowed_recover_cases = {
	'variable_named_recover':                      'fn main() {\n\trecover := 3\n\tprintln(recover)'
	'function_parameter_named_recover':            'fn invoke(recover fn ()) {\n\trecover()\n}\n\nfn noop() {}\n\nfn main() {\n\tinvoke(noop)'
	'local_closure_named_recover':                 'fn main() {\n\trecover := fn () ?string {\n\t\treturn none\n\t}\n\t_ = recover()'
	'variable_named_recover_in_an_unused_generic': 'fn unused[T](x T) {\n\trecover := 3\n\tprintln(recover)\n\t_ = x\n}\n\nfn main() {'
	'closure_capturing_a_local_named_recover':     'fn main() {\n\trecover := fn () ?string {\n\t\treturn none\n\t}\n\tg := fn [recover] () {\n\t\t_ = recover()\n\t}\n\tg()'
	'module_with_its_own_recover':                 own_recover_call
	'module_with_its_own_recover_as_a_value':      'fn main() {\n\tprintln(own.use_as_value())'
}

fn write_project(dir string, c Case) !string {
	project := os.join_path(dir, c.name)
	for name, text in c.files {
		path := os.join_path(project, name)
		os.mkdir_all(os.dir(path))!
		os.write_file(path, text)!
	}
	return project
}

fn recover_compiler_args() []string {
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			// These probes exercise explicit panics and recovery.
			return [vexe, '-d', 'glibc', '-gc', 'none', '-d', 'no_segfault_handler']
		}
	}
	return [vexe]
}

fn build_case(dir string, c Case, flags []string) !string {
	project := write_project(dir, c)!
	exe := os.join_path(project, 'app')
	mut args := recover_compiler_args()
	args << flags
	args << ['-o', exe, os.join_path(project, 'main.v')]
	compile := os.exec(args)
	if compile.exit_code != 0 {
		return error(compile.output)
	}
	return exe
}

fn build_and_run(dir string, c Case, flags []string) !os.Result {
	exe := build_case(dir, c, flags)!
	return os.exec([exe])
}

// check_cases builds and runs each case with `flags`, and returns what did not match.
fn check_cases(dir string, part []Case, flags []string) []string {
	// On Linux x64, omit backtrace symbolization from the panic-frame matrix.
	mut build_flags := flags.clone()
	$if linux && amd64 {
		build_flags << ['-d', 'no_backtrace']
	}
	mut failures := []string{}
	for c in part {
		want := if flags == ['-no-skip-unused'] { c.kept_cleanup } else { c.cleanup }
		run := build_and_run(dir, c, build_flags) or {
			failures << '${c.name} ${build_flags}: ${err}'
			continue
		}
		if run.exit_code != c.code || run.output.contains('cleanup') != want
			|| (c.output != '' && run.output != c.output) {
			failures << '${c.name} ${build_flags}: exit ${run.exit_code}: ${run.output}'
		}
	}
	return failures
}

fn test_panic_frames_with_and_without_no_skip_unused() {
	dir := os.join_path(os.vtmp_dir(), 'recover_no_skip_unused_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	// -nocache: the module cache turns the frames on for a whole build when
	// a cached module's code calls `recover()`, which is not what this tests.
	// The builds are independent, so they run side by side, a half of the cases each.
	// Each run has a folder of its own, made here: os.mkdir_all fails when another
	// thread makes the same folder at the same time.
	for flags in [['-nocache'], ['-no-skip-unused']] {
		for i in 0 .. 2 {
			os.mkdir_all(os.join_path(dir, '${flags[0].trim_left('-')}_${i}'))!
		}
	}
	mut checks := []thread []string{}
	for flags in [['-nocache'], ['-no-skip-unused']] {
		selected := if flags[0] == '-nocache' {
			cases.filter(it.name !in unused_recover_cases)
		} else {
			cases
		}
		for i, part in [selected[..selected.len / 2], selected[selected.len / 2..]] {
			part_dir := os.join_path(dir, '${flags[0].trim_left('-')}_${i}')
			checks << spawn check_cases(part_dir, part, flags)
		}
	}
	failures := arrays.flatten(checks.wait())
	assert failures.len == 0, failures.join('\n')
}

fn shadowed_recover_case(probes map[string]string) Case {
	mut functions := ['import own']
	with_guard := 'module_recover_nothing_calls' in probes
	if with_guard {
		functions << 'import guard'
	}
	mut branches := []string{}
	for name, source in probes {
		functions << source.replace_once('fn main() {', 'fn ${name}() {') +
			panic_tail.replace_once("panic('boom')", "panic('${name}')")
		branches << "		'${name}' { ${name}() }"
	}
	main := "fn main() {
	match arguments()[1] {
${branches.join('
')}
		else { panic('unknown recover probe') }
	}
}
"
	mut files := {
		'main.v':    functions.join('
') + main
		'own/own.v': own_recover_module + '
pub fn use_as_value() int {
	f := recover
	return f()
}
'
	}
	if with_guard {
		files['guard/guard.v'] = recover_guard
	}
	if 'module_recover_in_an_uninstantiated_generic' in probes {
		files['own/own.v'] += own_uninstantiated_generic
	}
	return Case{
		name:  'shadowed'
		files: files
	}
}

// recover_diagnostic_build_flags configures the probes that assert the panic message and cleanup.
fn recover_diagnostic_build_flags(flags []string) []string {
	mut build_flags := flags.clone()
	$if linux {
		build_flags << ['-d', 'no_backtrace']
		if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
			build_flags << ['-gc', 'none', '-glibc']
		}
	}
	return build_flags
}

fn test_shadowed_recover_does_not_run_panic_defer() {
	dir := os.join_path(os.vtmp_dir(), 'recover_shadowed_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }

	for flags in [['-nocache'], ['-no-skip-unused']] {
		mut probes := shadowed_recover_cases.clone()
		if flags[0] == '-nocache' {
			for name, source in unused_recover_cases {
				probes[name] = source
			}
		}
		build_flags := recover_diagnostic_build_flags(flags)
		exe := build_case(dir, shadowed_recover_case(probes), build_flags)!
		for name, _ in probes {
			run := os.exec([exe, name])
			assert run.exit_code == 1, '${name} ${flags}: ${run.output}'
			assert run.output.contains('V panic: ${name}'), '${flags}: ${run.output}'
			assert !run.output.contains('cleanup'), '${name} ${flags}: ${run.output}'
		}
	}
}

fn test_coverage_and_test_runs_keep_the_default_behavior() {
	dir := os.join_path(os.vtmp_dir(), 'recover_no_skip_unused_runs_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	build_flags := recover_diagnostic_build_flags(['-no-skip-unused'])
	// Plain files use the compiler's single-file test path. The value case
	// also exercises `v test` with coverage, alongside the directory run.
	sources := {
		'plain':   'fn test_panics() {' + panic_tail
		'guarded': 'fn stop() {\n\tdefer {\n\t\trecover()\n\t}\n}\n\nfn test_panics() {\n\tif arguments().len > 99 {\n\t\tstop()\n\t}' +
			panic_tail
		'value':   'fn test_panics() {\n\tf := recover\n\t_ = f' + panic_tail
	}
	// Both `v test` invocations can reuse one runner. Skip optimizing the
	// runner while keeping coverage enabled for the generated tests.
	test_coverage_dir := os.join_path(dir, 'test_coverage')
	mut runs := []thread string{}
	for name, body in sources {
		kinds := if name == 'value' { ['plain', 'coverage'] } else { ['plain'] }
		for kind in kinds {
			test_file := os.join_path(dir, '${name}_${kind}_test.v')
			os.write_file(test_file, body) or {
				runs.wait()
				panic(err)
			}
			coverage_dir := if kind == 'coverage' { test_coverage_dir } else { '' }
			runs << spawn check_test_file(test_file, build_flags, coverage_dir, name != 'plain')
		}
	}
	coverage := build_and_run(dir, cases[0], [...build_flags, '-coverage',
		os.join_path(dir, 'coverage')]) or {
		runs.wait()
		panic(err)
	}
	failures := runs.wait().filter(it != '')
	assert coverage.exit_code == 1 && !coverage.output.contains('cleanup'), coverage.output
	assert failures.len == 0, failures.join('\n')
	test_dir := os.join_path(dir, 'tests')
	os.mkdir_all(test_dir)!
	for name in ['plain', 'guarded'] {
		body := sources[name].replace("println('cleanup')", "println('${name} cleanup')").replace("panic('boom')", "panic('${name} boom')")
		os.write_file(os.join_path(test_dir, '${name}_test.v'), body)!
	}
	directory := run_recover_test([...recover_compiler_args(), ...build_flags, '-no-prod-options',
		'-coverage', test_coverage_dir, 'test', test_dir])
	assert directory.exit_code == 1, directory.output
	assert directory.output.contains('V panic: plain boom'), directory.output
	assert directory.output.contains('V panic: guarded boom'), directory.output
	assert directory.output.contains('guarded cleanup'), directory.output
	assert !directory.output.contains('plain cleanup'), directory.output
}

fn run_recover_test(args []string) os.Result {
	// The generated fixtures have their own file and function names.
	// The directory probe needs both intentionally failing tests to run.
	return cmdexec.run_in_merged_with_env(args[0], args[1..], '', {
		'VTEST_ONLY':      ''
		'VTEST_ONLY_FN':   ''
		'VTEST_FAIL_FAST': ''
	})
}

// check_test_file runs a test file that panics, and returns what did not match.
fn check_test_file(test_file string, build_flags []string, coverage_dir string, cleanup bool) string {
	mut args := [...recover_compiler_args(), ...build_flags]
	if coverage_dir != '' {
		args << ['-no-prod-options', '-coverage', coverage_dir, 'test']
	}
	args << test_file
	run := run_recover_test(args)
	if run.exit_code != 1 || !run.output.contains('V panic: boom')
		|| run.output.contains('cleanup') != cleanup {
		return '${args}: exit ${run.exit_code}: ${run.output}'
	}
	return ''
}

// An object file can export any function, so one that recovers keeps its
// panic frame even when nothing in it calls that function.
fn test_an_object_file_keeps_the_frames_of_an_exported_recover() {
	dir := os.join_path(os.vtmp_dir(), 'recover_no_skip_unused_obj_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	for name, source in {
		'exported': "pub fn parse(s string) int {\n\tdefer {\n\t\tif msg := recover() {\n\t\t\tprintln(msg)\n\t\t}\n\t}\n\tif s.len == 0 {\n\t\tpanic('empty')\n\t}\n\treturn s.int()\n}\n"
		'plain':    "pub fn parse(s string) int {\n\tdefer {\n\t\tprintln('cleanup')\n\t}\n\treturn s.int()\n}\n"
	} {
		src := os.join_path(dir, '${name}.v')
		os.write_file(src, source)!
		c_file := os.join_path(dir, '${name}.c')
		compile := os.exec([...recover_compiler_args(), '-no-skip-unused', '-is_o', '-o', c_file,
			src])
		assert compile.exit_code == 0, compile.output
		// The frame of `parse` is a landing pad in its own body (the exported
		// `main__parse` only calls it), not the v_unwind_setjmp macro of the preamble.
		mut body := []string{}
		mut inside := false
		for line in os.read_lines(c_file)! {
			if !inside {
				inside = line.ends_with(' parse(string s) {') && !line.contains('main__')
			} else if line == '}' {
				break
			} else {
				body << line
			}
		}
		assert body.len > 0, '${name}: no parse() in the C'
		frames := body.any(it.contains('if (v_unwind_setjmp('))
		assert frames == (name == 'exported'), '${name}: landing pad in parse() ${frames}'
	}
}

fn test_freestanding_panic_runs_defers_in_order_without_hosted_jump_symbols() ! {
	$if (!linux && !macos) || (!amd64 && !arm64) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'recover_freestanding_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(@VMODROOT, 'vlib/v/tests/recover/testdata/freestanding/main.v')
	args := [@VEXE, '-nocache', '-cc', 'cc', '-freestanding', '-gc', 'none']
	debug := os.join_path(root, 'debug')
	production := os.join_path(root, 'production')
	mut prod_args := [...args, '-prod']
	if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
		prod_args << '-O2'
	}
	prod_worker := spawn os.exec([...prod_args, '-o', production, source])
	debug_build := os.exec([...args, '-o', debug, source])
	prod_build := prod_worker.wait()
	assert debug_build.exit_code == 0, debug_build.output
	assert prod_build.exit_code == 0, prod_build.output
	for exe in [debug, production] {
		result := os.exec([exe])
		assert result.exit_code == 0, result.output
		symbols := os.exec(['nm', '-u', exe])
		assert symbols.exit_code == 0, symbols.output
		// On Mach-O, libc symbols have a leading underscore. Some ELF tools
		// also append a version to an imported symbol.
		assert !symbols.output.contains('setjmp'), symbols.output
		assert !symbols.output.contains('longjmp'), symbols.output
	}
}
