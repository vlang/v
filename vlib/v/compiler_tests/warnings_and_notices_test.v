module main

import os

// Programs whose unused private declarations a check has to report as a build
// does. Some are only told apart by markused: an exported function, or one
// marked `@[markused]`, is used although no V code names it; a function passed
// as a value is used when the code passing it is, and a function called only
// by an unused one is not reported.
// Pair the cases with unused declarations and keep the notice-free cases together.
const build_parity_programs = {
	'mixed_and_dead_callback': "module main

const limit = 3

const used_limit = 4

fn helper() int {
	return used_limit
}

fn unused_caller() int {
	return only_from_unused()
}

fn only_from_unused() int {
	return 2
}

@[export: 'exported_helper']
fn exported_helper() int {
	return 5
}

@[markused]
fn kept_helper() int {
	return 6
}

pub fn public_helper() int {
	return 7
}

type Visit = fn (name string) string

fn shout(name string) string {
	return name.to_upper()
}

fn register(visit Visit) {
	println(visit('a'))
}

fn unused_setup() {
	register(shout)
}

fn main() {
	println(helper())
	register(fn (name string) string {
		return name
	})
}
"
	'kept_and_live_callback':  "module main

@[export: 'exported_helper']
fn exported_helper() int {
	return 5
}

@[markused]
fn kept_helper() int {
	return 6
}

type Visit = fn (name string) string

fn shout(name string) string {
	return name.to_upper()
}

fn visit_all(names []string, visit Visit) []string {
	return names.map(visit(it))
}

fn main() {
	println('hi')
	println(visit_all(['a'], shout))
}
"
}

// write_program writes `source` as the main.v of a new directory and returns its path.
fn write_program(name string, source string) string {
	dir := os.join_path(os.vtmp_dir(), 'v_check_warnings_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	path := os.join_path(dir, 'main.v')
	os.write_file(path, source) or { panic(err) }
	return path
}

struct WarningCheck {
	name  string
	files map[string]string
mut:
	result ?os.Result
}

// Check each project on first use so either test in a pair can run alone.
fn (mut check WarningCheck) run() !os.Result {
	if result := check.result {
		return result
	}
	root := os.join_path(os.vtmp_dir(), 'v_check_warnings_${check.name}_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	for file, source in check.files {
		path := os.join_path(root, file)
		os.mkdir_all(os.dir(path))!
		os.write_file(path, source)!
	}
	result := os.exec([@VEXE, '-check', '-nocolor', '-message-limit', '-1', root])
	check.result = result
	return result
}

// check_and_build_notices returns the notices of a check and of a build of the same program.
fn check_and_build_notices(name string, source string) ([]string, []string) {
	path := write_program(name, source)
	defer {
		os.rmdir_all(os.dir(path)) or {}
	}
	// Compare all notices even when VFLAGS limits the number of diagnostics.
	args := [@VEXE, '-nocolor', '-message-limit', '-1']
	check_task := spawn os.exec([...args, '-check', path])
	exe := path.all_before_last('.v')
	build := os.exec([...args, '-nocache', '-gc', 'none', '-o', exe, path])
	check := check_task.wait()
	assert check.exit_code == 0, check.output
	assert build.exit_code == 0, build.output
	return notice_lines(check.output), notice_lines(build.output)
}

// check_library_output checks `source` as the only file of a module that no
// program imports, the way an editor checks it: on its own, as a library.
fn check_library_output(name string, source string) os.Result {
	dir := os.join_path(os.vtmp_dir(), 'v_check_warnings_${name}_${os.getpid()}', name)
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(os.dir(dir)) or {}
	}
	os.write_file(os.join_path(dir, '${name}.v'), source) or { panic(err) }
	return os.exec([@VEXE, '-shared', '-check', '-nocolor', dir])
}

fn notice_lines(output string) []string {
	mut lines := output.split_into_lines().filter(it.contains(': notice: '))
	lines.sort()
	return lines
}

const clean_warning_check = &WarningCheck{
	name:  'clean'
	files: {
		'main.v':            'module main

const limit = 3

fn helper() int {
	return 1
}

fn main() {
	unused := 1
	println(2)
	print_peer()
}
'
		'v.mod':             'Module { name: "notice_probe" }'
		'support/support.v': 'module support

pub fn echo(probe_threshold int) int {
	return probe_threshold
}
'
		'constants.v':       'module main

import support

const probe_threshold = 1
const used_in_peer = 2

fn print_peer() {
	println(support.echo(read_peer()))
}
'
		'peer.v':            'module main

fn read_peer() int {
	return used_in_peer
}
'
	}
}

// An editor needs warnings and unused-declaration notices from error-free programs too.
fn test_check_reports_warnings_and_notices_without_errors() ! {
	mut check := clean_warning_check
	res := check.run()!
	assert res.exit_code == 0, res.output
	assert res.output.contains('warning: unused variable: `unused`'), res.output
	assert res.output.contains('notice: unused constant: `limit`'), res.output
	assert res.output.contains('notice: unused function: `helper`'), res.output
}

fn test_check_counts_private_constant_references_in_the_declaring_module_only() ! {
	mut check := clean_warning_check
	res := check.run()!
	assert res.exit_code == 0, res.output
	assert res.output.contains('notice: unused constant: `probe_threshold`'), res.output
	assert !res.output.contains('notice: unused constant: `used_in_peer`'), res.output
}

const failing_warning_check = &WarningCheck{
	name:  'failing'
	files: {
		'main.v':  'module main\n\nfn main() {\n\tcheck_infix()\n\tcheck_calls()\n}\n'
		'infix.v': "module main

fn check_infix() {
	unused := 1
	bad := 'a' + 1
	println(bad)
}
"
		'calls.v': 'module main

const limit = 3

fn helper() int {
	return 1
}

fn called_badly(x int) int {
	return x
}

fn passed_to_unknown() {}

fn check_calls() {
	y := called_badly(1, 2)
	println(y)
	println(missing(passed_to_unknown))
}
'
	}
}

fn check_failing_warnings(name string) !os.Result {
	mut check := failing_warning_check
	// With only the first error visible, each case needs its own check.
	if os.getenv('VFLAGS').contains('-Wfatal-errors') {
		source := check.files['${name}.v']
		path := write_program(name, source + '\nfn main() { check_${name}() }\n')
		defer { os.rmdir_all(os.dir(path)) or {} }
		return os.exec([@VEXE, '-check', '-nocolor', '-message-limit', '-1', path])
	}
	return check.run()
}

fn test_check_prints_warnings_next_to_errors() ! {
	res := check_failing_warnings('infix')!
	assert res.exit_code == 1, res.output
	assert res.output.contains('warning: unused variable: `unused`'), res.output
	assert res.output.contains('error: infix expr'), res.output
}

fn test_check_reports_the_unused_declarations_a_build_reports() {
	for name, source in build_parity_programs {
		check, build := check_and_build_notices(name, source)
		assert check == build, '${name}:\ncheck: ${check}\nbuild: ${build}'
	}
}

// An editor shows the diagnostics of a program while its errors are being
// fixed, the unused declarations among them. With errors, only what nothing
// names is reported: a call the checker could not resolve still names its
// function, which may be used after all.
fn test_check_reports_unused_private_declarations_next_to_errors() ! {
	res := check_failing_warnings('calls')!
	assert res.exit_code == 1, res.output
	assert res.output.contains('error: expected 1 argument, but got 2'), res.output
	assert res.output.contains('notice: unused constant: `limit`'), res.output
	assert res.output.contains('notice: unused function: `helper`'), res.output
	assert !res.output.contains('`called_badly`'), res.output
	assert !res.output.contains('unused function: `passed_to_unknown`'), res.output
}

const library_with_unused = "module lib

pub const shared_limit = 1

const limit = 3

const used_limit = 4

pub fn api() int {
	return used_limit + helper()
}

fn helper() int {
	return 1
}

fn orphan() int {
	return 2
}

@[export: 'lib_exported']
fn exported() int {
	return 5
}

@[markused]
fn kept() int {
	return 6
}

pub fn unused_api() {}
"

// A module that no program imports is checked on its own, as a library. Its
// public declarations are what other programs use, and what a private one serves
// cannot be told without a program: the private ones that nothing names are
// reported, and one exported to C or kept with `@[markused]` is used.
fn test_check_reports_the_unused_private_declarations_of_a_library() {
	res := check_library_output('lib', library_with_unused)
	assert res.exit_code == 0, res.output
	assert notice_lines(res.output).len == 2, res.output
	assert res.output.contains('notice: unused constant: `limit`'), res.output
	assert res.output.contains('notice: unused function: `orphan`'), res.output
}

// With errors too, as an editor shows them while they are being fixed.
fn test_check_reports_the_unused_private_declarations_of_a_library_with_errors() {
	res := check_library_output('lib', library_with_unused + "\nfn broken() int {\n\treturn 'a'\n}\n\npub fn calls_broken() int {\n\treturn broken()\n}\n")
	assert res.exit_code == 1, res.output
	assert res.output.contains('error:'), res.output
	assert res.output.contains('notice: unused constant: `limit`'), res.output
	assert res.output.contains('notice: unused function: `orphan`'), res.output
	assert !res.output.contains('`shared_limit`'), res.output
	assert !res.output.contains('`exported`'), res.output
}

fn test_compile_notices_survive_generic_instantiation_and_production_builds() ! {
	root := os.join_path(os.vtmp_dir(), 'compile_notice_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'helper'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "notice_import" }')!
	os.write_file(os.join_path(root, 'helper', 'helper.v'), 'module helper
$compile_notice("imported module notice")
pub const value = 1
pub fn unused() {
	$compile_notice("imported function notice")
}
')!
	input := os.join_path(root, 'main.v')
	os.write_file(input, 'module main

import helper

$compile_notice("module notice")

fn unused[T](value T) T {
	$compile_notice("unused generic")
	return value
}

fn selected[T](value T) T {
	$compile_notice("generic always")
	$if T is int {
		$compile_notice("generic int")
	} $else $if T is string {
		$compile_notice("generic string")
	} $else {
		$compile_notice("unused generic branch")
	}
	return value
}

fn main() {
	$compile_notice("plain notice")
	$if notice_inactive ? {
		$compile_notice("unused define")
	}
	assert selected[int](1) == 1
	assert selected[int](2) == 2
	assert selected[string]("text") == "text"
	// Use the imported module without calling any of its functions.
	assert helper.value == 1
	println("notice program ran")
}
')!
	for production in [false, true] {
		mut args := [@VEXE, '-b', 'c', '-nocache']
		$if !windows {
			args << ['-cc', 'clang']
		}
		if production {
			$if windows {
				// VFLAGS may select TCC, which does not support production builds.
				args << ['-cc', 'gcc']
			}
			args << '-prod'
		}
		args << ['run', input]
		result := os.exec(args)
		assert result.exit_code == 0, result.output
		assert result.output.contains('notice program ran'), result.output
		for message in ['module notice', 'plain notice', 'generic always', 'generic int',
			'generic string', 'imported module notice'] {
			assert result.output.count('notice: ${message}') == 1, result.output
		}
		for message in ['unused generic', 'unused generic branch', 'unused define'] {
			assert !result.output.contains('notice: ${message}'), result.output
		}
	}
	formatted := os.exec([@VEXE, '-no-prod-options', 'fmt', '-w', input])
	assert formatted.exit_code == 0, formatted.output
	assert os.read_file(input)!.contains('$compile_notice(')
}

fn test_compile_notice_rejects_nonliteral_messages() ! {
	root := os.join_path(os.vtmp_dir(), 'compile_notice_invalid_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	input := os.join_path(root, 'main.v')
	messages := ['42', 'message', r'"value ${message}"']
	header := 'module main\nfn main() {\n message := "runtime"\n'
	calls := messages.map(' $compile_notice(${it})').join('\n')
	os.write_file(input, header + calls + '\n}\n')!
	result := os.exec([@VEXE, '-b', 'c', '-nocolor', '-check', input])
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines()
	first_call_line := header.count('\n') + 1
	for i, message in messages {
		location := '${os.file_name(input)}:${first_call_line + i}:'
		assert diagnostics.any(it.contains(location)
			&& it.ends_with('error: `$compile_notice` expects a string literal')), '${message}: ${result.output}'
	}
}

// A `$if test` helper that only a sibling test file calls is not unused in a
// build that compiles just one of the module's test files, or each test file
// on its own: the omitted test file names it. A helper no test file names is
// still reported. See #34193.
fn test_unused_notice_for_if_test_helper_in_partial_test_build() {
	dir := os.join_path(os.vtmp_dir(), 'v_check_warnings_partial_test_${os.getpid()}')
	pkg := os.join_path(dir, 'pkg')
	os.mkdir_all(pkg) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	os.write_file(os.join_path(pkg, 'helper.v'), 'module main

$if test {
	fn fixture_value() int {
		return 42
	}

	fn never_used() int {
		return 7
	}
}

fn main() {}
') or { panic(err) }
	os.write_file(os.join_path(pkg, 'a_test.v'), 'module main

fn test_a() {
	assert true
}
') or { panic(err) }
	os.write_file(os.join_path(pkg, 'b_test.v'), 'module main

fn test_b() {
	assert fixture_value() == 42
}
') or { panic(err) }

	test_cmd := [@VEXE, '-no-prod-options', '-nocolor', 'test']
	// One test file of the module: `fixture_value` is named only by the
	// omitted `b_test.v`, so no notice for it; `never_used` is named nowhere.
	single := os.exec([...test_cmd, os.join_path(pkg, 'a_test.v')])
	assert single.exit_code == 0, single.output
	assert !single.output.contains('unused function: `fixture_value`'), single.output
	assert single.output.contains('unused function: `never_used`'), single.output

	// Every test file on its own: the same, per file.
	os.setenv('VTEST_NO_BATCH', '1', true)
	unbatched := os.exec([...test_cmd, pkg])
	os.unsetenv('VTEST_NO_BATCH')
	assert unbatched.exit_code == 0, unbatched.output
	assert !unbatched.output.contains('unused function: `fixture_value`'), unbatched.output
	assert unbatched.output.contains('unused function: `never_used`'), unbatched.output

	// All test files in one build: both helpers are judged with every caller
	// present, so `never_used` is still reported and `fixture_value` is used.
	batched := os.exec([...test_cmd, pkg])
	assert batched.exit_code == 0, batched.output
	assert !batched.output.contains('unused function: `fixture_value`'), batched.output
	assert batched.output.contains('unused function: `never_used`'), batched.output
}
