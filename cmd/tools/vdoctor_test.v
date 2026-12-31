import os

const doctor_fixture_dir = os.join_path(os.vtmp_dir(), 'vdoctor_fixture_${os.getpid()}')
const doctor_git_name = 'git' + $if windows { '.exe' } $else { '' }

fn testsuite_begin() {
	marker := os.getenv('DOCTOR_FETCH_TEST_MARKER')
	if marker != '' && os.file_name(os.executable()) == doctor_git_name {
		args := os.args[1..]
		if args == ['rev-parse', '--is-inside-work-tree'] {
			println('true')
		} else if args == ['-C', '.', 'describe', '--abbrev=8', '--dirty', '--always', '--tags'] {
			println('fixture')
		} else if 'fetch' in args {
			if args != ['-C', '.', 'fetch', 'V_REPO'] {
				eprintln('Unexpected Git fetch arguments: ${args}')
				exit(1)
			}
			os.write_file(marker, 'fetched') or { panic(err) }
		}
		exit(0)
	}
	os.rmdir_all(doctor_fixture_dir) or {}
}

fn testsuite_end() {
	os.rmdir_all(doctor_fixture_dir) or {}
}

// Build the doctor and its test entry point together so each case can call the
// same internal functions in a fresh process.
fn run_doctor_case(name string) ! {
	tool := os.join_path(doctor_fixture_dir, 'doctor_fixture' + $if windows { '.exe' } $else { '' })
	if !os.is_file(tool) {
		os.mkdir_all(doctor_fixture_dir)!
		source := os.read_file(os.join_path(@VMODROOT, 'cmd', 'tools', 'vdoctor.v'))!
		assert source.count('fn main() {') == 1
		path := os.join_path(doctor_fixture_dir, 'doctor_fixture.v')
		os.write_file(path, source.replace('fn main() {', 'fn doctor_main() {') +
			doctor_fixture_main + doctor_command_output_case + doctor_vlib_report_case +
			doctor_fetch_case + doctor_environment_case)!
		build := os.exec([@VEXE, '-o', tool, path])
		if build.exit_code != 0 {
			os.rm(tool) or {}
			return error(build.output)
		}
	}
	result := os.exec([tool, name])
	assert result.exit_code == 0, result.output
}

const doctor_fixture_main = '
fn main() {
	match os.args[1] {
  "-NoProfile" {
   assert os.args[2] == "-NonInteractive"
   assert os.args[3] == "-Command"
   if os.args[4].contains("Win32_Processor") { println("Sample CPU") }
   else if os.args[4].contains("Win32_OperatingSystem") { println("Windows 11 26100 64-bit") }
   else { exit(2) }
  }
		"success" {
			println("test tool version")
			println("second line")
		}
		"failure" {
			println("test tool failure")
			exit(2)
		}
		"command_output" { check_doctor_command_output() }
		"vlib_report" { check_doctor_vlib_report() }
		"fetch" { check_doctor_fetch()! }
		"linux_name" { check_doctor_linux_name()! }
		"non_ascii" { check_doctor_non_ascii()! }
		else { panic("unknown doctor fixture case") }
	}
}
'

const doctor_command_output_case = '
fn check_doctor_command_output() {
	for code in [2, 3] {
		missing := os.Result{
			exit_code: code
			output: "exec failed (CreateProcess) with code " + code.str() + ": localized missing file or path message"
		}
		assert doctor_command_is_unavailable(missing, "windows")
		assert !doctor_command_is_unavailable(missing, "linux")
		assert !doctor_command_is_unavailable(os.Result{exit_code: code, output: "tool failure"}, "windows")
		assert !doctor_command_is_unavailable(os.Result{exit_code: code, output: "exec failed (CreatePipe): failure"}, "windows")
	}
	assert !doctor_command_is_unavailable(os.Result{exit_code: 5, output: "exec failed (CreateProcess) with code 5: access denied"}, "windows")
	assert doctor_command_is_unavailable(os.Result{exit_code: -1}, "linux")
	assert doctor_command_is_unavailable(os.Result{exit_code: 127}, "linux")
	assert doctor_command_is_unavailable(os.Result{exit_code: 1}, "windows")
	mut app := App{}
	missing_wmic := os.join_path(os.dir(os.executable()), "missing-wmic.exe")
 assert app.windows_info(missing_wmic, os.executable(), "cpu") == "Sample CPU"
 assert app.windows_info(missing_wmic, os.executable(), "os") == "Windows 11 26100 64-bit"
 assert app.cmd(command: [os.join_path(os.dir(os.executable()), "missing-doctor-test-tool.exe")]) == "N/A"
	assert app.cmd(command: [os.executable(), "success"]) == "test tool version"
	assert app.cmd(command: [os.executable(), "success"], line: 1) == "second line"
	assert app.cmd(command: [os.executable(), "success"], line: -1).replace("\\r\\n", "\\n") == "test tool version\\nsecond line\\n"
	assert app.cmd(command: [os.executable(), "failure"]).replace("\\r\\n", "\\n") == "Error: test tool failure\\n"
}
'

fn test_vdoctor_reports_unavailable_commands_without_hiding_tool_failures() {
	run_doctor_case('command_output')!
}

const doctor_vlib_report_case = '
fn check_doctor_vlib_report() {
	// The root that the compiler resolved for this program, holds the modules it is made of.
	assert os.is_dir(os.join_path(compiled_vroot, "vlib", "builtin"))

	assert diagnose_vlib_commit("9e70451", "9e70451") == "OK, value: 9e70451"
	assert diagnose_vlib_commit("9e70451", "cd7a898") == "MISMATCH: V was built from commit 9e70451, but this vlib is at commit cd7a898"
	assert diagnose_vlib_commit("", "cd7a898") == "N/A"
	assert diagnose_vlib_commit("9e70451", "") == "N/A"

	root := os.dir(os.executable())
	checkout := os.join_path(root, "checkout")
	os.mkdir_all(os.join_path(checkout, ".git")) or { panic(err) }
	os.mkdir_all(os.join_path(checkout, "vlib")) or { panic(err) }
	os.write_file(os.join_path(checkout, ".git", "HEAD"), "cd7a89860f0123456789abcdef0123456789abcd") or { panic(err) }
	elsewhere := os.join_path(root, "elsewhere")
	os.mkdir_all(elsewhere) or { panic(err) }
	checkout_vlib := os.join_path(checkout, "vlib")

	assert diagnose_vlib_dir(checkout, checkout) == "OK"
	assert diagnose_vlib_dir(os.join_path(checkout_vlib, ".."), checkout + os.path_separator) == "OK"
	assert diagnose_vlib_dir(checkout, elsewhere) == "NOT in the folder of the V executable"

	// A compiler in its own checkout, built from the commit that the checkout is at.
	// Uncommitted changes there do not make it a different commit.
	os.write_file(os.join_path(checkout_vlib, "uncommitted.v"), "module main") or { panic(err) }
	mut in_sync := App{}
	in_sync.report_vlib("V", checkout, checkout, "cd7a898")
	assert in_sync.report_lines.len == 2
	assert in_sync.report_lines[0].starts_with("|V vlib dir "), in_sync.report_lines[0]
	assert in_sync.report_lines[0].contains("OK"), in_sync.report_lines[0]
	assert in_sync.report_lines[0].contains(checkout_vlib), in_sync.report_lines[0]
	assert in_sync.report_lines[1].starts_with("|V vlib commit "), in_sync.report_lines[1]
	assert in_sync.report_lines[1].contains("OK, value: cd7a898"), in_sync.report_lines[1]

	// The same compiler, after its checkout moved to another commit without a rebuild,
	// or an executable that was copied into another checkout.
	mut other_commit := App{}
	other_commit.report_vlib("V", checkout, checkout, "9e70451")
	assert other_commit.report_lines[0].contains("OK"), other_commit.report_lines[0]
	assert other_commit.report_lines[1].contains("MISMATCH: V was built from commit 9e70451, but this vlib is at commit cd7a898"), other_commit.report_lines[1]

	// An executable that was copied out of its checkout keeps using the vlib there.
	mut copied := App{}
	copied.report_vlib("V", elsewhere, checkout, "cd7a898")
	assert copied.report_lines[0].contains("NOT in the folder of the V executable"), copied.report_lines[0]
	assert copied.report_lines[0].contains(checkout_vlib), copied.report_lines[0]
	assert copied.report_lines[1].contains("OK, value: cd7a898"), copied.report_lines[1]

	// Without a Git checkout, there is no commit to compare with.
	mut no_git := App{}
	no_git.report_vlib("V", elsewhere, elsewhere, "cd7a898")
	assert no_git.report_lines[0].contains("OK"), no_git.report_lines[0]
	assert no_git.report_lines[1].contains("N/A"), no_git.report_lines[1]

	// A working folder inside another V checkout: the sources there use the vlib of it.
	nested := os.join_path(checkout_vlib, "builtin", "linux_bare")
	os.mkdir_all(nested) or { panic(err) }
	assert is_same_dir(vroot_of(nested), checkout)
	assert is_same_dir(vroot_of(checkout), checkout)
	assert !is_same_dir(vroot_of(elsewhere), checkout)
	mut other_checkout := App{}
	other_checkout.report_vlib("cwd", elsewhere, vroot_of(nested), "9e70451")
	assert other_checkout.report_lines[0].starts_with("|cwd vlib dir "), other_checkout.report_lines[0]
	assert other_checkout.report_lines[0].contains("NOT in the folder of the V executable"), other_checkout.report_lines[0]
	assert other_checkout.report_lines[1].starts_with("|cwd vlib commit "), other_checkout.report_lines[1]
	assert other_checkout.report_lines[1].contains("MISMATCH: V was built from commit 9e70451, but this vlib is at commit cd7a898"), other_checkout.report_lines[1]
}
'

fn test_vdoctor_reports_a_vlib_that_does_not_match_the_compiler() {
	run_doctor_case('vlib_report')!
}

const doctor_fetch_case = '
fn check_doctor_fetch() ! {
	// Use the same unoptimized timeout tool for the warmup and the nested fetch.
	flags := os.getenv("VFLAGS")
	if "-no-prod-options" !in flags.fields() {
		os.setenv("VFLAGS", (flags + " -no-prod-options").trim_space(), true)
	}
	// Build/cache the real timeout tool before putting the git fixture on PATH.
	warmup := os.exec([@VEXE, "timeout", "5.1", "--", @VEXE, "version"])
	assert warmup.exit_code == 0, warmup.output
	root := os.getenv("DOCTOR_FETCH_TEST_DIR")
	delimiter := \$if windows { ";" } \$else { ":" }
	os.setenv("PATH", root + delimiter + os.getenv("PATH"), true)
	mut app := App{vexe: @VEXE}
	assert app.git_info() == "fixture"
	assert os.read_file(os.getenv("DOCTOR_FETCH_TEST_MARKER"))! == "fetched"
}
'

fn test_doctor_fetch_reaches_git_through_timeout() {
	root := os.join_path(os.vtmp_dir(), 'doctor_fetch_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.cp(os.executable(), os.join_path(root, doctor_git_name))!
	marker := os.join_path(root, 'fetch.marker')
	os.setenv('DOCTOR_FETCH_TEST_MARKER', marker, true)
	os.setenv('DOCTOR_FETCH_TEST_DIR', root, true)
	defer {
		os.unsetenv('DOCTOR_FETCH_TEST_MARKER')
		os.unsetenv('DOCTOR_FETCH_TEST_DIR')
	}
	run_doctor_case('fetch')!
}

const doctor_environment_case = '
fn check_doctor_linux_name() ! {
	release := os.join_path(os.dir(os.executable()), "os-release")
	os.write_file(release, "NAME=Fixture\\nPRETTY_NAME=\\\"Fixture Linux 1.0\\\"\\n")!
	mut app := App{}
	assert app.get_linux_os_name(release) == "Fixture Linux 1.0"
}

fn check_doctor_non_ascii() ! {
	os.chdir(os.dir(os.executable()))!
	os.mkdir_all("ascii")!
	os.mkdir_all("jörg-é")!
	assert diagnose_dir("ascii") == "OK"
	assert diagnose_dir("jörg-é").contains("contains these non ASCII characters")
}
'

fn test_doctor_linux_name_uses_os_release() {
	run_doctor_case('linux_name')!
}

fn test_doctor_reports_non_ascii_latin_paths() {
	run_doctor_case('non_ascii')!
}
