module builtin

import os

// Regression coverage for bench/soak_gc_matrix.v, which shells out to a child
// VEXE and therefore cannot live in bench/ (every file there is its own
// `module main` program, so `v test` cannot compile the directory).
//
// The matrix driver once reported success when every mode failed to build: the
// failed builds only marked their modes unbuilt, and the exit status depended
// solely on execution failures, so `0 PASS, 0 FAIL ... over 0 cases` exited
// successfully. Pointing VEXE at a compiler that always fails must exit
// nonzero and name every unbuilt mode.
//
// The ASan arm is opt-in and must never claim UNIMPLEMENTED: a compiler that
// cannot link -fsanitize=address makes it BLOCKED with the compiler's own
// error, a working one makes it build and run, and a sanitizer report is FAIL
// even when the process still exits 0.
//
// Note: the driver is compiled to a binary and run directly, because
// `v run` overrides VEXE with its own compiler path.

// Stub is a stand-in executable plus the argument log it appends to.
struct Stub {
	bin string
	log string
}

// command_stub builds a stand-in executable that logs its arguments and exits
// with `exit_code`, optionally printing `message` first. It stands in for VEXE
// (always failing) and for a C compiler in the ASan probe (0 = ASan works,
// nonzero = no ASan runtime).
fn command_stub(dir string, name string, exit_code int, message string) !Stub {
	src := os.join_path(dir, '${name}.v')
	mut bin := os.join_path(dir, name)
	$if windows {
		bin += '.exe'
	}
	mut lines := [
		'import os',
		'',
		'fn main() {',
		'  log := os.join_path(os.dir(os.executable()), "${name}_args.txt")',
		'  mut f := os.open_file(log, "a") or { panic(err) }',
		'  f.write_string(os.args[1..].join(" ") + "\\n") or {}',
		'  f.close()',
	]
	if message != '' {
		lines << "  eprintln('${message}')"
	}
	lines << '  exit(${exit_code})'
	lines << '}'
	os.write_file(src, lines.join('\n') + '\n')!
	r := os.exec([@VEXE, '-o', bin, src])
	assert r.exit_code == 0, r.output
	return Stub{
		bin: bin
		log: os.join_path(dir, '${name}_args.txt')
	}
}

fn failing_vexe_stub(dir string) !Stub {
	return command_stub(dir, 'failing_vexe', 1, '')
}

// fake_vexe_stub builds a stand-in V compiler: for a build it copies itself to
// the `-o` path (so the matrix has something to execute), and when that copy is
// run with --scenario it behaves like the soak target. SOAK_FAKE_ASAN_REPORT
// selects the target behavior: clean PASS, a sanitizer report with exit 0, or
// a platform BLOCKED.
fn fake_vexe_stub(dir string) !Stub {
	name := 'fake_vexe'
	src := os.join_path(dir, '${name}.v')
	mut bin := os.join_path(dir, name)
	$if windows {
		bin += '.exe'
	}
	lines := [
		'import os',
		'',
		'fn main() {',
		'  mut as_soak := false',
		'  for a in os.args {',
		"    if a == '--scenario' { as_soak = true }",
		'  }',
		'  if as_soak {',
		"    report := os.getenv('SOAK_FAKE_ASAN_REPORT')",
		"    println('SCENARIO scenario=fake')",
		"    if report == 'crash' {",
		"      eprintln('==1==ERROR: AddressSanitizer: heap-use-after-free on address 0x1')",
		"      println('PASS scenario=fake')",
		'      exit(0)',
		'    }',
		"    if report == 'blocked' {",
		"      println('BLOCKED scenario=fork reason=os.fork unsupported on Windows')",
		'      exit(0)',
		'    }',
		"    println('PASS scenario=fake')",
		'    exit(0)',
		'  }',
		'  mut out := ""',
		'  for i, a in os.args {',
		"    if a == '-o' && i + 1 < os.args.len { out = os.args[i + 1] }",
		'  }',
		'  if out == "" { exit(2) }',
		'  $if windows {',
		"    if !out.ends_with('.exe') { out += '.exe' }",
		'  }',
		'  os.copy_file(os.executable(), out) or { panic(err) }',
		'  log := os.join_path(os.dir(os.executable()), "${name}_args.txt")',
		'  mut f := os.open_file(log, "a") or { panic(err) }',
		'  f.write_string(os.args[1..].join(" ") + "\\n") or {}',
		'  f.close()',
		'}',
	]
	os.write_file(src, lines.join('\n') + '\n')!
	r := os.exec([@VEXE, '-o', bin, src])
	assert r.exit_code == 0, r.output
	return Stub{
		bin: bin
		log: os.join_path(dir, '${name}_args.txt')
	}
}

fn build_soak_matrix_driver(dir string) !string {
	src := os.join_path(@VMODROOT, 'bench', 'soak_gc_matrix.v')
	mut bin := os.join_path(dir, 'soak_gc_matrix')
	$if windows {
		bin += '.exe'
	}
	r := os.exec([@VEXE, '-o', bin, src])
	assert r.exit_code == 0, r.output
	return bin
}

fn run_soak_matrix_with_vexe(driver_bin string, stub_bin string, extra []string) os.Result {
	prev := os.getenv_opt('VEXE')
	os.setenv('VEXE', stub_bin, true)
	defer {
		if v := prev {
			os.setenv('VEXE', v, true)
		} else {
			os.unsetenv('VEXE')
		}
	}
	mut cmd := [driver_bin]
	cmd << extra
	return os.exec(cmd)
}

fn soak_matrix_work_dir(name string) !string {
	dir := os.join_path(os.vtmp_dir(), 'soak_matrix_${name}_${os.getpid()}')
	os.mkdir_all(dir)!
	return dir
}

fn test_soak_matrix_all_builds_failing_exits_nonzero() {
	dir := soak_matrix_work_dir('allfail')!
	defer {
		os.rmdir_all(dir) or {}
	}
	stub := failing_vexe_stub(dir)!
	driver := build_soak_matrix_driver(dir)!
	r := run_soak_matrix_with_vexe(driver, stub.bin, [])
	assert r.exit_code != 0, r.output
	assert r.output.contains('BUILD_FAIL'), r.output
	for mode in ['vgc', 'vgc+gt', 'vgc+par'] {
		assert r.output.contains(mode), r.output
	}
	assert r.output.contains('over 0 cases'), r.output
	assert r.output.contains('unbuilt modes: vgc, vgc+gt, vgc+par'), r.output
}

fn test_soak_matrix_asan_is_opt_in() {
	dir := soak_matrix_work_dir('asan_optin')!
	defer {
		os.rmdir_all(dir) or {}
	}
	stub := failing_vexe_stub(dir)!
	driver := build_soak_matrix_driver(dir)!
	r := run_soak_matrix_with_vexe(driver, stub.bin, [])
	assert !r.output.contains('asan\t'), r.output
	assert r.output.contains('pass --asan'), r.output
}

fn test_soak_matrix_asan_blocked_when_compiler_cannot_link_asan() {
	dir := soak_matrix_work_dir('asan_blocked')!
	defer {
		os.rmdir_all(dir) or {}
	}
	stub := failing_vexe_stub(dir)!
	cc := command_stub(dir, 'cc_no_asan', 1, 'ld: cannot find -lasan')!
	driver := build_soak_matrix_driver(dir)!
	r := run_soak_matrix_with_vexe(driver, stub.bin, ['--asan', '--asan-cc', cc.bin])
	assert r.exit_code != 0, r.output
	assert r.output.contains('asan\t-\t-\t-\t-\t-\tBLOCKED'), r.output
	assert r.output.contains('-fsanitize=address'), r.output
	assert r.output.contains('cannot find -lasan'), r.output
	assert !r.output.contains('UNIMPLEMENTED'), r.output
	// The probe is a real compile+link attempt, not a compiler-version guess.
	probe_log := os.read_file(cc.log)!
	assert probe_log.contains('-fsanitize=address'), probe_log
	assert probe_log.contains('-fno-omit-frame-pointer'), probe_log
}

fn test_soak_matrix_asan_arm_builds_when_compiler_supports_asan() {
	dir := soak_matrix_work_dir('asan_supported')!
	defer {
		os.rmdir_all(dir) or {}
	}
	stub := failing_vexe_stub(dir)!
	cc := command_stub(dir, 'cc_with_asan', 0, '')!
	driver := build_soak_matrix_driver(dir)!
	r := run_soak_matrix_with_vexe(driver, stub.bin, ['--asan', '--asan-cc', cc.bin])
	assert r.exit_code != 0, r.output
	assert r.output.contains('compiling asan...'), r.output
	assert r.output.contains('asan\t-\t-\t-\t-\t-\tBUILD_FAIL'), r.output
	assert r.output.contains('unbuilt modes: vgc, vgc+gt, vgc+par, asan'), r.output
	assert !r.output.contains('UNIMPLEMENTED'), r.output
	// The ASan build must carry the sanitizer in both compile and link flags.
	build_log := os.read_file(stub.log)!
	assert build_log.contains('-cc ${cc.bin}'), build_log
	assert build_log.contains('-cflags -fsanitize=address -fno-omit-frame-pointer'), build_log
	assert build_log.contains('-ldflags -fsanitize=address'), build_log
	// cl.exe is driven like MSVC: the sanitizer flag is /fsanitize=address.
	msvc := command_stub(dir, 'cl', 0, '')!
	r2 := run_soak_matrix_with_vexe(driver, stub.bin, ['--asan', '--asan-cc', msvc.bin])
	assert r2.exit_code != 0, r2.output
	assert r2.output.contains('compiling asan...'), r2.output
	probe_log := os.read_file(msvc.log)!
	assert probe_log.contains('/fsanitize=address'), probe_log
	msvc_build_log := os.read_file(stub.log)!
	assert msvc_build_log.contains('-cflags /fsanitize=address'), msvc_build_log
	assert msvc_build_log.contains('-ldflags /fsanitize=address'), msvc_build_log
}

fn test_soak_matrix_asan_arm_reports_real_toolchain_state() {
	dir := soak_matrix_work_dir('asan_host')!
	defer {
		os.rmdir_all(dir) or {}
	}
	stub := failing_vexe_stub(dir)!
	driver := build_soak_matrix_driver(dir)!
	r := run_soak_matrix_with_vexe(driver, stub.bin, ['--asan'])
	assert !r.output.contains('UNIMPLEMENTED'), r.output
	// Every summary mentions BLOCKED, including a successful probe.
	blocked_row := 'asan\t-\t-\t-\t-\t-\tBLOCKED\t'
	for line in r.output.split_into_lines() {
		if line.starts_with(blocked_row) {
			// Compilers can be missing or use different flag spellings.
			assert line[blocked_row.len..].trim_space() != '', r.output
			assert !r.output.contains('compiling asan...'), r.output
			return
		}
	}
	assert r.output.contains('asan\t-\t-\t-\t-\t-\tBUILD_FAIL'), r.output
}

fn test_soak_matrix_asan_classifies_pass_report_and_platform_skip() {
	dir := soak_matrix_work_dir('asan_classify')!
	defer {
		os.rmdir_all(dir) or {}
	}
	fake_v := fake_vexe_stub(dir)!
	cc := command_stub(dir, 'cc_with_asan', 0, '')!
	driver := build_soak_matrix_driver(dir)!
	extra := ['--asan', '--asan-cc', cc.bin]
	prev := os.getenv_opt('SOAK_FAKE_ASAN_REPORT')
	defer {
		if v := prev {
			os.setenv('SOAK_FAKE_ASAN_REPORT', v, true)
		} else {
			os.unsetenv('SOAK_FAKE_ASAN_REPORT')
		}
	}
	// A clean run passes, ASan arm included.
	os.setenv('SOAK_FAKE_ASAN_REPORT', '', true)
	clean := run_soak_matrix_with_vexe(driver, fake_v.bin, extra)
	assert clean.exit_code == 0, clean.output
	assert clean.output.contains('asan\ttree\t12\t2\t4\t42\tPASS'), clean.output
	// A sanitizer report fails the arm even though the process exits 0.
	os.setenv('SOAK_FAKE_ASAN_REPORT', 'crash', true)
	report := run_soak_matrix_with_vexe(driver, fake_v.bin, extra)
	assert report.exit_code != 0, report.output
	assert report.output.contains('asan\ttree\t12\t2\t4\t42\tFAIL'), report.output
	assert report.output.contains('AddressSanitizer'), report.output
	// A platform skip stays BLOCKED, not FAIL.
	os.setenv('SOAK_FAKE_ASAN_REPORT', 'blocked', true)
	blocked := run_soak_matrix_with_vexe(driver, fake_v.bin, extra)
	assert blocked.exit_code == 0, blocked.output
	assert blocked.output.contains('asan\tfork\t12\t1\t0\t42\tBLOCKED'), blocked.output
}
