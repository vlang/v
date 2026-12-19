import os

// panic_probe_exit_code compiles a panicking program with the given extra
// flags, runs it, and asserts that it exits with code 1. A crash while the
// backtrace is printed must not override the panic's exit code (see issue
// #31422); both the debug (`panic_debug`) and the production (ordinary
// `panic`) dispatch paths have to keep it.
fn panic_probe_exit_code(extra_flags []string) ! {
	label := if extra_flags.len == 0 { 'debug' } else { extra_flags.join(' ') }
	dir := os.join_path(os.vtmp_dir(), 'v_panic_exit_${os.getpid()}_${label.replace(' ', '_')}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	src := os.join_path(dir, 'panic_probe.v')
	os.write_file(src, "fn main() {\n\tpanic('boom')\n}\n")!
	mut bin := os.join_path(dir, 'panic_probe')
	$if windows {
		bin += '.exe'
	}
	mut build := [@VEXE, '-o', bin, src]
	build << extra_flags
	compiled := os.exec(build)
	assert compiled.exit_code == 0, '${label} build failed:\n${compiled.output}'
	result := os.exec([bin])
	assert result.exit_code == 1, '${label} panic must exit with code 1, got ${result.exit_code}:\n${result.output}'
	assert result.output.contains('boom'), '${label} panic must print its message:\n${result.output}'
}

fn test_panic_debug_dispatch_keeps_exit_code_1() ! {
	// A plain user program reports its position through `panic_debug`.
	panic_probe_exit_code([])!
}

fn test_panic_production_dispatch_keeps_exit_code_1() ! {
	// `-prod` binaries keep no source paths and use the ordinary `panic`.
	panic_probe_exit_code(['-prod'])!
}

// fault_probe_exit_code compiles `source` with the given extra flags, runs it, and
// returns its exit code and output. The probe faults while it marks a panic backtrace.
fn fault_probe_exit_code(name string, source string, extra_flags []string) !os.Result {
	label := '${name}_${extra_flags.join('_').replace('-', '')}'
	dir := os.join_path(os.vtmp_dir(), 'v_panic_fault_${os.getpid()}_${label}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	src := os.join_path(dir, '${name}.v')
	os.write_file(src, source)!
	mut bin := os.join_path(dir, name)
	$if windows {
		bin += '.exe'
	}
	mut build := [@VEXE, '-enable-globals', '-o', bin]
	build << extra_flags
	build << src
	compiled := os.exec(build)
	assert compiled.exit_code == 0, '${label} build failed:\n${compiled.output}'
	return os.exec([bin])
}

const fault_after_c_mark = "fn C.v_segfault_set_printing_backtrace(active i32)

fn main() {
	println('before')
	C.v_segfault_set_printing_backtrace(1)
	unsafe {
		mut p := &int(nil)
		*p = 1
	}
	println('not reached')
}
"

const fault_after_v_mark = "fn main() {
	println('before')
	g_printing_backtrace = true
	unsafe {
		mut p := &int(nil)
		*p = 1
	}
	println('not reached')
}
"

// A fault while panic() prints its backtrace must exit with 1, even when a handler
// that was installed earlier (TCC's `-bt` runtime on Linux) would exit with 255:
// V's Unix signal handler checks the mark before it forwards the fault (issue #31422).
fn test_fault_while_printing_backtrace_exits_with_1_unix() ! {
	$if windows {
		return
	}
	mut flag_sets := [][]string{}
	flag_sets << []string{}
	if os.exists(os.join_path(@VEXEROOT, 'thirdparty', 'tcc')) {
		flag_sets << ['-cc', 'tcc']
	}
	for flags in flag_sets {
		result := fault_probe_exit_code('c_mark', fault_after_c_mark, flags)!
		assert result.exit_code == 1, '${flags}: got ${result.exit_code}:\n${result.output}'
		assert result.output.contains('before'), result.output
		assert !result.output.contains('not reached'), result.output
	}
}

// Without an earlier handler, V's fallback handler also keeps the panic's exit code.
fn test_fault_while_printing_backtrace_fallback_exits_with_1() ! {
	$if windows || linux {
		// Windows reports faults elsewhere; Linux TinyCC builds forward to the `-bt` runtime.
		return
	}
	result := fault_probe_exit_code('v_mark', fault_after_v_mark, [])!
	assert result.exit_code == 1, 'got ${result.exit_code}:\n${result.output}'
	assert !result.output.contains('not reached'), result.output
}
