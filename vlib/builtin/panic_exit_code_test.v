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
