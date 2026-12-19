import os

const vexe = @VEXE

// A `-stats` build that never ran the SSA optimizer has no optimizer fallbacks
// to report, so it must not print a `native fallbacks:` line after the
// program's own output.
fn test_c_backend_stats_run_prints_no_native_fallbacks() {
	dir := os.join_path(os.vtmp_dir(), 'native_fallbacks_stats_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	src := os.join_path(dir, 'hello.v')
	os.write_file(src, "println('hello')\n") or { panic(err) }
	res := os.exec([vexe, '-stats', 'run', src])
	assert res.exit_code == 0, res.output
	assert res.output.contains('hello')
	assert !res.output.contains('native fallbacks'), res.output
}
