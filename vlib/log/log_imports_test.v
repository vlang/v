import os

// A program that only uses the plain `log` functions must not pull in the
// structured logging submodule `log.slog` and its `context`/`rand` imports.
fn test_plain_log_does_not_link_context_or_rand() {
	dir := os.join_path(os.vtmp_dir(), 'log_imports_test_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	src := os.join_path(dir, 'plain_log.v')
	os.write_file(src, "import log\n\nfn main() {\n\tlog.info('x')\n}\n")!
	cfile := os.join_path(dir, 'plain_log.c')
	res := os.exec([@VEXE, '-o', cfile, src])
	assert res.exit_code == 0, res.output
	c := os.read_file(cfile)!
	assert c.contains('log__')
	assert !c.contains('context__')
	assert !c.contains('rand__')
	assert !c.contains('slog__')
}
