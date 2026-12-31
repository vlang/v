import os
import rand

fn test_mcp_rename_rejects_keywords() {
	dir := os.join_path(os.vtmp_dir(), 'mcp_keyword_' + rand.uuid_v4())
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'a.v')
	source := 'module main\nfn greet() {}\n'
	os.write_file(path, source)!
	for keyword in ['match', 'fn'] {
		args := '{"name":"greet","new_name":"${keyword}","dry_run":false}'
		mut process := os.new_process(@VEXE)
		process.set_args(['-no-prod-options', 'mcp', 'call', '--tool', 'v_rename_symbol', '--json',
			args, '--stdio', '--', @VEXE, '-no-prod-options', 'mcp', 'serve'])
		process.set_work_folder(dir)
		process.set_redirect_stdio()
		process.run()
		output := process.stdout_slurp()
		errors := process.stderr_slurp()
		process.wait()
		process.close()
		assert process.code == 0, errors
		assert output.contains('not a valid V identifier'), output
	}
	assert os.read_file(path)! == source
}
