import os
import rand

fn test_mcp_insert_blank_lines() {
	dir := os.join_path(os.vtmp_dir(), 'mcp_insert_' + rand.uuid_v4())
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'a.v')
	os.write_file(path, 'one\ntwo\n')!
	for args in [r'{"path":"a.v","start_line":2,"expected_old":"","new_text":"\n"}',
		r'{"path":"a.v","start_line":4,"expected_old":"","new_text":"// end\n\n"}'] {
		mut process := os.new_process(@VEXE)
		process.set_args(['-no-prod-options', 'mcp', 'call', '--tool', 'v_edit_replace', '--json',
			args, '--stdio', '--', @VEXE, '-no-prod-options', 'mcp', 'serve'])
		process.set_work_folder(dir)
		process.set_redirect_stdio()
		process.run()
		output := process.stdout_slurp()
		errors := process.stderr_slurp()
		process.wait()
		process.close()
		assert process.code == 0, errors
		assert output.contains('bytes_written'), output
	}
	assert os.read_file(path)! == 'one\n\ntwo\n// end\n\n'
}
