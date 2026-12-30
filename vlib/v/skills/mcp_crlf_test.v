import os
import rand

fn test_mcp_preserves_line_endings() {
	dir := os.join_path(os.vtmp_dir(), 'mcp_crlf_' + rand.uuid_v4())
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'a.v')
	os.write_file(path, 'one\r\ntwo\r\nthree')!
	insert := call_edit_tool(dir, 'v_edit_replace', r'{"path":"a.v","start_line":2,"expected_old":"","new_text":"new"}')!
	assert insert.contains('bytes_written'), insert
	stale := call_edit_tool(dir, 'v_edit_replace', r'{"path":"a.v","start_line":3,"expected_old":"two\n","new_text":"bad"}')!
	assert stale.contains('does not match'), stale
	assert os.read_file(path)! == 'one\r\nnew\r\ntwo\r\nthree'
	replace := call_edit_tool(dir, 'v_edit_replace', r'{"path":"a.v","start_line":3,"expected_old":"two\r\n","new_text":"TWO"}')!
	assert replace.contains('bytes_written'), replace
	assert os.read_file(path)! == 'one\r\nnew\r\nTWO\r\nthree'
	os.write_file(path, 'module main\r\nfn greet() {}')!
	rename := call_edit_tool(dir, 'v_rename_symbol', r'{"name":"greet","new_name":"welcome","dry_run":false}')!
	assert os.read_file(path)! == 'module main\r\nfn welcome() {}', rename
}

fn call_edit_tool(dir string, tool string, args string) !string {
	mut process := os.new_process(@VEXE)
	process.set_args(['-no-prod-options', 'mcp', 'call', '--tool', tool, '--json', args, '--stdio',
		'--', @VEXE, '-no-prod-options', 'mcp', 'serve'])
	process.set_work_folder(dir)
	process.set_redirect_stdio()
	process.run()
	output := process.stdout_slurp()
	errors := process.stderr_slurp()
	process.wait()
	process.close()
	assert process.code == 0, errors
	return output
}
