import os
import v.cmdexec

const root = os.join_path(os.vtmp_dir(), 'where_paths_${os.getpid()}')
const tool = os.join_path(root, $if windows { 'vwhere.exe' } $else { 'vwhere' })
const project = os.join_path(root, 'project')

fn testsuite_begin() {
	os.mkdir_all(project) or { panic(err) }
	// Give the tool a small vlib next to its VEXE so a default search stays local.
	module_dir := os.join_path(root, 'vlib', 'net', 'http')
	os.mkdir_all(module_dir) or { panic(err) }
	os.write_file(os.join_path(module_dir, 'http.v'), 'module http\npub fn get() {}\n') or { panic(err) }
	build := os.exec([@VEXE, '-o', tool, os.join_path(@VEXEROOT, 'cmd', 'tools', 'vwhere')])
	assert build.exit_code == 0, build.output
}

fn testsuite_end() {
	os.rmdir_all(root) or {}
}

fn where_get(options ...string) os.Result {
	return cmdexec.run_in_merged_with_env(tool, ['where', 'fn', 'get', ...options], project, {
		'VEXE':     tool
		'VMODULES': os.join_path(root, 'missing') + os.path_delimiter + os.join_path(root, 'also_missing')
	})
}

fn test_where_default_skips_absent_module_directories() {
	result := where_get()
	assert result.exit_code == 0 && result.output.contains('http.v'), result.output
}

fn test_where_mod_resolves_dotted_names() {
	result := where_get('-mod', 'net.http')
	assert result.exit_code == 0 && result.output.contains('http.v'), result.output
}

fn test_where_dir_recurses_unless_combined_with_mod() {
	dir := os.join_path(root, 'vlib')
	recursive := where_get('-dir', dir)
	assert recursive.exit_code == 0 && recursive.output.contains('http.v'), recursive.output
	combined := where_get('-dir', dir, '-mod', 'main')
	assert combined.exit_code == 0 && !combined.output.contains('http.v'), combined.output
}
