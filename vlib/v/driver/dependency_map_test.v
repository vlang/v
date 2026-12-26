module driver

import os
import v.cmdexec

fn test_make_escape_path_and_dependency_target() {
	assert v_make_escape_path('a b/c#d$e.v') == 'a\\ b/c\\#d$$e.v'
	assert v_dependency_map_target('C:/work/main.v') == 'main.o'
	assert v_dependency_map_target('C:/work/my.prog.v') == 'my.prog.o'
}

fn test_dependency_map_flag_forwarding() {
	assert v_driver_option_requires_value('-M')
	assert v_driver_option_consumes_value('-M')
	refreshed := v3_module_cache_refresh_args(['-M', 'deps.d', 'main.v'], 'cc',
		[]string{}, []string{})
	assert !refreshed.contains('-M'), refreshed.str()
	assert !refreshed.contains('deps.d'), refreshed.str()
	options := v_live_rebuild_options(['-M', 'deps.d', 'run', 'main.v', '--program-option'],
		'cc', []string{})
	assert !options.contains('-M'), options.str()
	assert !options.contains('deps.d'), options.str()
}

fn test_dependency_map_cli() {
	root := os.join_path(os.vtmp_dir(), 'dependency_map_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	depfile := os.join_path(root, 'main.d')
	os.write_file(source, 'fn main() {}\n')!
	result := cmdexec.run(@VEXE, ['-M', depfile, '-o', os.join_path(root, 'main'), source])
	assert result.exit_code == 0, result.output
	content := os.read_file(depfile)!
	assert content.starts_with('main.o: '), content
	assert content.contains(v_make_escape_path(os.real_path(source))), content
	missing := cmdexec.run(@VEXE, ['-M'])
	assert missing.exit_code != 0, missing.output
	assert missing.output.contains('requires a value'), missing.output
}
