module driver

import os
import v.cmdexec

fn test_max_generic_instances_flag_forwarding() {
	assert v_driver_option_requires_value('-max-generic-instances')
	assert v_driver_option_consumes_value('-max-generic-instances')
	flags := ['-max-generic-instances', '2']
	refreshed := v3_module_cache_refresh_args([...flags, 'main.v'], 'cc',
		[]string{}, []string{})
	assert refreshed.len >= 2 && refreshed[0] == '-max-generic-instances'
		&& refreshed[1] == '2', refreshed.str()
	options := v_live_rebuild_options([...flags, 'run', 'main.v', '--program-option'],
		'cc', []string{})
	assert options.len >= 2 && options[0] == '-max-generic-instances'
		&& options[1] == '2', options.str()
}

fn test_max_generic_instances_cli() {
	root := os.join_path(os.vtmp_dir(), 'max_generic_instances_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	output := os.join_path(root, 'main')
	src := 'fn id[T](x T) T {\n\treturn x\n}\n\nfn main() {\n' +
		'\tprintln(id[int](1))\n\tprintln(id[string]("a"))\n}\n'
	os.write_file(source, src)!
	limited := cmdexec.run(@VEXE, ['-max-generic-instances', '1', '-o', output, source])
	assert limited.exit_code != 0, limited.output
	assert limited.output.contains('generic instantiation limit exceeded (1)'), limited.output
	assert limited.output.contains('raise -max-generic-instances'), limited.output
	ok := cmdexec.run(@VEXE, ['-max-generic-instances', '4096', '-o', output, source])
	assert ok.exit_code == 0, ok.output
	missing := cmdexec.run(@VEXE, ['-max-generic-instances'])
	assert missing.exit_code != 0, missing.output
	assert missing.output.contains('requires a value'), missing.output
	invalid := cmdexec.run(@VEXE, ['-max-generic-instances', '0', '-o', output, source])
	assert invalid.exit_code != 0, invalid.output
	assert invalid.output.contains('requires a positive integer'), invalid.output
}
