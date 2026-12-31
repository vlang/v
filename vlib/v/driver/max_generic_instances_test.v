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
	exact := cmdexec.run(@VEXE, ['-max-generic-instances', '2', '-o', output, source])
	assert exact.exit_code == 0, exact.output
	ok := cmdexec.run(@VEXE, ['-max-generic-instances', '4096', '-o', output, source])
	assert ok.exit_code == 0, ok.output
	missing := cmdexec.run(@VEXE, ['-max-generic-instances'])
	assert missing.exit_code != 0, missing.output
	assert missing.output.contains('requires a value'), missing.output
	invalid := cmdexec.run(@VEXE, ['-max-generic-instances', '0', '-o', output, source])
	assert invalid.exit_code != 0, invalid.output
	assert invalid.output.contains('requires a positive integer'), invalid.output
}

fn test_max_generic_instances_across_workers() {
	root := os.join_path(os.vtmp_dir(), 'max_generic_workers_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'nested.v')
	output := os.join_path(root, 'nested.c')
	// Each wrapper requests one new specialization, twice. Only the wrappers
	// are visible before the workers start lowering their bodies.
	mut declarations := []string{}
	mut calls := []string{}
	for i in 0 .. 8 {
		declarations << 'fn id${i}[T](x T) T { return x }'
		declarations << 'fn wrap${i}[T](x T) T { return id${i}[T](id${i}[T](x)) }'
		calls << 'println(wrap${i}[int](${i}))'
	}
	os.write_file(source, declarations.join('\n') + '\nfn main() {\n' + calls.join('\n') +
		'\n}\n')!
	for jobs in ['1', '4'] {
		env := {
			'VFLAGS':                   ''
			'VJOBS':                    jobs
			'V3_PARALLEL_MONOMORPHIZE': if jobs == '4' { '1' } else { '0' }
			'V3_MONOMORPH_JOBS':        jobs
		}
		exact := cmdexec.run_in_merged_with_env(@VEXE, ['-max-generic-instances', '16', '-o', output,
			source], '', env)
		assert exact.exit_code == 0, '${jobs} jobs: ${exact.output}'
		limited := cmdexec.run_in_merged_with_env(@VEXE, ['-max-generic-instances', '15', '-o',
			output, source], '', env)
		assert limited.exit_code != 0, '${jobs} jobs: ${limited.output}'
		assert limited.output.contains('generic instantiation limit exceeded (15)'), limited.output
	}
}
