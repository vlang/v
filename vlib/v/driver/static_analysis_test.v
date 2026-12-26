module driver

import os
import v.cmdexec

fn test_static_analysis_flag_forwarding() {
	refreshed := v3_module_cache_refresh_args(['-static-analysis', 'main.v'], 'cc',
		[]string{}, []string{})
	assert '-static-analysis' in refreshed, refreshed.str()
	options := v_live_rebuild_options(['-static-analysis=no', 'run', 'main.v'], 'cc',
		[]string{})
	assert '-static-analysis=no' in options, options.str()
}

fn test_static_analysis_lints_cli() {
	root := os.join_path(os.vtmp_dir(), 'static_analysis_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {\n\tx := 1 << -1\n\tprintln(x)\n}\n')!
	plain := cmdexec.run(@VEXE, ['-check', source])
	assert plain.exit_code == 0, plain.output
	assert !plain.output.contains('static analysis:'), plain.output
	enabled := cmdexec.run(@VEXE, ['-static-analysis', '-check', source])
	assert enabled.exit_code == 0, enabled.output
	assert enabled.output.contains('static analysis: negative constant shift count'), enabled.output
	disabled := cmdexec.run(@VEXE, ['-static-analysis', '-static-analysis=no', '-check', source])
	assert disabled.exit_code == 0, disabled.output
	assert !disabled.output.contains('static analysis:'), disabled.output
	os.write_file(source, 'fn main() {\n\tn := 12\n\tprintln(n / 2)\n\tprintln(n % 3)\n\tmut a := []int{}\n\ta << -1\n\tprintln(a)\n}\n')!
	safe := cmdexec.run(@VEXE, ['-static-analysis', '-check', source])
	assert safe.exit_code == 0, safe.output
	assert !safe.output.contains('static analysis:'), safe.output
}
