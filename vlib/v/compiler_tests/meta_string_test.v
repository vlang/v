import os
import v.cmdexec
import v.tempname

fn test_meta_aggregate_strings_match_runtime() {
	root := os.join_path(os.vtmp_dir(), 'meta_strings_${tempname.unique_token()}')
	os.mkdir_all(os.join_path(root, 'stringhelper'))!
	defer { os.rmdir_all(root) or {} }
	os.cp(os.join_path(@DIR, 'testdata', 'meta', 'strings.vv'), os.join_path(root, 'main.v'))!
	os.cp(os.join_path(@DIR, 'testdata', 'meta', 'stringhelper.vv'),
		os.join_path(root, 'stringhelper', 'stringhelper.v'))!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'meta_strings' }")!
	output := os.join_path(root, 'program')
	build := cmdexec.run_with_timeout(@VEXE, ['-meta', '-nocache', '-b', 'c', '-o', output,
		os.join_path(root, 'main.v')], 180_000)
	assert build.exit_code == 0, build.output
	run := cmdexec.run_with_timeout(output, [], 30_000)
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'meta aggregate strings ok', run.output
}
