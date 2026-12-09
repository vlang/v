import os
import v.cmdexec
import v.tempname

fn test_meta_formatted_strings_match_runtime() {
	dir := os.join_path(os.vtmp_dir(), 'meta_format_${tempname.unique_token()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	output := os.join_path(dir, 'program')
	os.cp(os.join_path(@DIR, 'testdata', 'meta', 'format.vv'), source)!
	compiled := cmdexec.run_with_timeout(@VEXE, ['-meta', '-o', output, source], 180_000)
	assert compiled.exit_code == 0, compiled.output
	ran := cmdexec.run_with_timeout(output, [], 30_000)
	assert ran.exit_code == 0, ran.output
	assert ran.output.trim_space() == 'meta formatting ok', ran.output
}
