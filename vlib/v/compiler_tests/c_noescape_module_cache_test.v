import os
import v.cmdexec

fn test_c_noescape_keeps_builtin_cached_when_main_changes() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_cache_noescape_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	args := ['-u', 'VEXE', '-u', 'VFLAGS', 'V3_CACHE_TRACE=1', 'V3CACHE=${root}/cache', @VEXE,
		'-v', '-o', 'program', source]
	for value in 1 .. 3 {
		os.write_file(source, "@[noescape: 'p']
fn C.consume(p &int)
fn main() { println(${value}) }
")!
		build := cmdexec.run_in('env', args, root)
		assert build.exit_code == 0, build.output
		assert !build.output.contains('allocation contracts need the original function bodies'), build.output
		if value == 2 {
			assert build.output.contains('.vh files:'), build.output
			assert !build.output.contains('/builtin/array.v'), build.output
		}
		run := cmdexec.run(os.join_path(root, 'program'), [])
		assert run.exit_code == 0 && run.output.trim_space() == value.str(), run.output
	}
	os.write_file(source, "@[noescape: 'missing']
fn C.consume(p &int)
fn main() {}
")!
	invalid := cmdexec.run_in('env', args, root)
	assert invalid.exit_code != 0 && invalid.output.contains('names unknown parameter'), invalid.output
}
