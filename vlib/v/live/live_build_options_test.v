module main

import os
import v.cmdexec

fn test_live_rebuild_keeps_compile_configuration() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'live build options_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'modules', 'liveconfig'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'modules', 'liveconfig', 'liveconfig.v'), 'module liveconfig\npub const value = 42\n@[live]\npub fn main() int { return value }\n')!
	source := os.join_path(root, 'main.v')
	os.write_file(source, r'module main
import liveconfig
@[live]
fn value() int {
 $if live_build_option ? { return liveconfig.main() } $else { return 0 }
}
@[live]
fn main() { assert value() == 42; println("ok") }
')!
	program := os.join_path(root, 'program')
	options := ['-cc', 'clang', '-prod', '-gc', 'none', '-d', 'live_build_option', '-path',
		os.join_path(root, 'modules') + '|@vlib|@vmodules', '-cflags', '-DLIVE_BUILD_OPTIONS=1',
		'-ldflags', '-lm', '-live']
	build := cmdexec.run_in_merged_with_env(@VEXE, [...options, '-keepc', '-o', program, source],
		'', {
			'VTMP': root
		})
	assert build.exit_code == 0, build.output
	retained := os.ls(root)!.filter(it.starts_with('program.') && it.ends_with('.tmp.c'))
	assert retained.len == 1, retained.str()
	c_source := os.read_file(os.join_path(root, retained[0]))!
	for flag in ['live_build_option', '-prod', '-gc', '-path', 'LIVE_BUILD_OPTIONS=1', '-ldflags'] {
		assert c_source.contains(flag), flag
	}
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

fn test_live_function_creates_capturing_closure() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'live closure_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, r'@[live]
fn tick(x int) int {
 f := fn [x] () int { return x + 1 }
 return f()
}
fn main() {
 assert tick(1) == 2
 assert tick(41) == 42
 println("ok")
}
')!
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-cc', 'clang', '-live', '-o', program, source])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}
