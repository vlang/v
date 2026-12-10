module main

import os
import v.cmdexec
import v.pref

fn test_meta_launcher_preserves_arguments_and_builds_only_the_helper() ! {
	root := os.join_path(os.vtmp_dir(), 'v_meta_launcher_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	tmp := os.join_path(root, 'tmp')
	os.mkdir_all(tmp)!
	// The fake root gives the launcher a small helper to compile. The host compiler
	// continues to use its baked-in standard library, as in tool_no_cache_test.v.
	os.mkdir_all(os.join_path(root, 'vlib', 'v'))!
	os.write_file(os.join_path(root, 'GNUmakefile'), '')!
	launcher := os.join_path(root, 'v' + $if windows { '.exe' } $else { '' })
	os.cp(@VEXE, launcher)!
	os.chmod(launcher, 0o755)!
	source := os.join_path(root, 'cmd', 'v')
	os.mkdir_all(source)!
	os.write_file(os.join_path(source, 'main.v'), 'import os\nfn main() {\n\t\$if vmeta ? { println("meta helper") }\n\tprintln(os.executable())\n\tprintln(os.args[1..].join("\\n"))\n\tprintln(os.getenv("VFLAGS"))\n\texit(7)\n}\n')!
	args := [pref.internal_meta_compiler_flag, 'run', 'input.v', 'argument with spaces', '--meta']
	result := cmdexec.run_in_merged_with_env(launcher, args, root, {
		'VTMP':                 tmp
		'VFLAGS':               '-d meta_launcher_environment'
		'VTOOLS_NO_CACHE':      '1'
		'VTOOLS_CACHE_VERBOSE': ''
	})
	assert result.exit_code == 7, result.output
	lines := result.output.trim_space().split_into_lines()
	assert lines.len == 8, result.output
	assert lines[0] == 'meta helper'
	executable := lines[1]
	assert os.file_name(executable) == 'vmeta' + $if windows { '.exe' } $else { '' }
	assert os.dir(os.dir(executable)) == os.real_path(tmp), executable
	assert lines[2..7] == args, result.output
	assert lines[7] == '-d meta_launcher_environment'
	assert !os.exists(os.dir(executable)), 'the temporary meta compiler must be removed'
	assert (os.ls(tmp) or { [] }).filter(it.starts_with('.v-toolcache-stage-')) == []
}
