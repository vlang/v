module main

import os
import v.cmdexec

// v-workflow's FLAGS.md says that `-no-lto` keeps the -prod optimization level
// and drops only the automatic LTO flags, while an explicit `-flto` from
// -cflags still applies.
fn test_no_lto_flag_keeps_prod_optimization_without_automatic_lto() ! {
	root := os.join_path(os.vtmp_dir(), 'skill no lto ${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {}\n')!
	prod := dump_c_flags(root, source, ['-prod'])
	assert '-O3' in prod, prod.str()
	assert '-flto' in prod, prod.str()
	no_lto := dump_c_flags(root, source, ['-prod', '-no-lto'])
	assert '-O3' in no_lto, no_lto.str()
	assert '-flto' !in no_lto, no_lto.str()
	explicit := dump_c_flags(root, source, ['-prod', '-no-lto', '-cflags', '-flto'])
	assert '-flto' in explicit, explicit.str()
	level := dump_c_flags(root, source, ['-prod', '-O2', '-no-lto'])
	assert '-O2' in level, level.str()
	assert '-flto' !in level, level.str()
}

fn dump_c_flags(root string, source string, extra []string) []string {
	dump_path := os.join_path(root, 'flags.txt')
	mut args := ['-gc', 'none', '-dump-c-flags', dump_path]
	args << extra
	args << source
	result := cmdexec.run_in_merged_with_env(@VEXE, args, '', {
		'VFLAGS':  ''
		'CFLAGS':  ''
		'LDFLAGS': ''
	})
	assert result.exit_code == 0, result.output
	return os.read_file(dump_path) or { panic(err) }.split_into_lines()
}
