import os
import v.cmdexec

fn test_fastc_uint_global_is_initialized_before_runtime_constants() {
	root := os.join_path(os.vtmp_dir(), 'fastc_uint_global_storage_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main
__global configured = uint(7)
const initial_value = read_configured()
fn read_configured() uint { return configured }
fn main() {
 assert initial_value == 7
 assert configured == 7
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	built := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', '-o', program,
		root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert built.exit_code == 0, built.output
	ran := cmdexec.run(program, [])
	assert ran.exit_code == 0, ran.output
}
