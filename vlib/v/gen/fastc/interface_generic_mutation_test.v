module fastc

import os
import v.cmdexec
import v.pref

fn test_fastc_generic_mutable_interface_fields_retain_concrete_types() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_interface_generic_${os.getpid()}')
	atomic_dir := os.join_path(root, 'atomics')
	os.mkdir_all(atomic_dir) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(atomic_dir, 'atomic_host.h'), $embed_file('testdata/oracle_atomic_host.h').to_string()) or { panic(err) }
	os.write_file(os.join_path(atomic_dir, 'atomics.c.v'), $embed_file('testdata/oracle_atomics.vv').to_string()) or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), $embed_file('testdata/oracle_generic_interface_fields.vv').to_string()) or { panic(err) }
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.target_libc_headers = true
	prefs.target = pref.target_from('vinix', pref.host_arch()) or { panic(err) }
	prefs.backend = 'fastc'
	prefs.ccompiler = 'clang'
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend', 'fastc_interface_width']
	prefs.exclude = [os.join_path(@VEXEROOT, 'vlib/builtin/backtraces_nix.c.v')]
	generated := generate_files([root], prefs) or { panic(err) }
	assert generated.contains('atomics__inc_mono_int(')
	assert generated.contains('atomics__inc_mono_u64(')
	assert generated.contains('atomics__cas_mono_int(')
	c_path := os.join_path(root, 'main.c')
	program := os.join_path(root, 'fastc')
	os.write_file(c_path, generated) or { panic(err) }
	build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-O2', '-fno-strict-aliasing', '-D__vinix__',
		'-o', program, c_path])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output == 'generic interface atomics work\n', run.output
}
