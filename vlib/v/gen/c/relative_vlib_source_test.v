module c

import os

fn test_relative_vlib_source_retains_native_helper_prototypes() ! {
	root := os.join_path(os.vtmp_dir(), 'relative_vlib_source_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'vlib', 'os'))!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path('vlib', 'os', 'os_nix.c.v')
	os.write_file(os.join_path(root, source), 'module os\n')!
	previous := os.getwd()
	os.chdir(root)!
	defer { os.chdir(previous) or {} }
	mut g := FlatGen.new()
	g.compiler_vroot = os.real_path(root)
	g.add_c_directive('os', '#include <stdio.h>', false)
	g.note_c_include_directive('os', source)
	assert g.c_source_file_is_in_vlib(source)
	for name in ['v_os_exec_capture_start', 'v_os_execute_capture_start'] {
		assert g.should_emit_c_extern_decl_from_file(name, source, 'os')
	}
	assert !g.should_emit_c_extern_decl_from_file('unrelated_external', source, 'os')
	// A similarly named file under another root is not part of this compiler's vlib.
	g.compiler_vroot = os.join_path(root, 'other')
	assert !g.c_source_file_is_in_vlib(source)
}
