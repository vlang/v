module main

import os
import v.cmdexec

fn test_v_types_uses_its_own_multi_return_type() {
	root := os.join_path(os.vtmp_dir(), 'v_types_module_collision_${os.getpid()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	modules := os.join_path(root, 'modules')
	other_types := os.join_path(modules, 'types')
	os.mkdir_all(other_types)!
	os.write_file(os.join_path(other_types, 'types.v'), 'module types\npub struct Type {}\n')!

	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import v.types as vtypes

fn main() {
	data := vtypes.MultiReturnData{
		types: [vtypes.Type(vtypes.Void{})]
	}
	assert data.types[0] is vtypes.Void
}
')!
	output := os.join_path(root, 'probe')
	result := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-o', output, source], root, {
		'VMODULES': modules
	})
	assert result.exit_code == 0, result.output
}
