module main

import os

fn test_translated_arrays_still_reject_negative_indexes() {
	root := os.join_path(os.vtmp_dir(), 'translated_array_index_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), '@[translated]\nmodule main\nfn main() { values := [3, 5]!; println(values[-1]) }\n')!
	result := os.exec([@VEXE, '-check', root])
	assert result.exit_code != 0, result.output
	assert result.output.contains('negative index `-1`'), result.output
}
