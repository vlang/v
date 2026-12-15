module main

import os
import v.cmdexec

fn test_cinit_defaults_remain_file_scope_initializers() {
	root := os.join_path(os.vtmp_dir(), 'cinit_defaults_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source_file := os.join_path(@VEXEROOT, 'vlib', 'v', 'tests', 'structs',
		'cinit_nested_defaults_test.v')
	for cc in ['gcc', 'clang', 'tcc'] {
		output_file := os.join_path(root, 'defaults_${cc}.c')
		generated := cmdexec.run(@VEXE, ['-gc', 'none', '-nocache', '-cc', cc, '-o', output_file,
			source_file])
		assert generated.exit_code == 0, generated.output
		source := os.read_file(output_file) or { panic(err) }
		declaration := source.split_into_lines().filter(it.contains('static_defaults = '))[0]
		assert declaration.contains('.label = {(u8*)"hello", 5, 1}'), declaration
		assert declaration.contains('.empty = {(u8*)"", 0, 1}'), declaration
		assert !declaration.contains('_str_'), declaration
		prototype_offset := source.index('first(void);') or { panic('missing callback prototype') }
		declaration_offset := source.index(declaration) or { panic('missing global initializer') }
		assert prototype_offset < declaration_offset
		assert source.contains('string static_text = {(u8*)"literal", 7, 1};')
	}
}
