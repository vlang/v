module main

import os
import v.cmdexec

// C has no `\``, `\$`, `\@`, `\{` or `\}` escape, so these runes are written as their codepoints.
fn test_v_only_char_escapes_are_valid_c() {
	test_dir := os.join_path(os.vtmp_dir(), 'cgen_v_only_char_escapes_${os.getpid()}')
	os.mkdir_all(test_dir) or { panic(err) }
	defer {
		os.rmdir_all(test_dir) or {}
	}
	v_file := os.join_path(test_dir, 'main.v')
	c_file := os.join_path(test_dir, 'main.c')
	os.write_file(v_file, r'fn main() {
	println([`\``, `\$`, `\@`, `\{`, `\}`])
}
') or {
		panic(err)
	}
	res := cmdexec.run(@VEXE, ['-gc', 'none', '-o', c_file, v_file])
	assert res.exit_code == 0, res.output
	code := os.read_file(c_file) or { panic(err) }
	for escape in [r'\`', r'\$', r'\@', r'\{', r'\}'] {
		assert !code.contains("'${escape}'"), escape
	}
}
