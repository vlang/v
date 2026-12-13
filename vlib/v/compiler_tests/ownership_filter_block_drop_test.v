import os

const ownership_filter_block_drop_source = "fn inner_block(words []string) int {
	mut total := 0
	{
		local := 'loc'.repeat(words.len)
		f := words.filter(it.contains('a'))
		total = f.len + local.len
	}
	return total
}

fn main() {
	words := ['abc'.clone(), 'de'.clone(), 'fah'.clone()]
	println(inner_block(words.clone()))
}
"

// The branch generated for `.filter()` must not take the scope-exit cleanup of the
// enclosing block, which would free `local` once per selected element.
fn test_ownership_filter_branch_keeps_block_cleanup_after_the_loop() {
	root := os.join_path(os.vtmp_dir(), 'ownership_filter_block_drop_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, ownership_filter_block_drop_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-ownership', '-gc', 'none',
			...mode, '-o', os.join_path(root, 'program'), 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert !out.output.contains('double string.free()'), '${mode}: ${out.output}'
		assert out.output.trim_space() == '11', '${mode}: ${out.output}'
	}
}
