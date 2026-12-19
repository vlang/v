import os

// With -autofree -gc none, os frees each startup argument at exit. It used to
// free a copy of each one instead, made by a for-in loop, so the arguments
// leaked: after main returns, the program allocated one copy per argument.
const autofree_startup_args_source = "import os

fn main() {
	eprintln('END \${os.args.len}')
}
"

// after_main returns the allocations and frees traced after main returns.
fn after_main(output string) (int, int) {
	assert output.contains('END '), output
	lines := output.all_after('END ').split_into_lines()
	allocs := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')).len
	return allocs, lines.filter(it.contains('free ptr:')).len
}

fn test_autofree_frees_startup_args() {
	root := os.join_path(os.vtmp_dir(), 'autofree_free_startup_args_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_startup_args_source) or { panic(err) }
	exe := os.join_path(root, $if windows { 'main.exe' } $else { 'main' })
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		build := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-o', exe, source])
		assert build.exit_code == 0, '${jobs}: ${build.output}'
		bare := os.exec([exe])
		assert bare.exit_code == 0, bare.output
		with_args := os.exec([exe, 'a', 'bb', 'cc'])
		assert with_args.exit_code == 0, with_args.output
		bare_allocs, bare_frees := after_main(bare.output)
		allocs, frees := after_main(with_args.output)
		assert bare_allocs == 0, bare.output
		assert allocs == 0, with_args.output
		assert frees - bare_frees == 3, with_args.output
	}
}
