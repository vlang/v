import os
import v.tempname

// The ownership checker is only compiled into the `-d ownership` compiler, and a test that
// imports `v.types` under `-d ownership` would have the compiler sources checked as well.
// Observe the checker's decisions in the code that `-autofree` generates instead.
const autofree_temporary_struct_copy_source = 'module main

struct Name {
	s string
}

struct Insert {
	name Name
}

fn (insert Insert) run() int {
	return insert.name.s.len
}

fn make() Name {
	return Name{ s: "x" }
}

fn create(with_data bool) int {
	name := make()
	mut total := name.s.len
	if with_data {
		total += Insert{ name: name }.run()
	}
	return total
}

fn main() {
	_ = create(false)
}
'

fn test_autofree_temporary_struct_copy_keeps_source_in_return_drop_snapshot() {
	root := os.join_path(os.vtmp_dir(), 'autofree_temporary_struct_copy_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_temporary_struct_copy_source)!
	for mode in [[]string{}, ['-no-parallel']] {
		result := os.exec([@VEXE, '-nocache', '-autofree', '-gc', 'none', '-no-retry-compilation',
			...mode, '-printfn', 'main__create', '-o', os.join_path(root, 'main.c'), source])
		assert result.exit_code == 0, '${mode}: ${result.output}'
		body := result.output.all_after('main__create(')
		assert body.len < result.output.len, '${mode}: ${result.output}'
		branch := body.all_after('if (with_data) {').all_before('\treturn ')
		// The temporary field gets an independent copy instead of consuming `name`.
		assert branch.contains('string__clone('), '${mode}: ${body}'
		assert !branch.contains('.name = name}'), '${mode}: ${body}'
		// `name` stays owned, so the return releases it even when the branch is skipped.
		tail := body.all_after_last('if (with_data) {').all_before('\treturn ')
		assert tail.contains('string__free(&((name).s));'), '${mode}: ${body}'
	}
}
