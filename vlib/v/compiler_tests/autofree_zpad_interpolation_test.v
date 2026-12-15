import os

const autofree_zpad_interpolation_source = 'fn use_zpad() {
	for i in 0 .. 3 {
		s := "\${i:02}"
		assert s.len == 2
	}
}

fn use_plain() {
	for i in 0 .. 3 {
		a := "\${i}"
		assert a.len == 1
	}
}

fn use_str() {
	for i in 0 .. 3 {
		c := i.str()
		assert c.len == 1
	}
}

fn main() {
	eprintln("BEGIN zpad")
	use_zpad()
	eprintln("END zpad")
	eprintln("BEGIN plain")
	use_plain()
	eprintln("END plain")
	eprintln("BEGIN strfn")
	use_str()
	eprintln("END strfn")
}
'

fn test_autofree_frees_zero_padded_interpolation_results_and_temps() {
	root := os.join_path(os.vtmp_dir(), 'autofree_zpad_interpolation_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_zpad_interpolation_source)!
	mut extra_args := []string{}
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		extra_args << ['-cflags', '-fsanitize=address -g']
	}
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, ...extra_args, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		zpad := out.output.all_after('BEGIN zpad\n').all_before('END zpad\n')
		// Three padded results, plus the str() temporaries for 1 and 2 (the
		// temporary for 0 is a literal, freeing it is a no-op).
		assert zpad.count('free ptr:') == 5, '${mode}: ${out.output}'
		plain := out.output.all_after('BEGIN plain\n').all_before('END plain\n')
		// The result for 0 is a literal, freeing it is a no-op that does not trace.
		assert plain.count('free ptr:') == 2, '${mode}: ${out.output}'
		strfn := out.output.all_after('BEGIN strfn\n').all_before('END strfn\n')
		assert strfn.count('free ptr:') == 2, '${mode}: ${out.output}'
	}
}
