import os

// println of a []string or of a map passes the result of `[]string.str` or
// `v_map_str` straight to println. Both build a new string, which is freed after
// the call. `[]string.str` also frees its own string builder, so printing the
// array frees two more pointers than not printing, and printing the map one more.
const autofree_print_array_map_str_source = 'fn print_words(n int, show bool) {
	words := ["ab".repeat(n), "cd".repeat(n)]
	if show {
		println(words)
	}
}

fn print_counts(n int, show bool) {
	mut counts := map[string]int{}
	counts["ab".repeat(n)] = n
	if show {
		println(counts)
	}
}

fn main() {
	eprintln("BEGIN words_quiet")
	print_words(2, false)
	eprintln("END words_quiet")
	eprintln("BEGIN words")
	print_words(2, true)
	eprintln("END words")
	eprintln("BEGIN counts_quiet")
	print_counts(2, false)
	eprintln("END counts_quiet")
	eprintln("BEGIN counts")
	print_counts(2, true)
	eprintln("END counts")
}
'

fn frees_in(output string, name string) int {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n').count('free ptr:')
}

fn test_autofree_frees_printed_array_and_map_str() {
	root := os.join_path(os.vtmp_dir(), 'autofree_print_array_map_str_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_print_array_map_str_source)!
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains("['abab', 'cdcd']"), out.output
		assert out.output.contains("{'abab': 2}"), out.output
		assert frees_in(out.output, 'words') == frees_in(out.output, 'words_quiet') + 2, '${jobs}: ${out.output}'
		assert frees_in(out.output, 'counts') == frees_in(out.output, 'counts_quiet') + 1, '${jobs}: ${out.output}'
	}
}
