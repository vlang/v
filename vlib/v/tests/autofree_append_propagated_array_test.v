import os

// `all << f()!` appends the elements of an array that `f()` returns, and frees
// the returned buffer after the append, as `all << g()` does for a function
// that returns `[]T`. This also holds when `f()` returns another function's
// result (`return parts(n)!`).
const autofree_append_propagated_array_source = 'fn parts(n int) ![]string {
	if n < 0 {
		return error("negative")
	}
	return [n.str(), "x"]
}

fn plain(n int) []string {
	return [n.str(), "x"]
}

fn element(n int) ![]string {
	if n == 1 {
		return [n.str(), "x"]
	}
	return parts(n)!
}

fn append_parts(mut all []string, n int) ! {
	all << parts(n)!
}

fn append_element(mut all []string, n int) ! {
	all << element(n)!
}

fn main() {
	mut all := []string{cap: 8}
	eprintln("BEGIN propagated")
	append_parts(mut all, 1) or { panic(err) }
	eprintln("END propagated")
	eprintln("BEGIN plain")
	all << plain(2)
	eprintln("END plain")
	eprintln("BEGIN nested")
	append_element(mut all, 3) or { panic(err) }
	eprintln("END nested")
	assert all == ["1", "x", "2", "x", "3", "x"]
}
'

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_frees_appended_propagated_array() {
	root := os.join_path(os.vtmp_dir(), 'autofree_append_propagated_array_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_append_propagated_array_source)!
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-d', 'trace_free', 'run', source])
	assert out.exit_code == 0, out.output
	plain_frees := region(out.output, 'plain').count('free ptr:')
	assert plain_frees > 0, out.output
	assert region(out.output, 'propagated').count('free ptr:') == plain_frees, out.output
	assert region(out.output, 'nested').count('free ptr:') == plain_frees, out.output
}
