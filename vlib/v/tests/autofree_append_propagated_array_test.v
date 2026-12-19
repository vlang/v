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

fn keep(a []string) ![]string {
	return a
}

fn pass_result(a []string) ![]string {
	return keep(a)
}

fn keep_option(a []string) ?[]string {
	return a
}

fn pass_option_local(a []string) ?[]string {
	r := keep_option(a)
	return r
}

fn append_pass_result(mut all []string, a []string) ! {
	all << pass_result(a)!
}

fn append_pass_option_local(mut all []string, a []string) ? {
	all << pass_option_local(a)?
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
	// A function that passes through another option or result does not return a
	// fresh buffer, so the array of the caller must not be freed by the append.
	src := ["a".repeat(3), "b".repeat(3)]
	mut passed := []string{cap: 8}
	eprintln("BEGIN pass")
	append_pass_result(mut passed, src) or { panic(err) }
	append_pass_option_local(mut passed, src) or { panic("none") }
	eprintln("END pass")
	assert passed == ["aaa", "bbb", "aaa", "bbb"]
	assert src == ["aaa", "bbb"]
	println(src)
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
	// The caller still owns the array passed through `pass_result` and
	// `pass_option_local`, so neither append frees it.
	assert region(out.output, 'pass').count('free ptr:') == 0, out.output
	assert out.output.contains("['aaa', 'bbb']"), out.output
}
