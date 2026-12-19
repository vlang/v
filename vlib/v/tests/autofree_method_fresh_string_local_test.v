import os

// A local set from a method that returns a new string (`id := n.id()`, where
// `id()` returns an interpolation) owns the string, as a local set from a
// function that returns a new string does, so it is freed at the end of its
// scope.
const autofree_method_fresh_string_source = 'struct Name {
	a string
	b string
}

fn (n Name) id() string {
	return "\${n.a}.\${n.b}"
}

fn name_id(n Name) string {
	return "\${n.a}.\${n.b}"
}

fn method_len(n Name) int {
	id := n.id()
	return id.len
}

fn fn_len(n Name) int {
	id := name_id(n)
	return id.len
}

fn main() {
	n := Name{"x", "y"}
	eprintln("BEGIN method")
	assert method_len(n) == 3
	eprintln("END method")
	eprintln("BEGIN function")
	assert fn_len(n) == 3
	eprintln("END function")
}
'

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_frees_method_fresh_string_local() {
	root := os.join_path(os.vtmp_dir(), 'autofree_method_fresh_string_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_method_fresh_string_source)!
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-d', 'trace_free', 'run', source])
	assert out.exit_code == 0, out.output
	function_frees := region(out.output, 'function').count('free ptr:')
	assert function_frees > 0, out.output
	assert region(out.output, 'method').count('free ptr:') == function_frees, out.output
}
