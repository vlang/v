import os

// `a << f()`, where f returns a local array that it only appended to, frees the
// buffer of the returned array after moving its elements, as it does when f
// returns an array literal. A local that shares an argument's buffer is not
// freed.
const autofree_append_returned_local_source = "fn literal(i int) []string {
	return ['n\${i}']
}

fn names(i int) []string {
	mut r := []string{}
	r << 'n\${i}'
	return r
}

fn names_len(i int) []string {
	mut r := []string{cap: 1}
	if r.len == 0 {
		r << 'n\${i}'
	}
	return r
}

// The local shares the buffer of the argument, so it is not new.
fn same(a []string) []string {
	r := a
	return r
}

fn main() {
	mut all := []string{cap: 20}
	keep := ['k'.repeat(2)]
	eprintln('BEGIN literal')
	for i in 0 .. 3 {
		all << literal(i)
	}
	eprintln('END literal')
	eprintln('BEGIN local')
	for i in 0 .. 3 {
		all << names(i)
	}
	eprintln('END local')
	eprintln('BEGIN len')
	for i in 0 .. 3 {
		all << names_len(i)
	}
	eprintln('END len')
	eprintln('BEGIN same')
	all << same(keep)
	eprintln('END same')
	assert all == ['n0', 'n1', 'n2', 'n0', 'n1', 'n2', 'n0', 'n1', 'n2', 'kk']
	assert keep == ['kk']
}
"

fn frees_in(output string, name string) int {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n').count('free ptr:')
}

fn run_traced(name string, src string) []string {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, src) or { panic(err) }
	mut outputs := []string{}
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		outputs << out.output
	}
	return outputs
}

fn test_autofree_frees_buffer_of_appended_returned_local() {
	for output in run_traced('autofree_append_returned_local', autofree_append_returned_local_source) {
		literal := frees_in(output, 'literal')
		assert literal > 0, output
		assert frees_in(output, 'local') == literal, output
		assert frees_in(output, 'len') == literal, output
		assert frees_in(output, 'same') == 0, output
	}
}
