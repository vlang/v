import os

// A function that returns `parts.join(...)` of a local or parameter array of
// strings returns a new string. A caller that keeps it in a local frees it, and
// appending it to an array moves it without a clone, so only the 3 appended
// strings stay allocated.
const autofree_join_return_fresh_source = "fn make(i int) string {
	mut parts := []string{}
	for j in 0 .. 2 {
		parts << 'p\${i}\${j}'
	}
	return parts.join(', ')
}

fn join_param(x []string) string {
	return x.join('.')
}

fn make_len(i int) int {
	s := make(i)
	return s.len
}

fn param_len(x []string) int {
	s := join_param(x)
	return s.len
}

fn keep(mut sets []string, i int) {
	set := make(i)
	sets << set
}

fn main() {
	words := ['w'.repeat(2), 'v'.repeat(3)]
	mut sets := []string{cap: 10}
	mut n := 0
	eprintln('BEGIN local')
	for i in 0 .. 3 {
		n += make_len(i)
	}
	eprintln('END local')
	eprintln('BEGIN param')
	for _ in 0 .. 3 {
		n += param_len(words)
	}
	eprintln('END param')
	eprintln('BEGIN keep')
	for i in 0 .. 3 {
		keep(mut sets, i)
	}
	eprintln('END keep')
	assert n == 3 * 8 + 3 * 6
	assert sets == ['p00, p01', 'p10, p11', 'p20, p21']
	assert words == ['ww', 'vvv']
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn allocs_in(output string, name string) int {
	return region(output, name).split_into_lines().filter(it.starts_with('_v_malloc')
		|| it.starts_with('malloc_noscan')).len
}

fn frees_in(output string, name string) int {
	return region(output, name).count('free ptr:')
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
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		outputs << out.output
	}
	return outputs
}

fn test_autofree_returned_join_is_fresh() {
	for output in run_traced('autofree_join_return_fresh', autofree_join_return_fresh_source) {
		for name in ['local', 'param'] {
			allocs := allocs_in(output, name)
			assert allocs > 0, output
			assert frees_in(output, name) == allocs, '${name}: ${output}'
		}
		assert allocs_in(output, 'keep') == allocs_in(output, 'local'), output
		assert allocs_in(output, 'keep') - frees_in(output, 'keep') == 3, output
	}
}
