import os

// The result of `[]string.join` is a new string, so a local that holds it is
// freed: the callers free everything that they allocate. The test also runs
// with VJOBS=4, where the call resolves to `[]string.join`. The storage of the
// array literal receiver comes from vcalloc, which only -d trace_vcalloc logs.
const autofree_join_result_owned_source = "fn join_literal(a string) int {
	s := [a, a].join('.')
	return s.len
}

fn join_param(words []string) int {
	s := words.join(',')
	return s.len
}

fn main() {
	p := 'p'.repeat(2)
	words := ['w'.repeat(2), 'v'.repeat(3)]
	mut n := 0
	eprintln('BEGIN literal')
	for _ in 0 .. 3 {
		n += join_literal(p)
	}
	eprintln('END literal')
	eprintln('BEGIN param')
	for _ in 0 .. 3 {
		n += join_param(words)
	}
	eprintln('END param')
	assert p == 'pp'
	assert words == ['ww', 'vvv']
	assert n == 3 * 5 + 3 * 6
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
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
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		outputs << out.output
	}
	return outputs
}

fn test_autofree_frees_join_result() {
	for output in run_traced('autofree_join_result_owned', autofree_join_result_owned_source) {
		for name in ['literal', 'param'] {
			r := region(output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc')).len
			assert allocs > 0, output
			assert r.count('free ptr:') == allocs, '${name}: ${output}'
		}
	}
}
