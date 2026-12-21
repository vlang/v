import os

// An array literal of borrowed strings (parameters and string literals) that
// is the receiver of `join` owns only its storage, which is freed after the
// call, and the joined string that only `.len` reads is freed too: the callers
// free everything that they allocate. The storage of the array literal comes
// from vcalloc, which only -d trace_vcalloc logs.
const autofree_array_literal_receiver_source = "// receiver_len joins an array literal of a borrowed string and a string literal.
fn receiver_len(a string) int {
	return [a, 'x'].join('.').len
}

fn receiver_idents_len(a string, b string) int {
	return [a, b, a].join('-').len
}

fn param_join_len(words []string) int {
	return words.join(',').len
}

fn main() {
	p := 'p'.repeat(2)
	q := 'q'.repeat(3)
	mut n := 0
	eprintln('BEGIN receiver')
	for _ in 0 .. 3 {
		n += receiver_len(p)
	}
	eprintln('END receiver')
	eprintln('BEGIN receiver_idents')
	for _ in 0 .. 3 {
		n += receiver_idents_len(p, q)
	}
	eprintln('END receiver_idents')
	words := [p, q]
	eprintln('BEGIN param_join')
	for _ in 0 .. 3 {
		n += param_join_len(words)
	}
	eprintln('END param_join')
	assert p == 'pp'
	assert q == 'qqq'
	assert words == ['pp', 'qqq']
	assert n == 3 * 4 + 3 * 9 + 3 * 6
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

fn test_autofree_frees_array_literal_receiver() {
	for output in run_traced('autofree_array_literal_receiver', autofree_array_literal_receiver_source) {
		for name in ['receiver', 'receiver_idents', 'param_join'] {
			r := region(output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc')).len
			assert allocs > 0, output
			assert r.count('free ptr:') == allocs, '${name}: ${output}'
		}
	}
}
