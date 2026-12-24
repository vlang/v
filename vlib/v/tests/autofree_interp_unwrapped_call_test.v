import os

// With -autofree, an interpolation part that unwraps an option call, such as
// `${f() or { 'x' }}` or `${f()?}`, is a new string. The interpolation must free
// it after the join, as it frees a plain call part.
const autofree_interp_unwrapped_call_source = "fn key(i int) ?string {
	if i < 0 {
		return none
	}
	return 'k'.repeat(i + 1)
}

fn exits(i int, text string) string {
	return '<\${key(i) or { return text.clone() }} asc>'
}

fn literal(i int) string {
	return '<\${key(i) or { 'none' }} asc>'
}

fn propagated(i int) ?int {
	s := '<\${key(i)?} asc>'
	return s.len
}

fn main() {
	mut n := 0
	eprintln('BEGIN exits')
	for i in -1 .. 3 {
		n += exits(i, 'text').len
	}
	eprintln('END exits')
	eprintln('BEGIN literal')
	for i in -1 .. 3 {
		n += literal(i).len
	}
	eprintln('END literal')
	eprintln('BEGIN propagated')
	for i in -1 .. 3 {
		n += propagated(i) or { 0 }
	}
	eprintln('END propagated')
	assert n == 86
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_interp_unwrapped_call() {
	root := os.join_path(os.vtmp_dir(), 'autofree_interp_unwrapped_call_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_interp_unwrapped_call_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['exits', 'literal', 'propagated'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
