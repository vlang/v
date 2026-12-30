import os

// An interpolation frees the strings that a width such as `:8s` makes or replaces.
const autofree_padded_interpolation_source = "fn text(n int) string {
	return 'v\${n}'
}

fn new_strings(n int) {
	x := '\${text(n):4s}|\${text(n):-4s}|'
	assert x == '  v\${n}|v\${n}  |'
}

fn wide_enough(n int) {
	x := '\${text(n):1s}|'
	assert x == 'v\${n}|'
}

fn existing(n int) {
	s := text(n)
	x := '\${s:4s}|\${s:1s}|'
	assert x == '  v\${n}|v\${n}|'
	assert s == 'v\${n}'
}

fn literal(n int) {
	x := '\${'ab':4s}|\${'ab':1s}|\${n:3}'
	assert x == '  ab|ab|  \${n}'
}

fn main() {
	for n in 0 .. 3 {
		eprintln('BEGIN new')
		new_strings(n)
		eprintln('END new')
		eprintln('BEGIN wide')
		wide_enough(n)
		eprintln('END wide')
		eprintln('BEGIN existing')
		existing(n)
		eprintln('END existing')
		eprintln('BEGIN literal')
		literal(n)
		eprintln('END literal')
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_padded_interpolation() {
	root := os.join_path(os.vtmp_dir(), 'autofree_padded_interpolation_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_padded_interpolation_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['new', 'wide', 'existing', 'literal'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
