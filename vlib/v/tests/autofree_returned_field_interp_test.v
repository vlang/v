import os

// With -autofree, the caller frees the string of a function that returns only a number field of
// a parameter, also in a branch.
const autofree_returned_field_interp_source = "import os

struct T {
	size  int
	scale int
}

fn (t T) a() string {
	return if t.scale > 1 { '\${t.size} OCTETS' } else { 'x' }
}

fn (t T) b() string {
	return if t.scale > 1 { '\${t.size}' } else { 'x' }
}

fn (t T) c() string {
	return if t.scale > 1 { '\${t.size}' } else { '\${t.size} O' }
}

fn (t T) d() string {
	return '\${t.size}'
}

fn main() {
	n := os.args.len + 5
	t := T{n, 2}
	mut s := 0
	eprintln('BEGIN suffix')
	for _ in 0 .. 3 { z := t.a() s += z.len }
	eprintln('END suffix')
	eprintln('BEGIN branch')
	for _ in 0 .. 3 { z := t.b() s += z.len }
	eprintln('END branch')
	eprintln('BEGIN both')
	for _ in 0 .. 3 { z := t.c() s += z.len }
	eprintln('END both')
	eprintln('BEGIN plain')
	for _ in 0 .. 3 { z := t.d() s += z.len }
	eprintln('END plain')
	assert s > 0
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_field_interp() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_field_interp_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_field_interp_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['suffix', 'branch', 'both', 'plain'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
