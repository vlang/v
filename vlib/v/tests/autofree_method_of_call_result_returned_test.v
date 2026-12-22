import os

// With -autofree, a function or method that returns `g().method()`, where the method
// returns a new string, gives its caller a new string, which the caller frees.
const autofree_method_of_call_result_returned_source = "module main

struct Ident {
	schema string
	entity string
}

fn (e Ident) plain() string {
	return e.schema + '.' + e.entity
}

fn new_ident(n int) Ident {
	return Ident{'s'.repeat(n), 'e'.repeat(n)}
}

fn label(n int) string {
	return new_ident(n).plain()
}

struct Coll {
	n int
}

fn (c Coll) name() Ident {
	return Ident{'s'.repeat(c.n), 'e'.repeat(c.n)}
}

fn (c Coll) text() string {
	return c.name().plain()
}

fn main() {
	c := Coll{1}
	eprintln('BEGIN result')
	for _ in 0 .. 3 {
		a := label(1)
		b := c.text()
		ok := a == 's.e' && b == 's.e'
		assert ok
	}
	eprintln('END result')
	s := c.text()
	x := ['xxxxxxxxxxxxxxxx', 'yyyyyyyyyyyyyyyy']
	assert s == 's.e'
	assert x.len == 2
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_method_of_call_result_returned() {
	root := os.join_path(os.vtmp_dir(), 'autofree_method_of_call_result_returned_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_method_of_call_result_returned_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['result'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
