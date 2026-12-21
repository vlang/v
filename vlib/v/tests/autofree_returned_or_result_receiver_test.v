import os

// With -autofree, a function that returns `f() or { panic(err) }`, `f() or { fallback }` or
// `f()!` of a new value returns a new value too. A method called on its result frees it.
const autofree_returned_or_result_receiver_source = "module main

struct Ident {
	schema string
	entity string
}

fn (e Ident) plain() string {
	return e.schema + '.' + e.entity
}

fn new_ident(n int) !Ident {
	if n > 100 {
		return error('long')
	}
	return Ident{'s'.repeat(n), 'e'.repeat(n)}
}

fn by_panic(n int) Ident {
	return new_ident(n) or { panic(err) }
}

fn by_fallback(n int) Ident {
	return new_ident(n) or { Ident{'x'.repeat(n), 'y'.repeat(n)} }
}

fn by_propagation(n int) !Ident {
	return new_ident(n)!
}

struct Coll {
	n int
}

fn (c Coll) name() Ident {
	return new_ident(c.n) or { panic(err) }
}

fn run() ! {
	c := Coll{2}
	eprintln('BEGIN receiver')
	for _ in 0 .. 2 {
		a := by_panic(1).plain()
		b := by_fallback(1).plain()
		d := by_propagation(1)!.plain()
		e := c.name().plain()
		assert a == 's.e' && b == 's.e' && d == 's.e' && e == 'ss.ee'
	}
	eprintln('END receiver')
	s := c.name().plain()
	churn := ['q'.repeat(2), 'r'.repeat(2)]
	assert s == 'ss.ee' && churn.len == 2
}

fn main() {
	run() or { panic(err) }
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_or_result_receiver() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_or_result_receiver_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_or_result_receiver_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['receiver'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
