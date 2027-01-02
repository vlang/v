import os

// A number that is read from a temporary, also through an `or` block, frees the temporary.
const autofree_projection_through_or_source = "struct Ident {
	start i64
	name  string
}

struct Column {
	name     string
	size     int
	identity ?Ident
}

struct Table {
	columns []Column
}

fn table() Table {
	return Table{
		columns: [
			Column{
				name:     'a'.repeat(3)
				size:     3
				identity: Ident{5, 's'.repeat(2)}
			},
			Column{
				name: 'b'.repeat(4)
				size: 4
			},
		]
	}
}

fn (t &Table) find(n int) ?Column {
	if n < t.columns.len {
		return t.columns[n]
	}
	return none
}

fn (t &Table) get(n int) Column {
	return t.columns[n]
}

fn (t &Table) start(n int) i64 {
	return ((t.find(n) or { return -1 }).identity or { return -2 }).start
}

fn (t &Table) start_or_zero(n int) i64 {
	return ((t.find(n) or { Column{} }).identity or { Ident{} }).start
}

fn (t &Table) propagated(n int) ?i64 {
	return t.find(n)?.identity?.start
}

fn sizes(n int) []int {
	return []int{len: n, init: index + 1}
}

fn use_number(t &Table) {
	size := t.get(1).size
	assert size == 4
}

fn use_found(t &Table) {
	start := t.start(0)
	assert start == 5
}

fn use_no_identity(t &Table) {
	start := t.start(1)
	missing := t.start(2)
	assert start == -2 && missing == -1
}

fn use_fallbacks(t &Table) {
	mut sum := i64(0)
	for i in 0 .. 3 {
		sum += t.start_or_zero(i)
	}
	assert sum == 5
}

fn use_propagated(t &Table) {
	first := t.propagated(0) or { -3 }
	second := t.propagated(1) or { -3 }
	assert first == 5 && second == -3
}

fn use_loop(t &Table) {
	mut sum := i64(0)
	for i in 0 .. 4 {
		sum += (t.get(i % 2).identity or { continue }).start
	}
	assert sum == 10
}

fn use_element(t &Table) {
	second := sizes(t.columns.len)[1]
	assert second == 2
}

fn main() {
	t := table()
	eprintln('BEGIN number')
	use_number(&t)
	eprintln('END number')
	eprintln('BEGIN found')
	use_found(&t)
	eprintln('END found')
	eprintln('BEGIN no_identity')
	use_no_identity(&t)
	eprintln('END no_identity')
	eprintln('BEGIN fallbacks')
	use_fallbacks(&t)
	eprintln('END fallbacks')
	eprintln('BEGIN propagated')
	use_propagated(&t)
	eprintln('END propagated')
	eprintln('BEGIN loop')
	use_loop(&t)
	eprintln('END loop')
	eprintln('BEGIN element')
	use_element(&t)
	eprintln('END element')
	name := t.columns[0].name
	assert name == 'aaa'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_projection_through_or() {
	root := os.join_path(os.vtmp_dir(), 'autofree_projection_through_or_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_projection_through_or_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['number', 'found', 'no_identity', 'fallbacks', 'propagated', 'loop', 'element'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
