import os

// With -autofree, an array element that is read with an `or` block is a copy, as without the
// `or` block. The array still owns its element.
const autofree_array_or_read_copy_source = "module main

struct State {
	names []string
}

struct Conn {
mut:
	list []State
	strs []string
	arrs [][]string
	last State
}

fn count(c Conn, i int) int {
	s := c.list[i] or { State{} }
	return s.names.len
}

fn inner(c Conn, i int) int {
	a := c.arrs[i] or { []string{} }
	return a.len
}

fn text(c Conn, i int) int {
	s := c.strs[i] or { 'none' }
	return s.len
}

fn returned(c Conn, i int) State {
	return c.list[i] or { State{} }
}

fn propagated(c Conn, i int) !int {
	s := c.strs[i]!
	return s.len
}

fn (mut c Conn) store(i int) {
	c.last = c.list[i] or { State{} }
}

fn new_conn(n int) Conn {
	return Conn{
		list: [State{['x\${n}']}]
		strs: ['s\${n}']
		arrs: [['a\${n}', 'b\${n}']]
	}
}

fn run(n int) ! {
	c := new_conn(n)
	eprintln('BEGIN local')
	for _ in 0 .. 2 {
		assert count(c, 0) == 1 && count(c, 4) == 0
	}
	eprintln('END local')
	eprintln('BEGIN array')
	for _ in 0 .. 2 {
		assert inner(c, 0) == 2 && inner(c, 4) == 0
	}
	eprintln('END array')
	eprintln('BEGIN string')
	for _ in 0 .. 2 {
		assert text(c, 0) == 2 && text(c, 4) == 4
	}
	eprintln('END string')
	eprintln('BEGIN returned')
	for _ in 0 .. 2 {
		r := returned(c, 0)
		assert r.names == ['x3']
	}
	eprintln('END returned')
	eprintln('BEGIN propagated')
	for _ in 0 .. 2 {
		assert propagated(c, 0)! == 2
	}
	eprintln('END propagated')
	eprintln('BEGIN stored')
	for _ in 0 .. 2 {
		mut d := new_conn(n)
		d.store(0)
		assert d.last.names == ['x3'] && d.list[0].names == ['x3']
	}
	eprintln('END stored')
	churn := ['q'.repeat(2), 'r'.repeat(2)]
	assert c.list[0].names == ['x3'] && c.strs == ['s3'] && c.arrs[0] == ['a3', 'b3']
	assert churn.len == 2
}

fn main() {
	run(3)!
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_array_or_read_copy() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_or_read_copy_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_or_read_copy_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['local', 'array', 'string', 'returned', 'propagated', 'stored'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
