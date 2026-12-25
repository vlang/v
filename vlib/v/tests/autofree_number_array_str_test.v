import os

// With -autofree, `a.str()` of an array frees the partial strings that it builds, and the caller
// frees the result. A program's own `str` method can return a string that it keeps.
const autofree_number_array_str_source = "import os
struct Foo {
	name string
}

fn (f []Foo) str() string {
	return f[0].name
}

fn main() {
	foos := [Foo{'x'.repeat(os.args.len)}]
	for _ in 0 .. 3 {
		s := foos.str()
		assert s == 'x' && foos.str() == 'x'
	}
	assert foos[0].name == 'x'
	n := os.args.len
	a := [n, 2, 3]
	b := [f64(n), 2.5]
	c := [n > 0, false]
	d := ['x'.repeat(n), 'y']
	e := [[n, 2], [3]]
	h := [u8(n), 2]
	z := []int{}
	eprintln('BEGIN local')
	for _ in 0 .. 3 { s := a.str() assert s == '[1, 2, 3]' }
	eprintln('END local')
	eprintln('BEGIN arg')
	for _ in 0 .. 3 { eprintln(a.str()) }
	eprintln('END arg')
	eprintln('BEGIN len')
	for _ in 0 .. 3 { assert a.str().len == 9 }
	eprintln('END len')
	eprintln('BEGIN f64')
	for _ in 0 .. 3 { s := b.str() assert s.len == 10 }
	eprintln('END f64')
	eprintln('BEGIN bool')
	for _ in 0 .. 3 { s := c.str() assert s == '[true, false]' }
	eprintln('END bool')
	eprintln('BEGIN str')
	for _ in 0 .. 3 { s := d.str() assert s.len == 10 }
	eprintln('END str')
	eprintln('BEGIN nest')
	for _ in 0 .. 3 { s := e.str() assert s == '[[1, 2], [3]]' }
	eprintln('END nest')
	eprintln('BEGIN byte')
	for _ in 0 .. 3 { s := h.str() assert s.len == 6 }
	eprintln('END byte')
	eprintln('BEGIN empty')
	for _ in 0 .. 3 { s := z.str() assert s == '[]' }
	eprintln('END empty')
	assert d[0] == 'x'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_number_array_str() {
	root := os.join_path(os.vtmp_dir(), 'autofree_number_array_str_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_number_array_str_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['local', 'arg', 'len', 'f64', 'bool', 'str', 'nest', 'byte', 'empty'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
