import os

// With -autofree, `list << s.bytes()` frees the buffer of the new array after the append copies
// its elements. The same is true for the other string methods that return a new array.
const autofree_append_string_method_array_source = "module main

fn encode(s string) []u8 {
	return s.bytes()
}

fn same(b []u8) []u8 {
	return b
}

fn run(l string) {
	eprintln('BEGIN bytes')
	for _ in 0 .. 2 {
		mut b := []u8{cap: 40}
		b << l.bytes()
		b << encode(l)
		assert b.len == 6 && b[1] == `b` && b[5] == `c`
	}
	eprintln('END bytes')
	eprintln('BEGIN strings')
	for _ in 0 .. 2 {
		mut s := []string{cap: 40}
		s << l.split('b')
		s << l.split_any('b')
		s << l.split_nth('b', 2)
		s << l.split_n('b', 2)
		s << l.rsplit('b')
		s << l.split_into_lines()
		s << l.fields()
		assert s.len == 12
		assert s[0] == 'a' && s[1] == 'c' && s[8] == 'c' && s[11] == 'abc'
	}
	eprintln('END strings')
	eprintln('BEGIN runes')
	for _ in 0 .. 2 {
		mut r := []rune{cap: 40}
		r << l.runes()
		assert r.len == 3 && r[2] == `c`
	}
	eprintln('END runes')
	// This array has another owner, so the append must not free it.
	owner := l.bytes()
	mut b := []u8{}
	b << same(owner)
	churn := ['q'.repeat(3), 'r'.repeat(3)]
	assert owner.len == 3 && owner[0] == `a` && owner[2] == `c`
	assert b == owner && churn.len == 2
}

fn main() {
	run('abc')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_append_string_method_array() {
	root := os.join_path(os.vtmp_dir(), 'autofree_append_string_method_array_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_append_string_method_array_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['bytes', 'strings', 'runes'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
