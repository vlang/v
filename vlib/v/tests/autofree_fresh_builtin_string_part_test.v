import os

// With -autofree, the result of a builtin such as to_upper() is freed after it is copied
// by a `+` or an interpolation, or read by the function that it is an argument of.
const autofree_fresh_builtin_string_part_source = "module main

fn length(s string) int {
	return s.len
}

fn shout(s string) string {
	return s.to_upper() + '!'
}

fn same(s string) string {
	return s
}

struct Table {
mut:
	rows [][]string
}

fn (mut t Table) add(row []string) {
	t.rows << row
}

fn make_row(s string) []string {
	return [s.repeat(2), s.to_upper()]
}

fn main() {
	n := 3
	eprintln('BEGIN plus')
	for _ in 0 .. 2 {
		a := 'x\${n}'
		b := a.to_upper() + a.repeat(2)
		assert b == 'X3x3x3'
	}
	eprintln('END plus')
	eprintln('BEGIN interpolation')
	for _ in 0 .. 2 {
		a := 'x\${n}'
		b := '\${a.to_upper()}!\${a.to_lower()}'
		assert b == 'X3!x3'
	}
	eprintln('END interpolation')
	eprintln('BEGIN hoisted')
	for _ in 0 .. 2 {
		b := shout('x\${n}') + 'q'
		c := '\${shout('y\${n}')}\${shout('z\${n}')}'
		assert b == 'X3!q' && c == 'Y3!Z3!'
	}
	eprintln('END hoisted')
	kept := 'k\${n}'
	joined := same(kept) + '-' + same(kept)
	assert joined == 'k3-k3' && kept == 'k3'
	eprintln('BEGIN argument')
	for _ in 0 .. 2 {
		a := 'x\${n}'
		assert length(a.to_upper()) == 2
	}
	eprintln('END argument')
	eprintln('BEGIN element')
	for _ in 0 .. 2 {
		a := 'x\${n}'
		mut t := Table{}
		t.add(make_row(a))
		t.add(make_row(a))
		assert t.rows[1] == ['x3x3', 'X3']
	}
	eprintln('END element')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_fresh_builtin_string_part() {
	root := os.join_path(os.vtmp_dir(), 'autofree_fresh_builtin_string_part_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_fresh_builtin_string_part_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['plus', 'interpolation', 'argument', 'element', 'hoisted'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
