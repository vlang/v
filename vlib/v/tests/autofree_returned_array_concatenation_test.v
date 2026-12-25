import os

// With -autofree, a returned array is freed by the caller when each element is new storage.
// A concatenation such as `l + s` is a new string, also when `l` is a parameter.
const autofree_returned_array_concatenation_source = "module main

struct Val {
	s string
}

fn count(row []Val) int {
	return row.len
}

fn literal(l string, i int) []Val {
	return [Val{l.repeat(2)}, Val{l + i.str()}]
}

fn appended(l string, i int) []Val {
	mut row := [Val{l.repeat(2)}]
	row << [Val{l.to_upper()}, Val{l + i.str()}]
	return row
}

fn names(l string) []string {
	mut row := [l.repeat(2)]
	row << [l + 'q', 'z']
	return row
}

fn run(n int) ! {
	f := fn (n int) int {
		return count(literal('abc', n))
	}
	eprintln('BEGIN literal')
	for _ in 0 .. 2 {
		r := literal('abc', n)
		assert r[1].s == 'abc3'
	}
	eprintln('END literal')
	eprintln('BEGIN argument')
	for _ in 0 .. 2 {
		size := count(literal('abc', n))
		assert size == 2
	}
	eprintln('END argument')
	eprintln('BEGIN appended')
	for _ in 0 .. 2 {
		r := appended('abc', n)
		assert r[0].s == 'abcabc' && r[2].s == 'abc3'
	}
	eprintln('END appended')
	eprintln('BEGIN names')
	for _ in 0 .. 2 {
		r := names('abc')
		assert r[1] == 'abcq' && r[2] == 'z'
	}
	eprintln('END names')
	eprintln('BEGIN fn_literal')
	for _ in 0 .. 2 {
		size := f(n)
		assert size == 2
	}
	eprintln('END fn_literal')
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

fn test_autofree_returned_array_concatenation() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_array_concatenation_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_array_concatenation_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['literal', 'argument', 'appended', 'names', 'fn_literal'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

// An alias of `string` can have its own `+` that returns an operand. The array then holds
// storage of the caller, which must not free it with the array.
const autofree_returned_array_overloaded_plus_source = "module main

import os

type Name = string

fn (a Name) + (b Name) Name {
	if a.len > 3 {
		return a
	}
	return Name(string(a).repeat(2))
}

struct Row {
	name Name
}

fn direct(l Name) []Name {
	return [l + 'x']
}

fn nested(l Name) []Name {
	return [l + 'x' + 'y']
}

fn in_struct(l Name) []Row {
	return [Row{l + 'x'}]
}

fn from_field(row Row) []Row {
	return [Row{
		name: row.name + 'x'
	}]
}

fn generic[T](l T) []T {
	return [l + 'x']
}

fn use(l Name) {
	a := direct(l)
	assert string(a[0]) == 'namename'
	b := nested(l)
	assert string(b[0]) == 'namename'
	c := in_struct(l)
	assert string(c[0].name) == 'namename'
	d := from_field(Row{l})
	assert string(d[0].name) == 'namename'
	e := generic(l)
	assert string(e[0]) == 'namename'
}

fn main() {
	// A run-time argument, because a constant would be folded to a literal.
	n := Name(os.args[1].repeat(2))
	eprintln('NAME ' + u64(n.str).hex())
	for _ in 0 .. 3 {
		use(n)
		println(string(n))
	}
	eprintln('DONE')
}
"

fn test_autofree_returned_array_overloaded_plus() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_array_overloaded_plus_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_array_overloaded_plus_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', 'run', source, 'name'])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.count('namename\n') == 3, '${jobs}: ${out.output}'
		address := out.output.all_after('NAME ').all_before('\n')
		assert address.len > 4, out.output
		before_end := out.output.all_before('DONE')
		assert !before_end.contains('free ptr: 0x${address}\n'), '${jobs}: ${out.output}'
	}
}
