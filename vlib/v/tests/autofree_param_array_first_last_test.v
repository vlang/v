import os

// With -autofree, `types.first()` and `types.last()` read an element of the
// parameter, as `types[i]` does. So a function that also stores a clone of
// `types` still borrows it, and the caller frees the array literal.
const autofree_param_array_first_last_source = "module main

struct Typ {
	name string
}

struct Holder {
	types []Typ
	n     int
}

fn keep_last(types []Typ) Holder {
	return Holder{
		types: types
		n:     types.last().name.len
	}
}

fn keep_first(types []Typ) Holder {
	return Holder{
		types: types
		n:     types.first().name.len
	}
}

fn with_last(i int) int {
	a := Typ{'a'.repeat(i + 1)}
	b := Typ{'b'.repeat(i + 2)}
	h := keep_last([a, b])
	return h.n + a.name.len
}

fn with_first(i int) int {
	a := Typ{'a'.repeat(i + 1)}
	b := Typ{'b'.repeat(i + 2)}
	h := keep_first([a, b])
	return h.n + b.name.len
}

fn main() {
	mut total := 0
	eprintln('BEGIN last')
	for i in 0 .. 3 {
		total += with_last(i)
	}
	eprintln('END last')
	eprintln('BEGIN first')
	for i in 0 .. 3 {
		total += with_first(i)
	}
	eprintln('END first')
	println(if total == 30 { 'ok' } else { total.str() })
}
"

// A field read through `p.first()` or `p.last()` addresses the storage of the array. When a
// generic function makes a `&int` of it, the array literal must outlive the call.
const autofree_param_array_borrowed_field_source = "module main

struct Item {
	name string
	n    int
}

struct RefHolder {
	r &int = unsafe { nil }
}

fn copy_last[X](p []X) int {
	return p.last().n
}

fn return_last[X](p []X) &int {
	return p.last().n
}

fn field_first[X](p []X) RefHolder {
	return RefHolder{
		r: p.first().n
	}
}

fn append_last[X](p []X, mut refs []&int) {
	refs << p.last().n
}

fn mk(i int) Item {
	return Item{'n'.repeat(i + 3), i + 5}
}

fn run(i int) {
	mut refs := []&int{cap: 1}
	eprintln('BEGIN copy_last')
	copied := copy_last([mk(i), mk(i + 1)])
	eprintln('END copy_last')
	eprintln('BEGIN return_last')
	returned := return_last([mk(i), mk(i + 1)])
	eprintln('END return_last')
	eprintln('BEGIN field_first')
	field := field_first([mk(i), mk(i + 1)])
	eprintln('END field_first')
	eprintln('BEGIN append_last')
	append_last([mk(i), mk(i + 1)], mut refs)
	eprintln('END append_last')
	mut churn := [][]Item{}
	for j in 0 .. 16 {
		churn << [mk(j + 20), mk(j + 21)]
	}
	assert churn.len == 16
	assert copied == 7
	assert *returned == 7
	assert *field.r == 6
	assert *refs[0] == 7
}

fn main() {
	run(1)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_param_array_first_last() {
	root := os.join_path(os.vtmp_dir(), 'autofree_param_array_first_last_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_param_array_first_last_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['first', 'last'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

fn test_autofree_keeps_param_array_with_borrowed_field() {
	root := os.join_path(os.vtmp_dir(), 'autofree_param_array_borrowed_field_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_param_array_borrowed_field_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		assert region(out.output, 'copy_last').contains('free ptr:'), '${jobs}: ${out.output}'
		for name in ['return_last', 'field_first', 'append_last'] {
			r := region(out.output, name)
			assert r.contains('malloc'), '${jobs} ${name}: ${out.output}'
			assert !r.contains('free ptr:'), '${jobs} ${name}: ${out.output}'
		}
	}
}
