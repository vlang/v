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
