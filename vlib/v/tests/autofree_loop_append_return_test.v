import os

// A function that appends to a local array in a loop and returns it gives the
// caller the whole array, not only its first element, so the caller frees the
// array and every element in it.
const autofree_loop_append_return_source = "struct Index {
	name string
}

struct St {
	indexes map[string]Index
}

fn (i Index) violation() IError {
	return error('dup \${i.name}')
}

fn table_indexes(f St, id int) []Index {
	mut out := []Index{}
	for _, index in f.indexes {
		out << index
	}
	return out
}

fn check(f St, id int) ! {
	items := table_indexes(f, id)
	for i in 0 .. items.len {
		if items[i].name.len > 10 {
			return items[i].violation()
		}
	}
}

fn main() {
	mut m := map[string]Index{}
	m['x'] = Index{'a'.repeat(2)}
	m['y'] = Index{'b'.repeat(2)}
	f := St{m}
	eprintln('BEGIN check')
	check(f, 1) or { panic(err) }
	eprintln('END check')
	assert f.indexes.len == 2
	assert f.indexes['x'].name == 'aa'
}
"

// The caller is checked before the function that builds the array (as a parallel
// checker worker may do), the loop runs over an array field, and each iteration
// appends its value twice. Every element is an independent clone of the loop value.
const autofree_loop_append_return_array_source = "struct Item {
	name string
}

struct Holder {
	items []Item
}

fn check(h Holder) int {
	r := twice(h)
	return r.len + r[3].name.len
}

fn twice(h Holder) []Item {
	mut out := []Item{}
	for x in h.items {
		out << x
		out << x
	}
	return out
}

fn main() {
	h := Holder{[Item{'a'.repeat(2)}, Item{'b'.repeat(2)}]}
	eprintln('BEGIN check')
	assert check(h) == 6
	eprintln('END check')
	assert h.items[1].name == 'bb'
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn run_traced(name string, src string) []string {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, src) or { panic(err) }
	mut outputs := []string{}
	for jobs in ['1', '2', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		outputs << out.output
	}
	return outputs
}

fn test_autofree_frees_array_appended_in_loop_and_returned() {
	assert_check_frees_all('autofree_loop_append_return', autofree_loop_append_return_source)
	assert_check_frees_all('autofree_loop_append_return_array',
		autofree_loop_append_return_array_source)
}

fn assert_check_frees_all(name string, src string) {
	for output in run_traced(name, src) {
		check := region(output, 'check')
		allocs := check.split_into_lines().filter(it.starts_with('_v_malloc')
			|| it.starts_with('malloc_noscan')).len
		assert allocs > 0, output
		assert check.count('free ptr:') == allocs, output
	}
}
