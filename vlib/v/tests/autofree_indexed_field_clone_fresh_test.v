import os

// A method that returns a local array of clones of map or array elements of its
// receiver (`t.names[key].clone()`) returns new strings, so the caller frees the array.
// The prescan types the receiver of the clone from the receiver of the method, since
// the method body may not be checked yet (VJOBS=4).
const autofree_indexed_field_clone_fresh_source = "module main

struct Tbl {
	cols  []string
	names map[string]string
	list  []string
}

fn use_map(t Tbl) int {
	names := t.map_names()
	return names.len
}

fn (t Tbl) map_names() []string {
	mut names := []string{}
	for c in t.cols {
		names << t.names[c].clone()
	}
	return names
}

fn use_array(t Tbl) int {
	names := t.array_names()
	return names.len
}

fn (t Tbl) array_names() []string {
	mut names := []string{}
	names << t.list[0].clone()
	return names
}

fn main() {
	t := Tbl{
		cols:  ['a', 'b']
		names: {
			'a': 'n'.repeat(2)
			'b': 'm'.repeat(2)
		}
		list:  ['l'.repeat(2)]
	}
	mut n := 0
	eprintln('BEGIN map')
	n += use_map(t)
	n += use_map(t)
	eprintln('END map')
	eprintln('BEGIN array')
	n += use_array(t)
	n += use_array(t)
	eprintln('END array')
	assert n == 6
	assert t.names['a'] == 'nn' && t.list[0] == 'll'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_frees_returned_clones_of_indexed_fields() {
	root := os.join_path(os.vtmp_dir(), 'autofree_indexed_field_clone_fresh_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_indexed_field_clone_fresh_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		for name in ['map', 'array'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
