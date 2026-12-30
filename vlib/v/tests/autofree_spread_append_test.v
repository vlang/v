import os

// `a << ...b` copies the elements of `b`, which `b` still frees at the end of its scope.
const autofree_spread_append_source = "struct Item {
	name string
}

struct Holder {
	names []string
}

fn make(n int) []string {
	return ['a'.repeat(n), 'b'.repeat(n)]
}

fn append_local(n int) {
	values := make(n)
	mut all := []string{}
	all << ...values
	assert all == values
}

fn append_structs(n int) {
	values := [Item{'a'.repeat(n)}, Item{'b'.repeat(n)}]
	mut all := []Item{}
	all << ...values
	assert all[1].name == values[1].name
}

fn append_field(n int) {
	h := Holder{make(n)}
	mut all := []string{}
	all << ...h.names
	assert all == h.names
}

fn append_slice(n int) {
	values := make(n)
	mut all := []string{}
	all << ...values[1..]
	assert all[0] == values[1]
}

fn append_call(n int) {
	mut all := []string{}
	all << ...make(n)
	assert all.len == 2
}

fn append_itself(n int) {
	mut all := make(n)
	all << ...all
	assert all[0] == all[2]
}

fn insert_spread(n int) {
	values := make(n)
	mut all := make(n + 1)
	all.insert(1, ...values)
	assert all[1] == values[0]
}

fn prepend_spread(n int) {
	values := make(n)
	mut all := make(n + 1)
	all.prepend(...values)
	assert all[1] == values[1]
}

fn map_value(n int) {
	values := make(n)
	mut m := map[string][]string{}
	m['k'] << ...values
	assert m['k'] == values
}

fn main() {
	eprintln('BEGIN local')
	append_local(3)
	eprintln('END local')
	eprintln('BEGIN structs')
	append_structs(3)
	eprintln('END structs')
	eprintln('BEGIN field')
	append_field(3)
	eprintln('END field')
	eprintln('BEGIN slice')
	append_slice(3)
	eprintln('END slice')
	eprintln('BEGIN call')
	append_call(3)
	eprintln('END call')
	eprintln('BEGIN itself')
	append_itself(3)
	eprintln('END itself')
	eprintln('BEGIN insert')
	insert_spread(3)
	eprintln('END insert')
	eprintln('BEGIN prepend')
	prepend_spread(3)
	eprintln('END prepend')
	eprintln('BEGIN map')
	map_value(3)
	eprintln('END map')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_spread_append() {
	root := os.join_path(os.vtmp_dir(), 'autofree_spread_append_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_spread_append_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['local', 'structs', 'field', 'slice', 'call', 'itself', 'insert', 'prepend',
			'map'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
