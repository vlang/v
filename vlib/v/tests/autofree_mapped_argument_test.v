import os

// `length(rows.map(it.id()))` and `list << rows.filter(it.size > 1)` free the new array.
const autofree_mapped_argument_source = "import os

struct Row {
	name string
	size int
}

struct Store {
mut:
	names []string
}

fn (r Row) id() string {
	return 'id' + r.name
}

fn (mut s Store) set(names []string) {
	s.names = names
}

fn rows(n int) []Row {
	return [Row{'a'.repeat(n), 1}, Row{'b'.repeat(n), 2}]
}

fn length(names []string) int {
	return names.len
}

fn sizes(list []Row) int {
	return list.len
}

fn first(names []string) string {
	return names[0]
}

fn run(n int) int {
	list := rows(n)
	mut sum := length(list.map(it.id())) + length(list.map(it.name))
	sum += sizes(list.filter(it.size > 1)) + length(rows(n).map(it.id()))
	sum += length(list.filter(it.size > 0).map(it.id()))
	if 'x' in list.map(it.id()) {
		sum += 100
	}
	mut names := ['x']
	names << list.map(it.id())
	names << names.filter(it.len > 1)
	mut found := []Row{}
	found << list.filter(it.size > 1)
	assert names.len == 5 && names[4] == 'id' + 'b'.repeat(n)
	assert found.len == 1 && found[0].name == 'b'.repeat(n)
	return sum
}

fn check(n int) {
	list := rows(n)
	mut store := Store{}
	store.set(list.map(it.id()))
	name := first(list.map(it.name))
	assert store.names == ['id' + 'a'.repeat(n), 'id' + 'b'.repeat(n)]
	assert name == 'a'.repeat(n)
	assert list[1].name == 'b'.repeat(n)
}

fn main() {
	n := os.args.len + 3
	run(n)
	eprintln('BEGIN')
	mut sum := 0
	for _ in 0 .. 3 {
		sum += run(n)
	}
	eprintln('END')
	assert sum == 3 * run(n)
	check(n)
	println('ok')
}
"

fn test_autofree_mapped_argument() {
	root := os.join_path(os.vtmp_dir(), 'autofree_mapped_argument_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_mapped_argument_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN').all_before('END').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}
