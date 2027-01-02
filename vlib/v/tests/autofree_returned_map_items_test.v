import os

// `m.keys()` and `m.values()` copy the items of the map, and `l << *item` copies the value behind the
// pointer, so the caller frees the result.
const autofree_map_items_source = "@[heap]
struct Item {
	name string
	tags []string
}

struct Ref {
	name string
	item &Item
}

fn values(n int) []string {
	m := {
		'a': 'x'.repeat(n)
		'b': 'y'.repeat(n)
	}
	return m.values()
}

fn keys(n int) []string {
	m := {
		'k'.repeat(n): n
	}
	return m.keys()
}

fn numbers(m map[string]int) []int {
	return m.values()
}

fn lists(m map[string][]string) [][]string {
	return m.values()
}

fn refs(m map[string]Ref) []Ref {
	return m.values()
}

fn filled(n int) map[string]string {
	mut m := map[string]string{}
	for i in 0 .. n {
		m['m'.repeat(i + 1)] = 'n'.repeat(n)
		if i > 0 {
			m['last'] = 'o'.repeat(i)
		}
	}
	return m
}

fn first(m map[string][]string) []string {
	return m.values()[0]
}

fn copies(item &Item) []Item {
	mut l := []Item{}
	l << *item
	l << *item
	return l
}

fn run(item &Item) int {
	counts := {
		'n': 1
	}
	mut n := values(3).len + keys(2).len + numbers(counts).len
	m := {
		'a': ['x'.repeat(2), 'y'.repeat(3)]
	}
	for list in lists(m) {
		n += list.len
	}
	n += filled(3).len + m.values().len + m.keys().len + m.values()[0].len
	if m.values().any(it.len == 2) {
		n++
	}
	for list in m.values() {
		n += list.len
	}
	for value in values(2) {
		n += value.len
	}
	r := {
		'r': Ref{'z'.repeat(2), item}
	}
	n += refs(r).len
	for copy in copies(item) {
		n += copy.name.len + copy.tags.len
	}
	return n + m['a'].len + r.len
}

fn main() {
	item := Item{'i'.repeat(3), ['t'.repeat(2)]}
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run(&item)
	}
	eprintln('END')
	// A buffer that was freed too early is used again here.
	more := ['x'.repeat(3), 'y'.repeat(2)]
	assert more.len == 2 && item.name == 'iii' && item.tags == ['tt']
	assert values(1) == ['x', 'y'] && keys(2) == ['kk']
	assert filled(2)['mm'] == 'nn' && filled(3)['last'] == 'oo'
	assert copies(&item)[1].tags == ['tt']
	assert first({
		'a': ['zz']
	}) == ['zz']
	assert total == 99
	println('ok')
}
"

fn test_autofree_frees_returned_map_items_and_dereferenced_values() {
	root := os.join_path(os.vtmp_dir(), 'autofree_map_items_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_map_items_source) or { panic(err) }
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
