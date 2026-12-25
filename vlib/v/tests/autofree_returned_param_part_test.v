import os

// With -autofree, a function that returns a part of a by-value parameter returns a copy, also
// when a caller passes a value whose parts it owns. The caller still frees its argument.
const autofree_returned_param_part_source = "import os

struct Item {
	name string
}

struct Box {
	items []Item
}

fn items_of(b Box) []Item {
	return b.items
}

fn (b Box) checked() ![]Item {
	if b.items.len == 0 {
		return error('empty')
	}
	return b.items
}

fn first(b Box) Item {
	return b.items[0]
}

fn from_field(item Item) []Item {
	b := Box{[item]}
	items := items_of(b)
	return items
}

fn from_method(item Item) ![]Item {
	b := Box{[item, item]}
	return b.checked()!
}

fn from_element(item Item) Item {
	b := Box{[item]}
	return first(b)
}

fn run(n int) int {
	item := Item{'n'.repeat(n)}
	b := from_method(item) or { return 0 }
	c := from_element(item)
	assert b[1].name == item.name && c.name == item.name
	return b.len
}

fn main() {
	n := os.args.len + 20
	mut total := 0
	eprintln('BEGIN parts')
	for _ in 0 .. 3 {
		total += run(n)
	}
	eprintln('END parts')
	item := Item{'n'.repeat(n)}
	a := from_field(item)
	assert a.len == 1 && a[0].name == item.name
	assert total == 6
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_param_part() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_param_part_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_param_part_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['parts'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
