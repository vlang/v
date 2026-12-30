import os

// `return item` of a `&Item` as an `!Item` copies the struct, like `return *item`.
const autofree_return_reference_as_value_source = "import os

struct Item {
	name string
	tags []string
}

struct Holder {
	one   &Item
	items []&Item
}

fn new_item(n int) &Item {
	return &Item{
		name: 'a'.repeat(n)
		tags: ['b'.repeat(n)]
	}
}

// This reuses storage that was freed by mistake.
fn reuse(n int) {
	other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
	assert other.len == 3
}

fn find(items map[string]&Item, key string) !Item {
	if item := items[key] {
		return item
	}
	return error('no item')
}

fn from_param(item &Item) !Item {
	return item
}

fn (item &Item) copy() !Item {
	return item
}

fn (h &Holder) field() !Item {
	return h.one
}

fn (h &Holder) element(i int) !Item {
	return h.items[i]
}

fn first(items []&Item) !Item {
	for item in items {
		return item
	}
	return error('no items')
}

fn check_item(item Item, n int) {
	assert item.name == 'a'.repeat(n)
	assert item.tags == ['b'.repeat(n)]
}

fn check(n int) {
	items := {
		'x': new_item(n)
	}
	for _ in 0 .. 3 {
		item := find(items, 'x') or { panic(err) }
		reuse(n)
		check_item(item, n)
	}
	if _ := find(items, 'y') {
		assert false
	}
	h := Holder{
		one:   new_item(n)
		items: [new_item(n)]
	}
	for _ in 0 .. 3 {
		check_item(from_param(h.one) or { panic(err) }, n)
		check_item(h.one.copy() or { panic(err) }, n)
		a := h.field() or { panic(err) }
		b := h.element(0) or { panic(err) }
		c := first(h.items) or { panic(err) }
		reuse(n)
		check_item(a, n)
		check_item(b, n)
		check_item(c, n)
	}
	check_item(*h.one, n)
	check_item(*h.items[0], n)
}

fn main() {
	n := os.args.len + 3
	for _ in 0 .. 3 {
		check(n)
	}
	println('ok')
}
"

fn test_autofree_return_reference_as_value() {
	root := os.join_path(os.vtmp_dir(), 'autofree_return_reference_as_value_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_return_reference_as_value_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}
