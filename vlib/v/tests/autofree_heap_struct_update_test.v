import os

// `&Item{...item}` copies the fields of `item`, which is freed by its own owner.
const autofree_heap_struct_update_source = "import os

struct Item {
	names []string
	text  string
	n     int
}

struct List {
mut:
	items []&Item
}

fn new_item(n int) Item {
	return Item{
		names: ['a'.repeat(n)]
		text:  'b'.repeat(n)
	}
}

// This reuses storage that was freed by mistake.
fn reuse(n int) {
	other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
	assert other.len == 3
}

fn (mut l List) add(item Item) {
	l.items << &Item{
		...item
		n: 7
	}
}

fn (mut l List) add_with_text(item Item, text string) {
	l.items << &Item{
		...item
		text: text
	}
}

fn (item Item) with_number(n int) &Item {
	return &Item{
		...item
		n: n
	}
}

fn from_local(n int) &Item {
	item := new_item(n)
	return &Item{
		...item
		n: 3
	}
}

fn check(n int) {
	name := 'a'.repeat(n)
	text := 'b'.repeat(n)
	mut l := List{}
	item := new_item(n)
	l.add(item)
	l.add(new_item(n))
	l.add_with_text(item, 'c'.repeat(n))
	l.items << item.with_number(5)
	l.items << new_item(n).with_number(6)
	l.items << from_local(n)
	{
		inner := new_item(n)
		l.add(inner)
	}
	reuse(n)
	for i, x in l.items {
		assert x.names == [name]
		assert x.text == if i == 2 { 'c'.repeat(n) } else { text }
	}
	assert l.items.map(it.n) == [7, 7, 0, 5, 6, 3, 7]
	assert item.names == [name]
	assert item.text == text
}

fn main() {
	n := os.args.len + 3
	for _ in 0 .. 3 {
		check(n)
	}
	println('ok')
}
"

fn test_autofree_heap_struct_update() {
	root := os.join_path(os.vtmp_dir(), 'autofree_heap_struct_update_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_heap_struct_update_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}
