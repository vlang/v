import os

// A function that returns a part of a local gives its caller a value that it does not free.
const autofree_returned_local_part_source = "struct Name {
	text  string
	parts []string
}

struct Inner {
	name ?Name
}

struct Item {
	name  ?Name
	text  ?string
	list  ?[]string
	inner Inner
}

type Value = Item | string

struct Leaf {
	text string
}

struct Pair {
	text string
	next &Tree
}

type Tree = Leaf | Pair

fn double(text string) string {
	return text.repeat(2)
}

fn new_name(text string) Name {
	return Name{double(text), [double(text)]}
}

fn new_item() Item {
	return Item{
		name:  new_name('n')
		text:  double('t')
		list:  [double('l')]
		inner: Inner{new_name('i')}
	}
}

fn name_of() !Name {
	item := new_item()
	return item.name or { error('no name') }
}

fn cast_name() !Name {
	item := Value(new_item()) as Item
	return item.name or { error('no name') }
}

fn inner_name() Name {
	item := new_item()
	return item.inner.name or { Name{} }
}

fn text_of() !string {
	item := new_item()
	return item.text or { error('no text') }
}

fn list_of() []string {
	item := new_item()
	return item.list or { []string{} }
}

fn text_of_name() string {
	item := new_item()
	return (item.name or { Name{} }).text
}

fn use_or() {
	first := name_of() or { Name{} }
	assert first.text == 'nn' && first.parts == ['nn']
	second := cast_name() or { Name{} }
	assert second.text == 'nn'
	third := inner_name()
	assert third.text == 'ii'
	fourth := text_of() or { '' }
	assert fourth == 'tt'
	fifth := list_of()
	assert fifth == ['ll']
	sixth := text_of_name()
	assert sixth == 'nn'
}

fn new_tree() Tree {
	leaf := Tree(Leaf{double('p')})
	return Tree(Pair{double('f'), &leaf})
}

fn tree_text(tree Tree) string {
	return match tree {
		Leaf { tree.text.clone() }
		Pair { tree.text + tree_text(tree.next) }
	}
}

fn main() {
	eprintln('BEGIN or')
	use_or()
	use_or()
	eprintln('END or')
	for _ in 0 .. 3 {
		tree := new_tree()
		assert tree_text(tree) == 'ffpp'
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_local_part() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_local_part_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_local_part_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['or'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
