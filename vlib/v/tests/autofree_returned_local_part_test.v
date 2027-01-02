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
	backup Name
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

fn backup_text() string {
	item := Item{
		backup: new_name('b')
	}
	return item.text or { item.backup.text }
}

fn backup_list() []string {
	item := Item{
		backup: new_name('b')
	}
	return item.list or {
		name := item.name or { Name{} }
		if name.text.len > 0 { name.parts } else { item.backup.parts }
	}
}

fn backup_name() Name {
	item := Item{
		backup: new_name('b')
	}
	return item.name or { (item.backup) }
}

fn count_and_text() (int, string) {
	item := new_item()
	return 1, (item.name or { Name{} }).text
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
	seventh := backup_text()
	assert seventh == 'bb'
	eighth := backup_list()
	assert eighth == ['bb']
	ninth := backup_name()
	assert ninth.text == 'bb' && ninth.parts == ['bb']
	count, tenth := count_and_text()
	assert count == 1 && tenth == 'nn'
}

fn new_tree() Tree {
	leaf := Tree(Leaf{double('p')})
	return Tree(Pair{double('f'), &leaf})
}

// Only one slot uses the local, so the address keeps its storage.
fn tree_and_count() (Tree, int) {
	leaf := Tree(Leaf{double('p')})
	return Tree(Pair{double('f'), &leaf}), 1
}

fn text_and_tree() (string, Tree) {
	leaf := Tree(Leaf{double('p')})
	return double('t'), Tree(Pair{double('f'), &leaf})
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
		second, count := tree_and_count()
		assert tree_text(second) == 'ffpp' && count == 1
		text, third := text_and_tree()
		assert tree_text(third) == 'ffpp' && text == 'tt'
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

// Another slot of the return gives the local too, and only one of them can take its storage.
fn test_autofree_returned_local_and_its_address_in_a_sum() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_local_and_address_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'struct Leaf {
	text string
}

struct Pair {
	text string
	next &Tree
}

type Tree = Leaf | Pair

fn both() (Tree, Tree) {
	leaf := Tree(Leaf{"p".repeat(2)})
	return Tree(Pair{"f".repeat(2), &leaf}), leaf
}

struct Note {
	text  string
	title ?string
}

struct Ref {
	next &Note
}

type Link = Note | Ref

fn link_and_title() (Link, string) {
	note := Note{"p".repeat(2), "t".repeat(2)}
	return Link(Ref{&note}), note.title or { note.text }
}

fn main() {
	_, leaf := both()
	_, title := link_and_title()
	println("\${leaf} \${title}")
}
') or {
		panic(err)
	}
	out := os.exec([@VEXE, '-no-retry-compilation', '-autofree', '-gc', 'none', '-o',
		os.join_path(root, 'main.c'), source])
	assert out.exit_code != 0, out.output
	assert out.output.contains('cannot move `leaf` because it is borrowed by `both__return_0.next`'), out.output
	assert out.output.contains('because `note` is borrowed by `link_and_title__return_0.next`'), out.output
}
