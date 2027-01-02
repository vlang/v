import os

// A function that returns a part of a local gives its caller a value that it does not free.
const autofree_returned_local_part_source = "struct Name {
mut:
	text  string
	parts []string
}

struct Inner {
	name ?Name
}

struct Item {
	name   ?Name
	text   ?string
	list   ?[]string
	inner  Inner
	backup Name
}

type Value = Item | string

struct Leaf {
mut:
	text string
}

struct Pair {
	text string
	next &Tree
}

type Tree = Leaf | Pair

struct Ref {
	text string
	next &Leaf
}

type Link = Leaf | Ref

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
}

fn new_tree() Tree {
	leaf := Tree(Leaf{double('p')})
	return Tree(Pair{double('f'), &leaf})
}

// The slot with the address takes the storage of the local, so the other slot is a copy.
fn cast_and_local() (Tree, Tree) {
	leaf := Tree(Leaf{double('p')})
	return Tree(Pair{double('f'), &leaf}), leaf
}

fn local_and_cast() (Tree, Tree) {
	leaf := Tree(Leaf{double('p')})
	return leaf, Tree(Pair{double('f'), &leaf})
}

fn sum_and_local() (Tree, Tree) {
	leaf := Tree(Leaf{double('p')})
	return Pair{double('f'), &leaf}, leaf
}

fn struct_and_local() (Pair, Tree) {
	leaf := Tree(Leaf{double('p')})
	return Pair{double('f'), &leaf}, leaf
}

fn cast_and_branch(use_leaf bool) (Tree, Tree) {
	leaf := Tree(Leaf{double('p')})
	return Tree(Pair{double('f'), &leaf}), if use_leaf { leaf } else { Tree(Leaf{'z'}) }
}

fn cast_and_field() (Link, string) {
	leaf := Leaf{double('p')}
	return Link(Ref{double('f'), &leaf}), leaf.text
}

fn two_addresses() (Tree, Tree) {
	leaf := Tree(Leaf{double('p')})
	return Tree(Pair{double('f'), &leaf}), Tree(Pair{double('g'), &leaf})
}

struct Note {
	text ?string
}

struct NoteRef {
	next &Note
}

fn option_and_address() (?string, NoteRef) {
	note := Note{double('t')}
	return note.text, NoteRef{&note}
}

fn count_parts(name Name) ?int {
	return if name.parts.len == 1 { none } else { name.parts.len }
}

fn copy_and_error() ?([]string, string, int) {
	name := new_name('p')
	return name.parts, name.text, count_parts(name)?
}

fn rename(mut leaf Leaf) int {
	leaf.text = double('n')
	return 1
}

fn (mut leaf Leaf) try_rename() !string {
	rename(mut leaf)
	return double('r')
}

// The copy of the local has the changes of the slots before it, and not those after it.
fn change_and_local() (int, Leaf, Link) {
	mut leaf := Leaf{double('p')}
	return rename(mut leaf), leaf, Link(Ref{double('f'), &leaf})
}

fn address_change_and_local() !(Ref, string, Link) {
	mut leaf := Leaf{double('p')}
	return Ref{double('f'), &leaf}, leaf.try_rename()!, leaf
}

fn local_and_change() (Leaf, int, Ref) {
	mut leaf := Leaf{double('p')}
	return leaf, rename(mut leaf), Ref{double('f'), &leaf}
}

fn change_and_branch(use_leaf bool) (int, Leaf, Ref) {
	mut leaf := Leaf{double('p')}
	return rename(mut leaf), if use_leaf { leaf } else { Leaf{'z'} }, Ref{double('f'), &leaf}
}

fn change_and_field() (int, []string) {
	mut name := new_name('p')
	return name.add(), name.parts
}

fn (mut name Name) add() int {
	name.parts << double('n')
	return name.parts.len
}

fn check_changed() ! {
	count, leaf, link := change_and_local()
	assert count == 1 && leaf.text == 'nn' && link_text(link) == 'ffnn'
	ref, text, copied := address_change_and_local()!
	assert link_text(ref) == 'ffnn' && text == 'rr' && link_text(copied) == 'nn'
	before, _, changed := local_and_change()
	assert before.text == 'pp' && link_text(changed) == 'ffnn'
	_, branch, next := change_and_branch(true)
	assert branch.text == 'nn' && link_text(next) == 'ffnn'
	len, parts := change_and_field()
	assert len == 2 && parts == ['pp', 'nn']
	option, note := option_and_address()
	assert option or { '' } == 'tt' && note.next.text or { '' } == 'tt'
}

// Each of these functions frees one slot of the result and gives the other one back.
fn first_slot(kind int) Tree {
	if kind == 0 {
		tree, leaf := cast_and_local()
		assert tree_text(leaf) == 'pp'
		return tree
	}
	if kind == 1 {
		tree, leaf := sum_and_local()
		assert tree_text(leaf) == 'pp'
		return tree
	}
	if kind == 2 {
		pair, leaf := struct_and_local()
		assert tree_text(leaf) == 'pp'
		return pair
	}
	if kind == 3 {
		tree, leaf := cast_and_branch(true)
		assert tree_text(leaf) == 'pp'
		return tree
	}
	tree, other := two_addresses()
	assert tree_text(other) == 'ggpp'
	return tree
}

fn second_slot() Tree {
	leaf, tree := local_and_cast()
	assert tree_text(leaf) == 'pp'
	return tree
}

fn first_link() Link {
	link, text := cast_and_field()
	assert text == 'pp'
	return link
}

fn link_text(link Link) string {
	return match link {
		Leaf { link.text.clone() }
		Ref { link.text + link.next.text }
	}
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
	eprintln('BEGIN error')
	for _ in 0 .. 2 {
		if _, _, _ := copy_and_error() {
			assert false
		}
	}
	eprintln('END error')
	for _ in 0 .. 3 {
		tree := new_tree()
		assert tree_text(tree) == 'ffpp'
	}
	for kind in 0 .. 5 {
		tree := first_slot(kind)
		// New strings take the storage that the first slot would share with the freed one.
		others := [double('1'), double('2'), double('3')]
		assert tree_text(tree) == 'ffpp', kind.str()
		assert others.len == 3
	}
	tree := second_slot()
	others := [double('1'), double('2'), double('3')]
	assert tree_text(tree) == 'ffpp'
	link := first_link()
	more := [double('1'), double('2'), double('3')]
	assert link_text(link) == 'ffpp'
	assert others.len == more.len
	for _ in 0 .. 3 {
		check_changed()!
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
		for name in ['or', 'error'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

// A value that has no copy cannot be in a slot after the one that keeps its address.
fn test_autofree_returned_uncopyable_local_and_its_address() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_uncopyable_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'struct Handle {
mut:
	data voidptr
}

fn (mut h Handle) free() {
	unsafe { free(h.data) }
}

struct Holder {
	next &Handle
}

type Value = Holder | int

fn both() (Value, Handle) {
	handle := Handle{unsafe { malloc(8) }}
	return Value(Holder{&handle}), handle
}

fn main() {
	_, handle := both()
	println(isnil(handle.data))
}
') or {
		panic(err)
	}
	out := os.exec([@VEXE, '-no-retry-compilation', '-autofree', '-gc', 'none', '-o',
		os.join_path(root, 'main.c'), source])
	assert out.exit_code != 0, out.output
	assert out.output.contains('cannot move `handle` because this `return` also gives `&handle`'), out.output
}
