import os

// `Item{...item, name: value}` copies the fields that it does not replace, so an array of such values
// owns all of its elements.
const autofree_struct_update_source = "struct Item {
	name string
	tags []string
	n    int
}

struct Pair {
	key   []u8
	value []u8
	id    int
}

struct Iter {
	pairs []Pair
mut:
	i int
}

struct Node {
	name string
	next &Item = unsafe { nil }
}

fn (mut it Iter) next() ?Pair {
	if it.i >= it.pairs.len {
		return none
	}
	it.i++
	return it.pairs[it.i - 1]
}

fn all(item Item) []Item {
	mut l := []Item{}
	l << Item{
		...item
		name: item.name.clone()
		tags: item.tags.clone()
	}
	return l
}

fn some(item Item) []Item {
	mut l := []Item{}
	l << Item{
		...item
		name: 'new'.repeat(2)
	}
	return l
}

fn number(item Item) []Item {
	mut l := []Item{}
	l << Item{
		...item
		n: 7
	}
	return l
}

fn make_item(n int) !Item {
	return Item{'m'.repeat(n), ['t'.repeat(n)], n}
}

fn from_new(n int) ![]Item {
	mut l := []Item{}
	l << Item{
		...make_item(n)!
		tags: ['u'.repeat(n), 'v'.repeat(n)]
	}
	return l
}

fn pairs(p []Pair) []Pair {
	mut l := []Pair{}
	mut iter := Iter{
		pairs: p
	}
	for {
		pair := iter.next() or { break }
		l << Pair{
			...pair
			key:   pair.key.clone()
			value: pair.value.clone()
		}
	}
	return l
}

fn renamed(item Item) Item {
	return Item{
		...item
		name: item.name + '!'
	}
}

fn shared_tags(item Item, other Item) []Item {
	mut l := []Item{}
	l << Item{
		...item
		tags: other.tags
	}
	return l
}

fn nodes(node Node) []Node {
	mut l := []Node{}
	l << Node{
		...node
		name: node.name.clone()
	}
	return l
}

fn run(item Item, p []Pair) int {
	mut n := all(item).len + all(item)[0].tags[1].len
	n += some(item)[0].name.len + some(item)[0].tags[0].len
	n += number(item).len + number(item)[0].name.len
	fresh := from_new(3) or { [] }
	n += fresh[0].name.len + fresh[0].tags.len
	for x in from_new(2) or { [] } {
		n += x.tags[1].len
	}
	n += renamed(item).name.len + renamed(item).tags.len
	for pair in pairs(p) {
		n += pair.key.len + int(pair.value[0]) + pair.id
	}
	return n
}

fn main() {
	item := Item{'a'.repeat(3), ['b'.repeat(2), 'c'.repeat(4)], 1}
	other := Item{'o'.repeat(3), ['p'.repeat(2)], 2}
	p := [Pair{[u8(1), 2], [u8(3)], 4}, Pair{[u8(5)], [u8(6), 7], 8}]
	node := Node{'n'.repeat(3), &item}
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run(item, p)
	}
	eprintln('END')
	assert shared_tags(item, other)[0].tags[0] == 'pp'
	assert nodes(node)[0].next.name == 'aaa' && nodes(node).len == 1
	// A buffer that was freed too early is used again here.
	more := ['x'.repeat(3), 'y'.repeat(3), 'z'.repeat(4), 'w'.repeat(4)]
	assert more.len == 4
	assert item.name == 'aaa' && item.tags == ['bb', 'cccc'] && other.tags == ['pp']
	assert p[0].key == [u8(1), 2] && p[1].value == [u8(6), 7] && node.name == 'nnn'
	assert total == 162
	println('ok')
}
"

fn test_autofree_frees_an_array_of_struct_updates() {
	root := os.join_path(os.vtmp_dir(), 'autofree_struct_update_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_struct_update_source) or { panic(err) }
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
