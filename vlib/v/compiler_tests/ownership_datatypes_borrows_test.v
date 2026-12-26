import os

fn test_ownership_datatypes_containers_borrow_read_only_inputs() {
	root := os.join_path(os.vtmp_dir(), 'ownership_datatypes_borrows_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main

import datatypes
import datatypes.crdt
import datatypes.lockfree

fn main() {
	mut set := datatypes.Set[string]{}
	set.add("one")
	value := "one".to_owned()
	assert set.exists(value)
	assert value == "one"
	assert set.size() == 1
	assert !set.is_empty()
	assert set.pick() or { "" } == "one"
	copied := set.copy()
	set.add("two")
	assert set.size() == 2
	assert copied.size() == 1
	assert copied.exists(value)
	assert set.array().len == 2

	mut other := datatypes.Set[string]{}
	other.add("two")
	joined := set.@union(other)
	assert joined.size() == 2
	assert set.size() == 2
	assert other.size() == 1
	assert set.intersection(other).size() == 1
	difference := set - other
	assert difference.size() == 1
	assert difference.array() == ["one"]
	assert set.subset(other)
	assert !other.subset(set)
	assert set == set
	assert set != other
	assert set.exists("one")
	assert set.array().len == 2
	assert other.array().len == 1

	mut stack := datatypes.Stack[string]{}
	stack.push("a".to_owned())
	assert stack.peek() or { "" } == "a"
	assert stack.len() == 1
	assert !stack.is_empty()
	assert stack.array().len == 1
	_ = stack.str()
	stack.push("b".to_owned())
	assert stack.len() == 2

	mut heap := datatypes.MinHeap[string]{}
	heap.insert("b".to_owned())
	assert heap.peek() or { "" } == "b"
	assert heap.len() == 1
	heap.insert("a".to_owned())
	assert heap.pop() or { "" } == "a"
	assert heap.len() == 1

	mut queue := datatypes.Queue[string]{}
	queue.push("q".to_owned())
	assert queue.peek() or { "" } == "q"
	assert queue.last() or { "" } == "q"
	assert queue.index(0) or { "" } == "q"
	assert queue.len() == 1
	assert !queue.is_empty()
	assert queue.array().len == 1
	_ = queue.str()
	assert queue.pop() or { "" } == "q"
	assert queue.is_empty()

	mut list := datatypes.LinkedList[string]{}
	list.push("l".to_owned())
	assert list.first() or { "" } == "l"
	assert list.last() or { "" } == "l"
	assert list.index(0) or { "" } == "l"
	assert list.len() == 1
	assert !list.is_empty()
	assert list.array().len == 1
	_ = list.str()
	list.push("m".to_owned())
	assert list.len() == 2

	mut rb := datatypes.new_ringbuffer[string](3)
	rb.push("r".to_owned()) or {}
	capacity := rb.capacity()
	assert capacity > 0
	assert rb.occupied() == 1
	assert rb.remaining() == capacity - 1
	assert !rb.is_empty()
	assert !rb.is_full()
	rb.push("s".to_owned()) or {}
	assert rb.occupied() == 2

	quad := datatypes.Quadtree{}
	assert quad.get_nodes().len == 0
	assert quad.get_nodes().len == 0

	mut bloom := datatypes.new_bloom_filter_fast[string](fn (x string) u32 {
		return u32(x.len)
	})
	bloom.add("one")
	bloom_key := "one".to_owned()
	assert bloom.exists(bloom_key)
	assert bloom_key == "one"
	assert bloom.exists("one")

	mut tree := datatypes.new_btree[string, int]()
	tree.set("a", 1)
	tree_key := "a".to_owned()
	assert tree.get(tree_key) or { 0 } == 1
	assert tree_key == "a"
	assert tree.exists(tree_key)
	lo := "a".to_owned()
	hi := "z".to_owned()
	assert tree.range_keys(lo, hi).len == 1
	assert lo == "a"
	assert hi == "z"
	_ = tree.iterate(lo, hi)
	assert lo == "a"
	assert hi == "z"

	mut bset := datatypes.new_btree_set[string]()
	bset.add("a")
	bset_key := "a".to_owned()
	assert bset.contains(bset_key)
	assert bset_key == "a"
	bset_lo := "a".to_owned()
	bset_hi := "z".to_owned()
	assert bset.range(bset_lo, bset_hi).len == 1
	assert bset_lo == "a"
	assert bset_hi == "z"

	mut bst := datatypes.BSTree[string]{}
	bst.insert("m")
	bst_key := "m".to_owned()
	assert bst.contains(bst_key)
	assert bst_key == "m"
	_ = bst.to_left(bst_key) or { "" }
	_ = bst.to_right(bst_key) or { "" }
	assert bst_key == "m"
	assert bst.contains("m")

	mut graph := datatypes.new_graph[string]()
	graph.add_node("a")
	graph.add_node("b")
	graph.add_edge("a", "b")
	node := "a".to_owned()
	assert graph.successors(node).len == 1
	assert node == "a"

	mut gset := crdt.GSet[string]{}
	gset.add("one")
	crdt_key := "one".to_owned()
	assert gset.lookup(crdt_key)
	assert crdt_key == "one"
	assert gset.len() == 1

	mut orset := crdt.ORSet[string]{}
	orset.add("one")
	or_key := "one".to_owned()
	assert orset.lookup(or_key)
	assert or_key == "one"
	assert orset.len() == 1

	mut tps := crdt.TwoPhaseSet[string]{}
	tps.add("one")
	tps_key := "one".to_owned()
	assert tps.lookup(tps_key)
	assert tps_key == "one"
	assert tps.len() == 1

	mut lwweset := crdt.LWWESet[string]{}
	lwweset.add("one")
	lwweset_key := "one".to_owned()
	assert lwweset.lookup(lwweset_key)
	assert lwweset_key == "one"
	assert lwweset.len() == 1

	a := crdt.GSet[string]{}
	b := crdt.GSet[string]{}
	assert a == b
	assert a.len() == 0

	lockfree_rb := lockfree.new_ringbuffer[int](4)
	lockfree_capacity := lockfree_rb.capacity()
	assert lockfree_capacity > 0
	assert lockfree_rb.is_empty()
	assert !lockfree_rb.is_full()
	assert lockfree_rb.occupied() == 0
	assert lockfree_rb.remaining() == lockfree_capacity
	assert lockfree_rb.stat().push_full_count == 0
	assert lockfree_rb.capacity() == lockfree_capacity
}
')!
	modes := [['-no-parallel'], []string{}]
	mut jobs := []thread os.Result{}
	for i, mode in modes {
		output := os.join_path(root, 'program_${i}')
		jobs << spawn os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', ...mode, '-o', output,
			'run', source])
	}
	results := jobs.wait()
	for i, out in results {
		assert out.exit_code == 0, '${modes[i]}: ${out.output}'
	}
}

// Keep checking read-only borrows with the GC enabled. The no-GC case now
// rejects insertion because the nodes have no owning destructor.
fn test_doubly_linked_list_borrows_with_gc() {
	code := 'import datatypes

fn main() {
	mut dlist := datatypes.DoublyLinkedList[string]{}
	dlist.push_back("d".to_owned())
	key := "d".to_owned()
	assert dlist.index(key) or { -1 } == 0
	assert key == "d"
	assert dlist.first() or { "" } == "d"
	assert dlist.last() or { "" } == "d"
	assert dlist.len() == 1
	assert !dlist.is_empty()
	assert dlist.array().len == 1
	_ = dlist.str()
	dlist.push_back("e".to_owned())
	assert dlist.len() == 2
}'
	for mode in [['-no-parallel'], []string{}] {
		res := os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'boehm', ...mode, '-e', code])
		assert res.exit_code == 0, res.output
	}
}

fn test_ownership_datatypes_borrows_only_standard_library_queries() {
	root := os.join_path(os.vtmp_dir(), 'ownership_datatypes_user_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'struct Search {}

fn (s Search) exists(value string) bool {
	return value.len > 0 && s.str().len >= 0
}

fn main() {
	search := Search{}
	value := "one".to_owned()
	_ = search.exists(value)
	assert value == "one"
}
')!
	out := os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', '-check', source])
	assert out.exit_code != 0
	assert out.output.contains('use of moved value: `value`'), out.output
}
