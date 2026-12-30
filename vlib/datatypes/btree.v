module datatypes

const btree_page_size = 512

// BTreeEntry is one key/value pair yielded by BTree iteration.
pub struct BTreeEntry[K, V] {
pub:
	key   K
	value V
}

@[heap]
struct BTreeNode[K, V] {
	page_size int
	leaf      bool
mut:
	entries  []BTreeEntry[K, V]
	children []&BTreeNode[K, V]
}

// A split needs a median and at least one entry on either side.
fn btree_min_page_size[K, V]() int {
	link := int(sizeof(voidptr))
	entries := 3 * int(sizeof(BTreeEntry[K, V]))
	return (entries + link - 1) / link * link + 4 * link
}

fn new_btree_node[K, V](page_size int, leaf bool) &BTreeNode[K, V] {
	entry_size := int(sizeof(BTreeEntry[K, V]))
	link_size := if leaf { 0 } else { int(sizeof(voidptr)) }
	// Reserve one extra link and round down to an odd number for symmetric splits.
	usable := if leaf { page_size } else { page_size / link_size * link_size }
	slots := (usable - link_size) / (entry_size + link_size)
	capacity := slots - (slots + 1) % 2
	page := vcalloc(page_size)
	// Both views share one scanned allocation. Entries start at the base and
	// the pointer-aligned tail holds links. Neither view may grow or free it.
	entries := unsafe { []BTreeEntry[K, V](array{ data: page, cap: capacity, element_size: entry_size, flags: .nogrow | .nofree }) }
	mut node := &BTreeNode[K, V]{ page_size: page_size, leaf: leaf, entries: entries }
	if !leaf {
		offset := usable - (capacity + 1) * link_size
		node.children = unsafe { []&BTreeNode[K, V](array{ data: page + offset, cap: capacity + 1, element_size: link_size, flags: .nogrow | .nofree }) }
	}
	return node
}

fn (n &BTreeNode[K, V]) min_degree() int {
	return (n.entries.cap + 1) / 2
}

// BTree is an ordered map with logarithmic insert, lookup and delete. Keys
// must have a total order consistent with `<` and `==`; floating-point NaN
// keys are unsupported. Integer, other float and string keys work. It is
// the V-idiomatic equivalent of Rust's `std::collections::BTreeMap`,
// complementing the string-only builtin `SortedMap` and the unordered builtin
// `map` and `datatypes.Set`.
@[heap]
pub struct BTree[K, V] {
mut:
	root &BTreeNode[K, V]
	len  int
}

// new_btree creates an empty BTree.
// With -gc none, ownership and autofree cannot reclaim the nodes, keys and values.
// The compiler warns about this when creating the tree.
pub fn new_btree[K, V]() &BTree[K, V] {
	$if ownership ?&& !gcboehm ?&& !vgc ?&& !prealloc {
		$compile_warn('datatypes.BTree and BTreeSet nodes, keys and values are not released automatically with -gc none')
	}
	minimum := btree_min_page_size[K, V]()
	size := if minimum > btree_page_size { minimum } else { btree_page_size }
	return &BTree[K, V]{
		root: new_btree_node[K, V](size, true)
	}
}

// new_btree_with_page_size creates a BTree with the given payload size in bytes.
// A branch must fit three inline entries and four child pointers.
pub fn new_btree_with_page_size[K, V](page_size int) !&BTree[K, V] {
	if page_size < btree_min_page_size[K, V]() {
		return error('BTree page too small for three entries and four child pointers')
	}
	$if ownership ?&& !gcboehm ?&& !vgc ?&& !prealloc {
		$compile_warn('datatypes.BTree and BTreeSet nodes, keys and values are not released automatically with -gc none')
	}
	return &BTree[K, V]{
		root: new_btree_node[K, V](page_size, true)
	}
}

// len returns the number of entries.
pub fn (m &BTree[K, V]) len() int {
	return m.len
}

// is_empty reports whether the tree holds no entries.
pub fn (m &BTree[K, V]) is_empty() bool {
	return m.len == 0
}

// get returns the value for key, or none if absent.
pub fn (m &BTree[K, V]) get(key K) ?V {
	return m.root.search(key)
}

// exists reports whether key is present.
pub fn (m &BTree[K, V]) exists(key K) bool {
	_ := m.get(key) or { return false }
	return true
}

// set inserts or replaces key with value.
pub fn (mut m BTree[K, V]) set(key K, value V) {
	if m.get(key) == none {
		m.len++
	}
	mut r := m.root
	if r.entries.len == r.entries.cap {
		mut s := new_btree_node[K, V](r.page_size, false)
		s.children << r
		m.root = s
		s.split_child(0)
		s.insert_nonfull(key, value)
		return
	}
	r.insert_nonfull(key, value)
}

// delete removes key, returning false if it was absent.
pub fn (mut m BTree[K, V]) delete(key K) bool {
	removed := m.root.remove(key)
	if m.root.entries.len == 0 && !m.root.leaf {
		m.root = m.root.children[0]
	}
	if removed {
		m.len--
	}
	return removed
}

// min_key returns the smallest key, or none if empty.
pub fn (m &BTree[K, V]) min_key() ?K {
	if m.root.entries.len == 0 {
		return none
	}
	mut n := m.root
	for !n.leaf {
		n = n.children[0]
	}
	return n.entries[0].key
}

// max_key returns the largest key, or none if empty.
pub fn (m &BTree[K, V]) max_key() ?K {
	if m.root.entries.len == 0 {
		return none
	}
	mut n := m.root
	for !n.leaf {
		n = n.children[n.children.len - 1]
	}
	return n.entries[n.entries.len - 1].key
}

// keys returns all keys in ascending order.
pub fn (m &BTree[K, V]) keys() []K {
	mut out := []BTreeEntry[K, V]{}
	m.root.collect_all(mut out)
	mut keys := []K{cap: out.len}
	for e in out {
		keys << e.key
	}
	return keys
}

// range_keys returns the keys k with lo <= k <= hi, in ascending order.
pub fn (m &BTree[K, V]) range_keys(lo K, hi K) []K {
	mut it := m.iterate(lo, hi)
	mut keys := []K{}
	for {
		e := it.next() or { break }
		keys << e.key
	}
	return keys
}

// iterate returns an entry iterator over lo <= k <= hi (snapshot semantics).
pub fn (m &BTree[K, V]) iterate(lo K, hi K) BTreeIter[BTreeEntry[K, V]] {
	mut out := []BTreeEntry[K, V]{}
	m.root.collect_range(lo, hi, mut out)
	return BTreeIter[BTreeEntry[K, V]]{
		entries: out
	}
}

// BTreeIter iterates over BTree entries in ascending order.
pub struct BTreeIter[E] {
mut:
	entries []E
	pos     int
}

// next returns the next entry, or none when exhausted.
pub fn (mut it BTreeIter[E]) next() ?E {
	if it.pos >= it.entries.len {
		return none
	}
	e := it.entries[it.pos]
	it.pos++
	return e
}

// BTreeSet is an ordered set built on BTree.
@[heap]
pub struct BTreeSet[V] {
mut:
	tree &BTree[V, bool]
}

// new_btree_set creates an empty BTreeSet.
pub fn new_btree_set[V]() &BTreeSet[V] {
	$if ownership ?&& !gcboehm ?&& !vgc ?&& !prealloc {
		$compile_warn('datatypes.BTree and BTreeSet nodes, keys and values are not released automatically with -gc none')
	}
	return &BTreeSet[V]{
		tree: new_btree[V, bool]()
	}
}

// add inserts value, returning false if it was already present.
pub fn (mut s BTreeSet[V]) add(value V) bool {
	if s.tree.exists(value) {
		return false
	}
	s.tree.set(value, true)
	return true
}

// contains reports whether value is present.
pub fn (s &BTreeSet[V]) contains(value V) bool {
	return s.tree.exists(value)
}

// remove deletes value, returning false if it was absent.
pub fn (mut s BTreeSet[V]) remove(value V) bool {
	return s.tree.delete(value)
}

// len returns the number of elements.
pub fn (s &BTreeSet[V]) len() int {
	return s.tree.len()
}

// is_empty reports whether the set holds no elements.
pub fn (s &BTreeSet[V]) is_empty() bool {
	return s.tree.is_empty()
}

// min returns the smallest element, or none if empty.
pub fn (s &BTreeSet[V]) min() ?V {
	return s.tree.min_key()
}

// max returns the largest element, or none if empty.
pub fn (s &BTreeSet[V]) max() ?V {
	return s.tree.max_key()
}

// range returns the elements v with lo <= v <= hi, in ascending order.
pub fn (s &BTreeSet[V]) range(lo V, hi V) []V {
	return s.tree.range_keys(lo, hi)
}

// --- internal B-tree machinery (CLRS chapter 18) ---

fn (n &BTreeNode[K, V]) find_pos(key K) int {
	mut i := 0
	for i < n.entries.len && n.entries[i].key < key {
		i++
	}
	return i
}

fn (n &BTreeNode[K, V]) search(key K) ?V {
	i := n.find_pos(key)
	if i < n.entries.len && n.entries[i].key == key {
		return n.entries[i].value
	}
	if n.leaf {
		return none
	}
	return n.children[i].search(key)
}

fn (mut p BTreeNode[K, V]) split_child(i int) {
	mut y := p.children[i]
	t := y.min_degree()
	mut z := new_btree_node[K, V](y.page_size, y.leaf)
	median := y.entries[t - 1]
	for j in t .. y.entries.len {
		z.entries << y.entries[j]
	}
	if !y.leaf {
		for j in t .. y.children.len {
			z.children << y.children[j]
		}
		y.children.delete_many(t, y.children.len - t)
	}
	y.entries.delete_many(t - 1, t)
	p.children.insert(i + 1, z)
	p.entries.insert(i, median)
}

fn (mut n BTreeNode[K, V]) insert_nonfull(key K, value V) {
	i := n.find_pos(key)
	if i < n.entries.len && n.entries[i].key == key {
		n.entries[i] = BTreeEntry[K, V]{n.entries[i].key, value}
		return
	}
	if n.leaf {
		n.entries.insert(i, BTreeEntry[K, V]{key, value})
		return
	}
	mut j := i
	if n.children[j].entries.len == n.children[j].entries.cap {
		n.split_child(j)
		if key == n.entries[j].key {
			n.entries[j] = BTreeEntry[K, V]{n.entries[j].key, value}
			return
		}
		if key > n.entries[j].key {
			j++
		}
	}
	n.children[j].insert_nonfull(key, value)
}

fn (mut n BTreeNode[K, V]) remove(key K) bool {
	i := n.find_pos(key)
	if i < n.entries.len && n.entries[i].key == key {
		if n.leaf {
			n.entries.delete(i)
			return true
		}
		return n.remove_from_non_leaf(i)
	}
	if n.leaf {
		return false
	}
	last := i == n.entries.len
	if n.children[i].entries.len < n.children[i].min_degree() {
		n.fill(i)
	}
	if last && i > n.entries.len {
		return n.children[i - 1].remove(key)
	}
	return n.children[i].remove(key)
}

fn (mut n BTreeNode[K, V]) remove_from_non_leaf(i int) bool {
	t := n.children[i].min_degree()
	key := n.entries[i].key
	if n.children[i].entries.len >= t {
		pred := n.children[i].min_pair_last()
		n.entries[i] = pred
		return n.children[i].remove(pred.key)
	}
	if n.children[i + 1].entries.len >= t {
		succ := n.children[i + 1].min_pair_first()
		n.entries[i] = succ
		return n.children[i + 1].remove(succ.key)
	}
	n.merge(i)
	return n.children[i].remove(key)
}

fn (n &BTreeNode[K, V]) min_pair_first() BTreeEntry[K, V] {
	mut c := n
	for !c.leaf {
		c = c.children[0]
	}
	return c.entries[0]
}

fn (n &BTreeNode[K, V]) min_pair_last() BTreeEntry[K, V] {
	mut c := n
	for !c.leaf {
		c = c.children[c.children.len - 1]
	}
	return c.entries.last()
}

fn (mut n BTreeNode[K, V]) fill(i int) {
	t := n.children[i].min_degree()
	if i > 0 && n.children[i - 1].entries.len >= t {
		n.borrow_from_prev(i)
	} else if i < n.entries.len && n.children[i + 1].entries.len >= t {
		n.borrow_from_next(i)
	} else if i < n.entries.len {
		n.merge(i)
	} else {
		n.merge(i - 1)
	}
}

fn (mut n BTreeNode[K, V]) borrow_from_prev(i int) {
	mut child := n.children[i]
	mut sibling := n.children[i - 1]
	child.entries.insert(0, n.entries[i - 1])
	if !child.leaf {
		child.children.insert(0, sibling.children[sibling.children.len - 1])
		sibling.children.delete_last()
	}
	n.entries[i - 1] = sibling.entries[sibling.entries.len - 1]
	sibling.entries.delete_last()
}

fn (mut n BTreeNode[K, V]) borrow_from_next(i int) {
	mut child := n.children[i]
	mut sibling := n.children[i + 1]
	child.entries << n.entries[i]
	if !child.leaf {
		child.children << sibling.children[0]
		sibling.children.delete(0)
	}
	n.entries[i] = sibling.entries[0]
	sibling.entries.delete(0)
}

fn (mut n BTreeNode[K, V]) merge(i int) {
	mut child := n.children[i]
	sibling := n.children[i + 1]
	child.entries << n.entries[i]
	child.entries << sibling.entries
	if !child.leaf {
		child.children << sibling.children
	}
	n.entries.delete(i)
	n.children.delete(i + 1)
}

fn (n &BTreeNode[K, V]) collect_all(mut out []BTreeEntry[K, V]) {
	for i, entry in n.entries {
		if !n.leaf {
			n.children[i].collect_all(mut out)
		}
		out << entry
	}
	if !n.leaf {
		n.children[n.entries.len].collect_all(mut out)
	}
}

fn (n &BTreeNode[K, V]) collect_range(lo K, hi K, mut out []BTreeEntry[K, V]) {
	if n.entries.len == 0 {
		// Only the root can be empty; its single child is unbounded.
		if !n.leaf {
			n.children[0].collect_range(lo, hi, mut out)
		}
		return
	}
	// Each subtree is visited exactly once, as the left child of the key
	// following it; the trailing subtree is handled after the loop.
	for i, entry in n.entries {
		if !n.leaf && entry.key > lo && (i == 0 || n.entries[i - 1].key < hi) {
			n.children[i].collect_range(lo, hi, mut out)
		}
		if entry.key >= lo && entry.key <= hi {
			out << entry
		}
	}
	if !n.leaf && n.entries[n.entries.len - 1].key < hi {
		n.children[n.entries.len].collect_range(lo, hi, mut out)
	}
}
