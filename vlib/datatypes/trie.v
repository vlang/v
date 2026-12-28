module datatypes

@[heap]
struct TrieNode[V] {
mut:
	children  map[u8]&TrieNode[V]
	has_value bool
	value     V
}

// Trie is a prefix tree mapping string keys to generic values. Keys are
// stored byte by byte, so prefix queries operate on UTF-8 bytes. Lookups,
// insertions, and deletions are linear in the key length.
@[heap]
pub struct Trie[V] {
mut:
	root &TrieNode[V]
	len  int
}

// new_trie creates an empty Trie.
// With -gc none, ownership and autofree cannot reclaim the nodes and values.
// The compiler warns about this when creating the tree.
pub fn new_trie[V]() &Trie[V] {
	$if ownership ?&& !gcboehm ?&& !vgc ?&& !prealloc {
		$compile_warn('datatypes.Trie nodes and values are not released automatically with -gc none')
	}
	return &Trie[V]{
		root: &TrieNode[V]{}
	}
}

// len returns the number of stored keys.
pub fn (t &Trie[V]) len() int {
	return t.len
}

// is_empty reports whether the trie stores no keys.
pub fn (t &Trie[V]) is_empty() bool {
	return t.len == 0
}

// clear removes all keys from the trie.
pub fn (mut t Trie[V]) clear() {
	t.root = &TrieNode[V]{}
	t.len = 0
}

// set inserts or replaces the value stored under key.
pub fn (mut t Trie[V]) set(key string, value V) {
	mut node := t.root
	for i in 0 .. key.len {
		b := key[i]
		if b !in node.children {
			node.children[b] = &TrieNode[V]{}
		}
		node = node.children[b]
	}
	if !node.has_value {
		t.len++
	}
	node.has_value = true
	node.value = value
}

// get returns the value stored under key, or none if key is absent.
pub fn (t &Trie[V]) get(key string) ?V {
	mut node := t.root
	for i in 0 .. key.len {
		b := key[i]
		if b !in node.children {
			return none
		}
		node = node.children[b]
	}
	if !node.has_value {
		return none
	}
	return node.value
}

// contains reports whether key is stored in the trie.
pub fn (t &Trie[V]) contains(key string) bool {
	_ := t.get(key) or { return false }
	return true
}

// delete removes key and returns true if it was present. Nodes that no
// longer lead to any stored key are pruned.
pub fn (mut t Trie[V]) delete(key string) bool {
	mut path := []&TrieNode[V]{cap: key.len + 1}
	mut path_bytes := []u8{cap: key.len}
	mut node := t.root
	path << node
	for i in 0 .. key.len {
		b := key[i]
		if b !in node.children {
			return false
		}
		path_bytes << b
		node = node.children[b]
		path << node
	}
	if !node.has_value {
		return false
	}
	node.has_value = false
	t.len--
	for i := key.len; i > 0; i-- {
		child := path[i]
		if child.has_value || child.children.len > 0 {
			break
		}
		parent := path[i - 1]
		parent.children.delete(path_bytes[i - 1])
	}
	return true
}

// keys returns all stored keys in lexicographic byte order.
pub fn (t &Trie[V]) keys() []string {
	mut result := []string{}
	t.collect_keys(t.root, mut []u8{}, mut result)
	return result
}

// keys_with_prefix returns all stored keys starting with prefix, in
// lexicographic byte order. An empty prefix returns all keys.
pub fn (t &Trie[V]) keys_with_prefix(prefix string) []string {
	mut result := []string{}
	mut node := t.root
	mut path := []u8{cap: prefix.len}
	for i in 0 .. prefix.len {
		b := prefix[i]
		if b !in node.children {
			return result
		}
		path << b
		node = node.children[b]
	}
	t.collect_keys(node, mut path, mut result)
	return result
}

// has_prefix reports whether at least one stored key starts with prefix.
pub fn (t &Trie[V]) has_prefix(prefix string) bool {
	if prefix.len == 0 {
		return t.len > 0
	}
	mut node := t.root
	for i in 0 .. prefix.len {
		b := prefix[i]
		if b !in node.children {
			return false
		}
		node = node.children[b]
	}
	return true
}

// longest_prefix returns the longest stored key that is a prefix of key, or
// none if no stored key is a prefix of key.
pub fn (t &Trie[V]) longest_prefix(key string) ?string {
	mut node := t.root
	mut best_len := -1
	if node.has_value {
		best_len = 0
	}
	for i in 0 .. key.len {
		b := key[i]
		if b !in node.children {
			break
		}
		node = node.children[b]
		if node.has_value {
			best_len = i + 1
		}
	}
	if best_len < 0 {
		return none
	}
	return key[0..best_len]
}

struct TrieBranch[V] {
	node  &TrieNode[V]
	depth int
	edge  u8
}

fn (t &Trie[V]) collect_keys(start &TrieNode[V], mut path []u8, mut result []string) {
	mut pending := []TrieBranch[V]{}
	mut node := start
	for {
		if node.has_value {
			result << path.bytestr()
		}
		// Stack siblings in reverse order so the smallest byte is visited first.
		mut bytes := node.children.keys()
		bytes.sort()
		for i := bytes.len - 1; i >= 0; i-- {
			edge := bytes[i]
			pending << TrieBranch[V]{
				node:  node.children[edge]
				depth: path.len
				edge:  edge
			}
		}
		if pending.len == 0 {
			break
		}
		branch := pending.pop()
		path.trim(branch.depth)
		path << branch.edge
		node = branch.node
	}
}
