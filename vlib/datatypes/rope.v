module datatypes

import strings

struct RopeNode {
mut:
	text     string
	left     int = -1
	right    int = -1
	priority u32
	len      int
}

// Rope is a mutable text buffer stored as a balanced binary tree of string
// chunks. Insertions and deletions take O(log n) expected time by byte offset,
// while converting back to a string takes O(n).
pub struct Rope {
mut:
	nodes []RopeNode
	free  []int
	root  int = -1
	rng   u64 = 0x9e3779b97f4a7c15
}

// new_rope creates a Rope containing a copy of initial.
pub fn new_rope(initial string) Rope {
	mut rope := Rope{}
	if initial.len > 0 {
		rope.root = rope.alloc_node(initial.clone())
	}
	return rope
}

// len returns the number of bytes stored in the rope.
pub fn (r &Rope) len() int {
	if r.root < 0 {
		return 0
	}
	return r.nodes[r.root].len
}

// is_empty reports whether the rope holds no bytes.
pub fn (r &Rope) is_empty() bool {
	return r.len() == 0
}

// insert inserts text at byte position pos. It errors when pos is outside
// [0, len()].
pub fn (mut r Rope) insert(pos int, text string) ! {
	total := r.len()
	if pos < 0 || pos > total {
		return error('datatypes: Rope insert position ${pos} is out of bounds for length ${total}')
	}
	if text.len == 0 {
		return
	}
	middle := r.alloc_node(text.clone())
	if r.root < 0 {
		r.root = middle
		return
	}
	left, right := r.split(r.root, pos)
	r.root = r.merge(r.merge(left, middle), right)
}

// append appends text to the end of the rope.
pub fn (mut r Rope) append(text string) {
	if text.len == 0 {
		return
	}
	node := r.alloc_node(text.clone())
	r.root = r.merge(r.root, node)
}

// delete removes length bytes starting at byte position pos. It errors when the
// range is outside [0, len()].
pub fn (mut r Rope) delete(pos int, length int) ! {
	total := r.len()
	if pos < 0 || length < 0 || pos > total || length > total - pos {
		return error('datatypes: Rope delete range [${pos}, ${pos + length}) is out of bounds for length ${total}')
	}
	if length == 0 {
		return
	}
	left, rest := r.split(r.root, pos)
	middle, right := r.split(rest, length)
	r.release_tree(middle)
	r.root = r.merge(left, right)
}

// to_string returns the rope contents as a contiguous string.
pub fn (r &Rope) to_string() string {
	if r.root < 0 {
		return ''
	}
	mut builder := strings.new_builder(r.nodes[r.root].len)
	r.write_node(r.root, mut builder)
	return builder.str()
}

fn (r &Rope) write_node(idx int, mut builder strings.Builder) {
	if idx < 0 {
		return
	}
	node := r.nodes[idx]
	r.write_node(node.left, mut builder)
	builder.write_string(node.text)
	r.write_node(node.right, mut builder)
}

fn (mut r Rope) alloc_node(text string) int {
	idx := if r.free.len > 0 {
		r.free.pop()
	} else {
		r.nodes << RopeNode{}
		r.nodes.len - 1
	}
	mut x := r.rng
	x ^= x << 13
	x ^= x >> 7
	x ^= x << 17
	r.rng = x
	text_len := text.len
	r.nodes[idx] = RopeNode{
		text:     text
		left:     -1
		right:    -1
		priority: u32(x >> 32)
		len:      text_len
	}
	return idx
}

fn (r &Rope) node_len(idx int) int {
	if idx < 0 {
		return 0
	}
	return r.nodes[idx].len
}

fn (mut r Rope) update(idx int) {
	if idx < 0 {
		return
	}
	left := r.nodes[idx].left
	right := r.nodes[idx].right
	r.nodes[idx].len = r.node_len(left) + r.nodes[idx].text.len + r.node_len(right)
}

fn (mut r Rope) merge(a int, b int) int {
	if a < 0 {
		return b
	}
	if b < 0 {
		return a
	}
	if r.nodes[a].priority >= r.nodes[b].priority {
		right := r.merge(r.nodes[a].right, b)
		r.nodes[a].right = right
		r.update(a)
		return a
	}
	left := r.merge(a, r.nodes[b].left)
	r.nodes[b].left = left
	r.update(b)
	return b
}

// split splits the subtree into the first pos bytes and the remaining bytes.
fn (mut r Rope) split(idx int, pos int) (int, int) {
	if idx < 0 {
		return -1, -1
	}
	if pos <= 0 {
		return -1, idx
	}
	if pos >= r.nodes[idx].len {
		return idx, -1
	}
	left_len := r.node_len(r.nodes[idx].left)
	text_len := r.nodes[idx].text.len
	if pos < left_len {
		a, b := r.split(r.nodes[idx].left, pos)
		r.nodes[idx].left = b
		r.update(idx)
		return a, idx
	}
	if pos > left_len + text_len {
		a, b := r.split(r.nodes[idx].right, pos - left_len - text_len)
		r.nodes[idx].right = a
		r.update(idx)
		return idx, b
	}
	if pos == left_len {
		left := r.nodes[idx].left
		r.nodes[idx].left = -1
		r.update(idx)
		return left, idx
	}
	if pos == left_len + text_len {
		right := r.nodes[idx].right
		r.nodes[idx].right = -1
		r.update(idx)
		return idx, right
	}
	cut := pos - left_len
	left_text := r.nodes[idx].text[..cut].clone()
	right_text := r.nodes[idx].text[cut..].clone()
	old_right := r.nodes[idx].right
	r.nodes[idx].text = left_text
	r.nodes[idx].right = -1
	r.update(idx)
	created := r.alloc_node(right_text)
	right_tree := r.merge(created, old_right)
	return idx, right_tree
}

fn (mut r Rope) release_tree(idx int) {
	if idx < 0 {
		return
	}
	left := r.nodes[idx].left
	right := r.nodes[idx].right
	r.release_tree(left)
	r.release_tree(right)
	r.nodes[idx] = RopeNode{}
	r.free << idx
}
