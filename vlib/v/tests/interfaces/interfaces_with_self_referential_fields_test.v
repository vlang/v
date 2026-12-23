// Two interfaces whose fields refer to themselves through an option or an array, with
// structs that implement them, used to send the checker into an endless proof that a
// struct with a `next &Node` field implements them.
interface Linked {
mut:
	next ?&Linked
}

interface Tree {
mut:
	children []&Tree
}

struct Node {
mut:
	next &Node = unsafe { nil }
}

struct LinkedNode implements Linked {
mut:
	next ?&Linked
}

struct TreeNode implements Tree {
mut:
	children []&Tree
}

fn test_interfaces_with_self_referential_fields() {
	mut linked := Linked(LinkedNode{})
	assert linked.next == none
	mut tree := Tree(TreeNode{})
	assert tree.children.len == 0
	node := Node{}
	assert node.next == unsafe { nil }
}
