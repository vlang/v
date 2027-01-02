module datatypes

const bstree_chain_len = 50_000

// Sorted input turns the unbalanced BST into a linked list. Every recursive
// helper used to consume one native stack frame per element, crashing on a few
// tens of thousands of keys.
fn test_bstree_sorted_insert_search_and_traversal_without_stack_exhaustion() {
	n := bstree_chain_len
	mut bst := BSTree[int]{}
	for i in 0 .. n {
		assert bst.insert(i)
	}
	assert bst.contains(0)
	assert bst.contains(n / 2)
	assert bst.contains(n - 1)
	assert !bst.contains(n)
	assert (bst.min() or { -1 }) == 0
	assert (bst.max() or { -1 }) == n - 1

	ordered := bst.in_order_traversal()
	assert ordered.len == n
	assert ordered[0] == 0
	assert ordered[n - 1] == n - 1
	assert bst.pre_order_traversal().len == n
	assert bst.post_order_traversal().len == n

	// Sorted ascending input makes a right-skewed chain: nodes have no left
	// child, but get_node still has to descend n/2 levels to find them.
	if v := bst.to_left(n / 2) {
		assert false, 'expected no left child, got ${v}'
	} else {
		assert err.msg().contains('No left node')
	}
	assert (bst.to_right(n / 2) or { -1 }) == n / 2 + 1
	assert bst.remove(n / 2)
	assert !bst.contains(n / 2)
	assert bst.in_order_traversal().len == n - 1
}
