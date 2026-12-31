module transform

import v.flat
import v.types

// test_a_moved_batch_tree_gives_back_its_writes_below_the_base verifies that when a one-job
// monomorphization batch outgrows its reserve and its tree moves to a block of its own, the
// writes it then makes to nodes and children below the base reach the transformer's tree, and
// that the tree has room for the nodes the merge appends.
fn test_a_moved_batch_tree_gives_back_its_writes_below_the_base() {
	mut a := flat.FlatAst.new()
	first := a.add_val(.ident, 'first')
	second := a.add_val(.ident, 'second')
	children := a.begin_children()
	a.add_child(first)
	a.add_child(second)
	a.add_node(flat.Node{
		kind:           .array_literal
		children_start: children
		children_count: 2
	})
	mut tc := types.TypeChecker.new(&a)
	mut master := new_transformer(mut a, &tc, map[string]bool{})
	base_nodes := a.nodes.len
	base_children := a.children.len
	// A view with no room left, as a batch has once it outgrows its reserve.
	mut view := shared_region_view_lazy_parents(mut a, base_nodes, base_nodes, base_children,
		base_children)
	unsafe {
		view.nodes.flags.clear(.nogrow)
		view.children.flags.clear(.nogrow)
	}
	scope := transform_worker_scope_begin(true)
	mut worker := master.fork_worker(view, tc.fork_for_parallel_transform(view))
	// Append past the room the transformer's own tree has, so that the merge needs more.
	for worker.a.nodes.len <= master.a.nodes.cap || worker.a.children.len <= master.a.children.cap {
		worker.a.add_val(.ident, 'appended')
		worker.a.add_child(first)
	}
	assert worker.a.nodes.data != master.a.nodes.data
	assert worker.a.children.data != master.a.children.data
	// Writes below the base after the move land only in the worker's block.
	worker.a.nodes[int(first)].typ = 77
	worker.a.children[children] = second
	transform_worker_scope_leave(scope)
	defer {
		transform_worker_scope_free(scope)
	}
	master.take_back_grown_batch_tree(worker, base_nodes, base_children)
	assert master.a.nodes[int(first)].typ == 77
	assert master.a.children[children] == second
	assert master.a.nodes.len == base_nodes
	assert master.a.children.len == base_children
	assert master.a.nodes.cap >= worker.a.nodes.len
	assert master.a.children.cap >= worker.a.children.len
}
