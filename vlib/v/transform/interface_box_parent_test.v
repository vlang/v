module transform

import v.flat
import v.types

fn box_parent_add(mut a flat.FlatAst, kind flat.NodeKind, value string, children []flat.NodeId) flat.NodeId {
	start := a.children.len
	a.children << children
	return a.add_node(flat.Node{
		kind:           kind
		value:          value
		children_start: start
		children_count: flat.child_count(children.len)
	})
}

// box_parent_transformer indexes `fn f[T]() { source }` and then adds nodes that the index
// does not have, as lowering does.
fn box_parent_transformer(mut a flat.FlatAst, tc &types.TypeChecker) (Transformer, []flat.NodeId) {
	source := box_parent_add(mut a, .ident, 'source', [])
	block := box_parent_add(mut a, .block, '', [source])
	generic_fn := box_parent_add(mut a, .fn_decl, 'f', [block])
	a.nodes[int(generic_fn)].set_generic_params(['T'])
	mut t := new_transformer(mut a, tc, map[string]bool{})
	t.build_source_parent_index()
	in_source := box_parent_add(mut a, .ident, 'in_source', [])
	// The body of the indexed function now holds a node that the index does not have.
	a.nodes[int(block)].children_start = a.children.len
	a.children << in_source
	in_lowered := box_parent_add(mut a, .ident, 'in_lowered', [])
	paren := box_parent_add(mut a, .paren, '', [in_lowered])
	box_parent_add(mut a, .fn_decl, 'f_int', [paren])
	twice := box_parent_add(mut a, .ident, 'twice', [])
	box_parent_add(mut a, .paren, '', [twice])
	box_parent_add(mut a, .paren, '', [twice])
	return t, [in_source, in_lowered, twice]
}

fn test_a_box_scan_finds_the_parents_that_a_search_of_the_ast_finds() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t, added := box_parent_transformer(mut a, &tc)
	expected := []int{len: a.nodes.len, init: t.source_parent_id(index)}
	assert added.all(int(it) >= t.source_parent_ids.len && expected[int(it)] >= 0)
	t.box_scan_parents = &BoxScanParents{}
	assert []int{len: a.nodes.len, init: t.interface_box_parent_id(index)} == expected
	assert t.interface_box_in_generic_body(added[0])
	assert !t.interface_box_in_generic_body(added[1])
}

// A search of the whole AST for each node made the compile time grow with the square of the
// program. A parent that is added after the first lookup shows whether a lookup reads the AST
// again.
fn test_a_box_scan_reads_the_ast_once_for_all_its_lookups() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t, added := box_parent_transformer(mut a, &tc)
	t.box_scan_parents = &BoxScanParents{}
	assert !t.interface_box_in_generic_body(added[1])
	late := box_parent_add(mut a, .fn_decl, 'late', [added[1]])
	a.nodes[int(late)].set_generic_params(['T'])
	assert t.source_parent_id(int(added[1])) == int(late)
	assert !t.interface_box_in_generic_body(added[1])
	t.box_scan_parents = unsafe { nil }
	assert t.interface_box_in_generic_body(added[1])
}
