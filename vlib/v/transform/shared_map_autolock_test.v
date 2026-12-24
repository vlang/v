module transform

import v.flat
import v.types

// shared_map_test_node appends a node with the given children to a hand-built AST.
fn shared_map_test_node(mut a flat.FlatAst, kind flat.NodeKind, value string, children []flat.NodeId) flat.NodeId {
	start := a.children.len
	a.children << children
	return a.add_node(flat.Node{
		kind:           kind
		value:          value
		children_start: i32(start)
		children_count: flat.child_count(children.len)
	})
}

fn shared_map_test_op_node(mut a flat.FlatAst, kind flat.NodeKind, op flat.Op, value string, children []flat.NodeId) flat.NodeId {
	start := a.children.len
	a.children << children
	return a.add_node(flat.Node{
		kind:           kind
		op:             op
		value:          value
		children_start: i32(start)
		children_count: flat.child_count(children.len)
	})
}

fn test_for_in_header_length_and_mut_bindings() {
	mut a := flat.FlatAst.new()
	t := Transformer{
		a: &a
	}
	binding := shared_map_test_node(mut a, .ident, 'x', [])
	value := shared_map_test_node(mut a, .ident, 'y', [])
	container := shared_map_test_node(mut a, .ident, 'm', [])
	four := shared_map_test_node(mut a, .for_in_stmt, '4', [binding, value, container, container])
	three := shared_map_test_node(mut a, .for_in_stmt, '3', [binding, value, container])
	short := shared_map_test_node(mut a, .for_in_stmt, '4', [binding, container])
	assert t.for_in_header_len(a.nodes[int(four)]) == 4
	assert t.for_in_header_len(a.nodes[int(three)]) == 3
	assert t.for_in_header_len(a.nodes[int(short)]) == 2
	assert !t.for_in_binds_mut(a.nodes[int(four)])
	a.set_node_is_mut(binding, true)
	assert t.for_in_binds_mut(a.nodes[int(four)])
	assert t.for_in_binds_mut(a.nodes[int(short)])
	assert !t.for_in_binds_mut(a.nodes[int(shared_map_test_node(mut a, .for_in_stmt, '3', []))])
}

fn test_shared_map_base_finds_shared_maps_and_index_roots() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.set_var_type('m', flat.source_type_id('shared map[string]int'))
	t.set_var_type('plain', flat.source_type_id('map[string]int'))
	m := t.make_ident('m')
	plain := t.make_ident('plain')
	key := t.make_string_literal('k')
	key2 := t.make_string_literal('k2')
	index := shared_map_test_node(mut a, .index, '', [m, key])
	nested := shared_map_test_node(mut a, .index, '', [index, key2])
	plain_index := shared_map_test_node(mut a, .index, '', [plain, key])
	gated := shared_map_test_op_node(mut a, .index, .gated_index, '', [m, key])
	assert (t.shared_map_base(m) or { flat.empty_node }) == m
	assert t.shared_map_base(plain) == none
	assert (t.shared_map_index_base(index) or { flat.empty_node }) == m
	assert (t.shared_map_index_base(nested) or { flat.empty_node }) == m
	assert t.shared_map_index_base(plain_index) == none
	assert t.shared_map_index_base(gated) == none
	assert t.shared_map_index_base(m) == none
	assert t.is_shared_map_type_text(flat.source_type_id('shared map[string]int'))
	assert !t.is_shared_map_type_text(flat.source_type_id('map[string]int'))
	assert !t.is_shared_map_type_text(flat.source_type_int)
}

fn test_collect_shared_map_reads_records_index_selector_and_calls() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.set_var_type('m', flat.source_type_id('shared map[string]int'))
	m := t.make_ident('m')
	key := t.make_string_literal('k')
	index := shared_map_test_node(mut a, .index, '', [m, key])
	t.collect_shared_map_reads(index, false, false)
	assert t.shared_map_read_ids == [int(index)]
	assert t.shared_map_read_locks[int(index)] == m
	t.shared_map_read_ids = []
	t.collect_shared_map_reads(index, true, false)
	assert t.shared_map_read_ids.len == 0
	len_selector := t.make_selector(m, 'len', flat.source_type_int)
	t.collect_shared_map_reads(len_selector, false, false)
	assert t.shared_map_read_ids == [int(len_selector)]
	keys_call := t.make_method_call(m, 'keys', [])
	t.collect_shared_map_reads(keys_call, false, false)
	assert t.shared_map_read_ids.last() == int(keys_call)
	in_expr := shared_map_test_node(mut a, .in_expr, '', [key, m])
	t.collect_shared_map_reads(in_expr, false, false)
	assert t.shared_map_read_ids.last() == int(in_expr)
	block := shared_map_test_node(mut a, .block, '', [])
	or_expr := shared_map_test_node(mut a, .or_expr, '', [index, block])
	t.collect_shared_map_reads(or_expr, false, false)
	assert t.shared_map_read_ids.last() == int(or_expr)
	paren := shared_map_test_node(mut a, .paren, '', [index])
	t.collect_shared_map_reads(paren, false, false)
	assert t.shared_map_read_ids.last() == int(index)
}

fn test_collect_shared_map_reads_in_statements_and_blocks() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.set_var_type('m', flat.source_type_id('shared map[string]int'))
	m := t.make_ident('m')
	key := t.make_string_literal('k')
	index := shared_map_test_node(mut a, .index, '', [m, key])
	ret := shared_map_test_node(mut a, .return_stmt, '', [index])
	t.collect_shared_map_reads_in_stmt(ret, a.nodes[int(ret)])
	assert t.shared_map_read_ids == [int(index)]
	t.shared_map_read_ids = []
	assign := shared_map_test_node(mut a, .assign, '', [index, index])
	t.collect_shared_map_reads_in_stmt(assign, a.nodes[int(assign)])
	assert t.shared_map_read_ids == [int(index)]
	t.shared_map_read_ids = []
	expr_stmt := shared_map_test_node(mut a, .expr_stmt, '', [index])
	block := shared_map_test_node(mut a, .block, '', [expr_stmt])
	t.collect_shared_map_reads_in_block(block, true)
	assert t.shared_map_read_ids == [int(index)]
	t.shared_map_read_ids = []
	t.collect_shared_map_reads_in_block(block, false)
	assert t.shared_map_read_ids.len == 0
	t.record_shared_map_read(7, 5)
	assert t.shared_map_read_locks[7] == 5
	assert t.shared_map_read_ids == [7]
}
