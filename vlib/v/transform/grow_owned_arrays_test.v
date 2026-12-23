module transform

import v.flat
import v.types

// grow_owned_test_node appends a node with the given children to a hand-built AST.
fn grow_owned_test_node(mut a flat.FlatAst, kind flat.NodeKind, value string, children []flat.NodeId) flat.NodeId {
	return grow_owned_test_op_node(mut a, kind, .none, value, children)
}

fn grow_owned_test_op_node(mut a flat.FlatAst, kind flat.NodeKind, op flat.Op, value string, children []flat.NodeId) flat.NodeId {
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

fn test_grow_owned_candidate_accepts_fresh_local_arrays() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	init := t.make_array_init(flat.source_type_int)
	decl := grow_owned_test_op_node(mut a, .decl_assign, .assign, '', [
		t.make_ident('a'),
		init,
	])
	a.set_node_is_mut(decl, true)
	name, elem := t.grow_owned_candidate(decl) or { panic('expected an array init candidate') }
	assert name == 'a'
	assert elem == 'int'
	literal := t.make_array_literal_typed([t.make_int_literal(1)], flat.source_type_id('[]int'))
	literal_decl := grow_owned_test_op_node(mut a, .decl_assign, .assign, '', [
		t.make_ident('b'),
		literal,
	])
	a.set_node_is_mut(literal_decl, true)
	literal_name, literal_elem := t.grow_owned_candidate(literal_decl) or {
		panic('expected an array literal candidate')
	}
	assert literal_name == 'b'
	assert literal_elem == ''
	plain := grow_owned_test_op_node(mut a, .decl_assign, .assign, '', [
		t.make_ident('c'),
		init,
	])
	assert t.grow_owned_candidate(plain) == none
	scalar := grow_owned_test_op_node(mut a, .decl_assign, .assign, '', [
		t.make_ident('d'),
		t.make_int_literal(1),
	])
	a.set_node_is_mut(scalar, true)
	assert t.grow_owned_candidate(scalar) == none
	selector := t.make_selector(t.make_ident('e'), 'field', flat.source_type_int)
	field_decl := grow_owned_test_op_node(mut a, .decl_assign, .assign, '', [selector, init])
	a.set_node_is_mut(field_decl, true)
	assert t.grow_owned_candidate(field_decl) == none
}

fn test_collect_grow_owned_arrays_sets_flags_for_append_and_return() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	init := t.make_array_init(flat.source_type_int)
	decl := grow_owned_test_op_node(mut a, .decl_assign, .assign, '', [
		t.make_ident('a'),
		init,
	])
	a.set_node_is_mut(decl, true)
	append_expr := t.make_infix(.left_shift, t.make_ident('a'), t.make_int_literal(1))
	append_stmt := t.make_expr_stmt(append_expr)
	ret := grow_owned_test_node(mut a, .return_stmt, '', [t.make_ident('a')])
	t.collect_grow_owned_arrays([decl, append_stmt, ret])
	assert t.grow_owned_decls[int(decl)] == 'a'
	assert t.grow_owned_returns[int(ret)] == 'a'
	t.grow_owned_decls = map[int]string{}
	t.grow_owned_returns = map[int]string{}
	t.collect_grow_owned_arrays([decl, ret])
	assert t.grow_owned_decls.len == 0
	copy := grow_owned_test_node(mut a, .decl_assign, '', [t.make_ident('b'), t.make_ident('a')])
	t.collect_grow_owned_arrays([decl, append_stmt, copy])
	assert t.grow_owned_decls.len == 0
}

fn test_grow_owned_name_helpers_and_flag_statement() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, {
		'main': true
	})
	ident := t.make_ident('a')
	assert t.grow_owned_is_name(ident, 'a')
	assert !t.grow_owned_is_name(ident, 'b')
	assert !t.grow_owned_is_name(flat.empty_node, 'a')
	assert t.grow_owned_mentions(ident, 'a')
	nested := grow_owned_test_node(mut a, .index, '', [t.make_ident('b'), ident])
	assert t.grow_owned_mentions(nested, 'a')
	assert !t.grow_owned_mentions(nested, 'c')
	assert !t.grow_owned_mentions(flat.empty_node, 'a')
	stmt := t.make_grow_owned_flag_stmt('a', 'own_grown_buffers')
	node := a.nodes[int(stmt)]
	assert node.kind == .expr_stmt
	call := a.child_node(&node, 0)
	assert call.kind == .call
	assert a.child_node(call, 0).value == 'own_grown_buffers'
	assert t.used_fns['array.own_grown_buffers']
}
