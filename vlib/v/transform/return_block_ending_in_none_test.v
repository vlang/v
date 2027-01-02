module transform

import v.flat

fn none_block_node(mut a flat.FlatAst, kind flat.NodeKind, children []flat.NodeId) flat.NodeId {
	start := a.children.len
	a.children << children
	return a.add_node(flat.Node{
		kind:           kind
		children_start: i32(start)
		children_count: i32(children.len)
	})
}

fn none_block_expr_stmt(mut a flat.FlatAst, kind flat.NodeKind, value string) flat.NodeId {
	expr := a.add_node(flat.Node{ kind: kind, value: value })
	return none_block_node(mut a, .expr_stmt, [expr])
}

// none_block_ending_in_none builds `{ 1; none }`.
fn none_block_ending_in_none(mut a flat.FlatAst) flat.NodeId {
	lead := none_block_expr_stmt(mut a, .int_literal, '1')
	tail := none_block_expr_stmt(mut a, .none_expr, '')
	return none_block_node(mut a, .block, [lead, tail])
}

fn test_block_ends_in_none_accepts_a_block_of_statements_ending_in_none() {
	mut a := flat.FlatAst.new()
	block := none_block_ending_in_none(mut a)
	t := Transformer{
		a: &a
	}
	assert t.block_ends_in_none(block)
}

fn test_block_ends_in_none_rejects_ids_outside_the_ast() {
	mut a := flat.FlatAst.new()
	none_block_ending_in_none(mut a)
	t := Transformer{
		a: &a
	}
	assert !t.block_ends_in_none(flat.NodeId(-1))
	assert !t.block_ends_in_none(flat.NodeId(a.nodes.len))
}

fn test_block_ends_in_none_rejects_an_empty_block() {
	mut a := flat.FlatAst.new()
	empty := none_block_node(mut a, .block, [])
	t := Transformer{
		a: &a
	}
	assert !t.block_ends_in_none(empty)
}

// `{ none }` has no statements to lose: the plain `none` return already handles it.
fn test_block_ends_in_none_rejects_a_block_that_is_only_none() {
	mut a := flat.FlatAst.new()
	tail := none_block_expr_stmt(mut a, .none_expr, '')
	only_none := none_block_node(mut a, .block, [tail])
	t := Transformer{
		a: &a
	}
	assert !t.block_ends_in_none(only_none)
}

// A `$if` inside a `$if` branch: `{ 2; { 1; none } }` and `{ { 1; none } }` end in `none`
// through the inner block, and the lowering keeps the inner statements in a block of their own.
fn test_block_ends_in_none_through_a_nested_block() {
	mut a := flat.FlatAst.new()
	inner := none_block_ending_in_none(mut a)
	inner_stmt := none_block_node(mut a, .expr_stmt, [inner])
	lead := none_block_expr_stmt(mut a, .int_literal, '2')
	outer := none_block_node(mut a, .block, [lead, inner_stmt])
	only_inner := none_block_node(mut a, .block, [inner_stmt])
	source := none_block_node(mut a, .return_stmt, [outer])
	mut t := Transformer{
		a: &a
	}
	t.cur_fn_ret_type = flat.source_type_id('?int')
	assert t.block_ends_in_none(outer)
	assert t.block_ends_in_none(only_inner)
	lowered := t.lower_block_ending_in_none(outer, source)
	lowered_node := a.nodes[int(lowered)]
	nested := a.nodes[int(a.child(&lowered_node, lowered_node.children_count - 1))]
	assert nested.kind == .block
	assert a.nodes[int(a.child(&nested, nested.children_count - 1))].kind == .return_stmt
}

fn test_block_value_id_unwraps_only_a_one_child_expression_statement() {
	mut a := flat.FlatAst.new()
	value := a.add_node(flat.Node{ kind: .none_expr })
	ret := none_block_node(mut a, .return_stmt, [value])
	lead := none_block_expr_stmt(mut a, .int_literal, '1')
	ends_in_return := none_block_node(mut a, .block, [lead, ret])
	second := a.add_node(flat.Node{ kind: .none_expr })
	two_child_stmt := none_block_node(mut a, .expr_stmt, [value, second])
	ends_in_two_child_stmt := none_block_node(mut a, .block, [lead, two_child_stmt])
	t := Transformer{
		a: &a
	}
	assert t.block_value_id(a.nodes[int(ends_in_return)]) == ret
	assert !t.block_ends_in_none(ends_in_return)
	assert t.block_value_id(a.nodes[int(ends_in_two_child_stmt)]) == two_child_stmt
	assert !t.block_ends_in_none(ends_in_two_child_stmt)
}

fn test_return_block_ending_in_none_lowers_only_in_an_option_function() {
	mut a := flat.FlatAst.new()
	block := none_block_ending_in_none(mut a)
	ret := none_block_node(mut a, .return_stmt, [block])
	mut t := Transformer{
		a: &a
	}
	t.cur_fn_ret_type = flat.source_type_id('int')
	assert t.return_block_ending_in_none(a.nodes[int(ret)], ret) == none
}

// Only a single-value return is lowered: lowering `return { 1; none }, 2` from its first
// value would drop the second.
fn test_return_block_ending_in_none_ignores_a_return_of_several_values() {
	mut a := flat.FlatAst.new()
	block := none_block_ending_in_none(mut a)
	second := a.add_node(flat.Node{ kind: .int_literal, value: '2' })
	ret := none_block_node(mut a, .return_stmt, [block, second])
	mut t := Transformer{
		a: &a
	}
	t.cur_fn_ret_type = flat.source_type_id('?int')
	assert t.return_block_ending_in_none(a.nodes[int(ret)], ret) == none
	single := none_block_node(mut a, .return_stmt, [block])
	assert t.return_block_ending_in_none(a.nodes[int(single)], single) != none
}

fn test_lower_block_ending_in_none_marks_the_return_with_its_source() {
	mut a := flat.FlatAst.new()
	block := none_block_ending_in_none(mut a)
	source := none_block_node(mut a, .return_stmt, [block])
	mut t := Transformer{
		a: &a
	}
	t.cur_fn_ret_type = flat.source_type_id('?int')
	lowered := t.lower_block_ending_in_none(block, source)
	lowered_node := a.nodes[int(lowered)]
	last := a.nodes[int(a.child(&lowered_node, lowered_node.children_count - 1))]
	assert last.kind == .return_stmt
	marked := transformed_return_source(last.value) or {
		assert false, 'the lowered return has no source mark: `${last.value}`'
		return
	}
	assert marked == int(source).str()
}
