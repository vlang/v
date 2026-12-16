module c

import v.flat
import v.types

fn block_expr_defer_node(mut a flat.FlatAst, kind flat.NodeKind, value string, children []flat.NodeId) flat.NodeId {
	start := a.children.len
	a.children << children
	return a.add_node(flat.Node{
		kind:           kind
		value:          value
		children_start: i32(start)
		children_count: i32(children.len)
	})
}

// block_expr_defer_gen builds a block used as an expression whose first child is
// `defer { 42 }` and whose last child is `tail`, and returns the generator and the block.
fn block_expr_defer_gen(mut a flat.FlatAst, tail flat.NodeId) (&FlatGen, flat.NodeId) {
	marker := a.add_node(flat.Node{ kind: .int_literal, value: '42' })
	body_stmt := block_expr_defer_node(mut a, .expr_stmt, '', [marker])
	body := block_expr_defer_node(mut a, .block, '', [body_stmt])
	defer_stmt := block_expr_defer_node(mut a, .defer_stmt, '', [body])
	block := block_expr_defer_node(mut a, .block, '', [defer_stmt, tail])
	mut tc := types.TypeChecker.new(a)
	mut g := FlatGen.new()
	g.a = a
	g.tc = &tc
	return g, block
}

// A block whose last child is a statement, not a value: its defer runs after that statement.
fn test_block_expression_without_a_value_runs_its_defer_at_the_end() {
	mut a := flat.FlatAst.new()
	label := a.add_node(flat.Node{ kind: .label_stmt, value: 'block_end' })
	mut g, block := block_expr_defer_gen(mut a, label)
	g.gen_expr(block)
	code := g.sb.str()
	label_at := code.index(': ;') or { -1 }
	defer_at := code.index('42') or { -1 }
	assert label_at >= 0, code
	assert defer_at > label_at, code
	assert g.defers.len == 0
}

// A block whose value is void: the value is evaluated as a statement, then the defer runs,
// with no temporary to hold the value.
fn test_block_expression_with_a_void_value_runs_its_defer_after_the_value() {
	mut a := flat.FlatAst.new()
	value := a.add_node(flat.Node{ kind: .ident, value: 'void_value' })
	tail := block_expr_defer_node(mut a, .expr_stmt, '', [value])
	mut g, block := block_expr_defer_gen(mut a, tail)
	g.cur_param_types['void_value'] = types.Type(types.void_)
	g.gen_expr(block)
	code := g.sb.str()
	value_at := code.index('void_value') or { -1 }
	defer_at := code.index('42') or { -1 }
	assert value_at >= 0, code
	assert defer_at > value_at, code
	assert !code.contains('void _t'), code
	assert g.defers.len == 0
}

// A value whose type has no C spelling cannot be held in a temporary: the helper refuses it
// with an error before writing any of the value, instead of emitting `  _t1 = x;`.
fn test_block_expression_value_with_no_c_type_is_an_error() {
	mut a := flat.FlatAst.new()
	value := a.add_node(flat.Node{ kind: .ident, value: 'untyped_value' })
	tail := block_expr_defer_node(mut a, .expr_stmt, '', [value])
	mut g, _ := block_expr_defer_gen(mut a, tail)
	// A struct with no name has no C spelling (`value_c_type` gives '').
	g.cur_param_types['untyped_value'] = types.Type(types.Struct{})
	g.cur_fn_name = 'main.holder'
	g.cur_fn_source_file = 'holder.v'
	suffix := g.gen_block_expr_value_then_defers(value, 0) or {
		assert err.msg().contains('no C type'), err.msg()
		assert err.msg().contains('main.holder (holder.v)'), err.msg()
		assert g.sb.str() == '', g.sb.str()
		return
	}
	assert false, 'expected an error, got suffix `${suffix}` and `${g.sb.str()}`'
}

// A block whose value is a bare `none` runs its defer before the `none` is written, and the
// `none` is written once: it is not also evaluated as a statement before the defer.
fn test_block_expression_none_value_is_written_once_after_the_defer() {
	mut a := flat.FlatAst.new()
	none_id := a.add_node(flat.Node{ kind: .none_expr })
	tail := block_expr_defer_node(mut a, .expr_stmt, '', [none_id])
	mut g, block := block_expr_defer_gen(mut a, tail)
	g.gen_expr(block)
	code := g.sb.str()
	defer_at := code.index('42') or { -1 }
	assert defer_at >= 0, code
	assert code.count('.ok = false') == 1, code
	none_at := code.index('.ok = false') or { -1 }
	assert none_at > defer_at, code
	assert g.defers.len == 0
}

// block_expr_none_value finds the `none` a value yields: the `none` itself, the last value of
// a block (through a one-child expression statement or a nested block), and nothing for a
// node that is not a block even when its last child is a `none` (a call's argument), nor for
// an id outside the AST.
fn test_block_expr_none_value_finds_only_a_yielded_none() {
	mut a := flat.FlatAst.new()
	none_id := a.add_node(flat.Node{ kind: .none_expr })
	stmt := block_expr_defer_node(mut a, .expr_stmt, '', [
		a.add_node(flat.Node{ kind: .int_literal, value: '1' }),
	])
	tail := block_expr_defer_node(mut a, .expr_stmt, '', [none_id])
	inner := block_expr_defer_node(mut a, .block, '', [stmt, tail])
	outer := block_expr_defer_node(mut a, .block, '', [stmt, inner])
	callee := a.add_node(flat.Node{ kind: .ident, value: 'f' })
	call := block_expr_defer_node(mut a, .call, '', [callee, none_id])
	// A one-child node that is not an expression statement is not unwrapped, nor is an
	// expression statement with two children.
	one_arg_call := block_expr_defer_node(mut a, .call, '', [none_id])
	call_tail := block_expr_defer_node(mut a, .block, '', [stmt, one_arg_call])
	two_child_stmt := block_expr_defer_node(mut a, .expr_stmt, '', [none_id, callee])
	two_child_tail := block_expr_defer_node(mut a, .block, '', [stmt, two_child_stmt])
	// An empty block yields nothing; its children start right after a `none` child, so reading
	// a child of it would find that `none`.
	block_expr_defer_node(mut a, .expr_stmt, '', [none_id])
	empty := block_expr_defer_node(mut a, .block, '', [])
	mut g := FlatGen.new()
	g.a = &a
	assert g.block_expr_none_value(none_id) or { flat.NodeId(-2) } == none_id
	assert g.block_expr_none_value(inner) or { flat.NodeId(-2) } == none_id
	assert g.block_expr_none_value(outer) or { flat.NodeId(-2) } == none_id
	if found := g.block_expr_none_value(call) {
		assert false, 'a call is not a block; got ${found}'
	}
	if found := g.block_expr_none_value(call_tail) {
		assert false, 'a one-child call is not unwrapped; got ${found}'
	}
	if found := g.block_expr_none_value(two_child_tail) {
		assert false, 'a two-child expression statement is not unwrapped; got ${found}'
	}
	if found := g.block_expr_none_value(empty) {
		assert false, 'an empty block yields nothing; got ${found}'
	}
	if found := g.block_expr_none_value(flat.NodeId(-1)) {
		assert false, 'id -1 is outside the AST; got ${found}'
	}
	if found := g.block_expr_none_value(flat.NodeId(a.nodes.len)) {
		assert false, 'id nodes.len is outside the AST; got ${found}'
	}
}
