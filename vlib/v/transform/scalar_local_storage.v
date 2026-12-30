module transform

import v.flat { NodeId, Node }
import v.types

// scalar_local_stays_on_stack reports that the declaration `id` of the number `name` does not need
// heap storage, although a variable with the same name does. Escaping variables are recorded by
// name, so another scope of the function can declare the one whose address escapes.
fn (t &Transformer) scalar_local_stays_on_stack(id NodeId, name string, typ u32) bool {
	if isnil(t.tc) || t.tc.parse_type(typ) !is types.Primitive { return false }
	parent := t.a.parent(id)
	if !t.valid_node_id(parent) || t.a.node(parent).kind !in [.fn_decl, .block] { return false }
	mut in_scope := false
	for child in t.a.children_of(t.a.node(parent)) {
		if child == id {
			in_scope = true
			continue
		}
		if in_scope && !t.only_reads_scalar(child, name) { return false }
	}
	return in_scope
}

// only_reads_scalar reports that the code below `id` uses the number `name` only in ways that
// cannot take its address: in calculations and conditions, as the target or the value of an
// assignment to a number, and as a result or an argument that is a number too. Each other use
// returns false.
fn (t &Transformer) only_reads_scalar(id NodeId, name string) bool {
	if !t.valid_node_id(id) { return true }
	node := t.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr, .spawn_expr, .defer_stmt, .asm_stmt, .sql_expr,
		.comptime_if, .comptime_for] {
		return !t.node_mentions_name(id, name)
	}
	for i in 0 .. node.children_count {
		child := t.child(node, i)
		value := t.unwrap_parens(child)
		if !t.valid_node_id(value) { continue }
		value_node := t.a.node(value)
		if value_node.kind == .ident && value_node.value_text() == name {
			if !t.scalar_operand_is_read(id, node, i) { return false }
			continue
		}
		if !t.only_reads_scalar(child, name) { return false }
	}
	return true
}

fn (t &Transformer) scalar_operand_is_read(id NodeId, node &Node, i int) bool {
	return match node.kind {
		.infix { node.op != .left_shift && t.type_is_number(t.child(node, 1 - i)) }
		.prefix { node.op != .amp && node.op != .arrow }
		.postfix { true }
		.assign { node.children_count == 2 && t.type_is_number(t.child(node, 1 - i)) }
		.decl_assign { node.children_count == 2 && i == 1 && t.type_is_number(t.child(node, 0)) }
		.cast_expr { t.tc.resolve_type(id) is types.Primitive }
		.return_stmt { node.children_count == 1 && t.returns_number() }
		.call { i > 0 && t.call_param_is_number(id, node, i) }
		else { false }
	}
}

fn (t &Transformer) type_is_number(id NodeId) bool {
	return t.tc.resolve_type(id) is types.Primitive
}

fn (t &Transformer) returns_number() bool {
	mut typ := *t.tc.parse_type(t.cur_fn_ret_type)
	if typ is types.OptionType {
		typ = *typ.base_type
	} else if typ is types.ResultType {
		typ = *typ.base_type
	}
	return typ is types.Primitive
}

fn (t &Transformer) call_param_is_number(id NodeId, node &Node, i int) bool {
	name := t.tc.resolved_call_name(id) or { return false }
	params := t.tc.fn_param_types[name] or { return false }
	index := i - 1 + params.len - int(node.children_count) + 1
	return !t.tc.fn_variadic[name] && index >= 0 && index < params.len
		&& params[index] is types.Primitive
}

fn (t &Transformer) node_mentions_name(id NodeId, name string) bool {
	if !t.valid_node_id(id) { return false }
	node := t.a.node(id)
	return node.value_text() == name
		|| t.a.children_of(node).any(t.node_mentions_name(it, name))
}
