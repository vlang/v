module transform

import v.flat
import v.types

// Keep an all-return-path proof before function lowering replaces literals with
// temporary identifiers. The ownership call summary alone also includes functions
// with a mixture of fresh and borrowed returns.
fn (mut t Transformer) prepare_fresh_array_returns() {
	if isnil(t.tc) || !t.tc.autofree_enabled() {
		return
	}
	for i, node in t.a.nodes {
		if node.kind != .fn_decl || node.generic_params().len > 0
			|| !flat.source_type_shape(node.typ).has(.array_type)
			|| flat.source_type_shape(node.typ).has(.pointer)
			|| flat.source_type_shape(node.typ).has(.optional) {
			continue
		}
		mut returns := []flat.NodeId{}
		for j in 0 .. node.children_count {
			t.collect_outer_return_exprs(t.a.child(&node, j), mut returns)
		}
		if returns.len > 0 && returns.all(t.array_expr_allocates_buffer(it)) {
			t.fresh_array_return_fns[i] = true
		}
	}
}

// Only constructors prove a new outer buffer here. Elements can borrow existing
// values because cleanup after push_many releases storage without dropping them.
fn (t &Transformer) array_expr_allocates_buffer(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= t.a.nodes.len {
		return false
	}
	node := t.a.node(id)
	if node.kind == .paren && node.children_count == 1 {
		return t.array_expr_allocates_buffer(t.a.child(node, 0))
	}
	if node.kind == .array_literal {
		return !t.is_fixed_array_type(node.typ)
	}
	if node.kind == .array_init && flat.source_type_shape(node.typ).has(.array_type) {
		for i in 0 .. node.children_count {
			field := t.a.child_node(node, i)
			if field.kind != .field_init || field.value !in ['len', 'cap', 'init'] {
				return false
			}
		}
		return true
	}
	return false
}

fn (t &Transformer) fresh_array_append_source(id flat.NodeId) bool {
	if isnil(t.tc) || !t.tc.autofree_enabled() {
		return false
	}
	if types.unalias_type(t.tc.resolve_type(id)) !is types.Array {
		return false
	}
	if t.array_expr_allocates_buffer(id) {
		return true
	}
	call_id := t.unwrap_parens(id)
	call := t.a.node(call_id)
	if call.kind != .call || call.children_count == 0 {
		return false
	}
	callee := t.a.child_node(call, 0)
	if callee.kind == .selector {
		if callee.children_count != 1
			|| !t.callee_base_is_not_a_runtime_value(t.a.child(callee, 0)) {
			return false
		}
	} else if callee.kind != .ident {
		return false
	}
	name := t.call_name_for_node(call_id, *call)
	decl := t.fixed_array_call_param_ref(name, *call, 0) or { return false }
	return t.fresh_array_return_fns[decl.decl]
}
