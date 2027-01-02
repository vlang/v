module transform

import v.flat { NodeId, Node }
import v.types

// EscapeCallStorageBorrow holds a call's already-proven storage-only summary.
// The borrowed slice belongs to the transformer's immutable summary table.
struct EscapeCallStorageBorrow {
	summary []bool
	offset  int
}

fn (b EscapeCallStorageBorrow) borrows(child_index int) bool {
	if child_index == 0 && b.offset != 1 { return false }
	index := if child_index == 0 { 0 } else { child_index - 1 + b.offset }
	return index >= 0 && index < b.summary.len && b.summary[index]
}

// escape_call_storage_borrow uses the existing storage-only proof for an
// exactly aligned direct call. It does not prove that the value's payload is
// unrelated to the result: aggregate copies can carry pointers elsewhere.
fn (t &Transformer) escape_call_storage_borrow(id NodeId, call Node) EscapeCallStorageBorrow {
	if isnil(t.tc) || call.children_count == 0 {
		return EscapeCallStorageBorrow{}
	}
	callee := t.first_child_node(call)
	// Wrapped generic/function-value callees need an independent identity proof.
	if callee.kind !in [.ident, .selector] {
		return EscapeCallStorageBorrow{}
	}
	name := t.call_name_for_node(id, call)
	decl := t.fixed_array_call_param_ref(name, call, 0) or { return EscapeCallStorageBorrow{} }
	summary := t.fixed_array_borrow_params[decl.decl] or { return EscapeCallStorageBorrow{} }
	params := t.call_param_types_decl_cache[decl.decl] or { return EscapeCallStorageBorrow{} }
	offset := t.call_param_offset(name, call, params)
	// Optional/context arguments and named or spread forms need their own ABI
	// alignment proof. Leave those calls conservative.
	if call.children_count - 1 != params.len - offset {
		return EscapeCallStorageBorrow{}
	}
	for i in 1 .. call.children_count {
		if t.a.node(t.child(call, i)).kind == .field_init || t.call_arg_is_spread(t.child(call, i)) {
			return EscapeCallStorageBorrow{}
		}
	}
	if is_selector(callee) {
		base_id := t.first_child(callee)
		base := types.unalias_type(types.unwrap_all_pointers(t.tc.resolve_type(base_id)))
		if base is types.Interface {
			return EscapeCallStorageBorrow{}
		}
		// The receiver type only tells a function-valued field from a method.
		if t.struct_field_name_may_exist(callee.value)
			&& t.receiver_selector_is_fn_field(t.normalize_type_alias(t.trim_pointer_type(t.lvalue_type(base_id))), callee.value) {
			return EscapeCallStorageBorrow{}
		}
	}
	return EscapeCallStorageBorrow{
		summary: summary
		offset:  offset
	}
}

// escape_storage_borrow_ident restricts the new storage projection to locals
// whose complete recorded payload provenance is available by name. Dereferences
// and scalar fields/indexes need their original conservative address provenance.
fn (t &Transformer) escape_storage_borrow_ident(id NodeId) bool {
	return t.a.node(t.fixed_array_unwrap_arg(id)).kind == .ident
}

// A fixed array stores its elements inline. Keep the root's complete payload
// provenance, even when the callee only receives one element's address.
fn (t &Transformer) escape_storage_borrow_root(id NodeId) ?NodeId {
	operand := t.fixed_array_unwrap_arg(id)
	node := t.a.node(operand)
	if node.kind == .ident { return operand }
	if node.kind != .index || node.children_count != 2 || node.value == 'range' || isnil(t.tc) {
		return none
	}
	root := t.fixed_array_unwrap_arg(t.first_child(node))
	if t.a.node(root).kind != .ident || types.unalias_type(t.tc.resolve_type(root)) !is types.ArrayFixed {
		return none
	}
	return root
}
