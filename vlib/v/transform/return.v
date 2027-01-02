module transform

import v.flat { NodeId, Node, source_type_id, source_type_syntax }
import v.types { unalias_type }

const direct_optional_forward_return_value = '__direct_optional_forward'
const optional_success_return_value = '__optional_success_return'
const transformed_return_value_prefix = '__transformed_return:'
const transformed_direct_optional_forward_value_prefix = '__transformed_direct_optional_forward:'
const ownership_propagation_sync_expr_value = '__v_ownership_propagation_sync'

// branch_tail_expr extracts the tail EXPRESSION id from a branch block,
// unwrapping a trailing `.expr_stmt` so we get the expression inside it
// rather than the statement wrapper.
fn (t &Transformer) branch_tail_expr(block_id NodeId) NodeId {
	if block_id < 0 { return block_id }
	block := t.node_value(block_id)
	if block.kind != .block || block.children_count == 0 { return block_id }
	last_id := t.last_child(block)
	last := t.node_value(last_id)
	if last.kind == .expr_stmt && last.children_count > 0 { return t.first_child(last) }
	return last_id
}

// make_return builds a `return <val>` statement node with the given type.
fn (mut t Transformer) make_return(val NodeId, ret_typ_id u32) NodeId {
	return t.make_return_values([val], ret_typ_id)
}

fn (mut t Transformer) make_direct_optional_forward_return(val NodeId, ret_typ_id u32) NodeId {
	ret := t.make_return(val, ret_typ_id)
	t.set_node_value(int(ret), direct_optional_forward_return_value)
	return ret
}

fn (mut t Transformer) make_return_values(vals []NodeId, ret_typ_id u32) NodeId {
	return t.add_with_children(vals, Node{ kind: .return_stmt, typ: ret_typ_id })
}

// transformed_return_source returns the source node in the mark of a return: its id, and for a
// copy of a match branch body the patterns that it was copied for (`12;1`).
fn transformed_return_source(value string) ?string {
	prefix := if value.starts_with(transformed_return_value_prefix) {
		transformed_return_value_prefix
	} else if value.starts_with(transformed_direct_optional_forward_value_prefix) {
		transformed_direct_optional_forward_value_prefix
	} else {
		return none
	}
	text := value[prefix.len..]
	if text.len == 0 { return none }
	return text
}

fn (mut t Transformer) transformed_direct_optional_forward_return(value_id NodeId, ret_typ_id u32, source_return_id NodeId) ?NodeId {
	if !t.is_optional_type_name(ret_typ_id) || !t.return_expr_is_optional_result(value_id)
		|| t.returned_option_payload_needs_conversion(value_id, ret_typ_id) {
		return none
	}
	expr_type := t.qualify_optional_type(t.optional_result_expr_type_name(value_id))

	qualified_ret_id := t.qualify_optional_type(ret_typ_id)
	if !t.optional_types_match(qualified_ret_id, expr_type) { return none }
	value := t.clone_borrowed_storage_projection(value_id, t.transform_optional_wrapper_expr(value_id), qualified_ret_id)
	t.annotate(value, qualified_ret_id)
	ret := t.make_return(value, qualified_ret_id)
	t.set_node_value(int(ret), transformed_direct_optional_forward_value_prefix +
		t.return_drop_source(source_return_id))
	return ret
}

// return_drop_source returns the source of the drop list of the return `id`, which can be a
// source node or a return that is already marked with its source.
fn (t &Transformer) return_drop_source(id NodeId) string {
	return transformed_return_source(t.node_value(id).value) or { int(id).str() }
}

fn (t &Transformer) transformed_return_value(source_id NodeId) string {
	return transformed_return_value_prefix + t.return_drop_source(source_id)
}

fn (mut t Transformer) mark_transformed_return(ret_id NodeId, source_id NodeId) {
	if source_id == flat.empty_node { return }
	t.set_node_value(int(ret_id), t.transformed_return_value(source_id))
}

fn (mut t Transformer) make_transformed_return(val NodeId, ret_typ_id u32, source_id NodeId) NodeId {
	return t.make_transformed_return_values([val], ret_typ_id, source_id)
}

fn (mut t Transformer) make_transformed_return_values(vals []NodeId, ret_typ_id u32, source_id NodeId) NodeId {
	ret := t.make_return_values(vals, ret_typ_id)
	t.mark_transformed_return(ret, source_id)
	return ret
}

fn (t &Transformer) current_return_multi_count() int {
	if isnil(t.tc) || t.cur_fn_ret_type == 0 { return 0 }
	items := multi_return_types_from_type(t.tc.parse_type(t.cur_fn_ret_type), 0) or { return 0 }
	return items.len
}

fn (mut t Transformer) return_values_from_ids(ids []NodeId) []NodeId {
	mut vals := []NodeId{cap: ids.len}
	for i, id in ids {
		vals << t.transform_return_child(id, i, ids.len)
	}
	return vals
}

fn (mut t Transformer) transformed_branch_error_return(value_id NodeId, ret_typ_id u32, source_return_id NodeId) ?NodeId {
	if !has_shape(t.normalize_type_alias(ret_typ_id), .result_type) { return none }
	payload_type := t.qualified_optional_base(ret_typ_id)

	if !t.return_expr_is_propagated_err(value_id, payload_type) { return none }
	ret := t.make_none_return_stmt_with_err_expr(t.transform_returned_error(value_id))
	t.mark_transformed_return(ret, source_return_id)
	return ret
}

// IError boxing needs the alias that supplies the methods even after the
// operand has been lowered to its scalar storage type.
fn (mut t Transformer) box_ierror_alias(id NodeId, target u32) ?NodeId {
	if isnil(t.tc) { return none }
	operand := t.node_value(id)
	by_ref := operand.kind == .prefix && operand.op == .amp && operand.children_count == 1
	source := if by_ref { t.first_child(operand) } else { id }
	raw := t.raw_var_type_for_expr(source) or { return none }
	if !t.is_type_alias_name(raw) || !t.tc.named_type_compatible_with_ierror(raw) { return none }
	// Let normal interface boxing dispatch pointer aliases through their pointee.
	if is_pointer_type(t.normalize_type_alias(raw)) { return none }
	typ := if by_ref { pointer_to(raw) } else { raw }
	return t.cast_to(target, t.cast_to(typ, t.transform_expr(id)))
}

// transform_returned_error lowers the error of a failed-result return. When ownership analysis
// decided that the error is read from borrowed storage, such as a module-level `IError`
// constant, the caller receives an independent clone that it may free.
fn (mut t Transformer) transform_returned_error(value_id NodeId) NodeId {
	source_id := t.unwrap_parens(value_id)
	source := t.node_value(source_id)
	if source.kind == .ident && source.value == 'err' && t.implicit_err_binding_active()
		&& t.expr_has_smartcast(source_id) && !isnil(t.tc) && t.tc.autofree_mode
		&& !t.tc.ownership_expr_is_borrowed_projection(source_id)
		&& t.is_builtin_ierror_interface_name(t.raw_expr_type_without_smartcast(source_id)) {
		// After `if err is MyError` the same error is returned, not a new one for its value.
		return t.make_plain_expr_for_smartcast(source_id)
	}
	err_expr := t.box_ierror_alias(value_id, source_type_id('IError')) or {
		t.transform_expr(value_id)
	}
	mut err_type := t.return_ierror_expr_type(value_id)
	if err_type == 0 {
		err_type = source_type_id('IError')
	}
	return t.clone_borrowed_projection(value_id, err_expr, err_type)
}

fn (mut t Transformer) return_expr_is_propagated_err(id NodeId, payload_type_id u32) bool {
	if !t.valid_node_id(id) { return false }
	mut expression_id := id
	mut node := t.node_value(expression_id)
	mut shadows_implicit_err := false
	mut shadowed_err_type := u32(0)
	for node.children_count > 0 {
		if node.kind in [.paren, .expr_stmt] && node.children_count == 1 {
			expression_id = t.first_child(node)
		} else if node.kind == .block {
			for i in 0 .. node.children_count - 1 {
				statement := t.a.child_node(node, i)
				if statement.kind != .decl_assign { continue }
				for j in 0 .. t.multi_assign_lhs_count(statement) {
					binding := t.a.node(t.multi_assign_lhs_id(statement, j))
					if binding.kind == .ident && binding.value == 'err' {
						shadows_implicit_err = true
						shadowed_err_type = t.return_decl_binding_type(*statement, j)
						break
					}
				}
			}
			expression_id = t.last_child(node)
		} else {
			break
		}
		node = t.a.nodes[expression_id]
	}
	actual_type := (if node.kind == .ident && node.value == 'err' && shadows_implicit_err {
		(t.return_ierror_type_candidate(shadowed_err_type) or { u32(0) })
	} else {
		t.return_ierror_expr_type(expression_id)
	})
	if actual_type == 0 { return false }
	// Explicit error construction and the active implicit `err` binding denote
	// failure. Other IError-compatible values can instead be successful payloads
	// when the surrounding result expects their type (for example `!IError`).
	if t.is_error_call(node)
		|| (node.kind == .ident && node.value == 'err' && !shadows_implicit_err
			&& t.implicit_err_binding_active()) {
		return true
	}
	if payload_type_id == u32(0) || payload_type_id == flat.source_type_unknown
		|| flat.source_type_query(payload_type_id).has(.unknown_fragment) {
		return true
	}
	return !t.resolved_receiver_arg_compatible(expression_id, actual_type, payload_type_id)
}

fn (t &Transformer) return_decl_binding_type(decl Node, index int) u32 {
	lhs_count := t.multi_assign_lhs_count(decl)
	if lhs_count == 1 { return t.infer_decl_type(&decl) }
	lhs_id := t.multi_assign_lhs_id(decl, index)
	if !isnil(t.tc) {
		if typ := t.tc.expr_type(lhs_id) {
			name_id := t.tc.type_name(typ)
			if decl_type_is_usable(name_id) { return name_id }
		}
	}
	lhs := t.a.node(lhs_id)
	if decl_type_is_usable(lhs.typ) { return lhs.typ }
	if t.multi_assign_rhs_count(decl) == lhs_count {
		return t.decl_rhs_type(t.multi_assign_rhs_id(decl, index))
	}
	if items := t.multi_return_types_for_expr(t.child(decl, 1), lhs_count) {
		return t.semantic_type_name(items[index])
	}
	return 0
}

fn (t &Transformer) return_ierror_expr_type(id NodeId) u32 {
	if !t.valid_node_id(id) { return 0 }
	if sc := t.find_smartcast_for_expr(id) {
		return t.return_ierror_type_candidate(t.smartcast_target_type(sc)) or { u32(0) }
	}
	node := t.node_value(id)
	primary_type := match node.kind {
		.struct_init, .cast_expr, .as_expr {
			node.source_value_id()
		}
		.ident {
			t.var_type(node.value)
		}
		.call {
			t.get_call_return_type(id, node)
		}
		else {
			u32(0)
		}
	}
	if typ_id := t.return_ierror_type_candidate(primary_type) { return typ_id }
	for typ in [node.typ, t.raw_checker_node_type(id), t.original_expr_type(id), t.node_type(id)] {
		if candidate_id := t.return_ierror_type_candidate(typ) { return candidate_id }
	}
	return 0
}

fn (t &Transformer) return_ierror_type_candidate(typ_id u32) ?u32 {
	if typ_id == u32(0) || typ_id == flat.source_type_unknown
		|| flat.source_type_query(typ_id).has(.unknown_fragment) {
		return none
	}
	if t.is_ierror_type(typ_id) { return typ_id }
	if !t.is_type_alias_name(t.trim_pointer_type(typ_id)) { return none }
	resolved_id := t.alias_str_resolved_base_type(typ_id)
	if resolved_id != typ_id && t.is_ierror_type(resolved_id) {
		return resolved_id
	}
	return none
}

fn (mut t Transformer) try_return_direct_optional_expr(node Node) ?[]NodeId {
	if node.children_count != 1 || !t.is_optional_type_name(t.cur_fn_ret_type) { return none }
	mut child_id := t.first_child(node)
	child := t.node_value(child_id)
	if child.kind == .none_expr { return none }
	mut skipped_propagation := false
	if !t.return_expr_is_optional_result(child_id) {
		// `return call()!` is represented as an or-expression whose semantic type
		// is the successful payload. When the surrounding function returns the
		// same Result, forward the source wrapper directly. Lowering the synthetic
		// propagation body first can otherwise stage the payload using the wrapper
		// type after generic specialization.
		if child.kind != .or_expr || child.value !in ['!', '?']
			|| child.children_count == 0 {
			return none
		}
		child_id = t.first_child(child)
		skipped_propagation = true
	}
	ret_type := t.qualify_optional_type(t.cur_fn_ret_type)
	expr_type := t.qualify_optional_type(t.optional_result_expr_type_name(child_id))

	if !t.optional_types_match(ret_type, expr_type)
		|| t.returned_option_payload_needs_conversion(child_id, ret_type) {
		return none
	}
	mut new_expr := t.clone_borrowed_storage_projection(child_id, t.transform_optional_wrapper_expr(child_id), ret_type)
	t.annotate(new_expr, ret_type)
	if skipped_propagation {
		// Keep CGen's positional ownership records aligned after removing the or-expression.
		new_expr = t.make_paren(new_expr)
		t.set_node_value(int(new_expr), ownership_propagation_sync_expr_value)
		t.annotate(new_expr, ret_type)
	}
	mut result := []NodeId{}
	t.drain_pending(mut result)
	result << t.make_direct_optional_forward_return(new_expr, ret_type)
	return result
}

fn (mut t Transformer) optional_types_match(a_id u32, b_id u32) bool {
	if !t.is_optional_type_name(a_id) || !t.is_optional_type_name(b_id)
		|| has_shape(a_id, .option_type) != has_shape(b_id, .option_type) {
		return false
	}
	a_base_id := t.normalize_type_alias(t.optional_base_type(a_id))

	b_base_id := t.normalize_type_alias(t.optional_base_type(b_id))

	if a_base_id == b_base_id { return true }
	if isnil(t.tc) { return false }
	old_tc_file := t.tc.cur_file
	old_tc_module := t.tc.cur_module
	t.tc.cur_file = t.cur_file
	t.tc.cur_module = t.cur_module
	a_type := t.tc.parse_type(a_base_id)
	b_type := t.tc.parse_type(b_base_id)
	t.tc.cur_file = old_tc_file
	t.tc.cur_module = old_tc_module
	if a_type is types.Unknown || b_type is types.Unknown { return false }
	return t.tc.type_name(a_type) == t.tc.type_name(b_type)
}

// try_expand_return_optional_expr
// supports helper handling in transform.
fn (mut t Transformer) try_expand_return_optional_expr(source_return_id NodeId, node Node) ?[]NodeId {
	if node.children_count != 1 || !t.is_optional_type_name(t.cur_fn_ret_type) { return none }
	child_id := t.first_child(node)
	child := t.node_value(child_id)
	if child.kind == .none_expr || !t.return_expr_is_optional_result(child_id) { return none }
	expr_type0_id := t.optional_result_expr_type_name(child_id)

	if !t.is_optional_type_name(expr_type0_id)
		|| t.returned_option_payload_needs_conversion(child_id, t.cur_fn_ret_type) {
		return none
	}
	ret_type := t.qualify_optional_type(t.cur_fn_ret_type)
	expr_type := t.qualify_optional_type(expr_type0_id)
	new_expr := t.clone_borrowed_storage_projection(child_id, t.transform_optional_wrapper_expr(child_id), expr_type)
	mut result := []NodeId{}
	t.drain_pending(mut result)
	tmp_name := t.new_temp('return_opt')
	result << t.make_decl_assign_typed(tmp_name, new_expr, expr_type)
	ok_cond := t.make_named_selector(tmp_name, 'ok', flat.source_type_bool)
	value := t.make_selector(t.make_ident(tmp_name), 'value', t.optional_base_type(expr_type))
	then_block := t.try_convert_forwarded_wrapped_multi_return(value, expr_type, ret_type, source_return_id) or {
		t.make_block([t.make_transformed_return(value, ret_type, source_return_id)])
	}
	err_return := t.make_none_return_stmt_with_err_expr(t.result_error_expr(t.make_ident(tmp_name)))
	t.mark_transformed_return(err_return, source_return_id)
	else_block := t.make_block([err_return])
	result << t.make_if(ok_cond, then_block, else_block)
	return result
}

fn (mut t Transformer) try_convert_forwarded_wrapped_multi_return(value_id NodeId, actual_wrapper u32, expected_wrapper u32, source_return_id NodeId) ?NodeId {
	if isnil(t.tc) { return none }
	actual_types := multi_return_types_from_type(t.tc.parse_type(actual_wrapper), 0) or {
		return none
	}
	expected_types := multi_return_types_from_type(t.tc.parse_type(expected_wrapper), 0) or {
		return none
	}
	if actual_types.len != expected_types.len { return none }
	mut needs_conversion := false
	for i, actual_type in actual_types {
		if t.semantic_type_name(actual_type) != t.semantic_type_name(expected_types[i])
			&& t.forwarded_slot_conversion_supported(actual_type, expected_types[i]) {
			needs_conversion = true
			break
		}
	}
	if !needs_conversion { return none }
	pending_start := t.pending_stmts.len
	mut return_values := []NodeId{cap: expected_types.len}
	for i, actual_type in actual_types {
		field := t.make_selector(value_id, 'arg${i}', t.semantic_type_name(actual_type))
		return_values << t.transform_forwarded_return_slot(field, actual_type, expected_types[i])
	}
	mut then_body := t.take_pending_since(pending_start)
	then_body << t.make_transformed_return_values(return_values, expected_wrapper, source_return_id)
	return t.make_block(then_body)
}

// return_expr_is_optional_result supports return expr is optional result handling for Transformer.
fn (t &Transformer) return_expr_is_optional_result(id NodeId) bool {
	if id < 0 { return false }
	node := t.node_value(id)
	if node.kind == .call && !isnil(t.tc) {
		// The checker annotation reflects the sum receiver before a match-branch
		// smartcast. The call transformer resolves the concrete variant method, so
		// use that same return type before deciding this is a direct Option/Result
		// forward. Otherwise a scalar variant method with the same name as an
		// optional sum method is emitted as a bare scalar return.
		if smartcast_ret_id := t.smartcast_receiver_call_return_type(node) {
			return t.is_optional_type_name(smartcast_ret_id)
		}
		if typ := t.tc.expr_type(id) {
			if typ !is types.Unknown && typ !is types.Void {
				// A propagated `call()!` is annotated with its successful payload
				// type. In a compatible `return` position it can still forward the
				// callee's complete Result directly, so a non-wrapper expression
				// annotation must not hide the declared call return below.
				if typ is types.OptionType || typ is types.ResultType { return true }
			}
		}
		if name := t.tc.resolved_call_name(id) {
			if ret := t.tc.fn_ret_types[name] {
				return t.is_optional_type_name(t.semantic_type_name(ret))
			}
		}
		call_type := t.get_call_return_type(id, node)

		if t.is_optional_type_name(call_type) { return true }
		// Interface selector calls can have no canonical call name while their
		// checker annotation still carries the exact Option/Result return type.
		return t.is_optional_type_name(t.node_type(id))
	}
	if node.kind == .ident {
		return t.is_optional_type_name(t.var_type(node.value)) || t.is_optional_type_name(node.typ)
	}
	if node.kind in [.selector, .index, .if_expr, .match_stmt, .or_expr] {
		return t.is_optional_type_name(t.node_type(id))
	}
	return t.is_optional_type_name(node.typ)
}

fn (t &Transformer) smartcast_receiver_call_return_type(node Node) ?u32 {
	if node.children_count == 0 { return none }
	callee := t.first_child_node(node)
	if !is_selector(callee) { return none }
	method_name := t.resolve_smartcast_target_receiver_method(t.first_child(callee), callee.value) or {
		return none
	}
	return t.receiver_method_return_type(method_name, node.typ)
}

fn (mut t Transformer) try_expand_forwarded_multi_return(source_return_id NodeId, node Node) ?[]NodeId {
	if node.children_count != 1 || isnil(t.tc) || t.is_optional_type_name(t.cur_fn_ret_type) {
		return none
	}
	expected_types := multi_return_types_from_type(t.tc.parse_type(t.cur_fn_ret_type), 0) or {
		return none
	}
	value_id := t.first_child(node)
	actual_types := t.multi_return_types_for_expr(value_id, expected_types.len) or { return none }
	mut needs_conversion := false
	for i, actual_type in actual_types {
		if t.semantic_type_name(actual_type) != t.semantic_type_name(expected_types[i])
			&& t.forwarded_slot_conversion_supported(actual_type, expected_types[i]) {
			needs_conversion = true
			break
		}
	}
	if !needs_conversion { return none }
	mut result := []NodeId{}
	value := t.transform_expr(value_id)
	t.drain_pending(mut result)
	tmp_name := t.new_temp('return_multi')
	result << t.make_decl_assign_typed(tmp_name, value, t.multi_return_type_name(actual_types))
	mut return_values := []NodeId{cap: expected_types.len}
	for i, actual_type in actual_types {
		field := t.make_selector(t.make_ident(tmp_name), 'arg${i}', t.semantic_type_name(actual_type))
		return_values << t.transform_forwarded_return_slot(field, actual_type, expected_types[i])
	}
	t.drain_pending(mut result)
	result << t.make_transformed_return_values(return_values, t.cur_fn_ret_type, source_return_id)
	return result
}

fn (mut t Transformer) transform_forwarded_return_slot(value_id NodeId, actual types.Type, expected types.Type) NodeId {
	clone_borrowed := t.borrowed_projection_clone_required(value_id, t.semantic_type_name(actual))
	return t.transform_forwarded_return_slot_inner(value_id, actual, expected, clone_borrowed)
}

// option_payload_conversion_types returns the option (or result) types of the value
// `value_id`, whose own type is `source_type_id`, and of `target_type_id`, when the value
// is stored as the target although their payloads are stored differently: a `?[2]int` or
// a `?[]Item` used as a `?[]int` or `?[]Named`, a `?Item` as a `?Named`, a `?u8` as a
// `?u64`. Such an option cannot be copied as it is.
fn (mut t Transformer) option_payload_conversion_types(value_id NodeId, source_type_id u32, target_type_id u32) ?(types.Type, types.Type) {
	if value_id < 0 || source_type_id == u32(0) || target_type_id == u32(0) || isnil(t.tc)
		|| !t.is_optional_type_name(source_type_id) || !t.is_optional_type_name(target_type_id) {
		return none
	}
	qualified_source := t.qualify_optional_type(source_type_id)
	qualified_target := t.qualify_optional_type(target_type_id)
	if qualified_source == qualified_target { return none }
	actual_type := t.tc.parse_type(qualified_source)
	expected_type := t.tc.parse_type(qualified_target)
	actual_base := unalias_type(actual_type)
	expected_base := unalias_type(expected_type)
	if !(actual_base is types.OptionType && expected_base is types.OptionType)
		&& !(actual_base is types.ResultType && expected_base is types.ResultType) {
		return none
	}
	actual_payload := t.tc.parse_type(t.optional_base_type(qualified_source))
	expected_payload := t.tc.parse_type(t.optional_base_type(qualified_target))
	// Option wrappers use the C payload spelling: ?int and ?i64 share a
	// representation on 64-bit targets, while fixed-array wrappers remain distinct.
	if actual_payload.is_integer() && expected_payload.is_integer()
		&& t.tc.c_type(actual_payload) == t.tc.c_type(expected_payload) {
		return none
	}
	if !t.forwarded_slot_conversion_supported(*actual_type, *expected_type) { return none }
	return *actual_type, *expected_type
}

// transform_optional_value_for_option_target converts an option or a result stored as one
// whose payload is stored differently (option_payload_conversion_types): a present payload
// is converted like a plain value of the target's payload type, and `none` or the error is
// kept.
fn (mut t Transformer) transform_optional_value_for_option_target(value_id NodeId, source_type_id u32, target_type_id u32) ?NodeId {
	actual_type, expected_type := t.option_payload_conversion_types(value_id, source_type_id,
		target_type_id) or { return none }
	return t.transform_forwarded_return_slot(value_id, actual_type, expected_type)
}

// returned_option_payload_needs_conversion reports whether the option or result
// `value_id`, returned from a function returning `ret_typ_id`, must have its payload
// converted. It is then not forwarded as it is, and transform_return_child converts it.
fn (mut t Transformer) returned_option_payload_needs_conversion(value_id NodeId, ret_typ_id u32) bool {
	if value_id < 0 || t.a.nodes[value_id].kind in [.if_expr, .match_stmt, .or_expr] {
		return false
	}
	t.option_payload_conversion_types(value_id, t.optional_conversion_source_type(value_id),
		ret_typ_id) or { return false }
	return true
}

fn (mut t Transformer) transform_forwarded_return_slot_inner(value_id NodeId, actual types.Type, expected types.Type, clone_borrowed bool) NodeId {
	if !t.forwarded_slot_conversion_supported(actual, expected) {
		value := t.transform_expr(value_id)
		return t.clone_forwarded_return_value(value, actual, clone_borrowed)
	}
	actual_base := unalias_type(actual)
	expected_base := unalias_type(expected)
	if actual_base is types.OptionType && expected_base is types.OptionType
		&& t.semantic_type_name(actual_base.base_type) != t.semantic_type_name(expected_base.base_type) {
		return t.convert_forwarded_optional_result(value_id, actual, actual_base.base_type, expected, expected_base, expected_base.base_type, clone_borrowed)
	}
	if actual_base is types.ResultType && expected_base is types.ResultType
		&& t.semantic_type_name(actual_base.base_type) != t.semantic_type_name(expected_base.base_type) {
		return t.convert_forwarded_optional_result(value_id, actual, actual_base.base_type, expected, expected_base, expected_base.base_type, clone_borrowed)
	}
	if expected_base is types.Array {
		if actual_base is types.Array
			&& t.semantic_type_name(actual_base.elem_type) != t.semantic_type_name(expected_base.elem_type)
			&& !forwarded_array_elems_storage_identical(actual_base.elem_type, expected_base.elem_type) {
			return t.convert_forwarded_array_to_dynamic_with_borrowed(value_id, actual, actual_base.elem_type, expected, expected_base.elem_type, false, clone_borrowed)
		}
		if actual_base is types.ArrayFixed {
			return t.convert_forwarded_array_to_dynamic_with_borrowed(value_id, actual, actual_base.elem_type, expected, expected_base.elem_type, true, clone_borrowed)
		}
	}
	if actual_base is types.ArrayFixed && expected_base is types.ArrayFixed
		&& t.semantic_type_name(actual_base.elem_type) != t.semantic_type_name(expected_base.elem_type) {
		return t.convert_forwarded_fixed_array(value_id, actual, actual_base, expected, expected_base, clone_borrowed)
	}
	mut value := flat.empty_node
	if expected_base is types.SumType
		&& t.sum_target_accepts_variant_type(expected_base.source_type_id(), t.semantic_type_name(actual_base)) {
		value = t.wrap_sum_value(value_id, expected_base.source_type_id())
	} else {
		value = t.transform_expr_for_type(value_id, t.semantic_type_name(expected))
	}
	return t.clone_forwarded_return_value(value, expected, clone_borrowed)
}

fn (mut t Transformer) clone_forwarded_return_value(value NodeId, typ types.Type, required bool) NodeId {
	if !required { return value }
	typ_name_id := t.semantic_type_name(typ)

	if !t.compiler_default_clone_type_needs_work(typ_name_id) { return value }
	return t.make_compiler_default_borrowed_clone_value(value, typ_name_id, true)
}

fn (t &Transformer) forwarded_slot_conversion_supported(actual types.Type, expected types.Type) bool {
	if forwarded_return_type_is_unresolved(actual) || forwarded_return_type_is_unresolved(expected) {
		return false
	}
	actual_base := unalias_type(actual)
	expected_base := unalias_type(expected)
	if t.semantic_type_name(actual_base) == t.semantic_type_name(expected_base) { return false }
	// Registered aliases can reach this comparison unresolved on one side only
	// (`[]flat.NodeId` vs `[]int`). Such slots are storage-identical: emitting a
	// per-element copy here is not just wasted work — the copy loop rebuilds the
	// array with cap==len, silently discarding reserved capacity (which broke
	// the self-host transform arena reserves).
	if t.normalize_type_alias(t.semantic_type_name(actual_base)) == t.normalize_type_alias(t.semantic_type_name(expected_base)) {
		return false
	}
	if actual_base.is_integer() && expected_base.is_integer() {
		// A registered integer alias can appear here unresolved on one side only
		// (`flat.NodeId` vs `int`) — the parsed primitive keeps the alias
		// spelling but carries the base storage. Converting such slots is not
		// just wasted work: the element-copy loop rebuilds arrays with cap==len,
		// silently discarding reserved capacity. Only genuine width or
		// signedness changes need the conversion.
		return !forwarded_integer_storage_matches(actual_base, expected_base)
	}
	if expected_base is types.Interface { return true }
	if expected_base is types.SumType {
		return t.sum_target_accepts_variant_type(expected_base.source_type_id(), t.semantic_type_name(actual_base))
			|| t.sum_target_accepts_variant_type(expected_base.source_type_id(), t.semantic_type_name(actual))
	}
	// C converts a plain number, but not the payload of an option or a result.
	if actual_base is types.OptionType && expected_base is types.OptionType {
		return t.forwarded_slot_conversion_supported(actual_base.base_type, expected_base.base_type)
			|| forwarded_number_storage_differs(actual_base.base_type, expected_base.base_type)
	}
	if actual_base is types.ResultType && expected_base is types.ResultType {
		return t.forwarded_slot_conversion_supported(actual_base.base_type, expected_base.base_type)
			|| forwarded_number_storage_differs(actual_base.base_type, expected_base.base_type)
	}
	if expected_base is types.Array {
		if actual_base is types.Array {
			return t.forwarded_slot_conversion_supported(actual_base.elem_type, expected_base.elem_type)
		}
		if actual_base is types.ArrayFixed {
			// A fixed array is stored in place, so it is always copied into a new
			// dynamic array, also when the elements need no conversion.
			return true
		}
	}
	if actual_base is types.ArrayFixed && expected_base is types.ArrayFixed {
		return t.forwarded_slot_conversion_supported(actual_base.elem_type, expected_base.elem_type)
	}
	if actual_base is types.Map && expected_base is types.Map {
		// The checker accepts only maps that store their entries the same way (such as
		// interface values used as another interface), and a map is never converted entry
		// by entry: transform_forwarded_return_slot_inner copies the map as it is, and
		// only the multi-return value around it is rebuilt.
		return t.forwarded_slot_conversion_supported(actual_base.key_type, expected_base.key_type)
			|| t.forwarded_slot_conversion_supported(actual_base.value_type, expected_base.value_type)
	}
	return false
}

fn forwarded_return_type_is_unresolved(typ types.Type) bool {
	base := unalias_type(typ)
	name := base.source_type_id()
	clean := if has_shape(name, .padded) {
		source_type_syntax(name).trimmed()
	} else {
		name
	}
	if unqualified_type(clean) == flat.source_type_unknown
		|| is_generic_placeholder_type_id(clean) {
		return true
	}
	if base is types.OptionType { return forwarded_return_type_is_unresolved(base.base_type) }
	if base is types.ResultType { return forwarded_return_type_is_unresolved(base.base_type) }
	if base is types.Array { return forwarded_return_type_is_unresolved(base.elem_type) }
	if base is types.ArrayFixed { return forwarded_return_type_is_unresolved(base.elem_type) }
	if base is types.Map {
		return forwarded_return_type_is_unresolved(base.key_type)
			|| forwarded_return_type_is_unresolved(base.value_type)
	}
	return false
}

fn (mut t Transformer) convert_forwarded_optional_result(value_id NodeId, actual_type types.Type, actual_payload types.Type, expected_type types.Type, expected_wrapper types.Type, expected_payload types.Type, clone_borrowed bool) NodeId {
	source := t.stable_transformed_expr_for_reuse(t.transform_expr(value_id), t.semantic_type_name(actual_type), 'return_optional')
	result_name := t.new_temp('return_optional')
	initial := t.make_optional_none(t.semantic_type_name(expected_wrapper))
	t.pending_stmts << t.make_decl_assign_typed(result_name, initial, t.semantic_type_name(expected_type))
	pending_start := t.pending_stmts.len
	payload := t.make_selector(source, 'value', t.semantic_type_name(actual_payload))
	converted := t.transform_forwarded_return_slot_inner(payload, actual_payload, expected_payload, clone_borrowed)
	mut then_body := t.take_pending_since(pending_start)
	wrapped := t.make_optional_some(converted, t.semantic_type_name(expected_wrapper))
	then_body << t.make_named_assign(result_name, wrapped)
	// Results share their error and payload storage, so read the error only on failure.
	return_err := if clone_borrowed {
		t.clone_result_error(source)
	} else {
		t.result_error_expr(source)
	}
	failure := t.make_optional_none_with_err(t.semantic_type_name(expected_wrapper), return_err)
	mut else_body := t.take_pending_since(pending_start)
	else_body << t.make_named_assign(result_name, failure)
	t.pending_stmts << t.make_if(t.make_selector(source, 'ok', flat.source_type_bool), t.make_block(then_body), t.make_block(else_body))
	result := t.make_ident(result_name)
	t.annotate(result, t.semantic_type_name(expected_type))
	return result
}

// forwarded_integer_storage_matches reports whether two integer types share the
// same C storage (width and signedness), regardless of their spellings.
fn forwarded_integer_storage_matches(a types.Type, b types.Type) bool {
	if a.source_type_id() == b.source_type_id() { return true }
	if a is types.Primitive && b is types.Primitive {
		// Unknown widths cannot prove a match; keep the conversion then.
		if a.size == 0 || b.size == 0 { return false }
		return a.size == b.size && a.props.has(.unsigned) == b.props.has(.unsigned)
	}
	return false
}

// forwarded_number_storage_differs reports whether two number types are stored
// differently, such as `int` and `f64`, or `f32` and `f64`.
fn forwarded_number_storage_differs(actual types.Type, expected types.Type) bool {
	actual_base := unalias_type(actual)
	expected_base := unalias_type(expected)
	if (!actual_base.is_integer() && !actual_base.is_float())
		|| (!expected_base.is_integer() && !expected_base.is_float()) {
		return false
	}
	if actual_base.is_integer() && expected_base.is_integer() {
		return !forwarded_integer_storage_matches(actual_base, expected_base)
	}
	return actual_base.source_type_id() != expected_base.source_type_id()
}

// forwarded_array_elems_storage_identical reports whether two array element
// types are the same type at the C level even though their spellings differ —
// a registered alias next to its base type (`flat.NodeId` vs `int`). Emitting
// an element-copy conversion for such slots is not just wasted work: the copy
// loop rebuilds the array with cap==len, silently discarding any reserved
// capacity (which broke the self-host transform arena reserves and, from
// there, the whole gen-2 bootstrap).
fn forwarded_array_elems_storage_identical(actual_elem types.Type, expected_elem types.Type) bool {
	actual_base := unalias_type(actual_elem)
	expected_base := unalias_type(expected_elem)
	if actual_base.source_type_id() == expected_base.source_type_id() { return true }
	// The checker has already verified the callback types. Both element types
	// store function pointers, even when their aliases have different IDs.
	// Rebuilding the array would pass the function itself to array_push
	// instead of the address of a slot holding the pointer.
	if actual_base is types.FnType && expected_base is types.FnType { return true }
	return actual_base.is_integer() && expected_base.is_integer()
		&& forwarded_integer_storage_matches(actual_base, expected_base)
}

fn (mut t Transformer) convert_forwarded_array_to_dynamic(value_id NodeId, actual_type types.Type, actual_elem types.Type, expected_type types.Type, expected_elem types.Type, actual_is_fixed bool) NodeId {
	clone_borrowed := t.borrowed_projection_clone_required(value_id, t.semantic_type_name(actual_type))
	return t.convert_forwarded_array_to_dynamic_with_borrowed(value_id, actual_type, actual_elem, expected_type, expected_elem, actual_is_fixed, clone_borrowed)
}

fn (mut t Transformer) convert_forwarded_array_to_dynamic_with_borrowed(value_id NodeId, actual_type types.Type, actual_elem types.Type, expected_type types.Type, expected_elem types.Type, actual_is_fixed bool, clone_borrowed bool) NodeId {
	src := t.node_value(value_id)
	actual_elem_type := t.semantic_type_name(actual_elem)

	pending_start := t.pending_stmts.len
	base := t.stable_transformed_expr_for_reuse(t.transform_expr(value_id), t.semantic_type_name(actual_type), 'return_array')
	mut prefix := t.take_pending_since(pending_start)
	out_name := t.new_temp('return_array')
	idx_name := t.new_temp('return_array_idx')
	len_expr := if actual_is_fixed {
		t.make_fixed_array_len_expr(t.semantic_type_name(unalias_type(actual_type)))
	} else {
		t.make_selector(base, 'len', flat.source_type_int)
	}
	prefix << t.make_decl_assign_typed(out_name, t.make_array_new_call(t.semantic_type_name(expected_elem), t.make_int_literal(0), len_expr), t.semantic_type_name(expected_type))
	init := t.make_decl_assign_typed(idx_name, t.make_int_literal(0), flat.source_type_int)
	cond := t.make_infix(.lt, t.make_ident(idx_name), len_expr)
	post := t.make_increment(idx_name)
	elem := if actual_is_fixed {
		t.make_index(base, t.make_ident(idx_name), actual_elem_type)
	} else {
		t.array_get_value(base, t.make_ident(idx_name), actual_elem_type)
	}
	body_pending_start := t.pending_stmts.len
	converted := t.transform_forwarded_return_slot_inner(elem, actual_elem, expected_elem, clone_borrowed)
	mut body := t.take_pending_since(body_pending_start)
	value_name := t.new_temp('return_array_value')
	body << t.make_decl_assign_typed(value_name, converted, t.semantic_type_name(expected_elem))
	body << t.make_call_stmt('array_push', [
		t.make_prefix(.amp, t.make_ident(out_name)),
		t.make_prefix(.amp, t.make_ident(value_name)),
	])
	prefix << t.make_for_stmt(init, cond, post, body, src)
	t.pending_stmts << prefix
	result := t.make_ident(out_name)
	t.annotate(result, t.semantic_type_name(expected_type))
	return result
}

fn (mut t Transformer) convert_forwarded_fixed_array(value_id NodeId, actual_type types.Type, actual types.ArrayFixed, expected_type types.Type, expected types.ArrayFixed, clone_borrowed bool) NodeId {
	if isnil(t.tc) {
		return t.transform_expr_for_type(value_id, t.semantic_type_name(expected_type))
	}
	len := t.tc.fixed_array_len_value(expected) or {
		return t.transform_expr_for_type(value_id, t.semantic_type_name(expected_type))
	}
	base := t.stable_transformed_expr_for_reuse(t.transform_expr(value_id), t.semantic_type_name(actual_type), 'return_fixed_array')
	mut values := []NodeId{cap: len}
	for i in 0 .. len {
		elem := t.make_index(base, t.make_int_literal(i), t.semantic_type_name(actual.elem_type))
		values << t.transform_forwarded_return_slot_inner(elem, actual.elem_type, expected.elem_type, clone_borrowed)
	}
	return t.make_array_literal_typed(values, t.semantic_type_name(expected_type))
}

// return_block_from_branch builds a block that keeps leading statements
// (transformed) and turns the tail expression of the branch into a `return`.
fn (mut t Transformer) return_block_from_branch(branch_id NodeId, ret_typ_id u32, extra_return_vals []NodeId, source_return_id NodeId) NodeId {
	heaped_state := t.save_heaped_local_state()
	defer {
		t.restore_heaped_local_state(heaped_state)
	}
	branch := t.node_value(branch_id)
	if branch.kind == .return_stmt {
		mut all := []NodeId{}
		ret_stmts := t.transform_stmt(branch_id)
		t.drain_pending(mut all)
		all << ret_stmts
		return t.make_block(all)
	}
	if extra_return_vals.len == 0 && branch.kind in [.if_expr, .match_stmt] {
		return t.make_block(t.transform_stmt(t.make_transformed_return(branch_id, ret_typ_id,
			source_return_id)))
	}
	if branch.kind != .block {
		// single expression branch: just `return <expr>`
		mut all := []NodeId{}
		if branch.kind == .call && !isnil(t.tc) && t.is_noreturn_call(branch_id) {
			value := t.transform_expr(branch_id)
			t.drain_pending(mut all)
			all << t.make_expr_stmt(value)
			return t.make_block(all)
		}
		if extra_return_vals.len == 0 {
			if ret := t.transformed_branch_error_return(branch_id, ret_typ_id, source_return_id) {
				t.drain_pending(mut all)
				all << ret
				return t.make_block(all)
			}
			if ret := t.transformed_direct_optional_forward_return(branch_id, ret_typ_id, source_return_id) {
				t.drain_pending(mut all)
				all << ret
				return t.make_block(all)
			}
		}
		ret_vals := t.return_values_with_extra(branch_id, extra_return_vals)
		t.drain_pending(mut all)
		all << t.make_transformed_return_values(ret_vals, ret_typ_id, source_return_id)
		return t.make_block(all)
	}
	mut stmt_ids := []NodeId{}
	for i in 0 .. branch.children_count {
		stmt_ids << t.child(branch, i)
	}
	if stmt_ids.len == 0 {
		return t.make_block([]NodeId{})
	}
	tuple_count := t.current_return_multi_count() - extra_return_vals.len
	if tuple_count > 1 {
		if parts := t.tuple_block_parts(branch_id, tuple_count) {
			mut all := t.transform_stmts(parts.prefix)
			mut ret_ids := parts.values.clone()
			ret_ids << extra_return_vals
			ret_vals := t.return_values_from_ids(ret_ids)
			t.drain_pending(mut all)
			all << t.make_transformed_return_values(ret_vals, ret_typ_id, source_return_id)
			return t.make_block(all)
		}
	}
	// all but the last are kept as statements (transformed); the last becomes a return
	lead := stmt_ids[..stmt_ids.len - 1].clone()
	new_lead := t.transform_stmts(lead)
	tail_id := stmt_ids[stmt_ids.len - 1]
	tail := t.node_value(tail_id)
	tail_expr := t.branch_tail_expr(branch_id)
	mut all := []NodeId{}
	all << new_lead
	if tail.kind == .return_stmt {
		ret_stmts := t.transform_stmt(tail_id)
		t.drain_pending(mut all)
		all << ret_stmts
		return t.make_block(all)
	}
	if t.node_value(tail_expr).kind == .call && !isnil(t.tc) && t.is_noreturn_call(tail_expr) {
		stmts := t.transform_stmt(tail_id)
		t.drain_pending(mut all)
		all << stmts
		return t.make_block(all)
	}
	if extra_return_vals.len == 0 && t.a.nodes[tail_expr].kind in [.if_expr, .match_stmt] {
		for stmt in t.transform_stmt(t.make_transformed_return(tail_expr, ret_typ_id, source_return_id)) {
			all << stmt
		}
		return t.make_block(all)
	}
	if extra_return_vals.len == 0 {
		if ret := t.transformed_branch_error_return(tail_expr, ret_typ_id, source_return_id) {
			t.drain_pending(mut all)
			all << ret
			return t.make_block(all)
		}
		if ret := t.transformed_direct_optional_forward_return(tail_expr, ret_typ_id, source_return_id) {
			t.drain_pending(mut all)
			all << ret
			return t.make_block(all)
		}
	}
	ret_vals := t.return_values_with_extra(tail_expr, extra_return_vals)
	t.drain_pending(mut all)
	ret := t.make_transformed_return_values(ret_vals, ret_typ_id, source_return_id)
	all << ret
	return t.make_block(all)
}

// build_return_if_chain recursively converts an if_expr (possibly an else-if
// chain) into an if-statement whose branch tails are `return` statements.
fn (mut t Transformer) build_return_if_chain(if_id NodeId, ret_typ_id u32, extra_return_vals []NodeId, source_return_id NodeId) NodeId {
	if_node := t.node_value(if_id)
	if expanded := t.build_return_map_index_if_guard_chain(if_node, ret_typ_id, extra_return_vals, source_return_id) {
		return expanded
	}
	// Other guards are lowered as in statement position, so a binding whose address
	// escapes gets heap storage and an indexing or receiving guard keeps its own check.
	tail := GuardReturnTail{
		active:            true
		ret_typ:           ret_typ_id
		extra_return_vals: extra_return_vals
		source_return_id:  source_return_id
	}
	if expanded := t.try_expand_if_guard_with_tail(if_node, tail) { return t.make_block(expanded) }
	cond_id := t.first_child(if_node)
	cond_smartcasts := t.extract_all_is_exprs(cond_id)
	else_smartcasts := t.extract_else_branch_smartcasts(cond_id)
	new_cond := t.transform_and_chain_smartcasts(cond_id)
	mut cond_prelude := []NodeId{}
	t.drain_pending(mut cond_prelude)
	then_id := t.child(if_node, 1)
	for info in cond_smartcasts {
		t.push_smartcast(info.expr_name, info.variant_name, info.sum_type_name)
	}
	then_block := t.return_block_from_branch(then_id, ret_typ_id, extra_return_vals, source_return_id)
	for _ in cond_smartcasts {
		t.pop_smartcast()
	}
	mut else_block := flat.empty_node
	if if_node.children_count >= 3 {
		for info in else_smartcasts {
			t.push_smartcast(info.expr_name, info.variant_name, info.sum_type_name)
		}
		else_id := t.child(if_node, 2)
		else_node := t.node_value(else_id)
		if else_node.kind == .if_expr {
			// else-if chain: recurse, wrap resulting if-stmt in a block
			inner := t.build_return_if_chain(else_id, ret_typ_id, extra_return_vals, source_return_id)
			else_block = t.make_block([inner])
		} else {
			else_block = t.return_block_from_branch(else_id, ret_typ_id, extra_return_vals, source_return_id)
		}
		for _ in else_smartcasts {
			t.pop_smartcast()
		}
	}
	new_if := t.make_if(new_cond, then_block, else_block)
	if cond_prelude.len == 0 { return new_if }
	cond_prelude << new_if
	return t.make_block(cond_prelude)
}

// build_return_map_index_if_guard_chain preserves the presence check while lowering a map
// lookup guard whose branches become returns. Transforming the guard condition as an ordinary
// index expression would replace it with `map__get` before C generation and lose the lookup's
// optional state.
fn (mut t Transformer) build_return_map_index_if_guard_chain(if_node Node, ret_typ_id u32, extra_return_vals []NodeId, source_return_id NodeId) ?NodeId {
	if if_node.kind != .if_expr || if_node.children_count < 2 { return none }
	cond := t.child_value(if_node, 0)
	if cond.kind != .decl_assign || cond.children_count < 2 { return none }
	lhs_ids := t.multi_assign_lhs_ids(cond)
	if lhs_ids.len != 1 { return none }
	lhs_id := lhs_ids[0]
	lhs := t.node_value(lhs_id)
	if lhs.kind != .ident || lhs.value.len == 0 { return none }
	info := t.map_index_info(t.child(cond, 1)) or { return none }

	outer_pending := t.take_pending()
	map_expr := t.stable_expr_for_reuse(info.base_id)
	key_name := t.new_temp(map_key_temp_prefix)
	ptr_name := t.new_temp(map_ptr_temp_prefix)
	key_expr := t.transform_expr_for_type(info.key_id, info.key_type)
	mut result := []NodeId{}
	t.drain_pending(mut result)
	result << t.make_decl_assign_typed(key_name, key_expr, info.key_storage_type)
	result << t.make_decl_assign_typed(ptr_name, t.make_map_get_check_expr(map_expr, info.base_type, key_name), flat.source_type_voidptr)
	t.append_owned_map_lookup_key_drop(info, key_name, mut result)
	found_cond := t.make_infix(.ne, t.make_ident(ptr_name), t.a.add(.nil_literal))

	saved_var_types := t.var_types.clone()
	saved_heaped_state := t.save_heaped_local_state()
	defer {
		t.restore_heaped_local_state(saved_heaped_state)
	}
	mut then_children := []NodeId{}
	if lhs.value != '_' {
		ptr_value := t.make_prefix(.mul, t.make_cast(pointer_to(info.value_type), t.make_ident(ptr_name), pointer_to(info.value_type)))
		value := t.clone_map_guard_value(if_node, ptr_value, info.value_type, mut then_children)
		then_children << t.make_guard_value_decls(lhs.value, value, info.value_type)
	}
	t.finish_guard_binding(if_node, mut then_children)
	then_id := t.child(if_node, 1)
	then_block0 := t.return_block_from_branch(then_id, ret_typ_id, extra_return_vals, source_return_id)
	then_children << t.a.children_of(&t.a.nodes[then_block0])
	then_block := t.make_block_prefix_scope_drops(then_children)
	t.restore_var_types(saved_var_types)
	t.restore_heaped_local_state(saved_heaped_state)

	mut else_block := flat.empty_node
	if if_node.children_count >= 3 {
		else_id := t.child(if_node, 2)
		else_node := t.node_value(else_id)
		else_block = if else_node.kind == .if_expr {
			t.make_block([
				t.build_return_if_chain(else_id, ret_typ_id, extra_return_vals, source_return_id),
			])
		} else {
			t.return_block_from_branch(else_id, ret_typ_id, extra_return_vals, source_return_id)
		}
	}
	t.pending_stmts = outer_pending
	result << t.make_if(found_cond, then_block, else_block)
	return t.make_block(result)
}

// try_expand_return_if detects a `return if cond { a } else { b }` pattern
// and expands it into `if cond { return a } else { return b }`.
// This simplification makes the C backend's job easier since it avoids
// needing statement-expressions for the if-as-value in the return position.
//
// Leading statements in each branch are preserved, and a trailing `.expr_stmt`
// is unwrapped so the inner expression (not the statement) is returned.
//
// Returns the expanded if-statement as a single-element array, or none if the
// pattern does not match. A plain `return if x {..}` with no else (if_expr with
// fewer than 3 children) is left unexpanded.
fn (mut t Transformer) try_expand_return_if(source_return_id NodeId, node Node) ?[]NodeId {
	if node.children_count == 0 { return none }
	val_id := t.first_child(node)
	val_node := t.checked_node(val_id) or { return none }
	if val_node.kind != .if_expr || val_node.children_count < 3 || t.return_if_chain_needs_wrapper_recovery(val_id) {
		return none
	}
	mut extra_return_vals := []NodeId{}
	for i in 1 .. node.children_count {
		extra_return_vals << t.child(node, i)
	}
	ret_typ := (if t.cur_fn_ret_type != 0 {
		t.cur_fn_ret_type
	} else {
		node.typ
	})
	return [
		t.build_return_if_chain(val_id, ret_typ, extra_return_vals, source_return_id),
	]
}

fn (mut t Transformer) return_if_chain_needs_wrapper_recovery(if_id NodeId) bool {
	mut arm_id := if_id
	for {
		arm := t.node_value(arm_id)
		cond := t.child_value(arm, 0)
		if cond.kind == .decl_assign && cond.children_count >= 2 {
			rhs_id := t.child(cond, 1)
			// Let the value guard path recover the wrapper when a prior check smartcast its source.
			if !t.is_optional_type_name(t.optional_result_expr_type_name(rhs_id))
				&& t.is_optional_type_name(t.if_guard_optional_type_name(rhs_id)) {
				return true
			}
		}
		if arm.children_count < 3 { break }
		else_id := t.child(arm, 2)
		if t.a.nodes[else_id].kind != .if_expr { break }
		arm_id = else_id
	}
	return false
}

fn (t &Transformer) match_branch_tuple_parts(branch Node, body_start_idx int, count int) ?TupleBlockParts {
	if count <= 1 || branch.children_count <= body_start_idx { return none }
	children := t.a.children_of(&branch).clone()
	mut values := []NodeId{}
	mut prefix_end := children.len
	for i := children.len - 1; i >= body_start_idx; i-- {
		child_id := children[i]
		child := t.node_value(child_id)
		if values.len == 0 && child.kind == .block {
			if nested := t.tuple_block_parts(child_id, count) {
				mut prefix := children[body_start_idx..i].clone()
				for prefix_id in nested.prefix {
					prefix << prefix_id
				}
				return TupleBlockParts{
					prefix: prefix
					values: nested.values.clone()
				}
			}
		}
		if child.kind != .expr_stmt || child.children_count == 0 { break }
		for j := child.children_count - 1; j >= 0; j-- {
			values.prepend(t.child(child, j))
			if values.len == count { break }
		}
		prefix_end = i
		if values.len == count {
			return TupleBlockParts{
				prefix: children[body_start_idx..prefix_end].clone()
				values: values.clone()
			}
		}
	}
	return none
}

// match_branch_return_block supports match branch return block handling for Transformer.
fn (mut t Transformer) match_branch_return_block(branch Node, body_start_idx int, ret_typ_id u32, source_return_id NodeId, prelude []NodeId, extra_return_vals []NodeId) NodeId {
	heaped_state := t.save_heaped_local_state()
	defer {
		t.restore_heaped_local_state(heaped_state)
	}
	mut body_ids := prelude.clone()
	for i in body_start_idx .. branch.children_count {
		body_ids << t.child(branch, i)
	}
	if body_ids.len == 0 {
		return t.make_block([]NodeId{})
	}
	tuple_count := t.current_return_multi_count() - extra_return_vals.len
	if tuple_count > 1 {
		if parts := t.match_branch_tuple_parts(branch, body_start_idx, tuple_count) {
			mut all := t.transform_stmts(parts.prefix)
			mut ret_ids := parts.values.clone()
			ret_ids << extra_return_vals
			ret_vals := t.return_values_from_ids(ret_ids)
			t.drain_pending(mut all)
			all << t.make_transformed_return_values(ret_vals, ret_typ_id, source_return_id)
			return t.make_block(all)
		}
	}
	mut all := []NodeId{}
	if body_ids.len > 1 {
		lead := body_ids[..body_ids.len - 1].clone()
		for stmt in t.transform_stmts(lead) {
			all << stmt
		}
	}
	tail_id := body_ids[body_ids.len - 1]
	tail := t.node_value(tail_id)
	if tail.kind == .return_stmt {
		for stmt in t.transform_stmt(tail_id) {
			all << stmt
		}
		return t.make_block(all)
	}
	tail_expr := if tail.kind == .expr_stmt && tail.children_count > 0 {
		t.first_child(tail)
	} else {
		tail_id
	}
	tail_expr_node := t.node_value(tail_expr)
	// A terminating call has no return value to acquire or wrap.
	if tail_expr_node.kind == .call && !isnil(t.tc) && t.is_noreturn_call(tail_expr) {
		stmts := t.transform_stmt(tail_id)
		t.drain_pending(mut all)
		all << stmts
		return t.make_block(all)
	}
	if tail_expr_node.kind in [.if_expr, .match_stmt] {
		// Transform a nested control-flow expression only once, as a return.
		nested_return := if extra_return_vals.len == 0 {
			t.make_transformed_return(tail_expr, ret_typ_id, source_return_id)
		} else {
			mut values := [tail_expr]
			values << extra_return_vals
			t.make_transformed_return_values(values, ret_typ_id, source_return_id)
		}
		for stmt in t.transform_stmt(nested_return) {
			all << stmt
		}
		return t.make_block(all)
	}
	expected_ret := t.optional_base_type(ret_typ_id)
	actual_tail := if tail_expr_node.kind == .enum_val {
		t.transform_enum_shorthand(tail_expr, tail_expr_node, expected_ret)
	} else {
		tail_expr
	}
	if ret := t.transformed_branch_error_return(actual_tail, ret_typ_id, source_return_id) {
		t.drain_pending(mut all)
		all << ret
		return t.make_block(all)
	}
	if ret := t.transformed_direct_optional_forward_return(actual_tail, ret_typ_id, source_return_id) {
		t.drain_pending(mut all)
		all << ret
		return t.make_block(all)
	}
	if extra_return_vals.len > 0 {
		ret_vals := t.return_values_with_extra(actual_tail, extra_return_vals)
		t.drain_pending(mut all)
		all << t.make_transformed_return_values(ret_vals, ret_typ_id, source_return_id)
		return t.make_block(all)
	}
	mut ret_val := t.transform_return_child(actual_tail, 0, 1)
	direct_fn_value := tail_expr_node.kind == .ident && t.is_optional_type_name(ret_typ_id)
		&& t.is_fn_pointer_type_name(t.normalize_type_alias(t.optional_base_type(ret_typ_id)))
		&& t.resolved_ident_fn_value(tail_expr, tail_expr_node.value) != none
	if t.is_optional_type_name(ret_typ_id) && tail_expr_node.kind != .none_expr
		&& !t.is_error_call(tail_expr_node) && direct_fn_value {
		// Match branch tails have already been transformed to the payload type.
		// Preserve that fact explicitly so C generation does not have to recover
		// a contextual Option/Result from the original function-value expression.
		ret_val = t.make_optional_some(ret_val, t.qualify_optional_type(ret_typ_id))
	}
	t.drain_pending(mut all)
	all << t.make_transformed_return(ret_val, ret_typ_id, source_return_id)
	return t.make_block(all)
}

// return_or_result_tail_as_return rewrites `return a() or { b() }` in a `!T`
// function, where `b()` is a `!T` value, to `return a() or { return b() }`:
// the `or {}` block passes the result of `b()`, error or value, on as it is.
fn (mut t Transformer) return_or_result_tail_as_return(node Node, source_return_id NodeId) ?NodeId {
	if node.children_count != 1
		|| !has_shape(t.normalize_type_alias(t.cur_fn_ret_type), .result_type) {
		return none
	}
	or_node := t.child_value(node, 0)
	if or_node.kind != .or_expr || or_node.children_count != 2 || or_node.value in ['!', '?'] {
		return none
	}
	block := t.child_value(or_node, 1)
	if block.kind != .block || block.children_count == 0 { return none }
	tail := t.child_value(block, block.children_count - 1)
	if tail.kind != .expr_stmt || tail.children_count != 1 { return none }
	value_id := t.first_child(tail)
	if !has_shape(t.normalized_node_type(value_id), .result_type) {
		return none
	}
	mut stmts := []NodeId{cap: block.children_count}
	for i in 0 .. block.children_count - 1 {
		stmts << t.child(block, i)
	}
	stmts << t.make_transformed_return(value_id, t.cur_fn_ret_type, source_return_id)
	new_block := t.make_block(stmts)
	t.a.nodes[new_block].value = block.value
	or_start := t.a.children.len
	t.a.children << t.first_child(or_node)
	t.a.children << new_block
	new_or := t.rebuild_expr(or_node, .or_expr, or_node.typ, or_start, 2)
	return t.add_unary(new_or, Node{
		kind:  .return_stmt
		op:    node.op
		pos:   node.pos
		value: t.transformed_return_value(source_return_id)
		typ:   node.typ
	})
}

// match_retests_smartcast_subject reports whether `node`, a match on the ident
// `subject_id` that an outer smartcast narrowed, tests the type of its value again:
// `match a { Dog {} else {} }` after `if a !is Dog { panic('') }`.
fn (t &Transformer) match_retests_smartcast_subject(node Node, subject_id NodeId) bool {
	if t.a.nodes[subject_id].kind != .ident || t.smartcasts_for_expr(subject_id).len == 0 {
		return false
	}
	for i in 1 .. node.children_count {
		branch := t.a.child_node(node, i)
		if branch.value == 'else' { continue }
		for j in 0 .. t.count_conds(branch) {
			if _ := t.match_type_pattern_for_subject(subject_id, t.child(branch, j)) {
				return true
			}
		}
	}
	return false
}

fn (mut t Transformer) try_expand_return_match(source_return_id NodeId, node Node) ?[]NodeId {
	if node.children_count == 0 { return none }
	mut val_id := t.first_child(node)
	if !t.valid_node_id(val_id) { return none }
	if t.a.nodes[val_id].kind == .or_expr {
		// `return match x {...} or {...}`: the `or` block unwraps `x`, so the
		// branches still return directly, like a plain `return match`.
		val_id = t.match_with_trailing_or_subject(t.a.nodes[val_id]) or { return none }
	}
	val := t.node_value(val_id)
	if val.kind != .match_stmt || val.children_count < 2 { return none }
	match_expr_id := t.first_child(val)
	match_expr := t.checked_node(match_expr_id) or { return none }
	needs_temp := match_expr.kind !in [.ident, .int_literal, .bool_literal, .string_literal,
		.char_literal]
	subject_drop := if needs_temp { t.match_subject_drop_type(match_expr_id) } else { u32(0) }

	mut result := []NodeId{}
	mut actual_expr_id := flat.empty_node
	if needs_temp {
		tmp_name := t.new_temp('match')
		match_type := t.node_type(match_expr_id)

		new_expr := t.transform_expr(match_expr_id)
		t.drain_pending(mut result)
		result << t.make_decl_assign_typed(tmp_name, new_expr, match_type)
		actual_expr_id = t.make_ident(tmp_name)
		t.annotate(actual_expr_id, match_type)
		t.set_var_type(tmp_name, match_type)
	} else if t.match_retests_smartcast_subject(val, match_expr_id) {
		// The branches test the type of the value again, so they need the declared
		// value, as lower_one_match keeps it, not the one an outer smartcast narrowed.
		actual_expr_id = match_expr_id
	} else {
		actual_expr_id = t.transform_expr(match_expr_id)
		t.drain_pending(mut result)
	}

	mut branches := []NodeId{}
	for i in 1 .. val.children_count {
		branches << t.child(val, i)
	}
	mut extra_return_vals := []NodeId{}
	for i in 1 .. node.children_count {
		extra_return_vals << t.child(node, i)
	}
	ret_typ := (if t.cur_fn_ret_type != 0 {
		t.cur_fn_ret_type
	} else {
		node.typ
	})
	result << t.build_match_chain(actual_expr_id, match_expr_id, branches, 0, MatchTarget{
		use_kind:          .return_value
		typ:               ret_typ
		source_return:     source_return_id
		subject_drop:      subject_drop
		extra_return_vals: extra_return_vals
	})
	return result
}
