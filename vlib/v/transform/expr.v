module transform

import v.flat { NodeId, Node, Op, source_type_id, source_type_name, source_type_syntax, source_type_shape }
import v.gen.c.naming { sum_field_name }
import v.types

const expr_array_type_id = source_type_id('array')
const expr_map_type_id = source_type_id('map')
const expr_string_pointer_type_id = source_type_id('&string')

// transform_infix_string_ops transforms transform infix string ops data for transform.
fn (mut t Transformer) transform_infix_string_ops(_id NodeId, node Node) ?NodeId {
	if node.children_count < 2 { return none }
	match node.op {
		.plus, .eq, .ne, .lt, .gt, .le, .ge {}
		else {
			return none
		}
	}

	lhs_id := t.a.children[node.children_start]
	rhs_id := t.a.children[node.children_start + 1]
	if node.op in [.eq, .ne] && (t.expr_is_char_const(lhs_id) || t.expr_is_char_const(rhs_id)) {
		return none
	}
	lhs_raw_type := t.node_type(lhs_id)

	rhs_raw_type := t.node_type(rhs_id)

	lhs_clean_type := t.normalize_type_alias(lhs_raw_type)

	rhs_clean_type := t.normalize_type_alias(rhs_raw_type)

	if _ := t.operator_alias_type_for_operand(lhs_id, node.op) { return none }
	lhs_is_string_ptr := t.equality_expr_is_string_pointer(lhs_id, lhs_clean_type)
	rhs_is_string_ptr := t.equality_expr_is_string_pointer(rhs_id, rhs_clean_type)
	if node.op == .plus && (lhs_is_string_ptr || rhs_is_string_ptr) { return none }
	if node.op in [.eq, .ne]
		&& ((lhs_is_string_ptr && !t.expr_or_selector_base_has_smartcast(lhs_id))
			|| (rhs_is_string_ptr && !t.expr_or_selector_base_has_smartcast(rhs_id))) {
		return none
	}

	is_string := t.is_string_type(lhs_id) || t.is_string_type(rhs_id) || lhs_is_string_ptr
		|| rhs_is_string_ptr

	if !is_string { return none }
	if result := t.lower_immediate_string_slice_comparison(_id, node) { return result }

	outer_pending := t.take_pending()
	mut new_lhs := t.transform_expr(lhs_id)
	lhs_pending := t.take_pending()
	mut new_rhs := t.transform_expr(rhs_id)
	rhs_pending := t.pending_stmts.clone()
	t.pending_stmts = outer_pending
	t.pending_stmts << lhs_pending
	t.pending_stmts << rhs_pending
	if !t.validate_specialized_comparison_operands(node, lhs_id, rhs_id, new_lhs, new_rhs) {
		return t.make_empty()
	}
	if lhs_is_string_ptr {
		new_lhs = t.make_prefix(.mul, new_lhs)
	}
	if rhs_is_string_ptr {
		new_rhs = t.make_prefix(.mul, new_rhs)
	}
	if node.op == .plus && lhs_clean_type in [
		flat.source_type_char,
		flat.source_type_rune,
	] {
		new_lhs = t.wrap_string_conversion(new_lhs, lhs_clean_type)
	}
	if node.op == .plus && rhs_clean_type in [
		flat.source_type_char,
		flat.source_type_rune,
	] {
		new_rhs = t.wrap_string_conversion(new_rhs, rhs_clean_type)
	}

	mut result := flat.empty_node
	result_type := (if node.op == .plus { flat.source_type_string } else { flat.source_type_bool })
	match node.op {
		.plus {
			lhs := t.node_value(new_lhs)
			rhs := t.node_value(new_rhs)
			if lhs.kind == .string_literal && rhs.kind == .string_literal {
				result = t.make_string_literal(lhs.value + rhs.value)
			} else {
				result = t.make_call('string__plus', [new_lhs, new_rhs])
			}
		}
		.eq {
			result = t.make_call('string__eq', [new_lhs, new_rhs])
		}
		.ne {
			eq_call := t.make_call('string__eq', [new_lhs, new_rhs])
			result = t.make_prefix(.not, eq_call)
		}
		.lt {
			result = t.make_call('string__lt', [new_lhs, new_rhs])
		}
		.gt {
			// a > b  ->  string__lt(b, a)
			result = t.make_call('string__lt', [new_rhs, new_lhs])
		}
		.le {
			// a <= b  ->  !(b < a)  ->  !string__lt(rhs, lhs)
			lt_call := t.make_call('string__lt', [new_rhs, new_lhs])
			result = t.make_prefix(.not, lt_call)
		}
		.ge {
			// a >= b  ->  !(a < b)  ->  !string__lt(lhs, rhs)
			lt_call := t.make_call('string__lt', [new_lhs, new_rhs])
			result = t.make_prefix(.not, lt_call)
		}
		else {
			return none
		}
	}

	if lhs_pending.len > 0 || rhs_pending.len > 0 {
		tmp_name := t.new_temp(if result_type == flat.source_type_string {
			'str_expr'
		} else {
			'str_cmp'
		})
		t.pending_stmts << t.make_decl_assign_typed(tmp_name, result, result_type)
		return t.make_ident(tmp_name)
	}
	return result
}

fn (t &Transformer) expr_is_char_const(id NodeId) bool {
	node := t.checked_node(id) or { return false }
	if node.kind == .char_literal { return true }
	if node.kind != .ident && !is_selector(node) { return false }
	if is_selector(node) && t.first_child_node(node).kind != .ident { return false }
	key := t.const_key_for_expr(id, t.cur_module, t.cur_file) or { return false }
	expr_id := t.tc.const_exprs[key] or { return false }
	return t.a.nodes[expr_id].kind == .char_literal
}

fn (t &Transformer) expr_or_selector_base_has_smartcast(id NodeId) bool {
	if !t.valid_node_id(id) { return false }
	if t.expr_has_smartcast(id) { return true }
	node := t.node_value(id)
	return is_selector(node) && t.expr_or_selector_base_has_smartcast(t.first_child(node))
}

// transform_infix_array_ops transforms transform infix array ops data for transform.
fn (mut t Transformer) transform_infix_array_ops(_id NodeId, node Node) ?NodeId {
	if node.children_count < 2 || node.op !in [.eq, .ne] { return none }
	if comparison := t.transform_translated_array_pointer_comparison(node) { return comparison }
	lhs_id := t.a.children[node.children_start]
	rhs_id := t.a.children[node.children_start + 1]
	lhs_raw_type := t.node_type(lhs_id)

	rhs_raw_type := t.node_type(rhs_id)

	mut effective_lhs_raw_type := lhs_raw_type
	mut effective_rhs_raw_type := rhs_raw_type
	checker_lhs_type := t.raw_checker_node_type(lhs_id)
	checker_rhs_type := t.raw_checker_node_type(rhs_id)
	if !is_array_type(t.membership_container_type(effective_lhs_raw_type))
		&& is_array_type(t.membership_container_type(checker_lhs_type)) {
		effective_lhs_raw_type = checker_lhs_type
	}
	if !is_array_type(t.membership_container_type(effective_rhs_raw_type))
		&& is_array_type(t.membership_container_type(checker_rhs_type)) {
		effective_rhs_raw_type = checker_rhs_type
	}
	if !is_array_type(t.membership_container_type(effective_lhs_raw_type)) {
		lhs := t.node_value(lhs_id)
		if lhs.kind == .or_expr && lhs.children_count > 0 {
			_, value_type := t.or_expr_types(t.first_child(lhs), lhs.typ)

			if is_array_type(t.membership_container_type(value_type)) {
				effective_lhs_raw_type = value_type
			}
		}
	}
	if !is_array_type(t.membership_container_type(effective_rhs_raw_type)) {
		rhs := t.node_value(rhs_id)
		if rhs.kind == .or_expr && rhs.children_count > 0 {
			_, value_type_id := t.or_expr_types(t.first_child(rhs), rhs.typ)

			if is_array_type(t.membership_container_type(value_type_id)) {
				effective_rhs_raw_type = value_type_id
			}
		}
	}
	if !t.is_fixed_array_type(t.membership_container_type(effective_lhs_raw_type))
		&& t.is_fixed_array_type(t.membership_container_type(checker_lhs_type)) {
		effective_lhs_raw_type = checker_lhs_type
	}
	if !t.is_fixed_array_type(t.membership_container_type(effective_lhs_raw_type)) {
		if map_value_type := t.array_comparison_map_index_value_type(lhs_id) {
			effective_lhs_raw_type = map_value_type
		}
	}
	if !t.is_fixed_array_type(t.membership_container_type(effective_rhs_raw_type))
		&& t.is_fixed_array_type(t.membership_container_type(checker_rhs_type)) {
		effective_rhs_raw_type = checker_rhs_type
	}
	if !t.is_fixed_array_type(t.membership_container_type(effective_rhs_raw_type)) {
		if map_value_type := t.array_comparison_map_index_value_type(rhs_id) {
			effective_rhs_raw_type = map_value_type
		}
	}
	// An `is` smartcast narrows the operand, but an index/selector node keeps its
	// declared sum type. Prefer the narrowed type, so that
	// `if a[0] is [3]f64 { a[0] == [1.0, 1.5, 2.0]! }` lowers as a fixed array
	// comparison, instead of falling through to the sum type's equality helper -
	// which would then be handed a raw fixed array and emit uncompilable C.
	if !t.is_fixed_array_type(t.membership_container_type(effective_lhs_raw_type)) {
		smartcast_lhs_type := t.smartcast_node_type(lhs_id)
		if t.is_fixed_array_type(t.membership_container_type(smartcast_lhs_type)) {
			effective_lhs_raw_type = smartcast_lhs_type
		}
	}
	if !t.is_fixed_array_type(t.membership_container_type(effective_rhs_raw_type)) {
		smartcast_rhs_type := t.smartcast_node_type(rhs_id)
		if t.is_fixed_array_type(t.membership_container_type(smartcast_rhs_type)) {
			effective_rhs_raw_type = smartcast_rhs_type
		}
	}
	lhs_is_array_ptr := t.equality_type_is_array_pointer(effective_lhs_raw_type)
	rhs_is_array_ptr := t.equality_type_is_array_pointer(effective_rhs_raw_type)
	// A mutable array parameter can carry an ABI pointer even though its
	// checked type is the array value. Only source pointers compare addresses.
	if lhs_is_array_ptr && rhs_is_array_ptr
		&& !is_array_type(t.normalize_type_alias(checker_lhs_type))
		&& !is_array_type(t.normalize_type_alias(checker_rhs_type)) {
		return none
	}
	if _ := t.operator_alias_type_for_operand(lhs_id, node.op) { return none }
	mut lhs_type := t.membership_container_type(effective_lhs_raw_type)
	mut rhs_type := t.membership_container_type(effective_rhs_raw_type)
	mut lhs_is_fixed := t.is_fixed_array_type(lhs_type)
	mut rhs_is_fixed := t.is_fixed_array_type(rhs_type)
	mut fixed_lhs_as_array := flat.empty_node
	mut fixed_rhs_as_array := flat.empty_node
	if lhs_is_fixed || rhs_is_fixed {
		if (lhs_is_fixed && rhs_is_fixed)
			|| (lhs_is_fixed && t.expr_can_be_fixed_array_literal(rhs_id))
			|| (rhs_is_fixed && t.expr_can_be_fixed_array_literal(lhs_id)) {
			mut fixed_type := t.resolved_fixed_array_canonical_type(lhs_type)
			if !lhs_is_fixed {
				fixed_type = t.resolved_fixed_array_canonical_type(rhs_type)
			}
			new_lhs := t.transform_expr_for_type(lhs_id, fixed_type)
			new_rhs := t.transform_expr_for_type(rhs_id, fixed_type)
			eq_call := t.make_membership_eq_expr(new_lhs, new_rhs, fixed_type)
			if node.op == .ne { return t.make_prefix(.not, eq_call) }
			return eq_call
		}
		if lhs_is_fixed && is_array_type(rhs_type) {
			fixed_type_id := t.resolved_fixed_array_canonical_type(lhs_type)
			fixed_type := fixed_type_id
			if fixed_array_elem_type(fixed_type) == t.array_elem_type(rhs_type) {
				fixed_lhs_as_array = t.fixed_array_value_to_array(lhs_id, fixed_type_id, rhs_type)
				lhs_type = rhs_type
				lhs_is_fixed = false
			} else {
				return none
			}
		} else if rhs_is_fixed && is_array_type(lhs_type) {
			fixed_type_type := t.resolved_fixed_array_canonical_type(rhs_type)
			fixed_type := fixed_type_type
			if fixed_array_elem_type(fixed_type) == t.array_elem_type(lhs_type) {
				fixed_rhs_as_array = t.fixed_array_value_to_array(rhs_id, fixed_type_type, lhs_type)
				rhs_type = lhs_type
				rhs_is_fixed = false
			} else {
				return none
			}
		} else {
			return none
		}
	}
	if !(is_array_type(lhs_type) || lhs_type == expr_array_type_id) || !(is_array_type(rhs_type)
		|| rhs_type == expr_array_type_id) {
		return none
	}
	mut elem_type := u32(0)
	if is_array_type(lhs_type) {
		elem_type = raw_base(lhs_type)
	} else if is_array_type(rhs_type) {
		elem_type = raw_base(rhs_type)
	}
	if elem_type == 0 {
		elem_type = flat.source_type_int
	}
	mut lhs_target_type := t.contextual_array_comparison_type(lhs_id, lhs_type, rhs_type)
	mut rhs_target_type := t.contextual_array_comparison_type(rhs_id, rhs_type, lhs_type)
	mut literal_elem_resolved := false
	if nested_elem_id := t.array_comparison_literal_elem_type(lhs_id) {
		elem_type = nested_elem_id
		lhs_type = array_of(nested_elem_id)
		lhs_target_type = lhs_type
		literal_elem_resolved = true
	}
	if nested_elem_id := t.array_comparison_literal_elem_type(rhs_id) {
		elem_type = nested_elem_id
		rhs_type = array_of(nested_elem_id)
		rhs_target_type = rhs_type
		literal_elem_resolved = true
	}
	mut new_lhs := if fixed_lhs_as_array >= 0 {
		fixed_lhs_as_array
	} else if is_array_type(lhs_target_type) {
		t.transform_expr_for_type(lhs_id, lhs_target_type)
	} else {
		t.transform_expr(lhs_id)
	}
	mut new_rhs := if fixed_rhs_as_array >= 0 {
		fixed_rhs_as_array
	} else if is_array_type(rhs_target_type) {
		t.transform_expr_for_type(rhs_id, rhs_target_type)
	} else {
		t.transform_expr(rhs_id)
	}
	new_lhs = t.preserve_array_comparison_deref(lhs_id, new_lhs, lhs_type)
	new_rhs = t.preserve_array_comparison_deref(rhs_id, new_rhs, rhs_type)
	new_lhs_type := t.membership_container_type(t.node_type(new_lhs))
	new_rhs_type := t.membership_container_type(t.node_type(new_rhs))
	// Keep an already resolved nested element type. Generic method calls can retain a
	// coarse scalar return type on the transformed node even though contextual typing
	// resolved the comparison itself to `[][]T`.
	if !literal_elem_resolved && !is_array_type(elem_type) && is_array_type(new_lhs_type) {
		elem_type = raw_base(new_lhs_type)
		lhs_type = new_lhs_type
	} else if !literal_elem_resolved && !is_array_type(elem_type)
		&& is_array_type(new_rhs_type) {
		elem_type = raw_base(new_rhs_type)
		rhs_type = new_rhs_type
	}
	if lhs_is_array_ptr && is_pointer_type(t.node_type(new_lhs)) {
		new_lhs = t.make_prefix(.mul, new_lhs)
	}
	if rhs_is_array_ptr && is_pointer_type(t.node_type(new_rhs)) {
		new_rhs = t.make_prefix(.mul, new_rhs)
	}
	eq_call := if t.array_elem_needs_element_eq(elem_type) {
		t.make_array_elementwise_eq_call(new_lhs, new_rhs, elem_type, lhs_type, rhs_type, node)
	} else if is_array_type(elem_type) {
		t.make_call_typed('__v_array_eq_array', [new_lhs, new_rhs,
			t.make_int_literal(array_nested_eq_depth(lhs_type))], flat.source_type_bool)
	} else if elem_type == flat.source_type_string {
		t.make_call_typed('__v_array_eq_string', [new_lhs, new_rhs], flat.source_type_bool)
	} else {
		t.make_call_typed('__v_array_eq_raw', [new_lhs, new_rhs, t.make_sizeof_type(elem_type)], flat.source_type_bool)
	}
	if node.op == .ne { return t.make_prefix(.not, eq_call) }
	return eq_call
}

fn (mut t Transformer) transform_translated_array_pointer_comparison(node Node) ?NodeId {
	if isnil(t.tc) { return none }
	file := t.a.source_files[node.pos.id] or { return none }
	if !t.tc.translated_files[file.name] { return none }
	lhs_id, rhs_id := t.operands(node)
	lhs_type := types.unalias_type(t.tc.resolve_type(lhs_id))
	rhs_type := types.unalias_type(t.tc.resolve_type(rhs_id))
	if !((lhs_type is types.ArrayFixed && rhs_type is types.Pointer)
		|| (rhs_type is types.ArrayFixed && lhs_type is types.Pointer)) {
		return none
	}
	// C array decay compares addresses, including pointers to nested fixed arrays.
	lhs := t.translated_array_pointer_comparison_operand(lhs_id, lhs_type)
	rhs := t.translated_array_pointer_comparison_operand(rhs_id, rhs_type)
	return t.make_infix(node.op, lhs, rhs)
}

fn (t &Transformer) translated_fixed_array_pointer_lvalue(id NodeId, other_id NodeId) bool {
	if isnil(t.tc) || !t.valid_node_id(id) { return false }
	file := t.a.source_files[t.a.nodes[id].pos.id] or { return false }
	if !t.tc.translated_files[file.name] { return false }
	return types.unalias_type(t.tc.resolve_type(id)) is types.ArrayFixed
		&& types.unalias_type(t.tc.resolve_type(other_id)) is types.Pointer
}

fn (mut t Transformer) translated_array_pointer_comparison_operand(id NodeId, typ types.Type) NodeId {
	mut value := t.transform_expr_preserving_pointer_value(id)
	if typ is types.ArrayFixed && t.expr_can_be_fixed_array_literal(id) {
		// Keep the literal's element type while C lowers it to a compound literal.
		elem_ptr_type := pointer_to(typ.elem_type.source_type_id())
		value = t.cast_to(elem_ptr_type, value)
	}
	return t.cast_to(flat.source_type_voidptr, value)
}

fn (t &Transformer) array_comparison_literal_elem_type(id NodeId) ?u32 {
	node := t.checked_node(id) or { return none }
	if node.kind != .array_literal || node.children_count == 0 { return none }
	first_id := t.first_child(node)
	first := t.node_value(first_id)
	if first.kind !in [.array_literal, .array_init] {
		scalar := if first.kind == .prefix && first.op in [.plus, .minus]
			&& first.children_count == 1 {
			t.first_child_node(first)
		} else {
			&first
		}
		return match scalar.kind {
			.string_literal, .string_interp {
				flat.source_type_string
			}
			.char_literal {
				flat.source_type_rune
			}
			.float_literal {
				if scalar.typ == flat.source_type_f32 {
					flat.source_type_f32
				} else {
					flat.source_type_f64
				}
			}
			.bool_literal {
				flat.source_type_bool
			}
			.cast_expr {
				clean_id := t.normalize_type_alias(scalar.source_value_id())
				if is_known_type(clean_id) {
					clean_id
				} else {
					none
				}
			}
			else {
				none
			}
		}
	}
	for candidate in [t.raw_checker_node_type(first_id), t.node_type(first_id), first.typ] {
		clean_type := t.membership_container_type(t.normalize_type_alias(candidate))
		clean_shape := source_type_shape(clean_type)
		// A nested map comparison can leave the row typed as []unknown.
		// In that case recover its element type from the literal below.
		if clean_shape.has(.array_type) && is_known_type(raw_base(clean_type)) {
			return clean_type
		}
	}
	if first.kind == .array_literal && first.children_count > 0 {
		inner_id := t.array_literal_elem_type(first)
		if is_known_type(inner_id) {
			return array_of(inner_id)
		}
	}
	return none
}

fn (mut t Transformer) preserve_array_comparison_deref(source_id NodeId, transformed_id NodeId, array_type_id u32) NodeId {
	if !t.valid_node_id(source_id) || transformed_id < 0
		|| int(transformed_id) >= t.a.nodes.len {
		return transformed_id
	}
	source := t.node_value(source_id)
	transformed := t.node_value(transformed_id)
	if source.kind != .prefix || source.op != .mul || source.children_count == 0
		|| (transformed.kind == .prefix && transformed.op == .mul) {
		return transformed_id
	}
	source_child_type_shape := source_type_shape(t.first_child_type(source))
	if !source_child_type_shape.has(.pointer) { return transformed_id }
	return t.make_deref(transformed_id, array_type_id)
}

fn (t &Transformer) array_comparison_map_index_value_type(id NodeId) ?u32 {
	node := t.checked_node(id) or { return none }
	if !is_index(node) { return none }
	base_id := t.first_child(node)
	base := t.node_value(base_id)
	mut base_type := (if base.kind == .ident {
		t.var_type(base.value)
	} else {
		u32(0)
	})
	if !is_known_type(base_type) {
		base_type = t.raw_checker_node_type(base_id)
	}
	if !is_known_type(base_type) {
		base_type = t.node_type(base_id)
	}
	_, value_type := t.map_type_parts(t.normalize_type_alias(base_type))
	if t.is_fixed_array_type(value_type) { return value_type }
	return none
}

fn (t &Transformer) contextual_array_comparison_type(id NodeId, own_type_id u32, other_type_id u32) u32 {
	if id < 0 || !is_array_type(own_type_id)
		|| !is_array_type(other_type_id) {
		return own_type_id
	}
	if t.node_value(id).kind != .array_literal { return own_type_id }
	own_elem := raw_base(own_type_id)
	other_elem := raw_base(other_type_id)
	if t.is_sum_type_name(other_elem) && t.sum_target_accepts_variant_type(other_elem, own_elem) {
		return other_type_id
	}
	other_iface_id := t.resolve_interface_type_name(other_elem)
	if other_iface_id != 0 {
		if !t.array_append_interface_has_requirements(other_iface_id) {
			return other_type_id
		}
		own_concrete_id := t.trim_pointer_type(t.normalize_type_alias(own_elem))
		if !isnil(t.tc) && t.tc.named_type_implements_interface(own_concrete_id, other_iface_id) {
			return other_type_id
		}
	}
	other_syntax := source_type_syntax(other_elem)
	if !other_syntax.generic_app_valid() { return own_type_id }
	if unqualified_type(own_elem) == unqualified_type(other_syntax.generic_app_base()) {
		return other_type_id
	}
	return own_type_id
}

fn (t &Transformer) expr_can_be_fixed_array_literal(id NodeId) bool {
	node := t.checked_node(id) or { return false }
	if node.kind == .array_literal { return true }
	if node.kind == .postfix && node.op == .not && node.children_count == 1 {
		return t.child_value(node, 0).kind == .array_literal
	}
	return false
}

// transform_infix_map_ops transforms transform infix map ops data for transform.
fn (mut t Transformer) transform_infix_map_ops(_id NodeId, node Node) ?NodeId {
	if node.children_count < 2 || node.op !in [.eq, .ne] { return none }
	lhs_id := t.a.children[node.children_start]
	rhs_id := t.a.children[node.children_start + 1]
	lhs_type := t.map_comparison_expr_type(lhs_id)

	rhs_type := t.map_comparison_expr_type(rhs_id)

	if t.equality_type_is_map_pointer(lhs_type) && t.equality_type_is_map_pointer(rhs_type) {
		return none
	}
	mut lhs_map_type := t.clean_map_type(lhs_type)
	mut rhs_map_type := t.clean_map_type(rhs_type)
	if !is_map_type(lhs_map_type) && is_map_type(rhs_map_type)
		&& t.is_empty_map_init(lhs_id) {
		lhs_map_type = rhs_map_type
	}
	if !is_map_type(rhs_map_type) && is_map_type(lhs_map_type)
		&& t.is_empty_map_init(rhs_id) {
		rhs_map_type = lhs_map_type
	}
	if !is_map_type(lhs_map_type) || !is_map_type(rhs_map_type) {
		return none
	}
	_, lhs_value_type := t.map_type_parts(lhs_map_type)

	_, rhs_value_type := t.map_type_parts(rhs_map_type)

	// A result/option wrapper can retain the checker's partial `map[K]` spelling
	// after its generic callee has been specialized to `map[K]V`. Prefer the
	// complete peer type so equality still uses V's element semantics (not a raw
	// byte comparison of string/array/map descriptors).
	map_type := (if (lhs_value_type in [u32(0), flat.source_type_void, flat.source_type_unknown] || t.generic_arg_is_unresolved(lhs_value_type))
		&& rhs_value_type !in [u32(0), flat.source_type_void, flat.source_type_unknown]
		&& !t.generic_arg_is_unresolved(rhs_value_type) {
		rhs_map_type
	} else {
		lhs_map_type
	})
	_, value_type := t.map_type_parts(map_type)
	if t.alias_eq_operator_handles_infix(lhs_id, rhs_id, node.op) {
		ordered := value_type != 0 && t.map_value_needs_element_eq(value_type)
		if result := t.transform_infix_struct_ops_with_order(_id, node, ordered) { return result }
	}
	mut new_lhs := t.transform_expr_for_type(lhs_id, map_type)
	mut new_rhs := t.transform_expr_for_type(rhs_id, map_type)
	if t.transformed_map_equality_operand_needs_deref(new_lhs, lhs_type) {
		new_lhs = t.make_prefix(.mul, new_lhs)
	}
	if t.transformed_map_equality_operand_needs_deref(new_rhs, rhs_type) {
		new_rhs = t.make_prefix(.mul, new_rhs)
	}
	eq_call := if value_type != 0 && t.map_value_needs_element_eq(value_type) {
		t.make_map_elementwise_eq_call(new_lhs, new_rhs, map_type, node)
	} else {
		t.make_call_typed('map_map_eq', [new_lhs, new_rhs], flat.source_type_bool)
	}
	if node.op == .ne { return t.make_prefix(.not, eq_call) }
	return eq_call
}

fn (t &Transformer) transformed_map_equality_operand_needs_deref(id NodeId, original_type_id u32) bool {
	original_type_shape := source_type_shape(original_type_id)
	if !original_type_shape.has(.pointer) { return false }
	typ := t.node_type(id)
	typ_shape := source_type_shape(typ)
	return typ == 0 || (typ_shape.has(.pointer) && is_map_type(t.clean_map_type(typ)))
}

fn (mut t Transformer) map_comparison_expr_type(id NodeId) u32 {
	if id < 0 { return 0 }
	node := t.node_value(id)
	if node.kind == .or_expr && node.children_count > 0 {
		_, value_type := t.or_expr_types(t.first_child(node), node.typ)
		if is_map_type(t.clean_map_type(value_type)) {
			return value_type
		}
		inner_type := t.map_comparison_expr_type(t.first_child(node))

		if is_map_type(t.clean_map_type(inner_type)) {
			return inner_type
		}
	}
	if node.kind == .call {
		concrete_id := t.concrete_generic_call_return_type(id, node)
		if concrete_id != 0 && is_map_type(t.clean_map_type(concrete_id)) {
			return concrete_id
		}
	}
	if !isnil(t.tc) {
		if typ := t.tc.expr_type(id) {
			name_id := typ.source_type_id()
			if name_id != 0 && is_map_type(t.clean_map_type(name_id)) {
				return name_id
			}
		}
	}
	mut typ := t.node_type(id)
	if typ == 0 && node.kind == .map_init {
		typ = if node.source_value_id() != 0 { node.source_value_id() } else { node.typ }
	}
	return typ
}

fn (t &Transformer) is_empty_map_init(id NodeId) bool {
	if id < 0 { return false }
	node := t.node_value(id)
	return node.kind == .map_init && node.children_count == 0
}

// expr_is_plain_lvalue reports whether the expression is an addressable chain
// of idents/selectors — no calls, indexes or other temporaries at any level.
fn (t &Transformer) expr_is_plain_lvalue(id NodeId) bool {
	node := t.checked_node(id) or { return false }
	match node.kind {
		.ident {
			return node.value.len > 0
		}
		.selector {
			return node.children_count != 0 && t.expr_is_plain_lvalue(t.first_child(node))
		}
		else {
			return false
		}
	}
}

fn (mut t Transformer) transform_infix_interface_ops(_id NodeId, node Node) ?NodeId {
	if node.children_count < 2 || node.op !in [.eq, .ne] { return none }
	lhs_id := t.a.children[node.children_start]
	rhs_id := t.a.children[node.children_start + 1]
	mut lhs_type := t.node_type(lhs_id)
	mut rhs_type := t.node_type(rhs_id)
	lhs_smartcast_id := t.smartcast_node_type(lhs_id)
	if lhs_smartcast_id != 0 {
		lhs_type = lhs_smartcast_id
	}
	rhs_smartcast_id := t.smartcast_node_type(rhs_id)
	if rhs_smartcast_id != 0 {
		rhs_type = rhs_smartcast_id
	}
	if lhs_type == 0 {
		lhs_type = t.checker_node_type(lhs_id)
	}
	if rhs_type == 0 {
		rhs_type = t.checker_node_type(rhs_id)
	}
	lhs_depth, _ := t.pointer_type_depth_and_base(t.normalize_type_alias(lhs_type))
	rhs_depth, _ := t.pointer_type_depth_and_base(t.normalize_type_alias(rhs_type))
	if lhs_depth > 1 || rhs_depth > 1 { return none }
	lhs_iface_id := t.resolve_interface_type_name(lhs_type)
	rhs_iface_id := t.resolve_interface_type_name(rhs_type)
	if lhs_iface_id == 0 && rhs_iface_id == 0 { return none }
	if rhs_iface_id == 0 && t.expr_is_nil_like(rhs_id) {
		if nil_cmp := t.interface_nil_compare_expr(lhs_id, lhs_type, node.op) { return nil_cmp }
	}
	if lhs_iface_id == 0 && t.expr_is_nil_like(lhs_id) {
		if nil_cmp := t.interface_nil_compare_expr(rhs_id, rhs_type, node.op) { return nil_cmp }
	}
	iface := if lhs_iface_id != 0 { lhs_iface_id } else { rhs_iface_id }
	if t.is_builtin_ierror_interface_name(iface)
		&& (t.a.node(lhs_id).kind == .none_expr || t.a.node(rhs_id).kind == .none_expr) {
		value_id := if t.a.node(lhs_id).kind == .none_expr { rhs_id } else { lhs_id }
		value := t.transform_expr_for_type(value_id, iface)
		stable := t.stable_transformed_expr_for_reuse(value, iface, 'ierr_none')
		typ := t.make_selector(stable, '_typ', flat.source_type_int)
		eq := t.make_ierror_none_type_check(typ, iface)
		if node.op == .ne { return t.make_prefix(.not, eq) }
		return eq
	}
	if t.alias_eq_operator_handles_infix(lhs_id, rhs_id, node.op) {
		if result := t.transform_infix_struct_ops_with_order(_id, node, true) { return result }
	}
	lhs := if lhs_iface_id == 0 && t.is_builtin_ierror_interface_name(iface) {
		t.make_interface_literal_from_expr(lhs_id, iface, false) or {
			t.transform_expr_for_type(lhs_id, iface)
		}
	} else {
		t.transform_expr_for_type(lhs_id, iface)
	}
	rhs := if rhs_iface_id == 0 && t.is_builtin_ierror_interface_name(iface) {
		t.make_interface_literal_from_expr(rhs_id, iface, false) or {
			t.transform_expr_for_type(rhs_id, iface)
		}
	} else {
		t.transform_expr_for_type(rhs_id, iface)
	}
	concrete_type := t.interface_box_concrete_type(lhs) or {
		t.interface_box_concrete_type(rhs) or {
			// The boxed concrete type is unknown at compile time. For IError
			// specifically, compare concrete type and observable identity (msg +
			// code) via the always-emitted C helpers, matching how error values compare in
			// practice (`assert err == other_err`). The helpers take addresses,
			// so a transformed non-lvalue operand is spilled to a temporary first.
			if iface in [source_type_id('IError'), source_type_id('builtin.IError')] {
				lhs_err := if t.expr_is_plain_lvalue(lhs) {
					lhs
				} else {
					t.stable_transformed_expr_for_reuse(lhs, iface, 'ierr_eq_lhs')
				}
				rhs_err := if t.expr_is_plain_lvalue(rhs) {
					rhs
				} else {
					t.stable_transformed_expr_for_reuse(rhs, iface, 'ierr_eq_rhs')
				}
				lhs_addr := t.make_prefix(.amp, lhs_err)
				rhs_addr := t.make_prefix(.amp, rhs_err)
				lhs_typ := t.make_selector(lhs_err, '_typ', flat.source_type_int)
				rhs_typ := t.make_selector(rhs_err, '_typ', flat.source_type_int)
				type_eq := t.make_infix(.eq, lhs_typ, rhs_typ)
				lhs_msg := t.make_call_typed('IError__msg', [lhs_addr], flat.source_type_string)
				rhs_msg := t.make_call_typed('IError__msg', [rhs_addr], flat.source_type_string)
				msg_eq := t.make_call_typed('string__eq', [lhs_msg, rhs_msg], flat.source_type_bool)
				lhs_code := t.make_call_typed('IError__code', [lhs_addr], flat.source_type_int)
				rhs_code := t.make_call_typed('IError__code', [rhs_addr], flat.source_type_int)
				code_eq := t.make_infix(.eq, lhs_code, rhs_code)
				err_eq := t.make_infix(.logical_and, type_eq, t.make_infix(.logical_and, msg_eq, code_eq))
				if node.op == .ne { return t.make_prefix(.not, err_eq) }
				return err_eq
			}
			eq := t.make_interface_semantic_eq_expr(lhs, rhs, iface, []EqualityTypeVisit{})
			if node.op == .ne { return t.make_prefix(.not, eq) }
			return eq
		}
	}
	lhs_value := t.stable_transformed_expr_for_reuse(lhs, iface, 'iface_eq_lhs')
	rhs_value := t.stable_transformed_expr_for_reuse(rhs, iface, 'iface_eq_rhs')
	lhs_typ := t.make_selector(lhs_value, '_typ', flat.source_type_int)
	rhs_typ := t.make_selector(rhs_value, '_typ', flat.source_type_int)
	if iface in [source_type_id('IError'), source_type_id('builtin.IError')] && unqualified_type(concrete_type) == source_type_id('None__') {
		lhs_none := t.make_ierror_none_type_check(lhs_typ, iface)
		rhs_none := t.make_ierror_none_type_check(rhs_typ, iface)
		eq := t.make_infix(.logical_and, lhs_none, rhs_none)
		if node.op == .ne { return t.make_prefix(.not, eq) }
		return eq
	}
	type_eq := t.make_infix(.eq, lhs_typ, rhs_typ)
	concrete_pointer := pointer_to(concrete_type)
	lhs_object := t.cast_to(concrete_pointer, t.make_selector(lhs_value, '_object', flat.source_type_voidptr))
	rhs_object := t.cast_to(concrete_pointer, t.make_selector(rhs_value, '_object', flat.source_type_voidptr))
	lhs_concrete := t.make_deref(lhs_object, concrete_type)
	rhs_concrete := t.make_deref(rhs_object, concrete_type)
	value_eq := t.make_membership_eq_expr(lhs_concrete, rhs_concrete, concrete_type)
	eq := t.make_infix(.logical_and, type_eq, value_eq)
	if node.op == .ne { return t.make_prefix(.not, eq) }
	return eq
}

fn (mut t Transformer) interface_nil_compare_expr(value_id NodeId, value_type_id u32, op Op) ?NodeId {
	value_type_shape := source_type_shape(value_type_id)
	if (t.resolve_interface_type_name(value_type_id)) == 0 { return none }
	value := t.transform_expr(value_id)
	lhs := if value_type_shape.has(.pointer) {
		value
	} else {
		t.make_selector(value, '_object', flat.source_type_voidptr)
	}
	return t.make_infix(op, lhs, t.a.add(.nil_literal))
}

fn (t &Transformer) interface_box_concrete_type(id NodeId) ?u32 {
	node := t.checked_node(id) or { return none }
	if node.kind == .ident {
		if concrete_id := t.interface_var_concrete_types.type_id(node.value) {
			return concrete_id
		}
	}
	if node.kind != .struct_init || !t.is_interface_type(node.source_value_id()) { return none }
	for i in 0 .. node.children_count {
		field := t.a.child_node(node, i)
		if field.value != '_object' || field.children_count == 0 { continue }
		typ := t.first_child_type(field)
		if is_pointer_type(typ) {
			pointee := raw_base(typ)
			if pointee != 0 { return pointee }
		}
	}
	return none
}

// transform_infix_struct_ops transforms transform infix struct ops data for transform.
fn (mut t Transformer) transform_infix_struct_ops(_id NodeId, node Node) ?NodeId {
	return t.transform_infix_struct_ops_with_order(_id, node, false)
}

// Preserve operand order when a sum, interface or elementwise map comparison
// delegates to an alias operator. Existing operator paths keep their lowering.
fn (mut t Transformer) transform_infix_struct_ops_with_order(_id NodeId, node Node, ordered bool) ?NodeId {
	if node.children_count < 2 { return none }
	lhs_id := t.a.children[node.children_start]
	rhs_id := t.a.children[node.children_start + 1]
	if node.op in [.eq, .ne] {
		lhs_pointer := t.infix_operand_pointer_type(lhs_id)
		rhs_pointer := t.infix_operand_pointer_type(rhs_id)
		if lhs_pointer != none || rhs_pointer != none {
			return t.transform_pointer_value_struct_eq(node, lhs_id, rhs_id, lhs_pointer, rhs_pointer)
		}
	}
	mut lhs_type := t.node_type(lhs_id)
	checker_lhs_type := t.checker_node_type(lhs_id)
	mut has_smartcast := false
	if t.smartcast_stack.len > 0 {
		lhs_key := t.expr_key(lhs_id)
		if lhs_key.len > 0 {
			if sc := t.find_smartcast(lhs_key) {
				has_smartcast = true
				lhs_type = t.smartcast_target_type(sc)
			}
		}
	}
	if lhs_type == 0
		|| (t.generic_arg_is_unresolved(lhs_type) && !t.generic_arg_is_unresolved(checker_lhs_type)) {
		lhs_type = checker_lhs_type
	}
	lhs_node := t.node_value(lhs_id)
	lhs_is_mut_value_param := lhs_node.kind == .ident && t.mut_param_values[lhs_node.value]
	lhs_is_explicit_pointer := (is_pointer_type(lhs_type) || is_pointer_type(checker_lhs_type))
		&& !lhs_is_mut_value_param
	lhs_is_pointer := lhs_is_explicit_pointer || lhs_is_mut_value_param
	if lhs_is_pointer {
		if node.op in [.eq, .ne] { return none }
		if is_pointer_type(lhs_type) {
			lhs_type = raw_base(lhs_type)
		}
	}
	mut struct_type := u32(0)
	mut is_alias_operator := false
	mut is_sum_operator := false
	if alias_type := t.operator_alias_type_for_operand(lhs_id, node.op) {
		struct_type = alias_type
		is_alias_operator = true
	} else {
		struct_type = t.struct_lookup_name(lhs_type)
	}
	if struct_type == 0 {
		// Generic-struct instance operand (e.g. `Vec4[f32]`): keep the instance type
		// so the operator lowers to the monomorphized method (`vec.Vec4[f32].+`).
		struct_type = t.generic_struct_instance_name(lhs_type)
	}
	if struct_type == 0 && !lhs_is_explicit_pointer {
		// An operator declared on a sum type is called like a struct operator.
		// Explicit `&Sum` pointers keep standard pointer arithmetic (`&Sum - &Sum`, `&Sum + int`).
		unaliased_lhs := t.normalize_type_alias(lhs_type)
		if t.is_sum_type_name(unaliased_lhs) {
			struct_type = t.resolve_sum_name(unaliased_lhs)
			is_sum_operator = true
		}
	}
	if struct_type == 0 { return none }
	// Skip the checker/transformer agreement guard for generic-struct instances:
	// they resolve reliably, and an alias name (`SimdFloat4`) vs the resolved form
	// (`vec.Vec4[f32]`) would otherwise spuriously fail the comparison.
	if !t.validating_generic_spec && checker_lhs_type != 0 && !has_smartcast && !lhs_is_pointer
		&& !has_shape(struct_type, .bracketed) && !is_alias_operator && !is_sum_operator {
		checker_struct_type := t.struct_lookup_name(checker_lhs_type)
		if checker_struct_type != 0 && checker_struct_type != struct_type { return none }
		if checker_struct_type == 0 && checker_lhs_type != lhs_type { return none }
	}
	if call_info := t.struct_operator_call_info(struct_type, node.op) {
		if t.is_disabled_fn_name(call_info.name) {
			ret_type_id := t.struct_operator_return_type(call_info.name)
			if !is_nonvoid_type(ret_type_id) {
				return t.make_empty()
			}
			return t.zero_value_for_type(ret_type_id)
		}
		mut lhs := if ordered {
			t.stable_expr_for_reuse(lhs_id)
		} else {
			t.transform_expr(lhs_id)
		}
		loaded_heap_value := lhs_node.kind == .ident && lhs_node.value in t.heaped_amp_locals
			&& !t.infix_operand_is_pointer(lhs)
		if lhs_is_pointer && !loaded_heap_value {
			// Ordinary reads already load heap storage. A source-level pointer
			// still needs its own pointee load before the value operator call.
			lhs = t.make_prefix(.mul, lhs)
			t.annotate(lhs, lhs_type)
		}
		if is_sum_operator {
			// Evaluate the dereferenced sum operand once, left to right, before the RHS.
			lhs_tmp := t.new_temp('sum_op_lhs')
			t.pending_stmts << t.make_decl_assign_typed(lhs_tmp, lhs, lhs_type)
			lhs = t.make_ident(lhs_tmp)
		}
		mut rhs := if ordered {
			t.stable_expr_for_reuse(rhs_id)
		} else {
			t.transform_expr(t.a.children[node.children_start + 1])
		}
		// A by-value operator parameter is owned and dropped by the callee.
		// When the operand reads storage that stays alive, give the callee an
		// independent clone (the checker recorded the decision) instead of a
		// shallow copy that would be freed twice.
		params := t.call_param_types(call_info.name)
		if params.len > 0 {
			op_lhs_param := if call_info.reverse && params.len > 1 {
				t.semantic_type_name(params[1])
			} else {
				t.semantic_type_name(params[0])
			}
			op_rhs_param := if call_info.reverse {
				t.semantic_type_name(params[0])
			} else if params.len > 1 {
				t.semantic_type_name(params[1])
			} else {
				u32(0)
			}
			lhs = t.clone_borrowed_projection(lhs_id, lhs, op_lhs_param)
			rhs = t.clone_borrowed_projection(rhs_id, rhs, op_rhs_param)
		}
		mut call_lhs := lhs
		mut call_rhs := rhs
		if is_sum_operator {
			rhs_tmp := t.new_temp('sum_op_rhs')
			t.pending_stmts << t.make_decl_assign_typed(rhs_tmp, rhs, t.node_type(rhs_id))
			call_rhs = t.make_ident(rhs_tmp)
		} else if call_info.reverse {
			call_lhs = t.stable_transformed_expr_for_reuse(lhs, lhs_type, 'op_lhs')
			call_rhs = t.stable_transformed_expr_for_reuse(rhs, t.node_type(t.a.children[node.children_start + 1]), 'op_rhs')
		}
		args := if call_info.reverse {
			[call_rhs, call_lhs]
		} else {
			[call_lhs, call_rhs]
		}
		t.mark_struct_operator_used_name(call_info.name)
		ret_type := t.infix_struct_operator_result_type(node, struct_type)
		call := t.make_call_typed(call_info.name, args, (if ret_type != 0 {
			ret_type
		} else {
			node.typ
		}))
		if call_info.negate { return t.make_prefix(.not, call) }
		return call
	}
	if node.op != .eq && node.op != .ne { return none }
	if !t.has_struct_operator_fn(struct_type, '==') {
		lhs := t.stable_expr_for_reuse(lhs_id)
		rhs_expr := t.transform_expr_for_type(rhs_id, lhs_type)
		rhs := t.stable_transformed_expr_for_reuse(rhs_expr, lhs_type, 'eq_rhs')
		if field_eq := t.make_struct_value_eq_expr(lhs, rhs, struct_type, []EqualityTypeVisit{}) {
			if node.op == .ne { return t.make_prefix(.not, field_eq) }
			return field_eq
		}
		cmp := t.make_call_typed('C.memcmp', [t.make_prefix(.amp, lhs), t.make_prefix(.amp, rhs),
			t.make_sizeof_type(struct_type)], flat.source_type_int)
		return t.make_infix(node.op, cmp, t.make_int_literal(0))
	}
	if eq_fn := t.struct_operator_fn_name(struct_type, '==') {
		if t.is_disabled_fn_name(eq_fn) { return t.make_bool_literal(node.op == .ne) }
		lhs := t.transform_expr(lhs_id)
		rhs := t.transform_expr(t.a.children[node.children_start + 1])
		t.mark_struct_operator_used_name(eq_fn)
		eq_call := t.make_call_typed(eq_fn, [lhs, rhs], flat.source_type_bool)
		if node.op == .ne { return t.make_prefix(.not, eq_call) }
		return eq_call
	}
	return none
}

fn (mut t Transformer) transform_pointer_value_struct_eq(node Node, lhs_id NodeId, rhs_id NodeId, lhs_pointer ?u32, rhs_pointer ?u32) ?NodeId {
	// Pointer-backed value locals (for example a struct heap-promoted because it is
	// later passed to a `voidptr` parameter) still have value semantics here. Treating
	// their storage pointer as a language-level pointer adds a second dereference when
	// the value equality is lowered.
	lhs_is_ptr := lhs_pointer != none && !t.infix_pointer_has_value_semantics(lhs_id)
	rhs_is_ptr := rhs_pointer != none && !t.infix_pointer_has_value_semantics(rhs_id)
	if !lhs_is_ptr && !rhs_is_ptr { return none }
	mut lhs_type := t.comptime_normalize_type_alias_chain(lhs_pointer or { t.node_type(lhs_id) })
	mut rhs_type := t.comptime_normalize_type_alias_chain(rhs_pointer or { t.node_type(rhs_id) })
	lhs_node := t.node_value(lhs_id)
	rhs_node := t.node_value(rhs_id)
	if lhs_node.kind == .ident
		&& (t.pointer_value_rvalues[lhs_node.value]
			|| (t.mut_param_values[lhs_node.value] && has_shape(lhs_type, .pointer_chain)))
		&& is_pointer_type(lhs_type) {
		lhs_type = raw_base(lhs_type)
	}
	if rhs_node.kind == .ident
		&& (t.pointer_value_rvalues[rhs_node.value]
			|| (t.mut_param_values[rhs_node.value] && has_shape(rhs_type, .pointer_chain)))
		&& is_pointer_type(rhs_type) {
		rhs_type = raw_base(rhs_type)
	}
	lhs_clean_id := t.trim_pointer_type(lhs_type)
	rhs_clean_id := t.trim_pointer_type(rhs_type)
	lhs_struct := t.struct_lookup_name(lhs_clean_id)
	rhs_struct := t.struct_lookup_name(rhs_clean_id)
	if lhs_struct == 0 || rhs_struct == 0 { return none }
	if lhs_struct != rhs_struct && unqualified_type(lhs_struct) != unqualified_type(rhs_struct) {
		return none
	}
	if lhs_is_ptr && rhs_is_ptr {
		if t.infix_operand_requests_pointer_identity(lhs_id)
			|| t.infix_operand_requests_pointer_identity(rhs_id) {
			// A user-defined equality operator takes precedence over the identity
			// semantics requested by reference parameters or explicit addresses.
			mut operator_type := lhs_struct
			if alias_type := t.operator_alias_type_for_operand(lhs_id, node.op) {
				operator_type = alias_type
			}
			if call_info := t.struct_operator_call_info(operator_type, node.op) {
				if t.is_disabled_fn_name(call_info.name) {
					return t.make_bool_literal(node.op == .ne)
				}
				lhs := t.transform_pointer_comparison_operand(lhs_id)
				rhs := t.transform_pointer_comparison_operand(rhs_id)
				args := if call_info.reverse { [rhs, lhs] } else { [lhs, rhs] }
				t.mark_struct_operator_used_name(call_info.name)
				call := t.make_call_typed(call_info.name, args, flat.source_type_bool)
				if call_info.negate { return t.make_prefix(.not, call) }
				return call
			}
			return none
		}
		return t.transform_struct_pointer_eq(node, lhs_id, rhs_id, lhs_type, rhs_type, lhs_clean_id, rhs_clean_id)
	}
	pending_base := t.pending_stmts.len
	mut ptr := NodeId(0)
	lhs := if lhs_is_ptr {
		ptr = t.struct_eq_pointer_operand(t.transform_expr(lhs_id), lhs_type, 'ptr_eq_lhs')
		t.make_deref(ptr, lhs_clean_id)
	} else {
		t.stable_transformed_expr_for_reuse(t.transform_expr(lhs_id), lhs_type, 'eq_lhs')
	}
	rhs := if rhs_is_ptr {
		ptr = t.struct_eq_pointer_operand(t.transform_expr(rhs_id), rhs_type, 'ptr_eq_rhs')
		t.make_deref(ptr, rhs_clean_id)
	} else {
		// Evaluate both operands even if the pointer is nil.
		t.stable_transformed_expr_for_reuse(t.transform_expr(rhs_id), rhs_type, 'eq_rhs')
	}
	result_name := t.new_temp('ptr_eq')
	t.pending_stmts << t.make_decl_assign_typed(result_name, t.make_bool_literal(false), flat.source_type_bool)
	not_nil := t.make_infix(.ne, t.cast_to(flat.source_type_voidptr, ptr), t.a.add(.nil_literal))
	return t.guarded_struct_eq(node, lhs, rhs, result_name, not_nil, pending_base)
}

fn (t &Transformer) infix_operand_requests_pointer_identity(id NodeId) bool {
	if !t.valid_node_id(id) { return false }
	node := t.a.node(id)
	if node.kind == .ident { return t.var_is_ref_param(node.value) }
	if node.kind == .paren && node.children_count == 1 {
		child_id := t.source_expr_child(id, node, 0) or { return false }
		return t.infix_operand_requests_pointer_identity(child_id)
	}
	if node.kind != .prefix || node.op != .amp || node.children_count != 1 { return false }
	child_id := t.source_expr_child(id, node, 0) or { return false }
	return t.source_expr_is_plain_lvalue(child_id)
}

fn (t &Transformer) source_expr_is_plain_lvalue(id NodeId) bool {
	if !t.valid_node_id(id) { return false }
	node := t.a.node(id)
	if node.kind == .ident { return node.value.len > 0 }
	if node.kind == .prefix {
		if node.op != .mul || node.children_count != 1 { return false }
		child_id := t.source_expr_child(id, node, 0) or { return false }
		return t.source_expr_is_plain_lvalue(child_id)
	}
	if node.kind !in [.selector, .index, .paren] || node.children_count == 0 { return false }
	if node.kind == .index && node.value == 'range' { return false }
	child_id := t.source_expr_child(id, node, 0) or { return false }
	return t.source_expr_is_plain_lvalue(child_id)
}

fn (t &Transformer) source_expr_child(id NodeId, node &Node, child_idx int) ?NodeId {
	if child_idx < 0 || child_idx >= node.children_count { return none }
	child_id := t.child(node, child_idx)
	if child_id >= 0 { return child_id }
	// In-place transform passes can consume a source child slot. Source nodes are
	// built post-order, so recover the requested direct child from the immutable
	// source-parent index. Walking backwards visits direct children right-to-left.
	target_from_right := node.children_count - 1 - child_idx
	mut direct_child_from_right := 0
	for source_child := int(id) - 1; source_child >= 0; source_child-- {
		if t.source_parent_id(source_child) != int(id) { continue }
		if direct_child_from_right == target_from_right { return NodeId(source_child) }
		direct_child_from_right++
	}
	return none
}

// struct_eq_pointer_operand keeps a pointer operand that is cheap to evaluate again
// and stores any other one (an array element, a call result) in a pointer temp, so a
// comparison through it neither repeats the access nor copies the pointee.
fn (mut t Transformer) struct_eq_pointer_operand(expr NodeId, typ_id u32, prefix string) NodeId {
	if t.is_cheap_pointer_operand(expr) { return expr }
	tmp_name := t.new_temp(prefix)
	t.pending_stmts << t.make_decl_assign_typed(tmp_name, expr, typ_id)
	return t.make_ident(tmp_name)
}

// is_cheap_pointer_operand reports whether a pointer expression only reads locals and
// fields, so evaluating it again neither calls a function nor indexes a container.
fn (t &Transformer) is_cheap_pointer_operand(id NodeId) bool {
	if id < 0 { return true }
	node := t.node_value(id)
	return match node.kind {
		.ident, .nil_literal {
			true
		}
		.selector, .cast_expr {
			node.children_count > 0 && t.is_cheap_pointer_operand(t.a.children[node.children_start])
		}
		else {
			false
		}
	}
}

fn (mut t Transformer) transform_struct_pointer_eq(node Node, lhs_id NodeId, rhs_id NodeId, lhs_type_id u32, rhs_type_id u32, lhs_clean u32, rhs_clean u32) ?NodeId {
	pending_base := t.pending_stmts.len
	lhs_ptr := t.struct_eq_pointer_operand(t.transform_pointer_comparison_operand(lhs_id), lhs_type_id, 'ptr_eq_lhs')
	rhs_ptr := t.struct_eq_pointer_operand(t.transform_pointer_comparison_operand(rhs_id), rhs_type_id, 'ptr_eq_rhs')
	result_name := t.new_temp('ptr_eq')
	// Compare addresses through voidptr casts so a later transform pass does not
	// auto-dereference a mutable pointer-value local in the synthesized identity checks.
	lhs_addr := t.cast_to(flat.source_type_voidptr, lhs_ptr)
	rhs_addr := t.cast_to(flat.source_type_voidptr, rhs_ptr)
	same_ptr := t.make_infix(.eq, lhs_addr, rhs_addr)
	t.pending_stmts << t.make_decl_assign_typed(result_name, same_ptr, flat.source_type_bool)
	lhs_not_nil := t.make_infix(.ne, lhs_addr, t.a.add(.nil_literal))
	rhs_not_nil := t.make_infix(.ne, rhs_addr, t.a.add(.nil_literal))
	both_not_nil := t.make_infix(.logical_and, lhs_not_nil, rhs_not_nil)
	not_same_ptr := t.make_prefix(.not, t.make_ident(result_name))
	compare_values := t.make_infix(.logical_and, not_same_ptr, both_not_nil)
	lhs_value := t.make_prefix(.mul, lhs_ptr)
	rhs_value := t.make_prefix(.mul, rhs_ptr)
	t.annotate(lhs_value, lhs_clean)
	t.annotate(rhs_value, rhs_clean)
	return t.guarded_struct_eq(node, lhs_value, rhs_value, result_name, compare_values, pending_base)
}

fn (mut t Transformer) guarded_struct_eq(node Node, lhs_value NodeId, rhs_value NodeId, result_name string, compare_values NodeId, pending_base int) ?NodeId {
	pending_start := t.pending_stmts.len
	eq_node := Node{
		kind: .infix
		op:   .eq
		typ:  flat.source_type_bool
		pos:  node.pos
	}
	// Compare the pointees in place. Copying them into temps read every field, even
	// those after the first difference, and raced with writers of a sibling that
	// guards its fields with a mutex (`list[i] == target`).
	old_reuse_deref_operands := t.reuse_deref_operands
	t.reuse_deref_operands = true
	value_eq := t.transform_transformed_struct_eq(eq_node, lhs_value, rhs_value) or {
		t.reuse_deref_operands = old_reuse_deref_operands
		t.pending_stmts = t.pending_stmts[..pending_base].clone()
		return none
	}
	t.reuse_deref_operands = old_reuse_deref_operands
	mut body_stmts := t.take_pending_since(pending_start)
	body_stmts << t.make_named_assign(result_name, value_eq)
	// The comparison block is synthetic: the checker never recorded a scope for
	// it, so cgen must not consume a scope-drop slot here.
	t.pending_stmts << t.make_if(compare_values, t.make_block_skip_scope_drops(body_stmts), t.make_empty())
	result := t.make_ident(result_name)
	t.annotate(result, flat.source_type_bool)
	if node.op == .ne {
		not_result := t.make_prefix(.not, result)
		t.annotate(not_result, flat.source_type_bool)
		return not_result
	}
	return result
}

fn (mut t Transformer) transform_transformed_struct_eq(node Node, lhs NodeId, rhs NodeId) ?NodeId {
	if node.op in [.eq, .ne] && (t.infix_operand_is_pointer(lhs) || t.infix_operand_is_pointer(rhs)) {
		return none
	}
	mut lhs_type := t.node_type(lhs)
	if is_pointer_type(lhs_type) {
		lhs_type = raw_base(lhs_type)
	}
	mut rhs_type := t.node_type(rhs)
	if is_pointer_type(rhs_type) {
		rhs_type = raw_base(rhs_type)
	}
	lhs_struct_type := t.struct_lookup_name(lhs_type)
	rhs_struct_type := t.struct_lookup_name(rhs_type)
	if lhs_struct_type == 0 || rhs_struct_type == 0 { return none }
	if lhs_struct_type != rhs_struct_type
		&& unqualified_type(lhs_struct_type) != unqualified_type(rhs_struct_type) {
		return none
	}
	if call_info := t.struct_operator_call_info(lhs_struct_type, node.op) {
		if t.is_disabled_fn_name(call_info.name) {
			ret_type_id := t.struct_operator_return_type(call_info.name)

			if !is_nonvoid_type(ret_type_id) {
				return t.make_empty()
			}
			return t.zero_value_for_type(ret_type_id)
		}
		call_lhs := t.stable_transformed_expr_for_reuse(lhs, lhs_type, 'op_lhs')
		call_rhs := t.stable_transformed_expr_for_reuse(rhs, rhs_type, 'op_rhs')
		args := if call_info.reverse {
			[call_rhs, call_lhs]
		} else {
			[call_lhs, call_rhs]
		}
		t.mark_struct_operator_used_name(call_info.name)
		ret_type := t.infix_struct_operator_result_type(node, lhs_struct_type)
		call := t.make_call_typed(call_info.name, args, (if ret_type != 0 {
			ret_type
		} else {
			node.typ
		}))
		if call_info.negate { return t.make_prefix(.not, call) }
		return call
	}
	if node.op != .eq && node.op != .ne { return none }
	if eq_fn := t.struct_operator_fn_name(lhs_struct_type, '==') {
		if t.is_disabled_fn_name(eq_fn) { return t.make_bool_literal(node.op == .ne) }
		call_lhs := t.stable_transformed_expr_for_reuse(lhs, lhs_type, 'eq_lhs')
		call_rhs := t.stable_transformed_expr_for_reuse(rhs, rhs_type, 'eq_rhs')
		t.mark_struct_operator_used_name(eq_fn)
		eq_call := t.make_call_typed(eq_fn, [call_lhs, call_rhs], flat.source_type_bool)
		if node.op == .ne { return t.make_prefix(.not, eq_call) }
		return eq_call
	}
	cmp_lhs := t.stable_transformed_expr_for_reuse(lhs, lhs_type, 'eq_lhs')
	cmp_rhs := t.stable_transformed_expr_for_reuse(rhs, rhs_type, 'eq_rhs')
	if field_eq := t.make_struct_value_eq_expr(cmp_lhs, cmp_rhs, lhs_struct_type, []EqualityTypeVisit{}) {
		if node.op == .ne { return t.make_prefix(.not, field_eq) }
		return field_eq
	}
	cmp := t.make_call_typed('C.memcmp', [t.make_prefix(.amp, cmp_lhs), t.make_prefix(.amp, cmp_rhs),
		t.make_sizeof_type(lhs_struct_type)], flat.source_type_int)
	return t.make_infix(node.op, cmp, t.make_int_literal(0))
}

fn (t &Transformer) infix_operand_is_pointer(id NodeId) bool {
	return t.infix_operand_pointer_type(id) != none
}

fn (t &Transformer) infix_operand_is_language_pointer(id NodeId) bool {
	return t.valid_node_id(id) && !t.infix_pointer_has_value_semantics(id) && t.infix_operand_is_pointer(id)
}

fn (t &Transformer) infix_pointer_has_value_semantics(id NodeId) bool {
	node := t.a.node(id)
	if node.kind == .ident && t.pointer_value_rvalues[node.value] {
		// Some value locals use pointer storage (mutable captures, `for mut` bindings,
		// and heap-promoted locals). Remove that storage indirection, but retain a
		// real pointer layer from the language type (`for mut p in []&T` is stored
		// as `&&T`, while `p` still has the value type `&T`).
		storage_type := t.comptime_normalize_type_alias_chain(t.var_type(node.value))
		return !has_shape(storage_type, .pointer_chain)
	}
	return false
}

fn (t &Transformer) infix_operand_pointer_type(id NodeId) ?u32 {
	if id < 0 { return none }
	node := t.node_value(id)
	if node.kind == .nil_literal { return source_type_id('&void') }
	if node.kind == .ident && (t.smartcast_stack.len == 0 || !t.has_smartcast(t.expr_key(id))) {
		normalized_var := t.comptime_normalize_type_alias_chain(t.var_type(node.value))
		if is_pointer_type(normalized_var) {
			return normalized_var
		}
	}
	if node.typ != 0 {
		normalized_node := t.comptime_normalize_type_alias_chain(node.typ)
		if is_pointer_type(normalized_node) { return normalized_node }
	}
	if !isnil(t.tc) {
		if typ := t.tc.expr_type(id) {
			unaliased := types.unalias_type(typ)
			if unaliased is types.Pointer { return unaliased.source_type_id() }
		}
		resolved := types.unalias_type(t.tc.resolve_type(id))
		if resolved is types.Pointer { return resolved.source_type_id() }
		// A postfix option unwrap (`value?`) is represented as an `or_expr`. Its
		// result metadata can lose the pointer wrapper after generic specialization,
		// while the source still retains the precise `?&T` type.
		if node.kind == .or_expr && node.children_count > 0 {
			source := types.unalias_type(t.tc.expr_type(t.first_child(node)) or {
				t.tc.resolve_type(t.first_child(node))
			})
			if source is types.OptionType {
				unaliased_base := types.unalias_type(source.base_type)
				if unaliased_base is types.Pointer { return unaliased_base.source_type_id() }
			}
			if source is types.ResultType {
				unaliased_base := types.unalias_type(source.base_type)
				if unaliased_base is types.Pointer { return unaliased_base.source_type_id() }
			}
		}
	}
	return none
}

fn (t &Transformer) checker_node_type(id NodeId) u32 {
	if isnil(t.tc) || id < 0 { return 0 }
	name_id := t.raw_checker_node_type(id)

	if !is_nonvoid_type(name_id) { return 0 }
	return t.normalize_type_alias(name_id)
}

// smartcast_node_type is the type `id` was narrowed to by an enclosing `is` check,
// or '' when it is not smartcast.
fn (t &Transformer) smartcast_node_type(id NodeId) u32 {
	if isnil(t.tc) || id < 0 { return 0 }
	name := t.tc.smartcast_type_name(id)
	if !is_nonvoid_type(name) { return 0 }
	return name
}

fn (t &Transformer) raw_checker_node_type(id NodeId) u32 {
	if isnil(t.tc) || id < 0 { return 0 }
	mut name_id := u32(0)
	if typ := t.tc.expr_type_reference(id) {
		name_id = t.tc.type_name(typ)
	} else {
		typ := t.tc.resolve_type(id)
		name_id = t.tc.type_name(typ)
	}

	if !is_nonvoid_type(name_id) { return 0 }
	return name_id
}

fn (t &Transformer) raw_alias_type_for_expr(id NodeId) u32 {
	node := t.checked_node(id) or { return 0 }
	if node.kind == .call {
		// A collection method call can retain its receiver alias in the parser's
		// node annotation (`DottedKey.last()` annotated as `DottedKey`) even though
		// the checker resolved its result to the element type (`string`). Do not let
		// that stale annotation make an enclosing literal an array of the alias.
		raw_type := t.raw_checker_node_type(id)

		if raw_type == 0 { return 0 }
		clean_type := t.trim_pointer_type(raw_type)

		if t.is_type_alias_name(clean_type) { return raw_type }
		return 0
	}
	if node.kind == .prefix && node.op == .amp && node.children_count == 1 {
		if raw_child_type := t.raw_var_type_for_expr(t.first_child(node)) {
			clean_child_type := t.trim_pointer_type(raw_child_type)

			if t.is_type_alias_name(clean_child_type)
				|| (t.is_optional_type_name(clean_child_type)
					&& t.is_type_alias_name(t.optional_base_type(clean_child_type))) {
				return pointer_to(raw_child_type)
			}
		}
	}
	if raw_var_type := t.raw_var_type_for_expr(id) {
		clean_var_type := t.trim_pointer_type(raw_var_type)

		if t.is_type_alias_name(clean_var_type) { return raw_var_type }
	}
	raw_type_id := t.raw_checker_node_type(id)
	raw_type_shape := source_type_shape(raw_type_id)
	if raw_type_id == 0 { return 0 }
	is_ptr := raw_type_shape.has(.pointer)
	clean_id := t.trim_pointer_type(raw_type_id)

	if t.is_type_alias_name(clean_id) { return raw_type_id }
	if node.kind == .infix && node.children_count > 0 {
		if lhs_type := t.raw_var_type_for_expr(t.first_child(node)) {
			clean_lhs_type := t.trim_pointer_type(lhs_type)

			if t.is_type_alias_name(clean_lhs_type)
				&& t.normalize_type_alias(clean_lhs_type) == t.normalize_type_alias(clean_id) {
				return lhs_type
			}
		}
	}
	if is_ptr { return 0 }
	return 0
}

fn (t &Transformer) is_type_alias_name(type_id u32) bool {
	if isnil(t.tc) || type_id == 0 { return false }
	if !isnil(t.type_alias_name_cache) {
		mut cache := t.type_alias_name_cache
		if !same_transform_text(cache.module, t.cur_module) {
			cache.module = t.cur_module
			cache.entries.clear()
			cache.last_name = 0
			cache.last_value = 0
		}
		cached := cache.get(type_id)
		if cached != 0 { return cached > 0 }
		result := t.is_type_alias_name_uncached(type_id)
		cache.put(type_id, if result { i8(1) } else { i8(-1) })
		return result
	}
	return t.is_type_alias_name_uncached(type_id)
}

fn (t &Transformer) is_type_alias_name_uncached(name_id u32) bool {
	if t.tc.type_aliases.contains(name_id) { return true }
	syntax := source_type_syntax(name_id)
	if syntax.generic_app_valid() && syntax.generic_app_base() != name_id {
		return t.is_type_alias_name_uncached(syntax.generic_app_base())
	}
	has_dot := is_dotted_type(name_id)
	if !has_dot && qualifies_names(t.cur_module) {
		return type_in_module(t.cur_module, name_id) in t.tc.type_aliases.ids
	}
	if !has_dot {
		for alias_source_id, _ in t.tc.type_aliases.ids {
			if unqualified_type(alias_source_id) == name_id { return true }
		}
	}
	return false
}

// Keep pointer-backed operands on the underlying
// equality lowering. Check both type views used by struct operator dispatch,
// following alias chains so an alias of a pointer cannot evade its exclusions.
fn (t &Transformer) alias_eq_operator_handles_infix(lhs_id NodeId, rhs_id NodeId, op Op) bool {
	if _ := t.operator_alias_type_for_operand(lhs_id, op) {
		for operand_id in [lhs_id, rhs_id]! {
			if operand_id < 0 || t.infix_operand_is_pointer(operand_id)
				|| is_pointer_type(t.normalize_type_alias_chain(t.node_type(operand_id)))
				|| is_pointer_type(t.normalize_type_alias_chain(t.checker_node_type(operand_id))) {
				return false
			}
			operand := t.node_value(operand_id)
			if operand.kind == .ident && t.mut_param_values[operand.value] { return false }
			if sc := t.find_smartcast_for_expr(operand_id) {
				if is_pointer_type(t.normalize_type_alias_chain(t.smartcast_target_type(sc))) {
					return false
				}
			}
		}
		return true
	}
	return false
}

fn (t &Transformer) operator_alias_type_for_operand(id NodeId, op Op) ?u32 {
	if id < 0 { return none }
	node := t.node_value(id)
	if is_index(node) {
		if raw_base_id := t.raw_var_type_for_expr(t.first_child(node)) {
			mut elem := source_type_syntax(raw_base_id).trimmed()
			mut is_pointer_element := false
			if has_shape(elem, .mutable_type) {
				elem = source_type_syntax(raw_base(elem)).trimmed()
			}
			if is_pointer_type(elem) {
				elem = source_type_syntax(raw_base(elem)).trimmed()
				is_pointer_element = true
			}
			shape := source_type_shape(elem)
			if shape.has(.array_type) {
				elem = source_type_syntax(raw_base(elem)).trimmed()
			} else if shape.has(.map_type) || shape.has(.leading_bracket) {
				syntax := source_type_syntax(elem)
				if syntax.first_bracket_closed() {
					elem = source_type_syntax(syntax.first_bracket_base()).trimmed()
				}
			} else if !is_pointer_element {
				return none
			}
			clean_id := t.trim_pointer_type(elem)
			for candidate in [clean_id, t.normalize_type_alias(clean_id)]! {
				if candidate != 0 && t.is_type_alias_name(candidate) {
					if _ := t.struct_operator_call_info(candidate, op) { return candidate }
				}
			}
			return none
		}
	}
	mut candidates := [3]u32{}
	mut candidate_count := 0
	raw_type := t.raw_checker_node_type(id)
	if raw_type != 0 {
		candidates[candidate_count] = raw_type
		candidate_count++
	}
	if node.typ != 0 {
		candidates[candidate_count] = node.typ
		candidate_count++
	}
	if node.kind == .cast_expr {
		operand_type := node.source_value_id()
		if operand_type != 0 {
			candidates[candidate_count] = operand_type
			candidate_count++
		}
	}
	for i in 0 .. candidate_count {
		clean_type := t.trim_pointer_type(candidates[i])

		if clean_type == 0 || !t.is_type_alias_name(clean_type) { continue }
		if _ := t.struct_operator_call_info(clean_type, op) { return clean_type }
	}
	return none
}

// StructOperatorCallInfo stores struct operator call info metadata used by transform.
struct StructOperatorCallInfo {
	name    string
	reverse bool
	negate  bool
}

// struct_operator_call_info supports struct operator call info handling for Transformer.
fn (t &Transformer) struct_operator_call_info(struct_type_id u32, op Op) ?StructOperatorCallInfo {
	if op_name := struct_operator_symbol(op) {
		if method_name := t.struct_operator_fn_name(struct_type_id, op_name) {
			return StructOperatorCallInfo{
				name: method_name
			}
		}
	}
	match op {
		.gt {
			if method_name := t.struct_operator_fn_name(struct_type_id, '<') {
				return StructOperatorCallInfo{
					name:    method_name
					reverse: true
				}
			}
		}
		.ge {
			if method_name := t.struct_operator_fn_name(struct_type_id, '<') {
				return StructOperatorCallInfo{
					name:   method_name
					negate: true
				}
			}
		}
		.le {
			if method_name := t.struct_operator_fn_name(struct_type_id, '<') {
				return StructOperatorCallInfo{
					name:    method_name
					reverse: true
					negate:  true
				}
			}
		}
		.ne {
			if method_name := t.struct_operator_fn_name(struct_type_id, '==') {
				return StructOperatorCallInfo{
					name:   method_name
					negate: true
				}
			}
		}
		else {}
	}

	return none
}

// struct_operator_symbol supports struct operator symbol handling for transform.
fn struct_operator_symbol(op Op) ?string {
	match op {
		.plus {
			return '+'
		}
		.minus {
			return '-'
		}
		.mul {
			return '*'
		}
		.power {
			return '**'
		}
		.div {
			return '/'
		}
		.mod {
			return '%'
		}
		.eq {
			return '=='
		}
		.ne {
			return '!='
		}
		.lt {
			return '<'
		}
		.gt {
			return '>'
		}
		.le {
			return '<='
		}
		.ge {
			return '>='
		}
		else {}
	}

	return none
}

// struct_operator_fn_name supports struct operator fn name handling for Transformer.
fn (t &Transformer) struct_operator_fn_name(struct_type_id u32, op_name string) ?string {
	if !isnil(t.tc) {
		if info := t.tc.c_struct_operator_call_info(t.tc.parse_type(struct_type_id), op_name, t.cur_file, t.cur_module) {
			if t.is_known_fn_name(info.name) { return info.name }
		}
	}
	for receiver in t.operator_receiver_candidates(struct_type_id) {
		// In a generic function of a module, a bare name can be a struct of the program. The
		// operator of a struct of the module that has the same name is not for it.
		if receiver != struct_type_id && t.bare_name_is_struct_of_main(struct_type_id) { break }
		method_name := '${flat.source_type_name(receiver)}.${op_name}'
		if t.is_known_fn_name(method_name) { return method_name }
		if name := t.generic_struct_operator_fn_name(receiver, op_name) { return name }
	}
	return none
}

fn (t &Transformer) bare_name_is_struct_of_main(name_id u32) bool {
	info := t.structs[name_id] or { return false }
	return info.module in ['', 'main'] && !t.is_type_alias_name(name_id)
}

fn (t &Transformer) operator_receiver_candidates(struct_type_id u32) []u32 {
	mut candidates := []u32{cap: 2}
	if struct_type_id == 0 { return candidates }
	candidates << struct_type_id
	if !is_dotted_type(struct_type_id) && t.cur_module.len > 0 && t.cur_module !in [
		'main',
		'builtin',
	] {
		candidates << type_in_module(t.cur_module, struct_type_id)
	}
	return candidates
}

// generic_struct_instance_name returns the resolved generic-struct instance type
// for `type_name` (its base is a known generic struct), else ''. A type alias to a
// generic instance (`SimdFloat4` -> `vec.Vec4[f32]`) is normalized first, so an
// operand typed by its alias still lowers to the monomorphized operator.
fn (t &Transformer) generic_struct_instance_name(type_name_id u32) u32 {
	if isnil(t.tc) { return 0 }
	normalized := t.normalize_type_alias(type_name_id)
	syntax := source_type_syntax(normalized)
	if !syntax.generic_app_valid() { return 0 }
	base := syntax.generic_app_base()
	if _ := t.generic_struct_params_for_base_id(base) {
		// Qualify imported bases so operator lowering uses the materialized struct.
		resolved := t.struct_lookup_name(base)
		if resolved != 0 && resolved != base {
			return flat.source_type_composition_two(.concat, resolved, syntax.generic_app_legacy_suffix())
		}
		return normalized
	}
	return 0
}

// generic_struct_operator_fn_name handles operator overloads on a generic-struct
// instance (e.g. `Vec4[f32] + Vec4[f32]`). The operator is declared on the generic
// form (`Vec4[T].+`) and specialized by the monomorphizer. Keep the operator
// spelling in the lowered call so signature lookup can distinguish `.+` from an
// ordinary `.plus` method with the same C spelling.
fn (t &Transformer) generic_struct_operator_fn_name(struct_type_id u32, op_name string) ?string {
	if isnil(t.tc) { return none }
	syntax := source_type_syntax(struct_type_id)
	if !syntax.generic_app_valid() { return none }
	base := syntax.generic_app_base()
	for candidate in [base, unqualified_type(base)] {
		params := t.generic_struct_params_for_base_id(candidate) or { continue }
		if params.len == 0 { continue }
		generic_key := '${flat.source_type_name(candidate)}[${params.join(', ')}].${op_name}'
		if generic_key in t.tc.fn_ret_types || generic_key in t.tc.fn_param_types {
			receiver := if flat.source_type_query(struct_type_id).has(.main_prefix) {
				syntax.main_base()
			} else {
				struct_type_id
			}
			return '${flat.source_type_name(receiver)}.${op_name}'
		}
	}
	return none
}

fn (t &Transformer) generic_struct_params_for_base(base string) ?[]string {
	return t.generic_struct_params_for_base_id(source_type_id(base))
}

fn (t &Transformer) generic_struct_params_for_base_id(base u32) ?[]string {
	if isnil(t.tc) || base == 0 { return none }
	if params := t.tc.struct_generic_params[base] { return types.generic_param_texts(params) }
	short := unqualified_type(base)
	if params := t.tc.struct_generic_params[short] { return types.generic_param_texts(params) }
	if !is_dotted_type(base) && t.cur_module.len > 0 && t.cur_module !in [
		'main',
		'builtin',
	] {
		if params := t.tc.struct_generic_params[type_in_module(t.cur_module, base)] {
			return types.generic_param_texts(params)
		}
	}
	mut found := []u32{}
	for name_source_id, params in t.tc.struct_generic_params {
		if unqualified_type(name_source_id) != short { continue }
		if found.len > 0 && found != params { return none }
		found = params.clone()
	}
	if found.len > 0 { return types.generic_param_texts(found) }
	return none
}

// has_struct_operator_fn reports whether has struct operator fn applies in transform.
fn (t &Transformer) has_struct_operator_fn(struct_type_id u32, op_name string) bool {
	if _ := t.struct_operator_fn_name(struct_type_id, op_name) { return true }
	return false
}

// struct_operator_return_type supports struct operator return type handling for Transformer.
fn (t &Transformer) struct_operator_return_type(fn_name string) u32 {
	mut ret_type := u32(0)
	if ret_id := t.fn_ret_types.type_id(fn_name) {
		ret_type = ret_id
	} else if !isnil(t.tc) {
		if ret := t.tc.fn_ret_types[fn_name] { ret_type = ret.source_type_id() }
	}
	if ret_type == 0 && fn_name.contains('.') {
		receiver := fn_name.all_before_last('.')
		op_name := fn_name.all_after_last('.')
		if _ := struct_operator_name_to_op(op_name) {
			if ret_id := t.generic_struct_operator_return_type_by_name(source_type_id(receiver), op_name) {
				ret_type = ret_id
			}
		}
	}
	if ret_type == 0 { return 0 }
	return t.normalize_type_alias(t.lock_colliding_main_generic_type_text(ret_type, t.cur_module))
}

// infix_struct_operator_result_type
// supports helper handling in transform.
fn (t &Transformer) infix_struct_operator_result_type(node Node, lhs_type_in_id u32) u32 {
	if node.children_count < 2 { return 0 }
	// `lhs_type_in_id` is the already-resolved source spelling of the left operand.
	// Reuse it so operator-overload checks do not resolve the operand again.
	lhs_type := if is_pointer_type(lhs_type_in_id) {
		raw_base(lhs_type_in_id)
	} else {
		lhs_type_in_id
	}
	struct_type := t.struct_lookup_name(lhs_type)
	if struct_type == 0 {
		// Generic-struct instance (`Vec4[f32]`): the specialized operator method is
		// not registered until monomorphization, so derive the result from the
		// generic operator's (substituted) return type.
		instance := t.generic_struct_instance_name(lhs_type)
		return t.generic_struct_operator_return_type(instance, node.op) or { u32(0) }
	}
	if call_info := t.struct_operator_call_info(struct_type, node.op) {
		return t.struct_operator_return_type(call_info.name)
	}
	return 0
}

// generic_struct_operator_return_type returns the result type of an operator on a
// generic-struct instance (`Vec4[f32]`), derived from the generic operator's
// declared return type (`Vec4[T].- -> Vec4[T]`) with the instance's type arguments
// substituted (`-> Vec4[f32]`), qualified with the struct's module so the outer
// expression resolves to the monomorphized operator.
fn (t &Transformer) generic_struct_operator_return_type(struct_type_id u32, op Op) ?u32 {
	if struct_type_id == u32(0) || isnil(t.tc) { return none }
	op_name := struct_operator_symbol(op) or { return none }
	return t.generic_struct_operator_return_type_by_name(struct_type_id, op_name)
}

fn (t &Transformer) generic_struct_operator_return_type_by_name(struct_type_id u32, op_name string) ?u32 {
	if struct_type_id == 0 || isnil(t.tc) { return none }
	syntax := source_type_syntax(struct_type_id)
	if !syntax.generic_app_valid() { return none }
	base := syntax.generic_app_base()
	params := t.generic_struct_params_for_base_id(base) or { return none }
	generic_key := '${flat.source_type_name(base)}[${params.join(', ')}].${op_name}'
	mut ret := u32(0)
	if r := t.fn_ret_types.type_id(generic_key) {
		ret = r
	} else if r := t.tc.fn_ret_types[generic_key] {
		ret = r.source_type_id()
	} else {
		return none
	}
	substituted := substitute_generic_type_text_with_params(ret, syntax.generic_app_args(), params)
	return_syntax := source_type_syntax(substituted)
	rbase := return_syntax.generic_app_base()
	base_syntax := source_type_syntax(base)
	if return_syntax.generic_app_valid() && is_dotted_type(base)
		&& !is_dotted_type(rbase) && rbase == base_syntax.unqualified() {
		return qualified_type(base_syntax.qualifier(), substituted)
	}
	return substituted
}

fn struct_operator_name_to_op(op_name string) ?Op {
	match op_name {
		'+' {
			return .plus
		}
		'-' {
			return .minus
		}
		'*' {
			return .mul
		}
		'/' {
			return .div
		}
		'%' {
			return .mod
		}
		'==' {
			return .eq
		}
		'!=' {
			return .ne
		}
		'<' {
			return .lt
		}
		'>' {
			return .gt
		}
		'<=' {
			return .le
		}
		'>=' {
			return .ge
		}
		else {}
	}

	return none
}

// transform_infix_sum_ops transforms transform infix sum ops data for transform.
fn (mut t Transformer) transform_infix_sum_ops(_id NodeId, node Node) ?NodeId {
	if node.op !in [.eq, .ne] || node.children_count < 2 { return none }
	lhs_id := t.a.children[node.children_start]
	rhs_id := t.a.children[node.children_start + 1]
	mut lhs_type := t.node_type(lhs_id)
	mut rhs_type := t.node_type(rhs_id)
	lhs_is_ptr := is_pointer_type(lhs_type)
	rhs_is_ptr := is_pointer_type(rhs_type)
	if lhs_is_ptr {
		lhs_type = raw_base(lhs_type)
	}
	if rhs_is_ptr {
		rhs_type = raw_base(rhs_type)
	}
	lhs_type = t.normalize_type_alias(lhs_type)
	rhs_type = t.normalize_type_alias(rhs_type)
	if !t.is_sum_type_name(lhs_type) && t.generic_arg_is_unresolved(lhs_type) {
		lhs_original := t.normalize_type_alias(t.trim_pointer_type(t.original_expr_type(lhs_id)))
		if t.is_sum_type_name(lhs_original) {
			lhs_type = lhs_original
		}
	}
	if !t.is_sum_type_name(rhs_type) && t.generic_arg_is_unresolved(rhs_type) {
		rhs_original := t.normalize_type_alias(t.trim_pointer_type(t.original_expr_type(rhs_id)))
		if t.is_sum_type_name(rhs_original) {
			rhs_type = rhs_original
		}
	}
	// A specialized generic call can retain its open `T` return type on the
	// call node, even though the surrounding comparison has already resolved
	// the other operand to the concrete sum type.  The checker has validated
	// the comparison, so one concrete sum operand is enough to provide the
	// lowering type for both sides.
	lhs_is_sum := t.is_sum_type_name(lhs_type)
	rhs_is_sum := t.is_sum_type_name(rhs_type)
	if !lhs_is_sum && !rhs_is_sum { return none }
	if lhs_is_sum != rhs_is_sum {
		unresolved_type := (if lhs_is_sum {
			rhs_type
		} else {
			lhs_type
		})
		sum_type := (if lhs_is_sum {
			lhs_type
		} else {
			rhs_type
		})
		if !t.generic_arg_is_unresolved(unresolved_type)
			&& !t.sum_target_accepts_variant_type(sum_type, unresolved_type) {
			return none
		}
	}
	sum_type_id := t.sum_eq_type_for_operands(lhs_type, rhs_type)

	if sum_type_id == 0 { return none }
	if t.alias_eq_operator_handles_infix(lhs_id, rhs_id, node.op) {
		if result := t.transform_infix_struct_ops_with_order(_id, node, true) { return result }
	}
	mut lhs := t.stable_expr_for_reuse(lhs_id)
	mut rhs := t.stable_expr_for_reuse(rhs_id)
	if lhs_is_ptr {
		lhs = t.make_prefix(.mul, lhs)
		t.annotate(lhs, lhs_type)
	}
	if rhs_is_ptr {
		rhs = t.make_prefix(.mul, rhs)
		t.annotate(rhs, rhs_type)
	}
	eq := t.make_sum_semantic_eq_expr(lhs, rhs, sum_type_id, []EqualityTypeVisit{})
	if node.op == .ne { return t.make_prefix(.not, t.make_paren(eq)) }
	return eq
}

fn (t &Transformer) sum_eq_type_for_operands(lhs_type_id u32, rhs_type_id u32) u32 {
	for candidate in [lhs_type_id, rhs_type_id] {
		if has_shape(candidate, .bracketed) {
			if variants_source_ids := t.sum_eq_variants(candidate) {
				if variants_source_ids.len > 0 { return candidate }
			}
		}
	}
	for candidate in [lhs_type_id, rhs_type_id] {
		if t.is_sum_type_name(candidate) { return t.resolve_sum_name(candidate) }
	}
	return 0
}

// expr_is_bare_nil reports whether an expression yields literally `nil`, seeing through
// the wrappers it is usually written behind. `nil` is only reachable in unsafe code,
// so `x == unsafe { nil }` is the normal spelling and the comparison has to recognise
// the block as the nil it yields. Unlike `expr_is_nil_like` this does not accept `0`,
// which for an option would turn `?int == 0` into a `none` test.
//
// A block is accepted on the strength of its last statement alone, so it may carry others
// before it. The lowering discards the operand entirely, so a caller that acts on this has
// to run `lower_discarded_nil_operand_effects` over the same node to keep them.
fn (t &Transformer) expr_is_bare_nil(id NodeId) bool {
	node := t.checked_node(id) or { return false }
	if node.kind == .nil_literal { return true }
	if is_expr_wrapper(node) {
		return t.expr_is_bare_nil(t.first_child(node))
	}
	return node.kind == .block && node.children_count > 0 && t.expr_is_bare_nil(t.last_child(node))
}

// transform_infix_optional_none_ops supports transform_infix_optional_none_ops handling.
fn (mut t Transformer) transform_infix_optional_none_ops(_id NodeId, node Node) ?NodeId {
	if node.op !in [.eq, .ne] || node.children_count < 2 { return none }
	lhs_id := t.a.children[node.children_start]
	rhs_id := t.a.children[node.children_start + 1]
	lhs := t.node_value(lhs_id)
	rhs := t.node_value(rhs_id)
	mut opt_id := flat.empty_node
	// the operand that yielded the `nil`, when the comparison was written that way
	mut nil_id := flat.empty_node
	if lhs.kind == .none_expr {
		opt_id = rhs_id
	} else if rhs.kind == .none_expr {
		opt_id = lhs_id
	} else if t.expr_is_bare_nil(lhs_id) && t.is_optional_type_name(t.node_type(rhs_id)) {
		// `nil == x` on a `?&T` behaves like `none == x`
		opt_id = rhs_id
		nil_id = lhs_id
	} else if t.expr_is_bare_nil(rhs_id) && t.is_optional_type_name(t.node_type(lhs_id)) {
		opt_id = lhs_id
		nil_id = rhs_id
	} else {
		mut lhs_type := t.raw_expr_type_without_smartcast(lhs_id)
		mut rhs_type := t.raw_expr_type_without_smartcast(rhs_id)
		if !t.is_optional_type_name(lhs_type) {
			lhs_type = t.node_type(lhs_id)
		}
		if !t.is_optional_type_name(rhs_type) {
			rhs_type = t.node_type(rhs_id)
		}
		if !t.is_optional_type_name(lhs_type) || !t.is_optional_type_name(rhs_type) { return none }
		// This operation compares the __Vo_T wrappers themselves. A payload
		// smartcast left by an earlier assignment must not leak into this comparison
		// or into a following wrapper comparison in the same logical condition.
		t.invalidate_smartcast_for_lvalue(lhs_id)
		t.invalidate_smartcast_for_lvalue(rhs_id)
		lhs_value := t.stable_optional_wrapper_expr_for_reuse(lhs_id, lhs_type, 'opt_eq_lhs')
		rhs_value := t.stable_optional_wrapper_expr_for_reuse(rhs_id, rhs_type, 'opt_eq_rhs')
		eq := t.make_optional_semantic_eq_expr(lhs_value, rhs_value, lhs_type, rhs_type, []EqualityTypeVisit{})
		if node.op == .ne { return t.make_prefix(.not, t.make_paren(eq)) }
		return eq
	}
	if nil_id == lhs_id {
		// `unsafe { record(); nil } == opt`: the left operand is evaluated first.
		t.lower_discarded_nil_operand_effects(nil_id)
	}
	// Look up the declared wrapper even when parentheses surround a smartcast payload.
	opt_id = t.unwrap_parens(opt_id)
	mut opt_type := t.normalize_type_alias(t.optional_result_expr_type_name(opt_id))
	if opt_type == 0 {
		opt_type = t.node_type(opt_id)
	}
	if !t.is_optional_type_name(opt_type) {
		opt_node := t.a.node(opt_id)
		if opt_node.kind == .ident {
			opt_type = t.raw_var_type(opt_node.value)
		}
	}
	if is_pointer_type(opt_type) {
		base := raw_base(opt_type)
		if t.is_optional_type_name(base) {
			opt_type = t.qualify_optional_type(base)
		}
	}
	if !t.is_optional_type_name(opt_type) {
		outer_pending := t.take_pending()
		transformed_opt := t.transform_expr(opt_id)
		transformed_pending := t.take_pending()
		transformed_type := t.node_type(transformed_opt)
		if !t.is_optional_type_name(transformed_type) {
			t.pending_stmts = outer_pending
			return none
		}
		t.pending_stmts = outer_pending
		t.pending_stmts << transformed_pending
		opt_id = transformed_opt
		opt_type = transformed_type
	}
	mut opt_expr := t.transform_optional_wrapper_expr(opt_id)
	opt_expr = t.optional_source_value_expr(opt_id, opt_expr, opt_type)
	if nil_id == rhs_id && t.nil_operand_carries_statements(nil_id) {
		// `opt == unsafe { record(); nil }`: the option is the left operand, so it has to be
		// read before `record()` runs. Pin it to a temp first -- left in the expression, its
		// own evaluation would happen after the statements lowered just below it.
		pinned := t.new_temp('opt_nil_eq')
		t.pending_stmts << t.make_decl_assign_typed(pinned, opt_expr, opt_type)
		opt_expr = t.make_ident(pinned)
		t.lower_discarded_nil_operand_effects(nil_id)
	} else if t.autofree_none_cmp_owns_operand(opt_id, opt_type) {
		// `f() == none` only reads the `ok` flag, so nothing else ever sees the payload
		// that `f()` returned. Save the flag, then release the payload right away.
		pinned := t.new_temp('opt_none_cmp')
		t.pending_stmts << t.make_decl_assign_typed(pinned, opt_expr, opt_type)
		ok_name := t.new_temp('opt_none_ok')
		t.pending_stmts << t.make_decl_assign_typed(ok_name, t.make_selector(t.make_ident(pinned),
			'ok', flat.source_type_bool), flat.source_type_bool)
		t.pending_stmts << t.make_call_stmt('drop_owned', [
			t.make_ident(pinned),
		])
		if node.op == .eq { return t.make_prefix(.not, t.make_ident(ok_name)) }
		return t.make_ident(ok_name)
	}
	ok := t.make_selector(opt_expr, 'ok', flat.source_type_bool)
	if node.op == .eq { return t.make_prefix(.not, ok) }
	return ok
}

// autofree_none_cmp_owns_operand reports whether the operand of a `none` comparison is a
// call whose option result owns a payload that nothing else will release.
fn (t &Transformer) autofree_none_cmp_owns_operand(opt_id flat.NodeId, opt_type u32) bool {
	if isnil(t.tc) || !t.tc.autofree_mode || t.cur_fn_manualfree || t.cur_fn_value_semantics {
		return false
	}
	call := t.unwrap_parens(opt_id)
	if t.a.nodes[int(call)].kind != .call || !t.tc.ownership_type_requires_destruction(t.tc.parse_type(opt_type)) {
		return false
	}
	name := t.tc.resolved_call_name(call) or { return false }
	return t.tc.ownership_discarded_call_is_owned(call, name)
}

// nil_operand_carries_statements reports whether a `nil` operand does anything besides
// yielding the nil, i.e. whether lowering it can be skipped entirely.
fn (t &Transformer) nil_operand_carries_statements(id NodeId) bool {
	node := t.checked_node(id) or { return false }
	if is_expr_wrapper(node) {
		return t.nil_operand_carries_statements(t.first_child(node))
	}
	if node.kind != .block || node.children_count == 0 { return false }
	return node.children_count > 1 || t.nil_operand_carries_statements(t.first_child(node))
}

// lower_discarded_nil_operand_effects evaluates the statements that a `nil` operand carries
// besides the `nil` itself. The comparison lowers to a test on the option's `ok` field and
// never mentions the operand again, so without this `opt == unsafe { record(); nil }` would
// silently drop the `record()` call.
fn (mut t Transformer) lower_discarded_nil_operand_effects(id NodeId) {
	// Collect against an empty pending list. Lowering a statement drains whatever is
	// pending, so anything the caller already hoisted -- notably the temp the option was
	// pinned to -- would otherwise be swept into the block below and go out of scope
	// before the comparison that reads it.
	outer_pending := t.take_pending()
	mut stmts := []NodeId{}
	t.collect_discarded_nil_operand_effects(id, mut stmts)
	t.drain_pending(mut stmts)
	t.pending_stmts = outer_pending
	if stmts.len == 0 { return }
	// The operand's own block scope is kept. Splicing the statements straight into the
	// enclosing list would move a block-local declaration up one scope, so
	// `opt == unsafe { local := 1; ... }` followed by an outer `local :=` would be two
	// declarations of the same name in one C scope and would not compile.
	t.pending_stmts << t.make_block(stmts)
}

// collect_discarded_nil_operand_effects gathers the statements a `nil` operand carries
// besides the `nil` itself, keeping one block per source block so that each level's
// declarations stay in their own scope.
fn (mut t Transformer) collect_discarded_nil_operand_effects(id NodeId, mut stmts []NodeId) {
	node := t.checked_node(id) or { return }
	if is_expr_wrapper(node) {
		t.collect_discarded_nil_operand_effects(t.first_child(node), mut stmts)
		return
	}
	if node.kind != .block || node.children_count == 0 { return }
	for index in 0 .. node.children_count - 1 {
		lowered := t.transform_stmt(t.child(node, index))
		// whatever this statement hoisted comes first, then the statement itself
		t.drain_pending(mut stmts)
		stmts << lowered
	}
	// The last statement is what yields the nil. It may itself be a nested block carrying
	// statements of its own, which belong in a nested scope rather than this one.
	mut nested := []NodeId{}
	t.collect_discarded_nil_operand_effects(t.last_child(node),
		mut nested)
	if nested.len > 0 {
		stmts << t.make_block(nested)
	}
}

// transform_optional_wrapper_expr preserves the __Vo_T wrapper when a prior
// payload assignment has left an option smartcast active for the same expression.
// Wrapper-level operations such as `x == none` and optional equality must inspect
// `.ok` on the wrapper, not on the smartcasted `.value` payload.
fn (mut t Transformer) transform_optional_wrapper_expr(id NodeId) NodeId {
	if !t.valid_node_id(id) { return id }
	if t.is_option_value_storage(id) && t.has_smartcast(t.expr_key(t.unwrap_parens(id))) {
		// The wrapper of an unwrapped capture is behind its storage pointer.
		name := t.node_value(t.unwrap_parens(id)).value
		storage_type := t.var_type(name)
		return t.make_deref(t.make_ident_typed(name, storage_type), t.trim_pointer_type(storage_type))
	}
	mut source_id := id
	for t.valid_node_id(source_id) {
		source := t.node_value(source_id)
		if source.kind == .paren && source.children_count == 1 {
			source_id = t.first_child(source)
			continue
		}
		if source.kind != .selector || source.value != 'value' || source.children_count == 0
			|| transformed_option_unwrap_access_marker !in source.generic_params() {
			break
		}
		base_id := t.first_child(source)
		if !t.is_optional_type_name(t.raw_expr_type_without_smartcast(base_id)) { break }
		source_id = base_id
	}
	raw_source_type := t.raw_expr_type_without_smartcast(source_id)
	mut raw_type := raw_source_type
	if !t.is_optional_type_name(raw_type) {
		raw_type = t.optional_result_expr_type_name(source_id)
	}
	if t.is_optional_type_name(raw_type) {
		source := t.node_value(source_id)
		if source.kind == .index {
			if lowered := t.try_lower_map_index_expr(source_id, source) {
				return t.transform_optional_wrapper_expr(lowered)
			}
			if source.op == .gated_index {
				if lowered := t.lower_gated_scalar_index(source) {
					return t.transform_optional_wrapper_expr(lowered)
				}
			}
			return t.transform_optional_wrapper_index_expr(source_id, source, raw_type)
		}
	}
	if t.is_optional_type_name(raw_type) && t.a.nodes[source_id].kind in [
		.ident,
		.selector,
	] {
		// An optional sum variant gets its wrapper from the active smartcast, not
		// from the declared expression storage. Select that variant before testing
		// `.ok`; otherwise this would emit `.ok` on the outer sum struct.
		if !t.is_optional_type_name(raw_source_type) && t.has_smartcast(t.expr_key(source_id)) {
			return t.transform_expr(id)
		}
		// `source_id` is the wrapper expression with redundant payload selectors
		// removed. A field selector still needs normal lowering for promoted fields.
		if t.a.nodes[source_id].kind == .selector {
			return t.transform_optional_wrapper_selector_expr(source_id, raw_type)
		}
		if view_param := t.mut_optional_view_param(t.a.nodes[source_id].value) {
			return t.mut_optional_view_read(view_param)
		}
		return t.mark_optional_wrapper_expr(source_id, raw_type)
	}
	return t.transform_expr(id)
}

fn (mut t Transformer) transform_optional_wrapper_selector_expr(id NodeId, raw_type_id u32) NodeId {
	key := t.expr_key(id)
	saved_smartcasts := t.smartcast_stack.clone()
	saved_smartcast_event_id := t.smartcast_event_id
	if key.len > 0 {
		mut remaining_smartcasts := []SmartcastContext{cap: saved_smartcasts.len}
		for smartcast in saved_smartcasts {
			if smartcast.expr_name == key { continue }
			remaining_smartcasts << smartcast
		}
		t.clear_node_type_memo()
		t.smartcast_stack = remaining_smartcasts
	}
	// Lower promoted fields and their bases before marking the optional wrapper.
	transformed := t.transform_expr(id)
	t.clear_node_type_memo()
	t.smartcast_stack = t.restore_smartcasts_since(saved_smartcast_event_id, saved_smartcasts)
	return t.mark_optional_wrapper_expr(transformed, raw_type_id)
}

fn (mut t Transformer) transform_optional_wrapper_index_expr(id NodeId, node Node, raw_type_id u32) NodeId {
	key := t.expr_key(id)
	saved_smartcasts := t.smartcast_stack.clone()
	saved_smartcast_event_id := t.smartcast_event_id
	if key.len > 0 {
		mut remaining_smartcasts := []SmartcastContext{cap: saved_smartcasts.len}
		for smartcast in saved_smartcasts {
			if smartcast.expr_name == key { continue }
			remaining_smartcasts << smartcast
		}
		t.clear_node_type_memo()
		t.smartcast_stack = remaining_smartcasts
	}
	transformed := t.transform_index_expr(id, node)
	t.clear_node_type_memo()
	t.smartcast_stack = t.restore_smartcasts_since(saved_smartcast_event_id, saved_smartcasts)
	return t.mark_optional_wrapper_expr(transformed, raw_type_id)
}

fn (mut t Transformer) mark_optional_wrapper_expr(id NodeId, raw_type_id u32) NodeId {
	t.annotate(id, raw_type_id)
	mut params := t.a.nodes[id].generic_params().clone()
	params << optional_wrapper_access_marker
	t.set_node_generic_params(int(id), params)
	return id
}

fn (mut t Transformer) stable_optional_wrapper_expr_for_reuse(id NodeId, typ_id u32, prefix string) NodeId {
	expr := t.transform_optional_wrapper_expr(id)
	tmp_name := t.new_temp(prefix)
	t.pending_stmts << t.make_decl_assign_typed(tmp_name, expr, typ_id)
	return t.make_ident(tmp_name)
}

// struct_lookup_name supports struct lookup name handling for Transformer.
fn (t &Transformer) struct_lookup_name(type_name_id u32) u32 {
	if type_name_id == 0 { return 0 }
	// Resolve aliases before consulting indexes whose short names may collide.
	if t.is_type_alias_name(type_name_id) {
		unalias := t.normalize_type_alias(type_name_id)
		if unalias != type_name_id { return t.struct_lookup_name(unalias) }
	}
	shape := source_type_shape(type_name_id)
	syntax := source_type_syntax(type_name_id)
	if shape.has(.dotted) && type_name_id in t.enum_types { return 0 }
	qualified := type_in_module(t.cur_module, type_name_id)
	if !shape.has(.dotted) && (type_name_id in t.enum_types || qualified in t.enum_types)
		&& !t.bare_struct_name_is_local_to_current_module(type_name_id) {
		if selected := t.selective_import_struct_lookup_name(type_name_id) { return selected }
		if builtin := t.visible_builtin_struct_lookup_name(type_name_id) { return builtin }
		return 0
	}
	// Primitives, arrays and maps never name structs.
	if shape.has(.leading_bracket) || types.is_builtin_type_name_id(type_name_id) || shape.has(.map_type) {
		return 0
	}
	if syntax.generic_app_valid() {
		base := syntax.generic_app_base()
		resolved := t.struct_lookup_name(base)
		if resolved != 0 {
			if resolved != base {
				return flat.source_type_composition_two(.concat, resolved, syntax.generic_app_legacy_suffix())
			}
			return type_name_id
		}
	}
	if flat.source_type_query(type_name_id).has(.main_prefix) && !is_dotted_type(syntax.main_base())
		&& !t.ident_is_import_alias('main') {
		if info := t.structs[syntax.main_base()] {
			if info.module in ['', 'main'] { return syntax.main_base() }
		}
		// A locked alias of the program (`main.Point` of `type Point = P`) names its target.
		if target := t.alias_target_type_preserving_main_lock(type_name_id) {
			if target != type_name_id { return t.struct_lookup_name(target) }
		}
	}
	if shape.has(.dotted) {
		if type_name_id in t.structs { return type_name_id }
		short := syntax.unqualified()
		type_mod := source_type_name(syntax.qualifier())
		if info := t.structs[short] {
			if info.module == type_mod { return short }
		}
		if info := t.structs[type_name_id] {
			if info.module == type_mod { return type_name_id }
		}
		checker := t.checker_struct_lookup_name(type_name_id)
		if checker != 0 { return checker }
		return 0
	}
	if info := t.structs[type_name_id] {
		if info.module.len == 0 || info.module == t.cur_module { return type_name_id }
	}
	if qualifies_names(t.cur_module) && qualified in t.structs {
		return qualified
	}
	return t.checker_struct_lookup_name(type_name_id)
}

fn (t &Transformer) selective_import_struct_lookup_name(name_id u32) ?u32 {
	if isnil(t.tc) || name_id == 0 || is_dotted_type(name_id) || t.cur_file.len == 0 {
		return none
	}
	for candidate_id in t.tc.file_selective_import_ids(t.cur_file, name_id) or { return none } {
		if candidate_id in t.structs || candidate_id in t.tc.structs { return candidate_id }
	}
	return none
}

// selective_import_type_name_for_file resolves a bare type spelling through the
// selective imports of `file`. The same spelling can name different types in
// different files (`import model { Context }` in one file, `import veb` with its
// own `Context` in another), so callers that know the writing file must resolve
// the name there instead of through a global short-name index.
fn (t &Transformer) selective_import_type_name_for_file(file string, name_id u32) ?u32 {
	if isnil(t.tc) || name_id == 0 || is_dotted_type(name_id) || file.len == 0 {
		return none
	}
	for candidate_id in t.tc.file_selective_import_ids(file, name_id) or { return none } {
		if candidate_id in t.structs || t.sum_types.contains(candidate_id) || candidate_id in t.enum_types
			|| candidate_id in t.tc.structs || t.tc.sum_types.contains(candidate_id)
			|| candidate_id in t.tc.enum_names || candidate_id in t.tc.interface_names
			|| t.tc.type_aliases.contains(candidate_id) {
			return candidate_id
		}
	}
	return none
}

// visible_builtin_struct_lookup_name resolves a globally visible builtin struct
// only when the current module or file does not shadow it with another type.
fn (t &Transformer) visible_builtin_struct_lookup_name(name_id u32) ?u32 {
	if isnil(t.tc) || name_id == 0 || is_dotted_type(name_id) { return none }
	if t.cur_file.len > 0 && t.tc.file_selective_import_ids(t.cur_file, name_id) != none {
		return none
	}
	if qualifies_names(t.cur_module) {
		local_name := type_in_module(t.cur_module, name_id)
		if local_name in t.structs || local_name in t.enum_types || t.sum_types.contains(local_name)
			|| local_name in t.tc.structs || local_name in t.tc.enum_names
			|| t.tc.sum_types.contains(local_name) || t.tc.type_aliases.contains(local_name)
			|| local_name in t.tc.interface_names {
			return none
		}
	} else if t.cur_module != 'builtin'
		&& (name_id in t.tc.enum_names || t.tc.sum_types.contains(name_id) || t.tc.type_aliases.contains(name_id)
			|| name_id in t.tc.interface_names) {
		return none
	}
	checker_name := t.checker_struct_lookup_name(name_id)
	if checker_name != 0 && t.tc.struct_modules[checker_name] == 'builtin' { return checker_name }
	if info := t.structs[name_id] {
		if info.module == 'builtin' { return name_id }
	}
	return none
}

// transform_in_expr transforms transform in expr data for transform.
fn (mut t Transformer) transform_in_expr(id NodeId, node Node) NodeId {
	if node.children_count < 2 { return id }
	if !isnil(t.tc) && t.tc.autofree_mode {
		if value := t.lower_autofree_membership(id, node) { return value }
	}
	lhs_id := t.a.children[node.children_start]
	rhs_id := t.a.children[node.children_start + 1]
	rhs := t.node_value(rhs_id)

	is_not_in := node.value == '!in'

	mut result := id
	if rhs.kind == .range {
		// x in low..high  ->  x >= low && x < high
		if rhs.children_count >= 2 {
			// Route value `match`/`if` operands (the tested value and the range bounds)
			// through value lowering so a propagating branch tail is materialized as a
			// value instead of in a value-less statement context, e.g.
			// `x in (match node { ... lower(node)! ... }) .. 10`. `transform_value_operand`
			// is a no-op for the common non-branch operands.
			low_id := t.a.children[rhs.children_start]
			high_id := t.a.children[rhs.children_start + 1]
			// The tested value is evaluated first; if either bound hoists a value branch whose
			// prelude could mutate it, snapshot its source-order value before that prelude.
			bound_hoists := t.operand_hoists_value_branch(low_id)
				|| t.operand_hoists_value_branch(high_id)
			new_lhs := if t.is_value_match_or_if_operand(lhs_id) {
				t.transform_value_operand(lhs_id)
			} else if bound_hoists && t.operand_needs_ordering_snapshot(lhs_id) {
				t.snapshot_expr_for_reuse(lhs_id)
			} else {
				t.stable_expr_for_reuse(lhs_id)
			}
			// If the high bound hoists a value branch — directly or nested inside a compound
			// bound (`.. (1 + (match ...))`) — its materialization below queues prelude
			// statements; snapshot a value-bearing low bound first so it evaluates before them,
			// preserving low-before-high order, e.g.
			// `x in low_with_effect() .. (match node { ... high_with_effect()! ... })`.
			// A value-branch low is materialized in order by `transform_value_operand`.
			new_low := if !t.is_value_match_or_if_operand(low_id)
				&& t.operand_hoists_value_branch(high_id)
				&& t.operand_needs_ordering_snapshot(low_id) {
				t.snapshot_expr_for_reuse(low_id)
			} else {
				t.transform_value_operand(low_id)
			}
			new_high := t.transform_value_operand(high_id)

			ge_cmp := t.make_infix(.ge, new_lhs, new_low)
			lt_cmp := t.make_infix(.lt, new_lhs, new_high)
			result = t.make_infix(.logical_and, ge_cmp, lt_cmp)
		}
	} else if rhs.kind == .array_literal {
		if type_checks := t.lower_type_pattern_membership(lhs_id, rhs, is_not_in) {
			return type_checks
		}
		if t.validate_specialized_in_type_list(id, node, lhs_id, rhs, is_not_in) {
			return t.make_bool_literal(false)
		}
		// x in [a, b, c]  ->  x == a || x == b || x == c
		if rhs.children_count == 0 {
			result = t.make_bool_literal(false)
		} else {
			elem_type := t.array_literal_membership_elem_type(lhs_id, rhs_id, rhs)

			new_lhs := t.stable_transformed_expr_for_reuse(t.transform_expr_for_type(lhs_id, elem_type), elem_type, in_lhs_temp_prefix)
			mut or_chain := flat.empty_node
			for i in 0 .. rhs.children_count {
				elem_id := t.a.children[rhs.children_start + i]
				new_elem := t.transform_expr_for_type(elem_id, elem_type)
				eq_cmp := t.make_membership_eq_expr(new_lhs, new_elem, elem_type)
				if or_chain < 0 {
					or_chain = eq_cmp
				} else {
					or_chain = t.make_infix(.logical_or, or_chain, eq_cmp)
				}
			}
			result = or_chain
		}
	} else {
		rhs_type := t.node_type(rhs_id)

		clean_rhs_type := t.membership_container_type(rhs_type)
		clean_rhs_shape := source_type_shape(clean_rhs_type)
		rhs_is_ptr_array := t.membership_container_is_pointer_array(rhs_type)
		if clean_rhs_shape.has(.array_type) || clean_rhs_type == expr_array_type_id {
			if lowered_const := t.lower_const_string_array_membership_expr(rhs_id, lhs_id) {
				result = lowered_const
			} else if lowered := t.lower_array_search(rhs_id, lhs_id, rhs_type, 'in', node) {
				result = lowered
			} else {
				// dynamic array membership -> __v_array_contains_int/string(arr, val)
				// (value-aware so a `match`/`if` container is materialized as a value)
				mut elem := if clean_rhs_shape.has(.array_type) {
					raw_base(clean_rhs_type)
				} else {
					u32(0)
				}
				if elem == 0 {
					elem = t.node_type(lhs_id)
				}
				// Evaluate the needle before materializing a value-branch container so a
				// side-effecting needle precedes the container's hoisted prelude.
				new_lhs := if t.is_value_match_or_if_operand(rhs_id) {
					t.snapshot_transformed_expr_for_reuse(t.transform_expr_for_type(lhs_id, elem), elem, in_lhs_temp_prefix)
				} else {
					t.transform_expr_for_type(lhs_id, elem)
				}
				mut new_rhs := t.transform_value_operand(rhs_id)
				if rhs_is_ptr_array {
					new_rhs = t.make_prefix(.mul, new_rhs)
				}
				fn_name := array_contains_fn_name(elem)
				result = t.make_call_typed(fn_name, [new_rhs, new_lhs], flat.source_type_bool)
			}
		} else if rhs.kind in [.ident, .selector] && (!is_known_type(rhs_type)) {
			new_lhs := t.transform_expr(lhs_id)
			new_rhs := t.transform_value_operand(rhs_id)
			mut elem := t.node_type(lhs_id)
			lhs := t.node_value(lhs_id)
			if elem == 0 && lhs.kind == .selector {
				elem = t.selector_field_type(lhs)
			}
			if elem == 0 && rhs.kind == .selector {
				elem = t.selector_array_elem_type(rhs)
			}
			if elem != 0 {
				fn_name := array_contains_fn_name(elem)
				result = t.make_call_typed(fn_name, [new_rhs, new_lhs], flat.source_type_bool)
			}
		} else if t.is_fixed_array_type(clean_rhs_type) {
			if lowered := t.lower_array_search(rhs_id, lhs_id, rhs_type, 'in', node) {
				result = lowered
			} else {
				// fixed array membership -> __v_fixed_array_contains_int/string(arr, len, val)
				// stabilize a side-effecting needle before a value-branch container hoists
				new_lhs := if t.is_value_match_or_if_operand(rhs_id) {
					t.snapshot_expr_for_reuse(lhs_id)
				} else {
					t.transform_expr(lhs_id)
				}
				new_rhs := t.transform_value_operand(rhs_id)
				elem := fixed_array_elem_type(clean_rhs_type)
				fn_name := fixed_array_contains_fn_name(elem)
				len_expr := t.make_fixed_array_len_expr(clean_rhs_type)
				result = t.make_call_typed(fn_name, [new_rhs, len_expr, new_lhs], flat.source_type_bool)
			}
		} else if clean_rhs_type == flat.source_type_string {
			// If the container hoists a value branch — directly or nested inside a compound
			// container (`... in wrap(match ...)`) — its materialization below hoists a
			// prelude; stabilize a side-effecting needle first so it evaluates before it,
			// e.g. `tr.needle() in (match n { First { tr.text_first(n)! } ... })`.
			new_lhs := if t.operand_hoists_value_branch(rhs_id) {
				t.snapshot_expr_for_reuse(lhs_id)
			} else {
				t.transform_expr(lhs_id)
			}
			new_rhs := t.transform_value_operand(rhs_id)
			fn_name := if t.node_type(lhs_id) == flat.source_type_u8 {
				'string__contains_u8'
			} else {
				'string__contains'
			}
			result = t.make_call_typed(fn_name, [new_rhs, new_lhs], flat.source_type_bool)
		} else if clean_rhs_shape.has(.map_type) || clean_rhs_type == expr_map_type_id {
			if lowered := t.lower_map_membership_expr(rhs_id, lhs_id, rhs_type) {
				result = lowered
			}
		} else {
			// Unknown containment is kept as in_expr so the backend can reject or
			// handle genuinely unresolved cases.
			// stabilize a side-effecting needle before a value-branch container hoists
			new_lhs := if t.is_value_match_or_if_operand(rhs_id) {
				t.snapshot_expr_for_reuse(lhs_id)
			} else {
				t.transform_expr(lhs_id)
			}
			new_rhs := t.transform_value_operand(rhs_id)
			result = t.add_binary(new_lhs, new_rhs, Node{
				kind:  .in_expr
				op:    node.op
				pos:   node.pos
				value: 'in'
				typ:   node.typ
			})
		}
	}

	if is_not_in && result != id {
		parenthesized := t.make_paren(result)
		return t.make_prefix(.not, parenthesized)
	}
	return result
}

fn (t &Transformer) array_literal_membership_elem_type(lhs_id NodeId, rhs_id NodeId, rhs Node) u32 {
	if rhs.children_count > 0 {
		first := t.node_value(t.a.children[rhs.children_start])
		if first.kind == .enum_val && first.typ == 0 {
			// An unqualified enum shorthand has no standalone type; its membership
			// needle provides the context before the literal defaults to `[]int`.
			lhs_type := t.node_type(lhs_id)

			if is_known_type(lhs_type) {
				return lhs_type
			}
		}
	}
	// The flat literal type can lose a module qualifier in a large import graph
	// (`[]ast.Type` becoming `[]Type`) and collide with an unrelated local struct.
	// When the checker's literal element agrees with the needle after unaliasing,
	// retain the needle's authoritative spelling.
	lhs_type_id := t.node_type(lhs_id)

	checker_rhs_type := t.membership_container_type(t.raw_checker_node_type(rhs_id))
	checker_elem := raw_base(checker_rhs_type)
	if is_known_type(lhs_type_id)
		&& is_array_type(checker_rhs_type) && checker_elem != 0
		&& t.normalize_type_alias(lhs_type_id) == t.normalize_type_alias(checker_elem) {
		return lhs_type_id
	}
	rhs_type := t.membership_container_type(t.node_type(rhs_id))
	rhs_elem := raw_base(rhs_type)
	if is_array_type(rhs_type) && rhs_elem != 0 { return rhs_elem }
	literal_elem := raw_base(rhs.typ)
	if is_array_type(rhs.typ) && literal_elem != 0 { return literal_elem }
	// In `value in [.a, .b]`, the value determines which enum owns the
	// shorthand fields. Resolving the first shorthand on its own is ambiguous
	// in large programs where many enums contain the same field name.
	if is_known_type(lhs_type_id) {
		return lhs_type_id
	}
	if rhs.children_count > 0 {
		first_type := t.node_type(t.a.children[rhs.children_start])
		if is_known_type(first_type) {
			return first_type
		}
	}
	return flat.source_type_int
}

// lower_const_string_array_membership_expr lowers `needle in const_string_array` without
// materializing the const array as a dynamic heap array for each membership test.
fn (mut t Transformer) lower_const_string_array_membership_expr(base_id NodeId, needle_id NodeId) ?NodeId {
	expr_id := t.const_expr_for_arg(base_id) or { return none }
	expr := t.node_value(expr_id)
	if expr.kind != .array_literal || expr.children_count == 0 { return none }
	for i in 0 .. expr.children_count {
		if t.child_value(expr, i).kind != .string_literal { return none }
	}
	// Route the needle through typed value lowering (the container is a string array),
	// so a value `match`/`if` needle materializes its propagating arm as a value instead
	// of in a value-less statement context, e.g.
	// `(match node { First { get_first(node)! } ... }) in allowed_words`.
	needle := t.transform_expr_for_type(needle_id, flat.source_type_string)
	base_value := t.transform_expr(base_id)
	base_data := t.cast_to(expr_string_pointer_type_id, t.make_selector(base_value, 'data', flat.source_type_voidptr))
	len_expr := t.make_int_literal(expr.children_count)
	return t.make_call_typed('__v_fixed_array_contains_string', [base_data, len_expr, needle], flat.source_type_bool)
}

// lower_type_pattern_membership builds lower type pattern membership data for transform.
fn (mut t Transformer) lower_type_pattern_membership(lhs_id NodeId, rhs Node, is_not_in bool) ?NodeId {
	if rhs.children_count == 0 { return none }
	mut patterns := []u32{cap: rhs.children_count}
	mut sum_name_id := u32(0)
	if sc := t.find_smartcast_for_expr(lhs_id) {
		sum_name_id = t.trim_pointer_type(t.smartcast_target_type(sc))
	}
	if sum_name_id == 0 {
		sum_name_id = t.trim_pointer_type(t.original_expr_type(lhs_id))
	}
	if !t.is_sum_type_name(sum_name_id) {
		sum_name_id = t.trim_pointer_type(t.node_type(lhs_id))
	}
	for i in 0 .. rhs.children_count {
		elem_id := t.child(rhs, i)
		elem := t.a.node(elem_id)
		if is_selector(elem) {
			if _ := t.enum_type_from_node(t.first_child(elem)) { return none }
		}
		pattern_id := t.type_pattern_name(elem_id)
		if pattern_id == 0 { return none }
		if !t.is_sum_type_name(sum_name_id) {
			if is_known_type(sum_name_id) { return none }
			pattern_sum_id := t.find_sum_type_for_variant(pattern_id)
			if pattern_sum_id == 0 { return none }
			sum_name_id = pattern_sum_id
		} else if t.sum_variant_path(sum_name_id, pattern_id).len == 0 {
			return none
		}
		patterns << pattern_id
	}
	if !t.is_sum_type_name(sum_name_id) { return none }
	// A value-branch subject (`(match node { First { make_foo(node)! } ... }) in [Foo1, Foo3]`)
	// must be lowered as a typed value so its propagating arms are materialized into a temp;
	// plain `stable_expr_for_reuse` would lower it with `transform_expr` in a value-less
	// statement context and emit an empty expression.
	base := if t.is_value_match_or_if_operand(lhs_id) {
		t.stable_transformed_expr_for_reuse(t.transform_expr_for_type(lhs_id, sum_name_id), sum_name_id, in_lhs_temp_prefix)
	} else {
		t.stable_expr_for_reuse(lhs_id)
	}
	// A non-trivial lhs is materialized as a value temp above. Use that temp's
	// storage type for the tag checks; retaining the source pointer type here
	// makes the generated checks dereference the value temp a second time.
	mut lhs_type := t.node_type(base)
	if !is_known_type(lhs_type) {
		lhs_type = t.original_expr_type(lhs_id)
	}
	mut chain := flat.empty_node
	for pattern_id in patterns {
		cmp := t.make_sum_type_pattern_check(base, lhs_type, sum_name_id, pattern_id) or { return none }
		if chain < 0 {
			chain = cmp
		} else {
			chain = t.make_infix(.logical_or, chain, cmp)
		}
	}
	if is_not_in { return t.make_prefix(.not, t.make_paren(chain)) }
	return chain
}

fn (t &Transformer) in_elem_is_known_type_pattern(elem_id NodeId) bool {
	if elem_id < 0 { return false }
	elem := t.node_value(elem_id)
	if elem.kind == .ident {
		name := elem.value_text()
		if name.len == 0 || t.raw_var_type(name) != 0 || name in t.mut_param_values {
			return false
		}
		if !isnil(t.tc) {
			if name in t.tc.const_types || '${t.cur_module}.${name}' in t.tc.const_types
				|| name in t.tc.global_names {
				return false
			}
		}
		sid := elem.source_value_id()
		return types.is_builtin_type_name_id(sid) || t.specialized_is_pattern_known(sid)
	}
	if elem.kind == .selector && elem.children_count > 0 {
		base := t.first_child_node(elem)
		if base.kind != .ident { return false }
		base_name := base.value_text()
		if t.raw_var_type(base_name) != 0 || base_name == 'C' { return false }
		if _ := t.enum_type_from_node(t.first_child(elem)) { return false }
		pattern_id := qualified_type(base.source_value_id(), elem.source_value_id())
		return t.specialized_is_pattern_known(pattern_id)
	}
	if elem.kind == .prefix && elem.op == .amp && elem.children_count == 1 {
		return t.in_elem_is_known_type_pattern(t.first_child(elem))
	}
	if elem.kind in [.array_init, .map_init] && elem.children_count == 0
		&& (elem.typ != 0 || elem.source_value_id() != 0) {
		if !isnil(t.tc) {
			if file := t.a.source_files[elem.pos.id] {
				if source := t.tc.source_texts_by_file[file.name] {
					start := if elem.pos.offset > 0 { elem.pos.offset } else { 0 }
					end := if elem.pos.end < source.len { elem.pos.end } else { source.len }
					if start < end && source[start..end].trim_space().ends_with('}') {
						return false
					}
				}
			}
		}
		return true
	}
	return false
}

fn (mut t Transformer) validate_specialized_in_type_list(id NodeId, node Node, lhs_id NodeId, rhs Node, is_not_in bool) bool {
	if isnil(t.tc) || rhs.children_count == 0 { return false }
	mut has_type_pattern := false
	for i in 0 .. rhs.children_count {
		if t.in_elem_is_known_type_pattern(t.child(rhs, i)) {
			has_type_pattern = true
			break
		}
	}
	if !has_type_pattern { return false }
	mut subject_type_id := u32(0)
	if sc := t.find_smartcast_for_expr(lhs_id) {
		subject_type_id = t.trim_pointer_type(t.smartcast_target_type(sc))
	}
	if !is_known_type(subject_type_id) {
		subject_type_id = t.trim_pointer_type(t.original_expr_type(lhs_id))
	}
	if !is_known_type(subject_type_id) {
		subject_type_id = t.trim_pointer_type(t.node_type(lhs_id))
	}
	if !is_known_type(subject_type_id) {
		lhs := t.node_value(lhs_id)
		if lhs.kind == .selector {
			subject_type_id = t.trim_pointer_type(t.selector_field_type(lhs))
		} else if lhs.kind == .ident {
			subject_type_id = t.trim_pointer_type(t.var_type(lhs.value_text()))
		}
	}
	if !is_known_type(subject_type_id)
		|| t.type_text_has_generic_placeholder(subject_type_id, t.cur_module) {
		return false
	}
	mut op := if is_not_in { '!in' } else { 'in' }
	if !is_not_in {
		lhs := t.node_value(lhs_id)
		if lhs.pos.id == rhs.pos.id {
			if file := t.a.source_files[lhs.pos.id] {
				if source := t.tc.source_texts_by_file[file.name] {
					start := if lhs.pos.end > 0 { lhs.pos.end } else { 0 }
					end := if rhs.pos.offset < source.len { rhs.pos.offset } else { source.len }
					if start < end && source[start..end].contains('!in') {
						op = '!in'
					}
				}
			}
		}
	}
	if t.is_sum_type_name(subject_type_id) {
		for i in 0 .. rhs.children_count {
			elem_id := t.child(rhs, i)
			if !t.in_elem_is_known_type_pattern(elem_id) { continue }
			pattern_id := t.type_pattern_name(elem_id)
			if pattern_id == 0 || t.sum_variant_path(subject_type_id, pattern_id).len > 0 {
				continue
			}
			elem := t.node_value(elem_id)
			if !t.tc.errors.any(it.pos == elem.pos && it.msg.contains('has no variant')) {
				t.tc.record_transform_error(elem_id, elem.pos, '`${source_type_name(subject_type_id)}` has no variant `${source_type_name(pattern_id)}`')
			}
			return true
		}
		return false
	}
	if !t.tc.errors.any(it.pos == node.pos && it.msg.contains('with type list can only be used with sum types')) {
		t.tc.record_transform_error(id, node.pos, '`${op}` with type list can only be used with sum types, not `${source_type_name(subject_type_id)}`')
	}
	return true
}

// type_pattern_name returns type pattern name data for Transformer.
fn (t &Transformer) type_pattern_name(id NodeId) u32 {
	if id < 0 { return 0 }
	node := t.node_value(id)
	match node.kind {
		.fn_literal, .lambda_expr {
			return t.fn_value_type_name(id) or { u32(0) }
		}
		.ident {
			return node.source_value_id()
		}
		.selector {
			if node.children_count == 0 { return source_type_id(node.value) }
			base_id := t.type_pattern_name(t.first_child(node))
			if base_id == 0 { return source_type_id(node.value) }
			return qualified_type(base_id, node.source_value_id())
		}
		.array_init {
			element := node.source_value_id()
			if element == 0 { return 0 }
			return array_of(element)
		}
		.array_literal {
			element := node.source_value_id()
			if element == 0 { return 0 }
			return flat.source_type_fixed_array(node.children_count, '', element, false)
		}
		else {
			return 0
		}
	}
}

// lower_array_search shares element resolution, operand staging and equality across
// array searches. Only the infix operator evaluates the needle before the receiver.
fn (mut t Transformer) lower_array_search(base_id NodeId, needle_id NodeId, base_type_id u32, method string, src Node) ?NodeId {
	contains := method in ['in', 'contains']
	if contains {
		if result := t.lower_literal_bytes_membership(base_id, needle_id) { return result }
	}
	container := t.membership_container_type(base_type_id)
	fixed := t.is_fixed_array_type(container)
	mut elem_type := if is_array_type(container) {
		raw_base(container)
	} else if fixed {
		fixed_array_elem_type(container)
	} else if container == expr_array_type_id {
		u32(0)
	} else {
		return none
	}
	if elem_type == 0 {
		elem_type = t.membership_container_type(t.node_type(needle_id))
	}
	if elem_type == 0 { return none }

	// Resolve the concrete generic element first. For `x in a`, keep a's prelude
	// after x and snapshot x before a hoisted branch can mutate it.
	mut prefix := []NodeId{}
	t.drain_pending(mut prefix)
	base := t.stable_array_expr_for_membership(base_id, base_type_id, container)
	if method != 'in' {
		t.drain_pending(mut prefix)
	}
	elem_type = t.resolved_membership_element_type(base, elem_type)
	mut base_pending := []NodeId{}
	if method == 'in' {
		t.drain_pending(mut base_pending)
	}
	snapshot := method == 'in' && (base_pending.len > 0 || t.operand_hoists_value_branch(base_id))
	name := if contains { 'contains' } else { method }
	needle := t.stable_membership_needle(needle_id, elem_type, '${name}_needle', snapshot)
	t.drain_pending(mut prefix)
	prefix << base_pending
	result_name := t.new_temp(if contains { 'Ct' } else { name })
	idx_name := t.new_temp(if contains { 'Ci' } else { '${name}_idx' })
	if contains {
		prefix << t.make_decl_assign_typed(result_name, t.make_bool_literal(false), flat.source_type_bool)
	} else {
		prefix << t.make_decl_assign_typed(result_name, t.make_int_literal(-1), flat.source_type_int)
	}
	backwards := method == 'last_index'
	len_expr := if fixed {
		t.make_fixed_array_len_expr(container)
	} else {
		t.make_selector(base, 'len', flat.source_type_int)
	}
	first := if backwards {
		t.make_infix(.minus, len_expr, t.make_int_literal(1))
	} else {
		t.make_int_literal(0)
	}
	init := t.make_decl_assign_typed(idx_name, first, flat.source_type_int)
	cond := if backwards {
		t.make_infix(.ge, t.make_ident(idx_name), t.make_int_literal(0))
	} else {
		t.make_infix(.lt, t.make_ident(idx_name), len_expr)
	}
	post := t.make_expr_stmt(t.make_postfix(t.make_ident(idx_name), if backwards {
		.dec
	} else {
		.inc
	}))
	elem_expr := t.make_index(base, t.make_ident(idx_name), elem_type)
	if !fixed {
		// Both search directions visit only indexes in 0 .. base.len.
		t.a.nodes[elem_expr].flags |= flat.node_flag_in_range_index
	}
	pending_start := t.pending_stmts.len
	eq_expr := t.make_membership_eq_expr(elem_expr, needle, elem_type)
	mut loop_body := t.take_pending_since(pending_start)
	result := t.make_ident(result_name)
	value := if contains { t.make_bool_literal(true) } else { t.make_ident(idx_name) }
	then_block := t.make_block_skip_scope_drops([t.make_assign(result, value), t.make_added_break()])
	loop_body << t.make_if_with_skip_ownership_drops(eq_expr, then_block, t.make_empty())
	prefix << t.make_for_stmt(init, cond, post, loop_body, src)
	needle_temp := t.autofree_membership_needle_temp(needle_id, needle, name, elem_type)
	if needle_temp.len > 0 {
		prefix << t.make_call_stmt('drop_owned', [t.make_ident(needle_temp)])
	}
	t.pending_stmts << prefix
	return t.make_ident(result_name)
}

// autofree_membership_needle_temp returns the generated temporary holding a fresh
// needle for `contains`/`index`/`in`, which the lowered loop only compares and
// therefore must release when it finishes.
fn (t &Transformer) autofree_membership_needle_temp(source_id NodeId, needle NodeId, name string, elem_type_id u32) string {
	if isnil(t.tc) || !t.tc.autofree_mode || t.cur_fn_manualfree || t.cur_fn_value_semantics {
		return ''
	}
	if !t.tc.ownership_type_requires_destruction(t.tc.parse_type(elem_type_id)) {
		return ''
	}
	if !t.tc.ownership_fresh_argument(source_id, t.autofree_generic_return_spec(source_id, false)) {
		return ''
	}
	temp := t.a.node(needle)
	if temp.kind != .ident || !temp.value.starts_with('__${name}_needle_') {
		return ''
	}
	return temp.value
}

// stable_array_expr_for_membership
// supports helper handling in transform.
fn (mut t Transformer) stable_array_expr_for_membership(id NodeId, raw_type_id u32, clean_type_id u32) NodeId {
	// Route a value `match`/`if` container through value lowering (e.g.
	// `needle in (match node { ... get_values(node)! ... })`); otherwise the propagating
	// arm tail is lowered in a value-less statement context and emits an empty expression.
	// `transform_value_operand` is a no-op for the common non-branch containers.
	mut expr := t.transform_value_operand(id)
	if t.membership_container_is_pointer_array(raw_type_id) {
		// A `mut` map/array loop binding is stored as a pointer, but reading it
		// as a value already dereferences that storage. Only add the read when
		// the transformed operand still is the pointer itself.
		expr_type := t.node_type(expr)
		if expr_type == 0 || is_pointer_type(expr_type) {
			expr = t.make_prefix(.mul, expr)
		}
	}
	mut storage_type := clean_type_id
	transformed_type := t.membership_container_type(t.node_type(expr))
	if transformed_type != storage_type && decl_type_is_usable(transformed_type)
		&& !t.generic_arg_is_unresolved(transformed_type) {
		storage_type = transformed_type
	}
	return t.stable_transformed_expr_for_reuse(expr, storage_type, 'in_arr')
}

fn (mut t Transformer) stable_membership_needle(id NodeId, elem_type_id u32, prefix string, snapshot bool) NodeId {
	if t.is_interface_type(elem_type_id) && !t.membership_type_is_pointer(elem_type_id) {
		// Resolve a generic needle's concrete type before equality boxes it as an interface.
		// Boxing the original expression can retain an unresolved generic payload type.
		return if snapshot {
			t.snapshot_expr_for_reuse(id)
		} else {
			t.stable_expr_for_reuse(id)
		}
	}
	expr := t.transform_expr_for_type(id, elem_type_id)
	return if snapshot {
		t.snapshot_transformed_expr_for_reuse(expr, elem_type_id, prefix)
	} else {
		t.stable_transformed_expr_for_reuse(expr, elem_type_id, prefix)
	}
}

fn (t &Transformer) resolved_membership_element_type(base NodeId, fallback_id u32) u32 {
	base_type := t.membership_container_type(t.node_type(base))
	if is_array_type(base_type) && decl_type_is_usable(base_type)
		&& !t.generic_arg_is_unresolved(base_type) {
		elem := raw_base(base_type)
		if elem != fallback_id { return elem }
	}
	return fallback_id
}

enum EqualityTypeVisitKind {
	struct_type
	interface_type
}

struct EqualityTypeVisit {
	typ  u32
	kind EqualityTypeVisitKind
}

// make_membership_eq_expr builds make membership eq expr data for transform.
fn (mut t Transformer) make_membership_eq_expr(lhs NodeId, rhs NodeId, elem_type_id u32) NodeId {
	return t.make_membership_eq_expr_with_seen(lhs, rhs, elem_type_id, []EqualityTypeVisit{})
}

fn (mut t Transformer) make_membership_eq_expr_with_seen(lhs NodeId, rhs NodeId, elem_type_id u32, seen []EqualityTypeVisit) NodeId {
	if t.membership_type_is_pointer(elem_type_id) {
		clean_ptr_id := t.membership_container_type(elem_type_id)

		if t.is_sum_type_name(clean_ptr_id) {
			lhs_value := t.make_deref(lhs, clean_ptr_id)
			rhs_value := t.make_deref(rhs, clean_ptr_id)
			return t.make_sum_semantic_eq_expr(lhs_value, rhs_value, clean_ptr_id, seen)
		}
		return t.make_infix(.eq, lhs, rhs)
	}
	mut clean := t.membership_container_type(elem_type_id)
	if clean != 0 {
		pointer_type := pointer_to(clean)
		if t.node_type(lhs) == pointer_type {
			lhs_value := t.make_deref(lhs, clean)
			return t.make_membership_eq_expr_with_seen(lhs_value, rhs, elem_type_id, seen)
		}
		if t.node_type(rhs) == pointer_type {
			rhs_value := t.make_deref(rhs, clean)
			return t.make_membership_eq_expr_with_seen(lhs, rhs_value, elem_type_id, seen)
		}
	}
	if clean == flat.source_type_string {
		return t.make_call_typed('string__eq', [lhs, rhs], flat.source_type_bool)
	}
	// clean_map_type unwraps options, so compare presence before the map payload.
	if t.is_optional_type_name(clean) {
		return t.make_optional_semantic_eq_expr(lhs, rhs, clean, clean, seen)
	}
	map_type_id := t.clean_map_type(clean)
	map_type_shape := source_type_shape(map_type_id)
	if map_type_shape.has(.map_type) {
		_, value_type := t.map_type_parts(map_type_id)

		if value_type != 0 && t.map_value_needs_element_eq(value_type) {
			src := if t.valid_node_id(lhs) {
				t.a.nodes[lhs]
			} else {
				Node{}
			}
			return t.make_map_elementwise_eq_call_with_seen(lhs, rhs, map_type_id, src, seen)
		}
		return t.make_call_typed('map_map_eq', [lhs, rhs], flat.source_type_bool)
	}
	if is_array_type(clean) {
		inner := raw_base(clean)
		if inner == flat.source_type_string {
			return t.make_call_typed('__v_array_eq_string', [lhs, rhs], flat.source_type_bool)
		}
		if t.array_elem_needs_element_eq(inner) {
			src := if t.valid_node_id(lhs) {
				t.a.nodes[lhs]
			} else {
				Node{}
			}
			return t.make_array_elementwise_eq_call_with_seen(lhs, rhs, inner, clean, clean, src, seen)
		}
		if is_array_type(inner) {
			return t.make_call_typed('__v_array_eq_array', [lhs, rhs,
				t.make_int_literal(array_nested_eq_depth(clean))], flat.source_type_bool)
		}
		return t.make_call_typed('__v_array_eq_raw', [lhs, rhs, t.make_sizeof_type(inner)], flat.source_type_bool)
	}
	if t.is_fixed_array_type(clean) {
		clean = t.resolved_fixed_array_canonical_type(clean)
		if t.type_needs_semantic_eq(clean) {
			if fixed_eq := t.make_fixed_array_elementwise_eq_expr_with_seen(lhs, rhs, clean, seen) {
				return fixed_eq
			}
		}
		lhs_value := t.stable_transformed_expr_for_reuse(lhs, clean, 'fixed_eq_lhs')
		rhs_value := t.stable_transformed_expr_for_reuse(rhs, clean, 'fixed_eq_rhs')
		cmp := t.make_call_typed('C.memcmp', [t.fixed_array_memcmp_addr(lhs_value),
			t.fixed_array_memcmp_addr(rhs_value), t.make_sizeof_type(clean)], flat.source_type_int)
		return t.make_infix(.eq, cmp, t.make_int_literal(0))
	}
	if t.is_sum_type_name(clean) { return t.make_sum_semantic_eq_expr(lhs, rhs, clean, seen) }
	if t.is_interface_type(clean) {
		if rhs_boxed := t.box_membership_interface_eq_rhs(rhs, clean) {
			return t.make_interface_semantic_eq_expr(lhs, rhs_boxed, clean, seen)
		}
		return t.make_interface_semantic_eq_expr(lhs, rhs, clean, seen)
	}
	struct_type := t.struct_lookup_name(clean)
	if struct_type != 0 {
		if method_name := t.struct_operator_fn_name(struct_type, '==') {
			t.mark_fn_used_name(method_name)
			return t.make_call_typed(method_name, [lhs, rhs], flat.source_type_bool)
		}
		if EqualityTypeVisit{ typ: struct_type, kind: .struct_type } in seen {
			return t.make_recursive_struct_eq_expr(lhs, rhs, struct_type)
		}
		if field_eq := t.make_struct_value_eq_expr(lhs, rhs, struct_type, seen) {
			return field_eq
		}
		cmp := t.make_call_typed('C.memcmp', [t.make_prefix(.amp, lhs), t.make_prefix(.amp, rhs),
			t.make_sizeof_type(struct_type)], flat.source_type_int)
		return t.make_infix(.eq, cmp, t.make_int_literal(0))
	}
	return t.make_infix(.eq, lhs, rhs)
}

// A repeated struct type needs a runtime call, rather than another inline
// expansion or a byte comparison of its strings and container descriptors.
fn (mut t Transformer) make_recursive_struct_eq_expr(lhs NodeId, rhs NodeId, struct_type_id u32) NodeId {
	// Name and type the helper after the `main.` lock of a bare main struct that an
	// imported module also declares, or the helper would compare the module's type.
	locked_type_id := t.lock_colliding_main_generic_type_text(struct_type_id, t.cur_module)
	struct_type := source_type_name(locked_type_id)
	helper_module := if t.sum_eq_helper_module.len > 0 {
		t.sum_eq_helper_module
	} else if t.validating_generic_spec {
		'main'
	} else if t.cur_module.len > 0 {
		t.cur_module
	} else {
		'main'
	}
	base := '__v_struct_eq_${c_name(struct_type)}'
	helper := if helper_module == 'main' { '${base}__v_program' } else { base }
	if helper !in t.sum_eq_types {
		t.sum_eq_types[helper] = SumEqRequest{
			struct_name:   locked_type_id
			module:        t.cur_module
			file:          t.cur_file
			helper_module: helper_module
		}
	}
	// The helper takes both structs by reference: by value, every comparison copies
	// them into its arguments, and tcc's arm64 backend crashes passing a struct larger
	// than about 4 KB by value.
	lhs_addr := t.struct_eq_operand_addr(t.struct_equality_operand(lhs, locked_type_id, 'struct_eq_lhs'), locked_type_id)
	rhs_addr := t.struct_eq_operand_addr(t.struct_equality_operand(rhs, locked_type_id, 'struct_eq_rhs'), locked_type_id)
	t.mark_fn_used_name(helper)
	return t.make_call_typed(helper, [lhs_addr, rhs_addr], flat.source_type_bool)
}

// struct_eq_operand_addr returns the address of a stable struct equality operand.
// A struct literal is addressed as its C compound literal rather than through a
// temp, so it stays in the comparison, where a failed assert reads its value.
fn (mut t Transformer) struct_eq_operand_addr(value NodeId, typ_id u32) NodeId {
	if value >= 0 && t.a.nodes[value].kind == .struct_init {
		// `&` directly on a struct literal would allocate it on the heap.
		paren := t.make_paren(value)
		t.annotate(paren, typ_id)
		return t.make_prefix(.amp, paren)
	}
	return t.runtime_addr(value, typ_id)
}

// A flat struct with more fields than this still compares through its helper.
const struct_eq_inline_field_limit = 16

// make_struct_value_eq_expr compares two struct values. A struct with a nested
// aggregate field calls its out-of-line helper; that helper's body compares its
// own fields and calls the helpers of nested aggregates in turn. Expanding the
// nested comparisons inline repeated whole object graphs at every comparison:
// one `==` on two references to a large struct produced megabytes of C.
// Helpers are requested only by comparisons that are transformed, so a struct
// that is never compared gets none. Interface comparisons stay inline only when
// their cycle fallback needs the current expansion's visited interfaces. C and
// anonymous structs stay inline as well: an anonymous struct nested in a C struct
// is an unnamed C struct, which a helper over the V type cannot take.
fn (mut t Transformer) make_struct_value_eq_expr(lhs NodeId, rhs NodeId, struct_type_id u32, seen []EqualityTypeVisit) ?NodeId {
	struct_type := t.lock_colliding_main_generic_type_text(struct_type_id, t.cur_module)
	if struct_eq_type_is_c_or_anonymous(struct_type) || t.struct_eq_is_flat(struct_type_id)
		|| t.struct_eq_reaches_seen_interface(struct_type_id, seen) {
		return t.make_struct_field_eq_expr_with_seen(lhs, rhs, struct_type_id, seen)
	}
	t.lookup_struct_info(struct_type) or { return none }
	return t.make_recursive_struct_eq_expr(lhs, rhs, struct_type_id)
}

// struct_eq_reaches_seen_interface checks whether outlining a struct comparison
// would lose an interface cycle cutoff. Walk types once instead of expanding
// every implementer's fields along every path through an acyclic interface graph.
fn (t &Transformer) struct_eq_reaches_seen_interface(struct_type_id u32, seen []EqualityTypeVisit) bool {
	if !seen.any(it.kind == .interface_type) { return false }
	mut pending := [struct_type_id]
	mut visited := map[u32]bool{}
	for pending.len > 0 {
		typ := pending.pop()
		if t.membership_type_is_pointer(typ) { continue }
		clean := t.membership_container_type(typ)
		if clean == 0 || clean in visited { continue }
		visited[clean] = true
		map_type := t.clean_map_type(clean)
		if is_map_type(map_type) {
			_, value_type := t.map_type_parts(map_type)
			pending << value_type
			continue
		}
		if is_array_type(clean) {
			pending << raw_base(clean)
			continue
		}
		if t.is_fixed_array_type(clean) {
			pending << fixed_array_elem_type(t.resolved_fixed_array_canonical_type(clean))
			continue
		}
		if t.is_optional_type_name(clean) {
			mut base := t.normalize_type_alias(t.optional_base_type(clean))
			if is_pointer_type(base) {
				pointee := raw_base(base)
				// Optional struct pointers compare their payloads by value.
				if t.struct_lookup_name(pointee) != 0 {
					base = pointee
				}
			}
			pending << base
			continue
		}
		// Sum equality already crosses a helper boundary and resets `seen`.
		if t.is_sum_type_name(clean) { continue }
		iface := t.resolve_interface_type_name(clean)
		if iface != 0 {
			if EqualityTypeVisit{ typ: iface, kind: .interface_type } in seen {
				return true
			}
			impl_names := if t.is_builtin_ierror_interface_name(iface) {
				t.tc.ierror_impl_names()
			} else {
				t.interface_impl_index_for_transform(iface).names.ids
			}
			for impl in impl_names {
				// Only boxed types participate in the emitted interface dispatch.
				if t.interface_boxed_type_marked(iface, impl) {
					pending << impl
				}
			}
			continue
		}
		struct_name := t.struct_lookup_name(clean)
		if struct_name == 0 { continue }
		if _ := t.struct_operator_fn_name(struct_name, '==') { continue }
		struct_type := t.lock_colliding_main_generic_type_text(struct_name, t.cur_module)
		info := t.lookup_struct_info(struct_type) or { continue }
		for field in info.fields {
			pending << t.lookup_struct_field_type(struct_type, field.name) or {
				if field.typ != 0 { field.typ } else { field.raw_typ }
			}
		}
	}
	return false
}

fn struct_eq_type_is_c_or_anonymous(struct_type u32) bool {
	name := source_type_name(struct_type)
	short := name.all_after_last('.')
	return name.starts_with('C.') || short.starts_with('AnonStruct_') || short.starts_with('AnonUnion_')
}

// struct_eq_is_flat reports whether every field of a struct compares directly:
// scalars, enums and fixed arrays of them, pointers (by identity) and strings.
// A struct that cannot be looked up keeps the inline path and its fallbacks.
fn (t &Transformer) struct_eq_is_flat(struct_type_id u32) bool {
	struct_type := t.lock_colliding_main_generic_type_text(struct_type_id, t.cur_module)
	info := t.lookup_struct_info(struct_type) or { return true }
	if info.fields.len > struct_eq_inline_field_limit { return false }
	for field in info.fields {
		field_type := t.lookup_struct_field_type(struct_type, field.name) or {
			if field.typ != 0 { field.typ } else { field.raw_typ }
		}
		if t.membership_type_is_pointer(field_type)
			|| t.membership_container_type(field_type) == flat.source_type_string {
			continue
		}
		if t.type_needs_semantic_eq(field_type) { return false }
	}
	return true
}

fn (mut t Transformer) box_membership_interface_eq_rhs(rhs NodeId, interface_type_id u32) ?NodeId {
	iface_id := t.resolve_interface_type_name(interface_type_id)

	if iface_id == 0 { return none }
	if rhs_iface := t.transform_interface_value_for_type(rhs, iface_id, true) {
		if rhs_iface != rhs { return rhs_iface }
	}
	return none
}

fn (mut t Transformer) make_sum_semantic_eq_expr(lhs NodeId, rhs NodeId, sum_type_id u32, seen []EqualityTypeVisit) NodeId {
	_ = seen
	clean_sum_source_id, variants_source_ids_2 := t.sum_eq_type_and_variants(t.trim_pointer_type(sum_type_id)) or {
		return t.make_memcmp_eq_expr(lhs, rhs, sum_type_id, 'eq')
	}
	clean_sum := source_type_name(clean_sum_source_id)

	if operator := t.struct_operator_fn_name(clean_sum_source_id, '==') {
		t.mark_fn_used_name(operator)
		return t.make_call_typed(operator, [lhs, rhs], flat.source_type_bool)
	}
	if variants_source_ids_2.len == 0 { return t.make_memcmp_eq_expr(lhs, rhs, sum_type_id, 'eq') }
	// A concrete generic specialization is emitted in main even while it is
	// transformed under its declaring module's type-resolution context.
	helper_module := if t.sum_eq_helper_module.len > 0 {
		t.sum_eq_helper_module
	} else if t.validating_generic_spec {
		'main'
	} else if t.cur_module.len > 0 {
		t.cur_module
	} else {
		'main'
	}
	helper := sum_eq_helper_name_in_module(clean_sum, helper_module)
	if helper !in t.sum_eq_types {
		t.sum_eq_types[helper] = SumEqRequest{
			sum_name:      clean_sum_source_id
			module:        t.cur_module
			file:          t.cur_file
			helper_module: helper_module
		}
	}
	t.mark_fn_used_name(helper)
	return t.make_call_typed(helper, [lhs, rhs], flat.source_type_bool)
}

fn (t &Transformer) sum_eq_type_and_variants(sum_type_id u32) ?(u32, []u32) {
	clean := t.normalize_type_alias(sum_type_id)
	if clean == 0 { return none }
	if variants := t.sum_eq_variants(clean) { return clean, variants }
	resolved := t.resolve_sum_name(clean)
	if resolved != clean {
		if variants := t.sum_eq_variants(resolved) { return resolved, variants }
	}
	return none
}

fn (t &Transformer) sum_eq_variants(sum_name_id u32) ?[]u32 {
	if sum_name_id == u32(0) { return none }
	if variants_source_ids := t.sum_types.type_ids(sum_name_id) {
		return variants_source_ids.clone()
	}
	variants_source_ids := t.concrete_sum_variants_for_candidate(sum_name_id).clone()

	if variants_source_ids.len > 0 { return variants_source_ids.clone() }
	return none
}

// sum_eq_helper_name is the global C-level name of the synthesized deep-equality
// helper for a sum type.
pub fn sum_eq_helper_name(sum_name string) string {
	return '__v_sum_eq_${c_name(sum_name)}'
}

// sum_eq_helper_name_in_module keeps program-specific helpers distinct from the
// same stable helper already supplied by an imported module-cache object.
fn sum_eq_helper_name_in_module(sum_name string, helper_module string) string {
	base := sum_eq_helper_name(sum_name)
	if helper_module == 'main' {
		return '${base}__v_program'
	}
	return base
}

// synthesize_sum_eq_helpers generates requested sum and recursive struct
// equality helpers. Building one helper body can request more nested aggregate
// helpers, so this drains a worklist. Runs
// serially on the merged AST (workers only record names). Returns the names
// newly marked used while building the helper bodies (e.g. a payload struct's
// overloaded `==`), so the caller can run them through the late-used-fn pass —
// synthesis happens after that pass, so such functions would otherwise miss
// body transformation.
pub fn (mut t Transformer) synthesize_sum_eq_helpers() []string {
	old_module := t.cur_module
	old_file := t.cur_file
	old_helper_module := t.sum_eq_helper_module
	old_tc_module := if isnil(t.tc) { '' } else { t.tc.cur_module }
	old_tc_file := if isnil(t.tc) { '' } else { t.tc.cur_file }
	old_temp_counter := t.temp_counter
	was_log_active := t.used_fns_log_active
	log_start := t.used_fns_log.len
	t.used_fns_log_active = true
	for {
		mut pending := []string{}
		for helper, req in t.sum_eq_types {
			if helper in t.sum_eq_synthesized { continue }
			if helper in t.fn_ret_types.ids {
				// already synthesized by an earlier Transformer over this AST
				t.sum_eq_synthesized[helper] = true
				continue
			}
			if req.sum_name != 0 || req.struct_name != 0 {
				pending << helper
			}
		}
		if pending.len == 0 { break }
		pending.sort()
		for helper in pending {
			t.sum_eq_synthesized[helper] = true
			req := t.sum_eq_types[helper] or { SumEqRequest{} }
			t.cur_module = req.module
			t.cur_file = req.file
			t.sum_eq_helper_module = if req.helper_module.len > 0 {
				req.helper_module
			} else if req.module.len > 0 {
				req.module
			} else {
				'main'
			}
			if !isnil(t.tc) {
				t.tc.cur_module = req.module
				t.tc.cur_file = req.file
			}
			// A helper is a function of its own: number its temporaries from zero,
			// not from whatever the transform lowered before it.
			t.temp_counter = 0
			if req.struct_name != 0 {
				t.build_struct_eq_helper_fn(req.struct_name, helper)
			} else {
				t.build_sum_eq_helper_fn(req.sum_name, helper)
			}
		}
	}
	new_names := t.finish_helper_log(log_start, was_log_active)
	t.cur_module = old_module
	t.cur_file = old_file
	t.temp_counter = old_temp_counter
	t.sum_eq_helper_module = old_helper_module
	if !isnil(t.tc) {
		t.tc.cur_module = old_tc_module
		t.tc.cur_file = old_tc_file
	}
	return new_names
}

// build_struct_eq_helper_fn appends `fn __v_struct_eq_<T>(a &T, b &T) bool`, which
// compares the fields of `*a` and `*b` through the references, without copying.
fn (mut t Transformer) build_struct_eq_helper_fn(struct_type_id u32, helper string) {
	saved_pending := t.pending_stmts
	t.pending_stmts = []NodeId{}
	ref_type_id := pointer_to(struct_type_id)
	param_a := t.add_typed_value(.param, '__struct_eq_a', ref_type_id)
	param_b := t.add_typed_value(.param, '__struct_eq_b', ref_type_id)
	lhs := t.make_ident_typed('__struct_eq_a', ref_type_id)
	rhs := t.make_ident_typed('__struct_eq_b', ref_type_id)
	eq := t.make_struct_fields_eq_expr(lhs, rhs, struct_type_id, []EqualityTypeVisit{}) or {
		t.pending_stmts = saved_pending
		return
	}
	mut stmts := t.pending_stmts.clone()
	stmts << t.make_return(eq, flat.source_type_bool)
	t.pending_stmts = saved_pending
	helper_module := if t.sum_eq_helper_module.len > 0 { t.sum_eq_helper_module } else { 'main' }
	t.add_generated_fn_decl_context(helper_module)
	start := t.a.children.len
	t.a.children << param_a
	t.a.children << param_b
	t.a.children << stmts
	fn_decl := t.a.add_node(Node{
		kind:           .fn_decl
		value:          helper
		typ:            flat.source_type_bool
		children_start: i32(start)
		children_count: flat.child_count(2 + stmts.len)
	})
	t.ensure_node_context_map_capacity()
	t.mark_node_context(fn_decl, helper_module, t.cur_file)
	t.register_sum_eq_helper_signature(helper, ref_type_id)
}

// build_sum_eq_helper_fn appends `fn __v_sum_eq_<Sum>(a Sum, b Sum) bool` to the
// AST: tags must match, then the active variant's inline payload is selected and compared
// by value (recursing through the usual membership-eq machinery, which routes
// nested sum types back through their own helpers).
fn (mut t Transformer) build_sum_eq_helper_fn(clean_sum_id u32, helper string) {
	variants := t.sum_eq_variants(clean_sum_id) or { return }
	if variants.len == 0 { return }
	saved_pending := t.pending_stmts
	t.pending_stmts = []NodeId{}
	param_a := t.add_typed_value(.param, '__sum_eq_a', clean_sum_id)
	param_b := t.add_typed_value(.param, '__sum_eq_b', clean_sum_id)
	mut stmts := []NodeId{}
	lhs_value := t.make_ident_typed('__sum_eq_a', clean_sum_id)
	rhs_value := t.make_ident_typed('__sum_eq_b', clean_sum_id)
	tag_ne := t.make_infix(.ne, t.make_sum_tag_selector(lhs_value, .dot), t.make_sum_tag_selector(rhs_value, .dot))
	ret_false := t.make_return(t.make_bool_literal(false), flat.source_type_bool)
	stmts << t.make_if(tag_ne, t.make_block([ret_false]), t.make_empty())
	result_name := t.new_temp('sum_eq_res')
	stmts << t.make_decl_assign_typed(result_name, t.make_bool_literal(true), flat.source_type_bool)
	for variant in variants {
		qv_id := t.resolve_variant(clean_sum_id, variant)
		qv := source_type_name(qv_id)
		if qv_id == 0 { continue }
		field := sum_field_name(qv)
		lhs_payload := t.make_selector_op(lhs_value, field, qv_id, .dot)
		rhs_payload := t.make_selector_op(rhs_value, field, qv_id, .dot)
		pending_start := t.pending_stmts.len
		payload_eq := if t.is_sum_type_name(qv_id) && t.resolve_sum_name(qv_id) == clean_sum_id {
			// a variant that aliases back to this same sum: recurse via the helper
			t.make_call_typed(helper, [lhs_payload, rhs_payload], flat.source_type_bool)
		} else {
			t.make_membership_eq_expr_with_seen(lhs_payload, rhs_payload, qv_id, []EqualityTypeVisit{})
		}
		mut body_stmts := t.take_pending_since(pending_start)
		set_false := t.make_assign(t.make_ident(result_name), t.make_bool_literal(false))
		body_stmts << t.make_if(t.make_prefix(.not, t.make_paren(payload_eq)), t.make_block([
			set_false,
		]), t.make_empty())
		guard := t.make_infix(.logical_and, t.make_ident(result_name), t.make_sum_is_check(lhs_value, clean_sum_id, clean_sum_id, variant))
		stmts << t.make_if(guard, t.make_block(body_stmts), t.make_empty())
	}
	ret_result := t.make_ident(result_name)
	t.annotate(ret_result, flat.source_type_bool)
	stmts << t.make_return(ret_result, flat.source_type_bool)
	t.pending_stmts = saved_pending
	// Keep the helper in its request's output segment. This is normally the requesting
	// module, but program-specific generic specializations and their nested helpers use
	// main even though their bodies are resolved under the declaring module.
	helper_module := if t.sum_eq_helper_module.len > 0 { t.sum_eq_helper_module } else { 'main' }
	t.add_generated_fn_decl_context(helper_module)
	start := t.a.children.len
	t.a.children << param_a
	t.a.children << param_b
	t.a.children << stmts
	fn_decl := t.a.add_node(Node{
		kind:           .fn_decl
		value:          helper
		typ:            flat.source_type_bool
		children_start: i32(start)
		children_count: flat.child_count(2 + stmts.len)
	})
	t.ensure_node_context_map_capacity()
	t.mark_node_context(fn_decl, helper_module, t.cur_file)
	t.register_sum_eq_helper_signature(helper, clean_sum_id)
}

fn (t &Transformer) sum_variant_is_direct_pointer(variant_id u32) bool {
	clean := t.trimmed_alias_type(variant_id)
	return is_pointer_type(clean) || is_builtin_pointer(clean)
}

fn (mut t Transformer) register_sum_eq_helper_signature(helper string, clean_sum_id u32) {
	t.set_fn_ret_type(helper, flat.source_type_bool)
	t.mark_fn_used_name(helper)
	if !isnil(t.tc) {
		t.tc.ensure_private_transform_signatures()
		ret := t.tc.parse_type(flat.source_type_bool)
		params := [*t.tc.parse_type(clean_sum_id), *t.tc.parse_type(clean_sum_id)]
		t.tc.register_generated_fn_return_type(helper, ret)
		t.tc.register_generated_fn_param_types(helper, params.clone())
		t.tc.fn_variadic[helper] = false
		t.tc_signature_names_log << helper
	}
}

fn (mut t Transformer) make_memcmp_eq_expr(lhs NodeId, rhs NodeId, typ_id u32, prefix string) NodeId {
	lhs_value := t.stable_transformed_expr_for_reuse(lhs, typ_id, '${prefix}_lhs')
	rhs_value := t.stable_transformed_expr_for_reuse(rhs, typ_id, '${prefix}_rhs')
	cmp := t.make_call_typed('C.memcmp', [t.fixed_array_memcmp_addr(lhs_value),
		t.fixed_array_memcmp_addr(rhs_value), t.make_sizeof_type(typ_id)], flat.source_type_int)
	return t.make_infix(.eq, cmp, t.make_int_literal(0))
}

fn (mut t Transformer) fixed_array_memcmp_addr(expr NodeId) NodeId {
	if t.valid_node_id(expr) {
		node := t.node_value(expr)
		if node.kind == .ident && t.fixed_array_param_values[node.value] { return expr }
	}
	return t.make_prefix(.amp, expr)
}

fn (mut t Transformer) make_optional_semantic_eq_expr(lhs NodeId, rhs NodeId, lhs_opt_type_id u32, rhs_opt_type_id u32, seen []EqualityTypeVisit) NodeId {
	lhs_value := t.stable_transformed_expr_for_reuse(lhs, lhs_opt_type_id, 'opt_eq_lhs')
	rhs_value := t.stable_transformed_expr_for_reuse(rhs, rhs_opt_type_id, 'opt_eq_rhs')
	lhs_ok := t.make_selector(lhs_value, 'ok', flat.source_type_bool)
	rhs_ok := t.make_selector(rhs_value, 'ok', flat.source_type_bool)
	ok_same := t.make_infix(.eq, lhs_ok, rhs_ok)
	lhs_value_type := t.optional_base_type(lhs_opt_type_id)
	rhs_value_type := t.optional_base_type(rhs_opt_type_id)
	if !is_nonvoid_type(lhs_value_type) {
		return ok_same
	}
	rhs_field_type := (if rhs_value_type == 0 {
		lhs_value_type
	} else {
		rhs_value_type
	})
	lhs_value_field := t.make_selector(lhs_value, 'value', lhs_value_type)
	rhs_value_field := t.make_selector(rhs_value, 'value', rhs_field_type)
	pending_start := t.pending_stmts.len
	lhs_payload_type := t.normalize_type_alias(lhs_value_type)
	rhs_payload_type_shape := source_type_shape(t.normalize_type_alias(rhs_field_type))
	lhs_pointee := if is_pointer_type(lhs_payload_type)
		&& rhs_payload_type_shape.has(.pointer) {
		raw_base(lhs_payload_type)
	} else {
		u32(0)
	}
	value_eq := if lhs_pointee != 0 && t.struct_lookup_name(lhs_pointee) != 0 {
		t.make_optional_pointer_payload_eq_expr(lhs_value_field, rhs_value_field, lhs_pointee, seen)
	} else {
		t.make_membership_eq_expr_with_seen(lhs_value_field, rhs_value_field, lhs_value_type, seen)
	}
	mut body_stmts := t.take_pending_since(pending_start)
	if body_stmts.len == 0 {
		ok_or_value_eq := t.make_infix(.logical_or, t.make_prefix(.not, t.make_selector(lhs_value, 'ok', flat.source_type_bool)), value_eq)
		return t.make_infix(.logical_and, ok_same, ok_or_value_eq)
	}
	result_name := t.new_temp('opt_eq')
	t.pending_stmts << t.make_decl_assign_typed(result_name, ok_same, flat.source_type_bool)
	compare_values := t.make_infix(.logical_and, t.make_ident(result_name), t.make_selector(lhs_value, 'ok', flat.source_type_bool))
	set_false := t.make_assign(t.make_ident(result_name), t.make_bool_literal(false))
	body_stmts << t.make_if(t.make_prefix(.not, t.make_paren(value_eq)), t.make_block([
		set_false,
	]), t.make_empty())
	t.pending_stmts << t.make_if(compare_values, t.make_block(body_stmts), t.make_empty())
	result := t.make_ident(result_name)
	t.annotate(result, flat.source_type_bool)
	return result
}

fn (mut t Transformer) make_optional_pointer_payload_eq_expr(lhs NodeId, rhs NodeId, pointee_type_id u32, seen []EqualityTypeVisit) NodeId {
	ptr_same := t.make_infix(.eq, lhs, rhs)
	result_name := t.new_temp('opt_ptr_eq')
	t.pending_stmts << t.make_decl_assign_typed(result_name, ptr_same, flat.source_type_bool)
	lhs_non_nil := t.make_infix(.ne, lhs, t.a.add(.nil_literal))
	rhs_non_nil := t.make_infix(.ne, rhs, t.a.add(.nil_literal))
	both_non_nil := t.make_infix(.logical_and, lhs_non_nil, rhs_non_nil)
	compare_pointees := t.make_infix(.logical_and, t.make_prefix(.not, t.make_ident(result_name)), both_non_nil)
	lhs_value := t.make_deref(lhs, pointee_type_id)
	rhs_value := t.make_deref(rhs, pointee_type_id)
	pending_start := t.pending_stmts.len
	pointee_eq := t.make_membership_eq_expr_with_seen(lhs_value, rhs_value, pointee_type_id, seen)
	mut body_stmts := t.take_pending_since(pending_start)
	body_stmts << t.make_named_assign(result_name, pointee_eq)
	t.pending_stmts << t.make_if(compare_pointees, t.make_block(body_stmts), t.make_empty())
	result := t.make_ident(result_name)
	t.annotate(result, flat.source_type_bool)
	return result
}

fn (t &Transformer) array_elem_needs_element_eq(elem_type_id u32) bool {
	if t.membership_type_is_pointer(elem_type_id) { return false }
	clean := t.membership_container_type(elem_type_id)
	// Signed zeros compare equal even though their representations differ.
	if is_float_type(clean) { return true }
	return clean != flat.source_type_string && t.type_needs_semantic_eq(clean)
}

fn (t &Transformer) map_value_needs_element_eq(value_type_id u32) bool {
	if t.membership_type_is_pointer(value_type_id) { return false }
	clean_id := t.membership_container_type(value_type_id)

	// Float equality is semantic: +0.0 and -0.0 compare equal even though their
	// representations differ, so the raw map equality helper cannot compare them.
	if is_float_type(clean_id) { return true }
	return t.is_fixed_array_type(clean_id) || t.type_needs_semantic_eq(clean_id)
}

fn (t &Transformer) type_needs_semantic_eq(typ_id u32) bool {
	if t.membership_type_is_pointer(typ_id) { return false }
	clean_id := t.membership_container_type(typ_id)
	if clean_id == flat.source_type_string || is_map_type(t.clean_map_type(clean_id)) {
		return true
	}
	if is_array_type(clean_id) {
		// A dynamic array is a descriptor that points at its elements. Comparing the
		// descriptor bytes only compares storage addresses, even when its elements
		// are primitive and can themselves use raw equality.
		return true
	}
	if t.is_fixed_array_type(clean_id) {
		elem_type := fixed_array_elem_type(clean_id)
		return elem_type != 0 && (is_float_type(t.normalize_type_alias(elem_type))
			|| t.type_needs_semantic_eq(elem_type))
	}
	if t.is_optional_type_name(clean_id) || t.is_interface_type(clean_id) {
		return true
	}
	return t.struct_lookup_name(clean_id) != 0 || t.is_sum_type_name(clean_id)
}

fn (mut t Transformer) make_array_elementwise_eq_call(lhs NodeId, rhs NodeId, elem_type_id u32, lhs_type_id u32, rhs_type_id u32, src Node) NodeId {
	return t.make_array_elementwise_eq_call_with_seen(lhs, rhs, elem_type_id, lhs_type_id, rhs_type_id, src, []EqualityTypeVisit{})
}

fn (mut t Transformer) make_array_elementwise_eq_call_with_seen(lhs NodeId, rhs NodeId, elem_type_id u32, lhs_type_id u32, rhs_type_id u32, src Node, seen []EqualityTypeVisit) NodeId {
	mut clean_elem := t.membership_container_type(elem_type_id)
	if t.is_fixed_array_type(clean_elem) {
		clean_elem = t.resolved_fixed_array_canonical_type(clean_elem)
	}
	// A slice of a generic method's return can retain an unresolved element type.
	// Use the comparison's resolved element type for the slice temporary.
	lhs_storage_type := if t.is_range_index_expr(t.unwrap_parens(lhs)) {
		array_of(elem_type_id)
	} else {
		lhs_type_id
	}
	rhs_storage_type := if t.is_range_index_expr(t.unwrap_parens(rhs)) {
		array_of(elem_type_id)
	} else {
		rhs_type_id
	}
	lhs_value := t.stable_transformed_expr_for_reuse(lhs, lhs_storage_type, 'arr_eq_lhs')
	rhs_value := t.stable_transformed_expr_for_reuse(rhs, rhs_storage_type, 'arr_eq_rhs')
	result_name := t.new_temp('arr_eq')
	idx_name := t.new_temp('arr_eq_idx')
	len_eq := t.make_infix(.eq, t.make_selector(lhs_value, 'len', flat.source_type_int), t.make_selector(rhs_value, 'len', flat.source_type_int))
	t.pending_stmts << t.make_decl_assign_typed(result_name, len_eq, flat.source_type_bool)
	init := t.make_decl_assign_typed(idx_name, t.make_int_literal(0), flat.source_type_int)
	in_bounds := t.make_infix(.lt, t.make_ident(idx_name), t.make_selector(lhs_value, 'len', flat.source_type_int))
	cond := t.make_infix(.logical_and, t.make_ident(result_name), in_bounds)
	post := t.make_increment(idx_name)
	lhs_elem := t.array_get_value(lhs_value, t.make_ident(idx_name), clean_elem)
	rhs_elem := t.array_get_value(rhs_value, t.make_ident(idx_name), clean_elem)
	pending_start := t.pending_stmts.len
	elem_eq := t.make_membership_eq_expr_with_seen(lhs_elem, rhs_elem, clean_elem, seen)
	mut body_stmts := t.take_pending_since(pending_start)
	set_false := t.make_assign(t.make_ident(result_name), t.make_bool_literal(false))
	body_stmts << t.make_if(t.make_prefix(.not, t.make_paren(elem_eq)), t.make_block([
		set_false,
	]), t.make_empty())
	t.pending_stmts << t.make_for_stmt(init, cond, post, body_stmts, src)
	result := t.make_ident(result_name)
	t.annotate(result, flat.source_type_bool)
	return result
}

fn (mut t Transformer) make_fixed_array_elementwise_eq_expr_with_seen(lhs NodeId, rhs NodeId, fixed_type_id u32, seen []EqualityTypeVisit) ?NodeId {
	clean_fixed_type := t.resolved_fixed_array_canonical_type(fixed_type_id)
	elem_type := fixed_array_elem_type(clean_fixed_type)
	if elem_type == 0 { return none }
	lhs_value := t.stable_transformed_expr_for_reuse(lhs, clean_fixed_type, 'fixed_eq_lhs')
	rhs_value := t.stable_transformed_expr_for_reuse(rhs, clean_fixed_type, 'fixed_eq_rhs')
	result_name := t.new_temp('fixed_eq')
	idx_name := t.new_temp('fixed_eq_idx')
	t.pending_stmts << t.make_decl_assign_typed(result_name, t.make_bool_literal(true), flat.source_type_bool)
	init := t.make_decl_assign_typed(idx_name, t.make_int_literal(0), flat.source_type_int)
	cond := t.make_infix(.lt, t.make_ident(idx_name), t.make_fixed_array_len_expr(clean_fixed_type))
	post := t.make_increment(idx_name)
	lhs_elem := t.make_index(lhs_value, t.make_ident(idx_name), elem_type)
	rhs_elem := t.make_index(rhs_value, t.make_ident(idx_name), elem_type)
	pending_start := t.pending_stmts.len
	elem_eq := t.make_membership_eq_expr_with_seen(lhs_elem, rhs_elem, elem_type, seen)
	mut body_stmts := t.take_pending_since(pending_start)
	set_false := t.make_assign(t.make_ident(result_name), t.make_bool_literal(false))
	body_stmts << t.make_if(t.make_prefix(.not, t.make_paren(elem_eq)), t.make_block([
		set_false,
	]), t.make_empty())
	t.pending_stmts << t.make_for_stmt(init, t.make_infix(.logical_and, t.make_ident(result_name), cond), post, body_stmts, Node{})
	result := t.make_ident(result_name)
	t.annotate(result, flat.source_type_bool)
	return result
}

fn (mut t Transformer) make_map_elementwise_eq_call(lhs NodeId, rhs NodeId, map_type_id u32, src Node) NodeId {
	return t.make_map_elementwise_eq_call_with_seen(lhs, rhs, map_type_id, src, []EqualityTypeVisit{})
}

fn (mut t Transformer) make_map_elementwise_eq_call_with_seen(lhs NodeId, rhs NodeId, map_type_id u32, src Node, seen []EqualityTypeVisit) NodeId {
	key_type_source_id, raw_value_type := t.map_type_parts(map_type_id)

	value_type := (if t.is_fixed_array_type(raw_value_type) {
		t.resolved_fixed_array_canonical_type(raw_value_type)
	} else {
		raw_value_type
	})
	if key_type_source_id == 0 || value_type == 0 {
		return t.make_call_typed('v_map_map_eq', [lhs, rhs], flat.source_type_bool)
	}
	t.refine_contextual_map_ident_type(lhs, map_type_id)
	t.refine_contextual_map_ident_type(rhs, map_type_id)
	lhs_value := t.stable_transformed_expr_for_reuse(lhs, map_type_id, 'map_eq_lhs')
	rhs_value := t.stable_transformed_expr_for_reuse(rhs, map_type_id, 'map_eq_rhs')
	result_name := t.new_temp('map_eq')
	key_name := t.new_temp('map_eq_key')
	lhs_val_name := t.new_temp('map_eq_val')
	len_eq := t.make_infix(.eq, t.make_selector(lhs_value, 'len', flat.source_type_int), t.make_selector(rhs_value, 'len', flat.source_type_int))
	t.pending_stmts << t.make_decl_assign_typed(result_name, len_eq, flat.source_type_bool)
	t.set_var_type(key_name, t.map_key_storage_type(key_type_source_id))
	t.set_var_type(lhs_val_name, value_type)
	key_ident := t.make_ident(key_name)
	val_ident := t.make_ident(lhs_val_name)
	rhs_exists := t.make_map_exists_expr(rhs_value, map_type_id, key_name)
	mut body := []NodeId{}
	rhs_val := t.make_map_lookup_value(rhs_value, map_type_id, key_name, value_type, mut body)
	pending_start := t.pending_stmts.len
	value_eq := t.make_membership_eq_expr_with_seen(t.make_ident(lhs_val_name), rhs_val, value_type, seen)
	body << t.take_pending_since(pending_start)
	missing := t.make_prefix(.not, t.make_paren(rhs_exists))
	value_diff := t.make_prefix(.not, t.make_paren(value_eq))
	failed := t.make_infix(.logical_or, missing, value_diff)
	active := t.make_infix(.logical_and, t.make_ident(result_name), failed)
	set_false := t.make_assign(t.make_ident(result_name), t.make_bool_literal(false))
	body << t.make_if(active, t.make_block([set_false]), t.make_empty())
	start := t.a.children.len
	t.a.children << key_ident
	t.a.children << val_ident
	t.a.children << lhs_value
	t.a.children << body
	mut flags := flat.node_flag_skip_ownership_drops
	// Aggregate equality can call user operators that delete the current map key.
	// Keep its owned copy across those callbacks and the final existence lookup.
	clean_value_type := t.membership_container_type(value_type)

	if (clean_value_type == flat.source_type_string || !t.type_needs_semantic_eq(value_type))
		&& !(t.membership_type_is_pointer(value_type) && t.is_sum_type_name(clean_value_type)) {
		flags |= flat.node_flag_borrowed_map_key
	}
	t.pending_stmts << t.a.add_node(Node{
		kind:           .for_in_stmt
		children_start: start
		children_count: flat.child_count(3 + body.len)
		pos:            src.pos
		value:          '3'
		flags:          flags
	})
	result := t.make_ident(result_name)
	t.annotate(result, flat.source_type_bool)
	return result
}

fn (mut t Transformer) refine_contextual_map_ident_type(id NodeId, map_type_id u32) {
	node := t.checked_node(id) or { return }
	if node.kind != .ident || node.value.len == 0 { return }
	_, expected_value_type := t.map_type_parts(map_type_id)

	if expected_value_type in [u32(0), flat.source_type_void, flat.source_type_unknown]
		|| t.generic_arg_is_unresolved(expected_value_type) {
		return
	}
	actual_type := t.clean_map_type(t.var_type(node.value))

	_, actual_value_type := t.map_type_parts(actual_type)

	if actual_value_type !in [u32(0), flat.source_type_void, flat.source_type_unknown]
		&& !t.generic_arg_is_unresolved(actual_value_type) {
		return
	}
	t.set_var_type(node.value, map_type_id)
	t.annotate(id, map_type_id)
}

fn (mut t Transformer) make_struct_field_eq_expr_with_seen(lhs NodeId, rhs NodeId, struct_type_id u32, seen []EqualityTypeVisit) ?NodeId {
	struct_type := t.lock_colliding_main_generic_type_text(struct_type_id, t.cur_module)
	t.lookup_struct_info(struct_type) or { return none }
	lhs_value := t.struct_equality_operand(lhs, struct_type, 'struct_eq_lhs')
	rhs_value := t.struct_equality_operand(rhs, struct_type, 'struct_eq_rhs')
	return t.make_struct_fields_eq_expr(lhs_value, rhs_value, struct_type_id, seen)
}

// make_struct_fields_eq_expr compares the fields of two stable struct operands:
// values, or references whose fields are selected through them.
fn (mut t Transformer) make_struct_fields_eq_expr(lhs_value NodeId, rhs_value NodeId, struct_type_id u32, seen []EqualityTypeVisit) ?NodeId {
	// A main-module struct is spelled bare, which an imported module with a
	// same-named struct reads as its own: compare the fields of the `main.` lock.
	struct_type := t.lock_colliding_main_generic_type_text(struct_type_id, t.cur_module)
	info := t.lookup_struct_info(struct_type) or { return none }
	mut next_seen := seen.clone()
	next_seen << EqualityTypeVisit{ typ: struct_type_id, kind: .struct_type }
	mut eq := flat.empty_node
	for field in info.fields {
		field_type := t.lookup_struct_field_type(struct_type, field.name) or {
			(if field.typ != 0 {
				field.typ
			} else {
				field.raw_typ
			})
		}

		lhs_field := t.make_selector(lhs_value, field.name, field_type)
		rhs_field := t.make_selector(rhs_value, field.name, field_type)
		field_eq := if t.membership_type_is_pointer(field_type) {
			t.make_infix(.eq, lhs_field, rhs_field)
		} else {
			t.make_membership_eq_expr_with_seen(lhs_field, rhs_field, field_type, next_seen)
		}
		eq = if eq < 0 { field_eq } else { t.make_infix(.logical_and, eq, field_eq) }
	}
	if eq < 0 { return t.make_bool_literal(true) }
	return eq
}

// struct_equality_operand gives field comparisons stable storage, including
// implicit map/array defaults that are absent from a struct literal's children.
fn (mut t Transformer) struct_equality_operand(expr NodeId, typ_id u32, prefix string) NodeId {
	if t.expr_can_take_address(expr) || !t.compiler_default_clone_type_needs_work(typ_id) {
		return t.stable_transformed_expr_for_reuse(expr, typ_id, prefix)
	}
	tmp_name := t.new_temp(prefix)
	t.pending_stmts << t.make_decl_assign_typed(tmp_name, expr, typ_id)
	return t.make_ident(tmp_name)
}

fn (mut t Transformer) make_interface_semantic_eq_expr(lhs NodeId, rhs NodeId, interface_type_id u32, seen []EqualityTypeVisit) NodeId {
	iface_id := t.resolve_interface_type_name(interface_type_id)
	if iface_id == 0 || isnil(t.tc) {
		return t.make_memcmp_eq_expr(lhs, rhs, interface_type_id, 'iface_eq')
	}
	seen_key := EqualityTypeVisit{ typ: iface_id, kind: .interface_type }
	if seen_key in seen {
		return t.make_memcmp_eq_expr(lhs, rhs, iface_id, 'iface_eq_cycle')
	}
	mut next_seen := seen.clone()
	next_seen << seen_key
	lhs_value := t.stable_transformed_expr_for_reuse(lhs, iface_id, 'iface_eq_lhs')
	rhs_value := t.stable_transformed_expr_for_reuse(rhs, iface_id, 'iface_eq_rhs')
	lhs_typ := t.make_selector(lhs_value, '_typ', flat.source_type_int)
	rhs_typ := t.make_selector(rhs_value, '_typ', flat.source_type_int)
	lhs_zero_tag := t.make_infix(.eq, lhs_typ, t.make_int_literal(0))
	rhs_zero_tag := t.make_infix(.eq, rhs_typ, t.make_int_literal(0))
	zero_tags := t.make_infix(.logical_and, lhs_zero_tag, rhs_zero_tag)
	empty_eq := if t.is_builtin_ierror_interface_name(iface_id) {
		lhs_addr := t.make_prefix(.amp, lhs_value)
		rhs_addr := t.make_prefix(.amp, rhs_value)
		lhs_msg := t.make_call_typed('IError__msg', [lhs_addr], flat.source_type_string)
		rhs_msg := t.make_call_typed('IError__msg', [rhs_addr], flat.source_type_string)
		msg_eq := t.make_call_typed('string__eq', [lhs_msg, rhs_msg], flat.source_type_bool)
		lhs_code := t.make_call_typed('IError__code', [lhs_addr], flat.source_type_int)
		rhs_code := t.make_call_typed('IError__code', [rhs_addr], flat.source_type_int)
		code_eq := t.make_infix(.eq, lhs_code, rhs_code)
		t.make_infix(.logical_and, zero_tags, t.make_infix(.logical_and, msg_eq, code_eq))
	} else {
		lhs_empty := t.make_infix(.eq, t.make_selector(lhs_value, '_object', flat.source_type_voidptr), t.make_int_literal(0))
		rhs_empty := t.make_infix(.eq, t.make_selector(rhs_value, '_object', flat.source_type_voidptr), t.make_int_literal(0))
		t.make_infix(.logical_and, zero_tags, t.make_infix(.logical_and, lhs_empty, rhs_empty))
	}
	result_name := t.new_temp('iface_eq_payload')
	t.pending_stmts << t.make_decl_assign_typed(result_name, empty_eq, flat.source_type_bool)
	impl_names := if t.is_builtin_ierror_interface_name(iface_id) {
		t.tc.ierror_impl_names()
	} else {
		t.interface_impl_index_for_transform(iface_id).names.ids.clone()
	}
	for impl_id in impl_names {
		if !t.interface_boxed_type_marked(iface_id, impl_id) { continue }
		// The box scan also marks the container of a boxed `map[K]V` and the generic
		// base of a boxed `Box[int]`. No value has either type, and neither can be compared.
		if impl_id == expr_map_type_id || t.interface_auto_str_impl_is_open_generic(impl_id) {
			continue
		}
		type_id := t.interface_impl_type_id(iface_id, impl_id) or { continue }
		impl_pointer_id := pointer_to(impl_id)
		lhs_object := t.cast_to(impl_pointer_id, t.make_selector(lhs_value, '_object', flat.source_type_voidptr))
		rhs_object := t.cast_to(impl_pointer_id, t.make_selector(rhs_value, '_object', flat.source_type_voidptr))
		lhs_concrete := t.make_prefix(.mul, lhs_object)
		rhs_concrete := t.make_prefix(.mul, rhs_object)
		t.annotate(lhs_concrete, impl_id)
		t.annotate(rhs_concrete, impl_id)
		saved := t.take_pending()
		value_eq := t.make_membership_eq_expr_with_seen(lhs_concrete, rhs_concrete, impl_id, next_seen)
		mut then_body := []NodeId{}
		t.drain_pending(mut then_body)
		t.pending_stmts = saved
		then_body << t.make_named_assign(result_name, value_eq)
		lhs_case := t.make_infix(.eq, lhs_typ, t.make_int_literal(type_id))
		rhs_case := t.make_infix(.eq, rhs_typ, t.make_int_literal(type_id))
		cond := t.make_infix(.logical_and, lhs_case, rhs_case)
		t.pending_stmts << t.make_if(cond, t.make_block(then_body), t.make_empty())
	}
	result := t.make_ident(result_name)
	t.annotate(result, flat.source_type_bool)
	return result
}

// selector_field_type supports selector field type handling for Transformer.
fn (t &Transformer) selector_field_type(node Node) u32 {
	if node.value.len == 0 { return 0 }
	for _, info in t.structs {
		for field in info.fields {
			if field.name == node.value { return t.normalize_type_alias(field.typ) }
		}
	}
	return 0
}

// selector_array_elem_type supports selector array elem type handling for Transformer.
fn (t &Transformer) selector_array_elem_type(node Node) u32 {
	if node.value.len == 0 { return 0 }
	for _, info in t.structs {
		for field in info.fields {
			clean_typ := t.membership_container_type(field.typ)
			if field.name == node.value && is_array_type(clean_typ) {
				return t.normalize_type_alias(raw_base(clean_typ))
			}
		}
	}
	return 0
}

// membership_container_type supports membership container type handling for Transformer.
fn (t &Transformer) membership_container_type(typ_id u32) u32 {
	mut clean := t.trimmed_alias_type(typ_id)
	for {
		shape := source_type_shape(clean)
		if shape.has(.shared_type) {
			clean = t.unshared_type_id(clean)
			continue
		}
		if shape.has(.pointer) {
			clean = t.trimmed_type_id(t.trim_pointer_type(clean))
			continue
		}
		if shape.has(.variadic) {
			clean = t.variadic_array_type_id(clean)
			continue
		}
		break
	}
	return t.normalize_type_alias(clean)
}

fn (t &Transformer) membership_type_is_pointer(typ_id u32) bool {
	mut clean := t.trimmed_alias_type(typ_id)
	for {
		shape := source_type_shape(clean)
		if shape.has(.shared_type) {
			clean = t.unshared_type_id(clean)
			continue
		}
		if shape.has(.mutable_type) {
			clean = t.trimmed_type_id(raw_base(clean))
			continue
		}
		break
	}
	return is_pointer_type(clean)
}

fn (t &Transformer) equality_pointer_type(typ_id u32) u32 {
	mut clean := t.trimmed_type_id(typ_id)
	for has_shape(clean, .shared_type) {
		clean = t.unshared_type_id(clean)
	}
	if has_shape(clean, .mutable_type) { return 0 }
	clean = t.trimmed_alias_type(clean)
	for has_shape(clean, .shared_type) {
		clean = t.unshared_type_id(clean)
	}
	return clean
}

fn (t &Transformer) equality_type_is_array_pointer(typ_id u32) bool {
	clean := t.equality_pointer_type(typ_id)
	if !is_pointer_type(clean) { return false }
	container := t.membership_container_type(clean)
	return is_array_type(container) || container == expr_array_type_id
}

fn (t &Transformer) equality_expr_is_string_pointer(id NodeId, typ_id u32) bool {
	node := t.checked_node(id) or { return false }
	if node.kind in [.string_literal, .string_interp] { return false }
	return t.equality_pointer_type(typ_id) == expr_string_pointer_type_id
}

fn (t &Transformer) equality_type_is_map_pointer(typ_id u32) bool {
	clean := t.equality_pointer_type(typ_id)
	return is_pointer_type(clean)
		&& is_map_type(t.clean_map_type(clean))
}

// membership_container_is_pointer_array supports membership_container_is_pointer_array handling.
fn (t &Transformer) membership_container_is_pointer_array(typ_id u32) bool {
	mut clean := t.trimmed_alias_type(typ_id)
	mut shape := source_type_shape(clean)
	for shape.has(.shared_type) {
		clean = t.unshared_type_id(clean)
		shape = source_type_shape(clean)
	}
	if !shape.has(.pointer) { return false }
	container := t.membership_container_type(clean)
	return is_array_type(container) || container == expr_array_type_id
}

// array_contains_fn_name reports whether array contains fn name applies in transform.
fn array_contains_fn_name(elem u32) string {
	return match elem {
		flat.source_type_string { '__v_array_contains_string' }
		flat.source_type_u8 { '__v_array_contains_u8' }
		else { '__v_array_contains_int' }
	}
}

// fixed_array_contains_fn_name reports whether fixed array contains fn name applies in transform.
fn fixed_array_contains_fn_name(elem u32) string {
	return match elem {
		flat.source_type_string { '__v_fixed_array_contains_string' }
		flat.source_type_u8 { '__v_fixed_array_contains_u8' }
		else { '__v_fixed_array_contains_int' }
	}
}

// stable_expr_for_reuse supports stable expr for reuse handling for Transformer.
fn (mut t Transformer) stable_expr_for_reuse(id NodeId) NodeId {
	expr := if _ := t.generated_variant_access_type(id) {
		id
	} else {
		t.transform_expr(id)
	}
	if t.is_stable_expr_for_reuse(expr) { return expr }
	tmp_name := t.new_temp(in_lhs_temp_prefix)
	mut tmp_typ := t.node_type(expr)
	if tmp_typ == 0 {
		tmp_typ = t.node_type(id)
	}
	decl := t.make_decl_assign(tmp_name, expr)
	if tmp_typ != 0 {
		t.annotate(decl, tmp_typ)
		t.set_var_type(tmp_name, tmp_typ)
	}
	t.pending_stmts << decl
	return t.make_ident(tmp_name)
}

// stable_transformed_expr_for_reuse
// supports helper handling in transform.
fn (mut t Transformer) stable_transformed_expr_for_reuse(expr NodeId, typ_id u32, prefix string) NodeId {
	if t.is_stable_expr_for_reuse(expr) { return expr }
	tmp_name := t.new_temp(prefix)
	t.pending_stmts << t.make_decl_assign_typed(tmp_name, expr, typ_id)
	return t.make_ident(tmp_name)
}

// materialize_comparison_literal preserves contextual element types when an operand's
// propagation or value branch requires the other operand to be evaluated into a temp.
fn (mut t Transformer) materialize_comparison_literal(op Op, id NodeId, peer NodeId) ?NodeId {
	if op !in [.eq, .ne] { return none }
	node := t.node_value(id)
	mut target := t.membership_container_type(t.node_type(peer))
	shape := source_type_shape(target)
	if node.kind == .array_literal && shape.has(.array_type)
		&& t.generic_arg_is_unresolved(raw_base(target)) {
		// A propagated generic method result can still carry []T here.
		// Keep the concrete type already inferred for the comparison literal.
		literal_type := t.membership_container_type(t.node_type(id))
		if is_array_type(literal_type) && !t.generic_arg_is_unresolved(raw_base(literal_type)) {
			target = literal_type
		}
	}
	if (node.kind == .array_literal && shape.has(.array_type))
		|| (node.kind == .map_init && shape.has(.map_type)) {
		expr := t.transform_expr_for_type(id, target)
		return t.stable_transformed_expr_for_reuse(expr, target, 'comparison_literal')
	}
	return none
}

// snapshot_expr_for_reuse materializes `id` into a temp holding its current value, unless it is
// a pure constant (which cannot change, so needs no snapshot). Ordering guards use it to capture
// the source-order value of an operand that precedes a value branch whose hoisted prelude might
// mutate that operand's storage. Unlike stable_expr_for_reuse it does snapshot value-bearing
// lvalues (idents/selectors/indexes) rather than leaving them inline.
fn (mut t Transformer) snapshot_expr_for_reuse(id NodeId) NodeId {
	if t.is_ordering_snapshot_temp(id) { return id }
	source_id := t.unwrap_parens(id)
	pointer_type := t.lvalue_type(source_id)
	pointer_shape := source_type_shape(pointer_type)
	source := t.node_value(source_id)
	borrowed_pointer_value := source.kind == .ident && t.pointer_value_rvalues[source.value]
		&& !t.mut_param_values[source.value] && pointer_shape.has(.pointer_chain)
	preserve_pointer_value := pointer_shape.has(.pointer)
	// A block expression (notably `unsafe { ... }`) drains pending statements into
	// its own statement-expression. Do not let it capture snapshots belonging to
	// earlier call operands; those declarations must remain in the surrounding
	// scope where the eventual call can refer to them.
	outer_pending := t.take_pending()
	mut expr := if _ := t.generated_variant_access_type(id) {
		id
	} else if borrowed_pointer_value {
		// Mutable pointer-valued iteration stores a pointer to the entry slot.
		// Capture the pointee before a later argument can replace that entry.
		t.transform_expr(id)
	} else if preserve_pointer_value {
		t.transform_expr_preserving_pointer_value(id)
	} else {
		t.transform_expr(id)
	}
	expr_pending := t.pending_stmts.clone()
	t.pending_stmts = outer_pending
	t.pending_stmts << expr_pending
	if t.is_pure_constant_expr(expr) || t.is_ordering_snapshot_temp(expr) { return expr }
	// A pointer to a sum type that is smart-cast to a variant (`e := &es[i]; match e {
	// Aa { f(e, g()!) } }`) is transformed to the variant field (`e->Aa`), which is a
	// value. The snapshot holds its address, so that it is still a pointer, to the variant.
	mut variant_pointer_type := u32(0)
	if preserve_pointer_value && !borrowed_pointer_value && t.node_value(expr).kind == .selector {
		variant_type := t.node_type(expr)
		if variant_type != 0 && !is_pointer_type(variant_type) {
			variant_pointer_type = pointer_to(variant_type)
			expr = t.make_prefix(.amp, expr)
			t.annotate(expr, variant_pointer_type)
		}
	}
	tmp_name := t.new_temp('order_snapshot')
	mut tmp_typ := (if borrowed_pointer_value {
		raw_base(pointer_type)
	} else if variant_pointer_type != 0 {
		variant_pointer_type
	} else if preserve_pointer_value {
		pointer_type
	} else {
		t.node_type(expr)
	})
	if tmp_typ == 0 {
		tmp_typ = t.node_type(id)
	}
	decl := t.make_decl_assign(tmp_name, expr)
	if tmp_typ != 0 {
		t.annotate(decl, tmp_typ)
		t.set_var_type(tmp_name, tmp_typ)
	}
	t.ordering_snapshot_names[tmp_name] = true
	t.pending_stmts << decl
	return t.make_ident(tmp_name)
}

// snapshot_transformed_expr_for_reuse is snapshot_expr_for_reuse for an already-transformed
// expression of known type.
fn (mut t Transformer) snapshot_transformed_expr_for_reuse(expr NodeId, typ_id u32, prefix string) NodeId {
	if t.is_pure_constant_expr(expr) || t.is_ordering_snapshot_temp(expr) { return expr }
	tmp_name := t.new_temp(prefix)
	t.ordering_snapshot_names[tmp_name] = true
	t.pending_stmts << t.make_decl_assign_typed(tmp_name, expr, typ_id)
	return t.make_ident(tmp_name)
}

// callee_base_is_not_a_runtime_value reports whether the base of a selector callee provably does
// not denote a value, which means it names a compile-time namespace that
// call_selector_base_is_namespace failed to recognize (`os.abs_path(...)`,
// `shapes.Box.make(...)`). Such a base has no storage, so a later branch prelude cannot change
// what it observes and leaving it inline forfeits no ordering guarantee — whereas spilling it
// declares a temp at a name no C declaration can use (`unknown __order_snapshot_0 = os;`,
// `void __order_snapshot_0 = shapes__Box;`).
//
// The test is deliberately positive rather than "the type text looks unusable". `node_type`
// answers `unknown` for anything it cannot resolve, an ordinary runtime operand included, so that
// spelling alone would silently drop the source-order guarantee the guards exist to provide.
// `void` is conclusive by itself because no value carries it. `unknown` counts only for a bare
// identifier that names nothing in scope: a runtime receiver is always a binding, and a generic
// clone still records one even where it has lost the expression type.
//
// Restricted to the callee-base position, the only operand a namespace can occupy.
fn (t &Transformer) callee_base_is_not_a_runtime_value(id NodeId) bool {
	if !t.valid_node_id(id) { return false }
	typ := t.trimmed_type_id(t.node_type(id))
	if typ == flat.source_type_void { return true }
	if typ != flat.source_type_unknown { return false }
	node := t.node_value(id)
	return node.kind == .ident && t.raw_var_type(node.value) == 0
}

// is_ordering_snapshot_temp reports whether `id` is an identifier naming a temp already created
// by a snapshot_*_for_reuse call. Such a temp holds a captured source-order value that no branch
// prelude mutates, so it must not be snapshotted again (which would recurse on a re-dispatch).
fn (t &Transformer) is_ordering_snapshot_temp(id NodeId) bool {
	node := t.checked_node(id) or { return false }
	return node.kind == .ident && node.value in t.ordering_snapshot_names
}

// operand_needs_ordering_snapshot reports whether a preceding operand must be snapshotted to
// preserve its source-order value before a later value branch's hoisted prelude runs: it is a
// value-bearing lvalue read (not a pure constant) and is not already a snapshot temp.
fn (t &Transformer) operand_needs_ordering_snapshot(id NodeId) bool {
	return !t.is_pure_constant_expr(id) && !t.is_ordering_snapshot_temp(id)
}

// is_stable_expr_for_reuse reports whether is stable expr for reuse applies in transform.
fn (t &Transformer) is_stable_expr_for_reuse(id NodeId) bool {
	if id < 0 { return true }
	node := t.node_value(id)
	return match node.kind {
		.ident, .int_literal, .float_literal, .bool_literal, .char_literal, .string_literal,
		.nil_literal, .none_expr, .enum_val, .sizeof_expr, .typeof_expr {
			true
		}
		.selector {
			node.children_count > 0 && t.is_stable_expr_for_reuse(t.a.children[node.children_start])
		}
		.field_init {
			node.children_count == 0
				|| t.is_stable_expr_for_reuse(t.a.children[node.children_start])
		}
		.struct_init {
			mut stable := true
			if info := t.lookup_struct_info(node.source_value_id()) {
				for field in info.fields {
					if t.is_fixed_array_type(t.normalize_type_alias(field.typ)) {
						// Fixed-array initialization can emit a C statement expression.
						// Its result and fields need storage before taking their address.
						stable = false
						break
					}
				}
			}
			for i in 0 .. node.children_count {
				if !t.is_stable_expr_for_reuse(t.child(node, i)) {
					stable = false
					break
				}
			}
			stable
		}
		.cast_expr {
			node.children_count == 0
				|| t.is_stable_expr_for_reuse(t.a.children[node.children_start])
		}
		.index {
			node.children_count >= 2
				&& t.is_stable_expr_for_reuse(t.a.children[node.children_start])
				&& t.is_stable_expr_for_reuse(t.a.children[node.children_start + 1])
		}
		.prefix {
			// A read-only struct comparison reads `*p` in place, like a selector through `p`.
			t.reuse_deref_operands && node.op == .mul && node.children_count == 1
				&& t.is_stable_expr_for_reuse(t.a.children[node.children_start])
		}
		else {
			false
		}
	}
}

// is_pure_constant_expr reports whether `id`'s value cannot be changed by a later mutation of
// any variable — a literal, declared function reference, enum value, `sizeof`/`typeof`, or a
// cast/paren/struct/unary operator made only of such, or arithmetic on numeric literals.
// Unlike is_stable_expr_for_reuse it returns false for storage reads (idents, selectors,
// indexes): those are cheap to re-evaluate, but a branch prelude can mutate their storage, so
// reading them after the prelude yields a different value. Ordering guards use this to decide
// whether a preceding operand must be snapshotted to preserve its source-order value.
fn (t &Transformer) is_pure_constant_expr(id NodeId) bool {
	if id < 0 { return true }
	node := t.node_value(id)
	return match node.kind {
		.ident {
			!t.static_assoc_ident_is_value(id) && t.ident_is_direct_function_callee(node.value)
		}
		.int_literal, .float_literal, .bool_literal, .char_literal, .string_literal, .nil_literal,
		.none_expr, .enum_val, .sizeof_expr, .typeof_expr, .empty {
			true
		}
		.cast_expr, .paren {
			node.children_count == 0 || t.is_pure_constant_expr(t.a.children[node.children_start])
		}
		.prefix {
			// A signed or negated constant, such as `-1.2` or `~0`.
			node.op in [.minus, .plus, .bit_not, .not] && node.children_count > 0
				&& t.is_pure_constant_expr(t.a.children[node.children_start])
		}
		.infix {
			// Arithmetic on numeric literals, such as `1.2 + 0.1`. Struct operands are
			// excluded: their operators are user methods.
			node.children_count == 2 && t.is_pure_constant_expr(t.first_child(node))
				&& t.is_pure_constant_expr(t.child(node, 1))
				&& t.is_untyped_numeric_literal_expr(id)
		}
		.struct_init, .field_init {
			mut pure := true
			for i in 0 .. node.children_count {
				if !t.is_pure_constant_expr(t.child(node, i)) {
					pure = false
					break
				}
			}
			pure
		}
		else {
			false
		}
	}
}

// transform_fixed_array_len transforms transform fixed array len data for transform.
fn (mut t Transformer) transform_fixed_array_len(_id NodeId, node Node) ?NodeId {
	if node.value != 'len' || node.children_count == 0 { return none }
	base_id := t.a.children[node.children_start]
	base_type := t.node_type(base_id)
	if !t.is_fixed_array_type(base_type) { return none }
	return t.make_fixed_array_len_expr(base_type)
}

// clean_map_type transforms clean map type data for transform.
fn (t &Transformer) clean_map_type(typ_id u32) u32 {
	mut clean := t.trimmed_alias_type(typ_id)
	for {
		shape := source_type_shape(clean)
		if shape.has(.shared_type) {
			clean = t.unshared_type_id(clean)
			continue
		}
		if shape.has(.pointer) {
			clean = t.trimmed_type_id(t.trim_pointer_type(clean))
			continue
		}
		if shape.has(.optional) || shape.has(.result_type) {
			// `?map[K]V` / `!map[K]V` still carry a map literal's element types.
			clean = t.optional_base_type(clean)
			continue
		}
		break
	}
	return t.normalize_type_alias(clean)
}

// runtime_addr supports runtime addr handling for Transformer.
fn (mut t Transformer) runtime_addr(expr NodeId, typ_id u32) NodeId {
	if source_type_shape(typ_id).has(.pointer) {
		if addr := t.redundant_deref_addr(expr) { return addr }
		return expr
	}
	if t.valid_node_id(expr) {
		node := t.node_value(expr)
		if node.kind == .cast_expr && node.children_count > 0 {
			child_id := t.first_child(node)
			child_type := t.node_type(child_id)

			if t.normalize_type_alias(typ_id) == t.normalize_type_alias(child_type) {
				return t.runtime_addr(child_id, child_type)
			}
		}
	}
	if !t.expr_can_take_address(expr) {
		if aligned := t.aligned_fixed_array_rvalue_address(expr, typ_id) { return aligned }
		name := t.new_temp('addr')
		t.pending_stmts << t.make_decl_assign_typed(name, expr, typ_id)
		return t.make_prefix(.amp, t.make_ident(name))
	}
	return t.make_prefix(.amp, expr)
}

// aligned_fixed_array_rvalue_address gives an over-aligned temporary durable backing.
// Existing addressable values keep their original storage and pointer identity.
fn (mut t Transformer) aligned_fixed_array_rvalue_address(value NodeId, typ_id u32) ?NodeId {
	if isnil(t.tc) { return none }
	typ := types.unalias_type(t.tc.parse_canonical_type_cached(typ_id))
	if typ !is types.ArrayFixed || !t.tc.requires_aligned_allocation(typ) { return none }
	// Reuse escaped-value promotion so the copy has the same allocator and lifetime policy.
	return t.heap_value(value, typ_id)
}

fn (t &Transformer) redundant_deref_addr(expr NodeId) ?NodeId {
	node := t.checked_node(expr) or { return none }
	if node.kind != .prefix || node.op != .mul || node.children_count == 0 { return none }
	child_id := t.first_child(node)
	child := t.checked_node(child_id) or { return none }
	if child.kind == .prefix && child.op == .amp { return child_id }
	return none
}

// transform_enum_shorthand transforms transform enum shorthand data for transform.
fn (mut t Transformer) transform_enum_shorthand(id NodeId, node Node, expected_enum_id u32) NodeId {
	resolved_enum_source_id := t.enum_type_name_for_expected(expected_enum_id, '')
	if resolved_enum_source_id == 0 { return id }
	short_name := node.value.trim_left('.')
	if fields := t.enum_types[resolved_enum_source_id] {
		for f in fields {
			if f == short_name {
				return t.add_typed_value(.enum_val, '${flat.source_type_name(resolved_enum_source_id)}.${short_name}', resolved_enum_source_id)
			}
		}
	}
	return id
}

// enum_type_name_for_expected supports enum type name for expected handling for Transformer.
fn (t &Transformer) enum_type_name_for_expected(expected_enum_id u32, owner_mod string) u32 {
	if expected_enum_id == 0 { return 0 }
	mut clean_id := expected_enum_id
	if is_pointer_type(clean_id) {
		clean_id = raw_base(clean_id)
	}
	clean := clean_id
	if clean in t.enum_types { return clean_id }
	if is_dotted_type(clean_id) { return 0 }
	for mod_name in [owner_mod, t.cur_module] {
		if mod_name.len == 0 || mod_name == 'main' || mod_name == 'builtin' { continue }
		qname := flat.source_type_existing_id('${mod_name}.${flat.source_type_name(clean_id)}') or {
			continue
		}
		if qname in t.enum_types { return qname }
	}
	mut cache_key := u64(0)
	if !isnil(t.enum_expected_cache) {
		mut cache := t.enum_expected_cache
		cache_key = cache.key(clean_id, owner_mod, t.cur_module)
		if cached := cache.entries[cache_key] { return cached }
		if cache.misses[cache_key] { return 0 }
	}
	mut found := u32(0)
	if !isnil(t.enum_unqualified_index) && t.enum_unqualified_index.count == t.enum_types.len {
		// The same enums in the same order as the scan below visits them.
		for enum_id in t.enum_unqualified_index.ids[clean_id] {
			if found != 0 && found != enum_id {
				if !isnil(t.enum_expected_cache) {
					mut cache := t.enum_expected_cache
					cache.misses[cache_key] = true
				}
				return 0
			}
			found = enum_id
		}
	} else {
		for enum_id, _ in t.enum_types {
			if unqualified_type(enum_id) != clean_id { continue }
			if found != 0 && found != enum_id {
				if !isnil(t.enum_expected_cache) {
					mut cache := t.enum_expected_cache
					cache.misses[cache_key] = true
				}
				return 0
			}
			found = enum_id
		}
	}
	if !isnil(t.enum_expected_cache) {
		mut cache := t.enum_expected_cache
		if found != 0 {
			cache.entries[cache_key] = found
		} else {
			cache.misses[cache_key] = true
		}
	}
	return found
}

// make_call builds make call data for transform.
pub fn (mut t Transformer) make_call(fn_name string, args []NodeId) NodeId {
	return t.make_call_typed(fn_name, args, 0)
}

// make_call_typed builds make call typed data for transform.
pub fn (mut t Transformer) make_call_typed(fn_name string, args []NodeId, typ_id u32) NodeId {
	call_id := t.make_call_expr_typed(t.make_ident(fn_name), args, typ_id)
	// The first byte tells most names apart from the few spellings handled here.
	first := if fn_name.len > 0 { fn_name[0] } else { u8(0) }
	if args.len == 1 && (first == `d` || first == `b`)
		&& (fn_name in ['drop_owned', 'builtin.drop_owned']
			|| fn_name.starts_with('drop_owned_T_') || fn_name.starts_with('builtin.drop_owned_T_')) {
		t.mark_drop_owned_destructor_used(args[0])
	}
	// `__v_` calls are C-generator intrinsics, not declarations in the
	// semantic function table. Keep them unresolved so Cgen recognizes them.
	if first != `_` || !fn_name.starts_with('__v_') {
		t.set_generated_resolved_call(call_id, fn_name)
	}
	if first == `v` && fn_name.starts_with('v_') {
		t.mark_prelude_helper_callees(fn_name)
	}
	return call_id
}

// mark_prelude_helper_callees keeps the V functions that a C helper of the cgen
// prelude (`v_*`, written by `vlib/v/gen/c/cleanc.v`) calls. Markused keeps them
// for the expressions that it can type, but a generic specialization is lowered
// after markused, so a helper call created there has to keep them itself.
fn (mut t Transformer) mark_prelude_helper_callees(helper string) {
	match helper {
		'v_f64_fixed', 'v_f64_trimmed' {
			t.mark_fn_used('f64.str')
		}
		'v_map_str', 'v_map_str_piece' {
			// The map formatter has a branch for every scalar kind, whatever the
			// map's own key and value types are, except floats in -nofloat builds.
			t.mark_fn_used('i64.str')
			t.mark_fn_used('u64.str')
			if !t.tc.nofloat {
				t.mark_fn_used('f64.str')
			}
			t.mark_fn_used('rune.str')
		}
		'v_char_string' {
			t.mark_fn_used('rune.str')
		}
		'v_int_zpad' {
			t.mark_fn_used('int.str')
		}
		'v_i64_zpad' {
			t.mark_fn_used('i64.str')
		}
		'v_u64_zpad' {
			t.mark_fn_used('u64.str')
		}
		else {}
	}
}

fn (mut t Transformer) mark_fn_used(fn_name string) {
	if fn_name == '' || !t.has_any_used_fns() { return }
	t.mark_used_fn_key(fn_name)
	t.mark_used_fn_key(c_name(fn_name))
}

// Synthetic drop_owned calls are inserted after markused, so they must keep the
// destructor of their argument type themselves.
fn (mut t Transformer) mark_drop_owned_destructor_used(arg_id NodeId) {
	if arg_id < 0 || isnil(t.tc) { return }
	$if ownership ? {
		typ := t.tc.parse_type(t.node_type(arg_id))
		method := t.tc.destructor_method_name()
		for receiver in t.tc.ownership_drop_methods_for_type(typ) {
			t.mark_fn_used_name('${flat.source_type_name(receiver)}.${method}')
		}
	}
}

// make_call_expr_typed builds make call expr typed data for transform.
pub fn (mut t Transformer) make_call_expr_typed(fn_expr NodeId, args []NodeId, typ_id u32) NodeId {
	start := t.a.children.len
	t.a.children << fn_expr
	t.a.children << args
	return t.a.add_node(Node{
		kind:           .call
		children_start: start
		children_count: flat.child_count(1 + args.len)
		typ:            typ_id
	})
}

// make_empty builds make empty data for transform.
pub fn (mut t Transformer) make_empty() NodeId {
	return t.a.add(.empty)
}

// make_method_call builds a call with an unresolved selector as its callee.
pub fn (mut t Transformer) make_method_call(receiver NodeId, method_name string, args []NodeId) NodeId {
	return t.make_call_expr_typed(t.make_selector_op(receiver, method_name, 0, .none), args, 0)
}

// make_selector builds make selector data for transform.
pub fn (mut t Transformer) make_selector(base NodeId, field string, typ_id u32) NodeId {
	return t.make_selector_op(base, field, typ_id, .dot)
}

// make_selector_op builds make selector op data for transform.
pub fn (mut t Transformer) make_selector_op(base NodeId, field string, typ_id u32, op Op) NodeId {
	return t.add_unary(base, Node{ kind: .selector, op: op, value: field, typ: typ_id })
}

// make_sum_tag_selector builds an internal selector for a sumtype discriminator.
pub fn (mut t Transformer) make_sum_tag_selector(base NodeId, op Op) NodeId {
	return t.make_selector_op(base, sum_type_tag_selector_field, flat.source_type_int, op)
}

// make_index builds make index data for transform.
pub fn (mut t Transformer) make_index(base NodeId, index NodeId, typ_id u32) NodeId {
	return t.add_binary(base, index, Node{ kind: .index, typ: typ_id })
}

// make_cast builds make cast data for transform.
pub fn (mut t Transformer) make_cast(target_type_id u32, expr NodeId, typ_id u32) NodeId {
	return t.add_unary(expr, Node{ kind: .cast_expr, source_value: target_type_id, typ: typ_id })
}

// make_postfix builds make postfix data for transform.
pub fn (mut t Transformer) make_postfix(expr NodeId, op Op) NodeId {
	return t.add_unary(expr, Node{ kind: .postfix, op: op })
}

// make_struct_init builds make struct init data for transform.
pub fn (mut t Transformer) make_struct_init(name_id u32) NodeId {
	return t.add_type_operand(.struct_init, name_id, name_id)
}

// make_array_init builds make array init data for transform.
pub fn (mut t Transformer) make_array_init(elem_type_id u32) NodeId {
	return t.add_type_operand(.array_init, elem_type_id, array_of(elem_type_id))
}

fn (mut t Transformer) make_fixed_array_init(fixed_type_id u32) NodeId {
	return t.add_type_operand(.array_init, fixed_type_id, fixed_type_id)
}

// make_map_init builds make map init data for transform.
pub fn (mut t Transformer) make_map_init(map_type_id u32) NodeId {
	return t.add_type_operand(.map_init, map_type_id, map_type_id)
}

// make_string_literal creates literal text without interpreting interpolation syntax.
pub fn (mut t Transformer) make_string_literal(value string) NodeId {
	return t.a.add_node(Node{
		kind:  .string_literal
		value: value
		flags: if value.contains(r'${') { flat.node_flag_literal_interpolation_text } else { 0 }
	})
}

// make_int_literal builds make int literal data for transform.
pub fn (mut t Transformer) make_int_literal(value int) NodeId {
	return t.a.add_val(.int_literal, '${value}')
}

// make_int_literal_typed creates an integer literal node with the given source type ID.
pub fn (mut t Transformer) make_int_literal_typed(value string, typ_id u32) NodeId {
	return t.add_typed_value(.int_literal, value, typ_id)
}

// make_float_literal builds make float literal data for transform.
pub fn (mut t Transformer) make_float_literal(value string) NodeId {
	return t.a.add_val(.float_literal, value)
}

// make_float_literal_typed creates a floating-point literal node with the given source type ID.
pub fn (mut t Transformer) make_float_literal_typed(value string, typ_id u32) NodeId {
	return t.add_typed_value(.float_literal, value, typ_id)
}

// make_bool_literal builds make bool literal data for transform.
pub fn (mut t Transformer) make_bool_literal(value bool) NodeId {
	return t.a.add_val(.bool_literal, if value { 'true' } else { 'false' })
}

// make_sizeof_type builds make sizeof type data for transform.
pub fn (mut t Transformer) make_sizeof_type(type_name_id u32) NodeId {
	return t.add_type_operand(.sizeof_expr, type_name_id, flat.source_type_uint)
}

// is_fixed_array_type reports whether a v-type string denotes a fixed array
// like `int[5]` (as opposed to a dynamic array `[]int` or a map `map[...]...`).
@[inline]
fn (t &Transformer) is_fixed_array_type(s_id u32) bool {
	query := flat.source_type_query(s_id)
	return query.has(.fixed_array_prefix) || (query.has(.fixed_array_postfix) && t.is_postfix_fixed_array_type(s_id))
}

fn (t &Transformer) is_postfix_fixed_array_type(type_id u32) bool {
	if !has_shape(type_id, .bracketed) { return false }
	syntax := source_type_syntax(type_id)
	length_id := if syntax.postfix_dims().len > 0 {
		syntax.postfix_dims()[0]
	} else {
		syntax.first_bracket_length()
	}
	length_syntax := source_type_syntax(length_id)
	if length_syntax.decimal() {
		// generic_app_parts rejects decimal bracket contents as fixed-array
		// lengths too, so avoid resolving the generic base before this result.
		return true
	}
	if !isnil(t.tc) && syntax.generic_app_valid()
		&& t.type_name_is_known_generic_app_base(syntax.generic_app_base()) {
		return false
	}
	// A postfix fixed-array name (`ArrayFixed.name()`) can carry a non-decimal length — a const
	// (`int[seg_count]`) or an expression (`int[segs + 1]`) — once the checker round-trips
	// `[n]int` to `int[n]`. Accept it when the bracket text resolves to an integer constant,
	// which distinguishes it from a generic instance (`vec.Vec4[f32]`, whose bracket is a type).
	if length_syntax.contains_comma() || isnil(t.tc) { return false }
	len_text := source_type_name(length_id)
	if t.tc.const_int_value_in_module(len_text, t.cur_module, []string{}) != none {
		return true
	}
	return t.const_type_key(len_text) != none
}

fn (t &Transformer) type_name_is_known_generic_app_base(base_id u32) bool {
	clean_id := transform_trimmed_type_id(base_id)
	if clean_id == 0 || isnil(t.tc) { return false }
	if clean_id in t.tc.struct_generic_params || clean_id in t.tc.sum_generic_params { return true }
	if is_dotted_type(clean_id) {
		short := unqualified_type(clean_id)
		return short in t.tc.struct_generic_params || short in t.tc.sum_generic_params
	}
	if t.cur_module.len > 0 {
		qname := type_in_module(t.cur_module, clean_id)
		if qname in t.tc.struct_generic_params || qname in t.tc.sum_generic_params { return true }
	}
	return false
}

// fixed_array_len supports fixed array len handling for transform.
fn fixed_array_len(type_id u32) int {
	return source_type_syntax(fixed_array_length_id(type_id)).integer_value()
}

fn fixed_array_length_id(type_id u32) u32 {
	syntax := source_type_syntax(type_id)
	if !has_shape(type_id, .leading_bracket) && syntax.postfix_dims().len > 0 {
		return syntax.postfix_dims()[0]
	}
	return syntax.first_bracket_length()
}

// fixed_array_elem_type supports fixed array elem type handling for transform.
fn fixed_array_elem_type(type_id u32) u32 {
	syntax := source_type_syntax(type_id)
	if has_shape(type_id, .leading_bracket) {
		return if syntax.first_bracket_closed() { syntax.first_bracket_base() } else { type_id }
	}
	if syntax.postfix_dims().len == 0 { return syntax.generic_base() }
	mut out := syntax.postfix_base()
	for i := syntax.postfix_dims().len - 1; i > 0; i-- {
		out = flat.source_type_composition_two(.fixed_array_suffix, syntax.postfix_dims()[i], out)
	}
	return out
}

fn fixed_array_canonical_type(type_id u32) u32 {
	shape := source_type_shape(type_id)
	if !shape.has(.leading_bracket) || shape.has(.array_type) { return type_id }
	elem_type := fixed_array_canonical_type(fixed_array_elem_type(type_id))
	length_id := fixed_array_length_id(type_id)
	// Postfix dimensions can bind inside composite elements (for example, to a
	// map's value type in `map[string]int[2]`). Keep prefix syntax when postfix
	// notation would change which type the dimension belongs to.
	kind := if fixed_array_elem_requires_prefix_syntax(elem_type) {
		flat.SourceTypeComposition.fixed_array
	} else {
		flat.SourceTypeComposition.fixed_array_suffix
	}
	return flat.source_type_composition_two(kind, length_id, elem_type)
}

fn fixed_array_elem_requires_prefix_syntax(elem_type u32) bool {
	shape := source_type_shape(elem_type)
	return shape.has(.array_type) || shape.has(.map_type) || shape.has(.leading_bracket)
		|| shape.has(.option_type) || shape.has(.result_type) || shape.has(.pointer)
		|| shape.has(.channel_type) || shape.has(.shared_type) || source_type_syntax(elem_type).function_space_prefix()
}

fn (t &Transformer) resolved_fixed_array_canonical_type(type_id u32) u32 {
	clean_id := fixed_array_canonical_type(type_id)
	if !t.is_fixed_array_type(clean_id) { return clean_id }
	elem_type := fixed_array_elem_type(clean_id)
	resolved_elem_id := if t.is_fixed_array_type(elem_type) {
		t.resolved_fixed_array_canonical_type(elem_type)
	} else {
		elem_type
	}
	length_id := fixed_array_length_id(clean_id)
	prefix := fixed_array_elem_requires_prefix_syntax(resolved_elem_id)
	kind := if prefix {
		flat.SourceTypeComposition.fixed_array
	} else {
		flat.SourceTypeComposition.fixed_array_suffix
	}
	if !source_type_syntax(length_id).decimal() && !isnil(t.tc) {
		if v := t.tc.const_int_value_in_module(source_type_name(length_id), t.cur_module, []string{}) {
			return flat.source_type_fixed_array(v, '', resolved_elem_id, !prefix)
		}
	}
	return flat.source_type_composition_two(kind, length_id, resolved_elem_id)
}

// is_decimal_text reports whether is decimal text applies in transform.
fn is_decimal_text(s string) bool {
	if s == '' { return false }
	for ch in s {
		if ch < `0` || ch > `9` { return false }
	}
	return true
}

// make_fixed_array_len_expr builds make fixed array len expr data for transform.
fn (mut t Transformer) make_fixed_array_len_expr(s_id u32) NodeId {
	length_id := fixed_array_length_id(s_id)
	length_syntax := source_type_syntax(length_id)
	if length_syntax.decimal() { return t.make_int_literal(length_syntax.decimal_value()) }
	len_text := source_type_name(length_id)
	// Fold a const length — a bare const (`SEGS`) or an expression (`segs + 1`) — to
	// its integer value. A fixed array's `.len` is a compile-time constant; emitting
	// the raw expression as an ident would c_name-mangle it into an undeclared
	// identifier such as `segs_+_1`.
	if !isnil(t.tc) {
		if v := t.tc.const_int_value_in_module(len_text, t.cur_module, []string{}) {
			return t.make_int_literal(v)
		}
	}
	if is_dotted_type(length_id) {
		base := source_type_name(source_type_syntax(length_id).qualifier())
		field := source_type_name(unqualified_type(length_id))
		return t.make_named_selector(base, field, flat.source_type_int)
	}
	return t.make_ident(len_text)
}

// c_name returns the C identifier used for a V symbol or type name.
fn c_name(name string) string {
	return naming.c_name(name)
}

// lookup_c_name is c_name for a spelling that is only compared or used as a
// lookup key: the text may belong to the checker's memo of c_name.
@[inline]
fn (t &Transformer) lookup_c_name(name string) string {
	if isnil(t.tc) { return naming.c_name(name) }
	return t.tc.cached_c_name(name)
}
