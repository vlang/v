module types

import v.flat

// concrete_value_error_is_reliable retains value errors whose operands the
// concrete clone can check before lowering. Calls, closure initializers and
// values narrowed by type tests still need the later lowering context.
fn (tc &TypeChecker) concrete_value_error_is_reliable(err TypeError, fn_idx int) bool {
	if !tc.valid_node_id(err.node) {
		return false
	}
	node := tc.a.node(err.node)
	if err.kind == .assignment_mismatch {
		if err.msg == 'cannot assign a `none` value to a variable' {
			return node.kind == .none_expr
		}
		if err.msg.starts_with('`') && err.msg.ends_with('` must be initialized') {
			return node.kind in [.ident, .selector]
		}
		if node.kind == .cast_expr && node.children_count == 1
			&& (err.msg.starts_with('cannot cast map ')
				|| err.msg == 'cannot cast map to string.'
				|| err.msg.starts_with('cannot cast to bool')
				|| (err.msg.starts_with('cannot cast `') && err.msg.ends_with('` to struct'))
				|| (err.msg.starts_with('cannot cast `') && err.msg.contains('` to `'))
				|| err.msg.starts_with('cannot cast literal value to ')
				|| err.msg.contains(', cannot cast `')) {
			child_id := tc.a.child(node, 0)
			if tc.concrete_value_is_reliable(child_id, fn_idx, 0) {
				actual := unalias_type(tc.resolve_type(child_id))
				target := unalias_type(tc.parse_type(node.source_value_id()))
				unwrapped_target := if target is OptionType {
					unalias_type(target.base_type)
				} else {
					target
				}
				if actual is Map {
					return !err.msg.contains('`voidptr`')
						|| node.source_value_id() == flat.source_type_voidptr
				}
				if unwrapped_target is Map {
					return !err.msg.contains('`voidptr`')
				}
			}
		}
		if err.msg.contains('`voidptr`') {
			return false
		}
		// Shift diagnostics point directly at the invalid operand.
		if err.msg.starts_with('invalid operation: shift on type `')
			|| err.msg.starts_with('cannot shift non-integer type `') {
			return tc.concrete_value_is_reliable(err.node, fn_idx, 0)
		}
		parent_id := tc.direct_parent_id(err.node)
		if !tc.valid_node_id(parent_id) {
			return false
		}
		parent := tc.a.node(parent_id)
		if err.msg == 'array_init: no type specified (maybe: `[]Type{}` instead of `[]`)' {
			// An inferred declaration supplies no element-type context. Other
			// uses of [] can acquire that context only after generic lowering.
			return node.kind == .array_literal && parent.kind == .decl_assign
		}
		if err.msg.starts_with('cannot assign to `')
			|| err.msg.starts_with('invalid right operand:') {
			return parent.kind == .assign && parent.children_count == 2
				&& tc.concrete_value_is_reliable(tc.a.child(parent, 0), fn_idx, 0)
				&& tc.concrete_value_is_reliable(tc.a.child(parent, 1), fn_idx, 0)
		}
		if err.msg.starts_with('invalid array element:') {
			return parent.kind == .array_literal
				&& tc.concrete_value_is_reliable(parent_id, fn_idx, 0)
		}
	}
	if is_concrete_operator_error(err.msg) && node.kind in [.infix, .prefix]
		&& node.children_count > 0 {
		for i in 0 .. node.children_count {
			if !tc.concrete_value_is_reliable(tc.a.child(node, i), fn_idx, 0) {
				return false
			}
		}
		return true
	}
	if err.kind == .if_branch_mismatch
		&& err.msg.starts_with('return type mismatch, it should be ')
		&& !err.msg.contains('`voidptr`') {
		return tc.concrete_match_values_are_reliable(err.node, fn_idx)
	}
	return false
}

// concrete_value_is_reliable extends plain clone values with array literals
// and indexing whose inputs are themselves reliable. In particular, [x][0]
// has the concrete type of x, while make_values()[0] may still carry the type
// inferred for the open generic body.
fn (tc &TypeChecker) concrete_value_is_reliable(id flat.NodeId, fn_idx int, depth int) bool {
	if depth > 32 || !tc.valid_node_id(id) {
		return false
	}
	if tc.operand_is_plain(id) {
		return !tc.value_is_type_tested(id, fn_idx)
			&& !tc.node_is_in_comptime_for(id, fn_idx)
			&& tc.locals_have_plain_initializers(id, fn_idx, 0)
	}
	node := tc.a.node(id)
	if node.kind == .paren && node.children_count == 1 {
		return tc.concrete_value_is_reliable(tc.a.child(node, 0), fn_idx, depth + 1)
	}
	if node.kind == .map_init {
		for i in 0 .. node.children_count {
			if !tc.concrete_value_is_reliable(tc.a.child(node, i), fn_idx, depth + 1) {
				return false
			}
		}
		return true
	}
	if (node.kind == .array_literal && node.children_count > 0)
		|| (node.kind == .index && node.children_count == 2) {
		for i in 0 .. node.children_count {
			if !tc.concrete_value_is_reliable(tc.a.child(node, i), fn_idx, depth + 1) {
				return false
			}
		}
		return true
	}
	return false
}

// concrete_match_values_are_reliable checks every value contributing to the
// match's inferred type, not just the tail where the mismatch was reported.
fn (tc &TypeChecker) concrete_match_values_are_reliable(id flat.NodeId, fn_idx int) bool {
	mut parent_id := tc.direct_parent_id(id)
	for tc.valid_node_id(parent_id) {
		parent := tc.a.node(parent_id)
		if parent.kind == .match_stmt {
			mut values := 0
			for i in 1 .. parent.children_count {
				branch_id := tc.a.child(parent, i)
				if tc.a.node(branch_id).kind != .match_branch {
					continue
				}
				tail := tc.branch_tail_expr_id(branch_id)
				if !tc.concrete_value_is_reliable(tail, fn_idx, 0) {
					return false
				}
				values++
			}
			return values > 1
		}
		if parent.kind !in [.expr_stmt, .block, .match_branch] {
			return false
		}
		parent_id = tc.direct_parent_id(parent_id)
	}
	return false
}
