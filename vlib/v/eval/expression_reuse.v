module eval

import v.flat

// The transform keeps these expressions inline when they are reused.
// Compound expressions, including parenthesized range bounds, become temporaries.
fn (e &Eval) is_stable_expr_for_reuse(id flat.NodeId) bool {
	if int(id) < 0 { return false }
	node := e.node(id)
	return match node.kind {
		.ident, .int_literal, .float_literal, .bool_literal, .char_literal, .string_literal,
		.nil_literal, .none_expr, .enum_val, .sizeof_expr, .typeof_expr {
			true
		}
		.selector, .cast_expr {
			node.children_count > 0 && e.is_stable_expr_for_reuse(e.child(node, 0))
		}
		.field_init {
			node.children_count == 0 || e.is_stable_expr_for_reuse(e.child(node, 0))
		}
		.struct_init {
			fields := e.struct_fields(node.source_value_id())
			mut initialized := []string{}
			mut positional := 0
			mut reusable := true
			for child_id in e.children(node) {
				child := e.node(child_id)
				if !e.is_stable_expr_for_reuse(child_id) { reusable = false }
				if child.kind == .field_init {
					if child.value.len > 0 {
						initialized << child.value
					} else if positional < fields.len {
						initialized << fields[positional].name
						positional++
					}
				}
			}
			for field in fields {
				typ := e.qualify_declared_type_name(field.module_name, field.file_name, field.typ)
				if is_fixed_array_type_name(e.comptime_unaliased_type(typ)) { reusable = false }
				if field.name !in initialized {
					if int(field.default_node) >= 0 {
						if !e.is_stable_expr_for_reuse(field.default_node) { reusable = false }
					} else if !e.default_value_is_stable_for_reuse(typ) {
						reusable = false
					}
				}
			}
			reusable
		}
		.index {
			node.value != 'range' && node.children_count == 2
				&& e.is_stable_expr_for_reuse(e.child(node, 0))
				&& e.is_stable_expr_for_reuse(e.child(node, 1))
		}
		else { false }
	}
}

// Implicit defaults are expanded before the transform classifies a literal.
// Include them here without evaluating a default expression for its side effects.
fn (e &Eval) default_value_is_stable_for_reuse(type_name u32) bool {
	typ := e.comptime_unaliased_type(type_name)
	shape := flat.source_type_shape(typ)
	if shape.has(.pointer) || shape.has(.optional) { return true }
	if shape.has(.array_type) || shape.has(.map_type) || is_fixed_array_type_name(typ) {
		return false
	}
	for field in e.struct_fields(typ) {
		if int(field.default_node) >= 0 {
			if !e.is_stable_expr_for_reuse(field.default_node) { return false }
		} else if !e.default_value_is_stable_for_reuse(e.qualify_declared_type_name(field.module_name,
			field.file_name, field.typ)) {
			return false
		}
	}
	return true
}
