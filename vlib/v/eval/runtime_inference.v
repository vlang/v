module eval

import v.flat
import v.types as vtypes

// Branch types are queried after execution as well as by typeof/sizeof. Keep a
// separate lexical type scope so neither query executes a branch or changes a
// live binding, reference, or deferred statement.
fn (e &Eval) runtime_type_context() Eval {
	mut context := *e
	context.scopes = e.scopes.clone()
	context.scopes << ScopeFrame{}
	return context
}

fn (mut e Eval) runtime_bind_inferred_type(id flat.NodeId, typ u32) {
	node := e.node(id)
	if node.kind != .ident || node.value == '_' { return }
	last := e.scopes.len - 1
	e.scopes[last].types.set_id(node.value_text(), typ)
	e.scopes[last].vars[node.value_text()] = void_value()
}

fn (mut e Eval) runtime_infer_declaration(node &flat.Node) {
	if node.children_count != 2 { return }
	typ := e.infer_expr_type_name(e.child(node, 1))
	e.runtime_bind_inferred_type(e.child(node, 0), typ)
}

fn (mut e Eval) runtime_infer_condition_bindings(id flat.NodeId) {
	node := e.node(id)
	if node.kind == .paren && node.children_count > 0 {
		e.runtime_infer_condition_bindings(e.child(node, 0))
	} else if node.kind == .infix && node.op == .logical_and && node.children_count == 2 {
		e.runtime_infer_condition_bindings(e.child(node, 0))
		e.runtime_infer_condition_bindings(e.child(node, 1))
	} else if node.kind == .decl_assign && node.children_count == 2 {
		mut typ := e.infer_expr_type_name(e.child(node, 1))
		if flat.source_type_shape(typ).has(.optional) {
			typ = flat.source_type_syntax(typ).raw_base()
		}
		e.runtime_bind_inferred_type(e.child(node, 0), typ)
	} else if node.kind == .is_expr && node.children_count > 0 && node.op != .not {
		typ := e.qualify_nested_type_name(e.current_module_name(), node.source_value_id())
		e.runtime_bind_inferred_type(e.child(node, 0), typ)
	}
}

fn (e &Eval) runtime_statement_tail_type(ids []flat.NodeId) u32 {
	if ids.len == 0 { return flat.source_type_void }
	mut context := e.runtime_type_context()
	for id in ids[..ids.len - 1] {
		node := context.node(id)
		if node.kind == .decl_assign { context.runtime_infer_declaration(node) }
	}
	tail := context.node(ids.last())
	if tail.kind in [.return_stmt, .break_stmt, .continue_stmt, .goto_stmt, .decl_assign, .assign,
		.defer_stmt, .assert_stmt, .label_stmt] {
		return flat.source_type_void
	}
	return context.infer_expr_type_name(ids.last())
}

fn (e &Eval) runtime_if_type(node &flat.Node) u32 {
	if node.children_count < 2 { return flat.source_type_void }
	mut context := e.runtime_type_context()
	context.runtime_infer_condition_bindings(e.child(node, 0))
	then_type := context.infer_expr_type_name(e.child(node, 1))
	else_type := if node.children_count > 2 {
		e.infer_expr_type_name(e.child(node, 2))
	} else {
		flat.source_type_void
	}
	if then_type == flat.source_type_void { return else_type }
	if else_type == flat.source_type_void { return then_type }
	if then_type == 0 || else_type == 0 { return 0 }
	if then_type == else_type { return then_type }
	if then_type == flat.source_type_none {
		return if flat.source_type_shape(else_type).has(.optional) {
			else_type
		} else {
			flat.source_type_composition_one(.option, else_type)
		}
	}
	if else_type == flat.source_type_none {
		return if flat.source_type_shape(then_type).has(.optional) {
			then_type
		} else {
			flat.source_type_composition_one(.option, then_type)
		}
	}
	if (then_type == flat.source_type_u8 && else_type == flat.source_type_rune)
		|| (then_type == flat.source_type_rune && else_type == flat.source_type_u8) {
		if e.runtime_if_tails_fit_byte(node) { return flat.source_type_u8 }
	}
	if variants := e.sum_types.type_ids(then_type) {
		if else_type in variants { return then_type }
	}
	if variants := e.sum_types.type_ids(else_type) {
		if then_type in variants { return else_type }
	}
	// The ordinary checker keeps the first primitive branch. Nominal types,
	// including rune, take precedence over a primitive branch.
	if vtypes.builtin_type_value_id(then_type) !is vtypes.Primitive { return then_type }
	if vtypes.builtin_type_value_id(else_type) !is vtypes.Primitive { return else_type }
	return then_type
}

fn (e &Eval) runtime_if_tails_fit_byte(node &flat.Node) bool {
	if node.children_count < 3 { return false }
	for i in 1 .. 3 {
		mut context := e.runtime_type_context()
		if i == 1 { context.runtime_infer_condition_bindings(e.child(node, 0)) }
		mut tail := context.child_node(node, i)
		if i == 2 && tail.kind == .if_expr {
			if !context.runtime_if_tails_fit_byte(tail) { return false }
			continue
		}
		for tail.kind in [.block, .expr_stmt] {
			if tail.children_count == 0 { return false }
			if tail.kind == .block {
				for id in context.children(tail)[..int(tail.children_count) - 1] {
					decl := context.node(id)
					if decl.kind == .decl_assign { context.runtime_infer_declaration(decl) }
				}
			}
			tail = context.child_node(tail, tail.children_count - 1)
		}
		if tail.kind == .char_literal {
			value := context.comptime_char_literal(tail.value_text()) or { return false }
			if value < 0 || value > 255 { return false }
		} else {
			// Infer the original branch in its own lexical context.
			if context.infer_expr_type_name(context.child(node, i)) != flat.source_type_u8 {
				return false
			}
		}
	}
	return true
}

fn (e &Eval) runtime_match_type(node &flat.Node) u32 {
	if node.children_count < 2 { return flat.source_type_void }
	mut result := flat.source_type_void
	mut numeric := u32(0)
	mut all_numeric := true
	mut optional := false
	mut is_result := false
	for i in 1 .. node.children_count {
		branch := e.child_node(node, i)
		if branch.kind != .match_branch { continue }
		start := if branch.value == 'else' { 0 } else { branch.value.int() }
		mut context := e.runtime_type_context()
		if start == 1 {
			pattern_id := context.child(branch, 0)
			pattern := context.node(pattern_id)
			mut typ := context.type_value_name_from_expr(pattern_id) or { u32(0) }
			if typ == 0 && pattern.kind == .ident && is_builtin_type_name(pattern.source_value_id()) {
				typ = pattern.source_value_id()
			}
			if typ != 0 {
				context.runtime_bind_inferred_type(context.child(node, 0), typ)
			}
		}
		typ := context.runtime_statement_tail_type(context.children(branch)[start..])
		if typ == flat.source_type_void { continue }
		if typ == 0 { return 0 }
		if result == flat.source_type_void { result = typ }
		shape := flat.source_type_shape(typ)
		base := if shape.has(.optional) { flat.source_type_syntax(typ).raw_base() } else { typ }
		optional = optional || shape.has(.optional)
		is_result = is_result || shape.has(.result_type)
		if runtime_match_numeric_type(base) {
			numeric = if numeric == 0 { base } else { runtime_match_promoted_type(numeric, base) }
		} else {
			all_numeric = false
		}
	}
	if all_numeric && numeric != 0 {
		return if optional {
			flat.source_type_composition_one(if is_result { .result } else { .option }, numeric)
		} else {
			numeric
		}
	}
	return result
}

fn runtime_match_numeric_type(typ u32) bool {
	return typ in [flat.source_type_int, flat.source_type_i8, flat.source_type_i16,
		flat.source_type_i32, flat.source_type_i64, flat.source_type_u8, flat.source_type_u16,
		flat.source_type_u32, flat.source_type_u64, flat.source_type_isize, flat.source_type_uint,
		flat.source_type_rune, flat.source_type_f32, flat.source_type_f64]
}

fn runtime_match_numeric_rank(typ u32) int {
	return match typ {
		flat.source_type_i8, flat.source_type_u8 { 8 }
		flat.source_type_i16, flat.source_type_u16 { 16 }
		flat.source_type_i64, flat.source_type_u64, flat.source_type_isize, flat.source_type_uint {
			64
		}
		else { 32 }
	}
}

fn runtime_match_promoted_type(a u32, b u32) u32 {
	if a == b { return a }
	if a == flat.source_type_f64 || b == flat.source_type_f64 { return flat.source_type_f64 }
	if a == flat.source_type_f32 || b == flat.source_type_f32 { return flat.source_type_f32 }
	ra := runtime_match_numeric_rank(a)
	rb := runtime_match_numeric_rank(b)
	if ra > rb { return a }
	if rb > ra { return b }
	return if a == flat.source_type_int { b } else { a }
}

fn (e &Eval) runtime_or_type(node &flat.Node) u32 {
	if node.children_count == 0 { return 0 }
	typ := e.infer_expr_type_name(e.child(node, 0))
	if typ != 0 {
		return if flat.source_type_shape(typ).has(.optional) {
			flat.source_type_syntax(typ).raw_base()
		} else {
			typ
		}
	}
	if node.children_count > 1 {
		return e.infer_expr_type_name(e.child(node, 1))
	}
	return 0
}

fn (e &Eval) runtime_typed_expression_flow(signal FlowSignal, typ u32) FlowSignal {
	if signal.kind != .normal || signal.values.len != 1
		|| typ in [u32(0), flat.source_type_void, flat.source_type_none] {
		return signal
	}
	return FlowSignal{
		...signal
		values: [e.adapt_value_to_type_name(signal.values[0], typ)]
	}
}
