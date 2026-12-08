module driver

import v.flat
import v.types

// A request has a file/module context, but it does not have the values of the
// surrounding runtime locals. Record their lexical names so evaluation cannot
// silently resolve a shadowed module constant or function instead.
fn meta_request_runtime_bindings(a &flat.FlatAst, requests []MetaRequest, tc &types.TypeChecker) map[int]map[string]u32 {
	mut wanted := map[int]bool{}
	for request in requests {
		wanted[int(request.id)] = true
	}
	mut bindings := map[int]map[string]u32{}
	for i, node in a.nodes {
		if node.kind == .file && node.children_count > 0 {
			mut locals := map[string]u32{}
			meta_collect_runtime_bindings(a, flat.NodeId(i), wanted, tc, mut locals, mut bindings)
		}
	}
	for id, _ in a.specialized_fn_nodes {
		mut locals := map[string]u32{}
		meta_collect_runtime_bindings(a, flat.NodeId(id), wanted, tc, mut locals, mut bindings)
	}
	return bindings
}

fn meta_collect_runtime_bindings(a &flat.FlatAst, id flat.NodeId, wanted map[int]bool, tc &types.TypeChecker,
	mut locals map[string]u32, mut bindings map[int]map[string]u32) {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return
	}
	if wanted[int(id)] {
		mut context := (bindings[int(id)] or { map[string]u32{} }).clone()
		for name, type_id in locals {
			context[name] = type_id
		}
		bindings[int(id)] = context
	}
	node := a.node(id)
	if node.kind == .paren && node.value == '__v3_comptime_value' {
		return
	}
	match node.kind {
		.fn_decl, .fn_literal {
			mut function_locals := map[string]u32{}
			mut in_signature := true
			for i in 0 .. node.children_count {
				child := a.child_node(node, i)
				if child.kind == .param || (node.kind == .fn_literal && in_signature
					&& child.kind == .ident) {
					meta_bind_runtime_name(a, a.child(node, i), tc, mut function_locals)
				} else {
					in_signature = false
				}
			}
			for i in 0 .. node.children_count {
				meta_collect_runtime_bindings(a, a.child(node, i), wanted, tc,
					mut function_locals, mut bindings)
			}
			return
		}
		.lambda_expr {
			mut lambda_locals := locals.clone()
			for i in 0 .. node.children_count - 1 {
				meta_bind_runtime_name(a, a.child(node, i), tc, mut lambda_locals)
			}
			if node.children_count > 0 {
				meta_collect_runtime_bindings(a, a.child(node, int(node.children_count) - 1),
					wanted, tc, mut lambda_locals, mut bindings)
			}
			return
		}
		.decl_assign {
			lhs_count := meta_assignment_lhs_count(node)
			rhs_count := int(node.children_count) - lhs_count
			for i in 0 .. rhs_count {
				meta_collect_runtime_bindings(a, a.child(node, i * 2 + 1), wanted, tc,
					mut locals, mut bindings)
			}
			// All initializers see the old scope; newly declared names enter it
			// together, including a tuple assignment with one shared initializer.
			for i in 0 .. lhs_count {
				index := if i < rhs_count { i * 2 } else { rhs_count + i }
				meta_bind_runtime_name(a, a.child(node, index), tc, mut locals)
			}
			return
		}
		.for_in_stmt {
			header_count := if node.value.int() > 0 { node.value.int() } else { 3 }
			for i in 2 .. header_count {
				meta_collect_runtime_bindings(a, a.child(node, i), wanted, tc, mut locals,
					mut bindings)
			}
			mut loop_locals := locals.clone()
			for i in 0 .. 2 {
				meta_bind_runtime_name(a, a.child(node, i), tc, mut loop_locals)
			}
			for i in header_count .. node.children_count {
				meta_collect_runtime_bindings(a, a.child(node, i), wanted, tc, mut loop_locals,
					mut bindings)
			}
			return
		}
		.if_expr {
			if node.children_count == 0 {
				return
			}
			mut then_locals := locals.clone()
			meta_collect_runtime_bindings(a, a.child(node, 0), wanted, tc, mut then_locals,
				mut bindings)
			if node.children_count > 1 {
				meta_collect_runtime_bindings(a, a.child(node, 1), wanted, tc, mut then_locals,
					mut bindings)
			}
			if node.children_count > 2 {
				mut else_locals := locals.clone()
				meta_collect_runtime_bindings(a, a.child(node, 2), wanted, tc, mut else_locals,
					mut bindings)
			}
			return
		}
		.or_expr {
			if node.children_count > 0 {
				meta_collect_runtime_bindings(a, a.child(node, 0), wanted, tc, mut locals,
					mut bindings)
			}
			mut fallback_locals := locals.clone()
			fallback_locals['err'] = flat.source_type_id('IError')
			for i in 1 .. node.children_count {
				meta_collect_runtime_bindings(a, a.child(node, i), wanted, tc, mut fallback_locals,
					mut bindings)
			}
			return
		}
		.select_branch {
			mut branch_locals := locals.clone()
			if node.value == 'recv' && node.children_count >= 2 {
				// A receive declaration stores the name and receive expression as
				// separate children, rather than a normal decl_assign node. The
				// channel expression still sees the surrounding scope.
				meta_collect_runtime_bindings(a, a.child(node, 1), wanted, tc, mut locals,
					mut bindings)
				meta_bind_runtime_name(a, a.child(node, 0), tc, mut branch_locals)
				for i in 2 .. node.children_count {
					meta_collect_runtime_bindings(a, a.child(node, i), wanted, tc,
						mut branch_locals, mut bindings)
				}
			} else {
				for i in 0 .. node.children_count {
					meta_collect_runtime_bindings(a, a.child(node, i), wanted, tc,
						mut branch_locals, mut bindings)
				}
			}
			return
		}
		.call {
			if node.children_count > 1 {
				callee := a.child_node(node, 0)
				if callee.kind == .selector && callee.value in ['map', 'filter', 'any', 'all',
					'count', 'sort', 'sorted'] {
					if element_type := meta_implicit_array_element_type(a, id, callee, tc) {
						meta_collect_runtime_bindings(a, a.child(node, 0), wanted, tc, mut locals,
							mut bindings)
						mut implicit_locals := locals.clone()
						for name in if callee.value in ['sort', 'sorted'] {
							['a', 'b']
						} else {
							['it']
						} {
							implicit_locals[name] = element_type
						}
						for i in 1 .. node.children_count {
							meta_collect_runtime_bindings(a, a.child(node, i), wanted, tc,
								mut implicit_locals, mut bindings)
						}
						return
					}
				}
			}
		}
		.array_init {
			for i in 0 .. node.children_count {
				child := a.child_node(node, i)
				mut initializer_locals := locals.clone()
				if child.kind == .field_init && child.value == 'init' {
					initializer_locals['index'] = flat.source_type_int
				}
				meta_collect_runtime_bindings(a, a.child(node, i), wanted, tc,
					mut initializer_locals, mut bindings)
			}
			return
		}
		.block, .for_stmt, .match_stmt, .match_branch, .comptime_if, .comptime_for {
			mut scope_locals := locals.clone()
			for i in 0 .. node.children_count {
				meta_collect_runtime_bindings(a, a.child(node, i), wanted, tc, mut scope_locals,
					mut bindings)
			}
			return
		}
		else {}
	}
	for i in 0 .. node.children_count {
		meta_collect_runtime_bindings(a, a.child(node, i), wanted, tc, mut locals, mut bindings)
	}
}

// Only array shorthand introduces it/a/b; an ordinary receiver method with the
// same name evaluates its arguments in the surrounding lexical scope.
fn meta_implicit_array_element_type(a &flat.FlatAst, call_id flat.NodeId, callee &flat.Node,
	tc &types.TypeChecker) ?u32 {
	if callee.children_count == 0 {
		return none
	}
	receiver_id := a.child(callee, 0)
	if !isnil(tc) {
		if resolved_name := tc.resolved_call_name(call_id) {
			if !resolved_name.starts_with('array.') {
				return none
			}
		}
		if checked := tc.expr_type(receiver_id) {
			mut resolved := checked
			for {
				match resolved {
					types.Alias, types.Pointer { resolved = *resolved.base_type }
					types.Array, types.ArrayFixed { return resolved.elem_type.source_type_id() }
					types.Unknown { break }
					else { return none }
				}
			}
		}
	}
	receiver := a.node(receiver_id)
	if receiver.kind == .struct_init {
		return none
	}
	if receiver.typ != 0 {
		shape := flat.source_type_shape(receiver.typ)
		syntax := flat.source_type_syntax(receiver.typ)
		if shape.has(.array_type) {
			return syntax.raw_base()
		}
		if shape.has(.leading_bracket) && syntax.bracket_closed() {
			return syntax.bracket_base()
		}
		return none
	}
	// An untyped script receiver still needs the runtime-name barrier. Once
	// checked, the receiver type above distinguishes ordinary user methods.
	return u32(0)
}

fn meta_bind_runtime_name(a &flat.FlatAst, id flat.NodeId, tc &types.TypeChecker,
	mut locals map[string]u32) {
	node := a.node(id)
	if node.kind in [.ident, .param] && node.value.len > 0 && node.value != '_' {
		mut type_id := node.typ
		if type_id == 0 && !isnil(tc) {
			if checked := tc.expr_type(id) {
				type_id = checked.source_type_id()
			}
		}
		locals[node.value] = type_id
	}
}

fn meta_assignment_lhs_count(node &flat.Node) int {
	if node.value.is_int() {
		count := node.value.int()
		if count > 0 && count <= int(node.children_count) {
			return count
		}
	}
	if node.children_count <= 2 {
		return if node.children_count > 0 { 1 } else { 0 }
	}
	return int(node.children_count) - 1
}
