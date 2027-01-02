module verify

import v.flat

const proof_attributes = ['never_panics', 'total', 'no_io', 'no_nan']

const effect_requirements = ['no_alloc', 'no_write', 'isolated']

fn (g &Generator) forbids_panic() bool {
	return g.policies[g.function_name].any(it in ['never_panics', 'total'])
}

// Stronger guarantees require a closed subset. In particular, a fresh result
// for an abstract call is sound for partial correctness but says nothing about
// the callee's termination, I/O or panics.
fn (mut g Generator) verify_policy_and_body(f Function) ! {
	policies := g.policies[f.name]
	if policies.len == 0 {
		g.function(f)!
		return
	}
	node := g.a.node(f.node)
	if f.template_name != '' || f.generic_names.len > 0 || f.return_mode != ''
		|| f.return_bindings.len > 0 || f.parameters.any(it.is_mut
		|| (!it.typ.is_scalar() && !it.typ.is_float() && it.typ != .text
			&& !(it.typ == .array && it.element_type.is_scalar())))
		|| !(f.result_type.is_scalar() || f.result_type.is_float() || f.result_type == .void) {
		return g.failure(node, 'verification attributes require immutable scalar or sequence inputs and a scalar or void result')
	}
	if policies.any(it in effect_requirements) {
		for param in f.parameters {
			decl := g.a.node(param.node)
			if g.version.enabled && param.typ in [.array, .text] && decl.op == .none
				&& (decl.typ_text() == 'string' || decl.typ_text() == '[]${param.element_type.name()}') {
				continue
			}
			if !param.typ.is_scalar() || decl.op != .none || decl.typ_text() != param.typ.name() {
				return g.failure(node, 'effect checks require built-in scalar inputs by value')
			}
		}
		if f.result_type != .void && (!f.result_type.is_scalar() || node.typ_text() != f.result_type.name()) {
			return g.failure(node, 'effect checks require a built-in scalar or void result')
		}
	}
	for id in f.body {
		g.check_policy_nodes(id, f, policies)!
	}
	g.function(f)!
	if g.calls_unseen[f.name] {
		return g.failure(node, 'verification attributes require all callees to be modeled')
	}
}

fn (g &Generator) check_policy_nodes(id flat.NodeId, f Function, policies []string) ! {
	if id == flat.empty_node { return }
	node := g.a.node(id)
	if is_proof_block(node) { return }
	if policies.any(it in effect_requirements) {
		if node.kind == .decl_assign && node.value in ['static', 'shared'] {
			return g.failure(node, 'effect checks exclude static and shared storage')
		}
		if node.kind == .ident && (node.value in g.global_decls[g.modules[f.file]]
			|| node.value in g.constants) {
			return g.failure(node, 'effect checks exclude global storage')
		}
		if (node.kind == .prefix && node.op in [.amp, .mul]) || (node.kind == .index && !g.version.enabled) || node.kind == .string_literal
			|| (node.kind == .call && g.is_builtin_panic(node, false)) {
			return g.failure(node, 'effect checks exclude references, sequences and panic')
		}
		if 'no_write' in policies && node.kind in [.assign, .postfix] {
			return g.failure(node, 'no_write forbids mutation after initialization')
		}
		if 'isolated' in policies {
			if node.kind == .for_stmt || f.measure != '' {
				return g.failure(node, 'isolated requires loop-free, nonrecursive workers')
			}
			// Only a top-level binding survives until every subsequent return.
			// Ordinary handle checks exclude copies, escapes and repeated waits.
			if node.kind == .decl_assign && node.children_count == 2 && id in f.body
				&& g.a.child_node(node, 1).kind == .spawn_expr {
				lhs := g.a.child_node(node, 0)
				worker := g.a.child_node(node, 1)
				if 'no_alloc' in policies || lhs.kind != .ident || lhs.value == '_'
					|| worker.children_count != 1 || worker.is_detached_spawn() {
					return g.failure(node, 'isolated spawn requires allocation and a named handle')
				}
				g.check_policy_nodes(g.a.child(worker, 0), f, policies)!
				return
			}
			if node.kind == .call && node.children_count == 1 {
				callee := g.a.node(g.callee_id(node))
				if callee.kind == .selector && callee.value == 'wait' && callee.children_count == 1
					&& g.a.child_node(callee, 0).kind == .ident {
					g.check_policy_nodes(g.a.child(callee, 0), f, policies)!
					return
				}
			}
		}
	}
	match node.kind {
		.empty, .int_literal, .float_literal, .bool_literal, .string_literal, .char_literal,
		.ident, .infix, .prefix, .postfix, .paren, .if_expr, .index, .expr_stmt, .assign,
		.decl_assign, .return_stmt, .for_stmt, .assert_stmt, .break_stmt, .continue_stmt {
		}
		.selector {
			if node.value != 'len' {
				return g.failure(node, 'only sequence lengths are supported in functions with verification attributes')
			}
		}
		.block {
			if node.value != '' {
				return g.failure(node, 'unsafe or special block in function with verification attributes')
			}
		}
		.call {
			callee := g.a.node(g.callee_id(node))
			if !g.is_builtin_panic(node, false) {
				if callee.kind != .ident || (callee.value !in f.calls && !(callee.value == f.name && f.measure != '')) {
					return g.failure(node, 'verification attributes require a direct verified call')
				}
				provided := g.policies[callee.value]
				for policy in policies {
					if policy !in provided && !(policy in ['never_panics', 'no_io'] && 'total' in provided) {
						return g.failure(node, 'callee `${callee.value}` must also guarantee `${policy}`')
					}
				}
			}
		}
		else {
			return g.failure(node, 'unsupported `${node.kind}` in function with verification attributes')
		}
	}
	for child in g.a.children_of(node) {
		g.check_policy_nodes(child, f, policies)!
	}
}
