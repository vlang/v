module verify

import v.flat

const proof_attributes = ['never_panics', 'total', 'no_io', 'no_nan']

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
