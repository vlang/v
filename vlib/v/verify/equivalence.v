module verify

import v.flat

// The reference is evaluated on the original arguments, before any local
// assignments. Restrict it to expressions that do not capture any other state.
fn (g &Generator) reference_expression(id flat.NodeId, params []Parameter) ! {
	node := g.a.node(id)
	match node.kind {
		.ident {
			if !params.any(it.name == node.value) {
				return g.failure(node, 'reference expression may read only its parameters')
			}
		}
		.int_literal, .bool_literal, .infix, .prefix, .paren {}
		else { return g.failure(node, 'unsupported reference expression `${node.kind}`') }
	}
	for child in g.a.children_of(node) {
		g.reference_expression(child, params)!
	}
}

fn (mut g Generator) prepare_reference(implementation string, reference string) ! {
	if implementation == '' || implementation == reference {
		return error('equivalence requires two distinct functions, use --only NAME --equivalent REFERENCE')
	}
	target := g.functions[implementation] or { return error('unavailable implementation `${implementation}`') }
	spec := g.functions[reference] or { return error('unavailable reference `${reference}`') }
	for f in [target, spec] {
		node := g.a.node(f.node)
		if f.requires.len > 0 || f.return_mode != '' || f.return_bindings.len != 0
			|| !f.result_type.is_scalar() || f.result_type != spec.result_type
			|| node.typ_text() != g.a.node(spec.node).typ_text()
			|| f.parameters.len != spec.parameters.len || node.generic_params().len > 0
			|| f.measure != '' || f.calls.len > 0 {
			return g.failure(node, 'equivalence requires matching, nonrecursive scalar functions without preconditions or calls')
		}
		for i, p in f.parameters {
			param := g.a.node(p.node)
			if p.is_mut || p.name == '_' || !p.typ.is_scalar() || p.typ != spec.parameters[i].typ
				|| param.op != .none || param.typ_text() != g.a.node(spec.parameters[i].node).typ_text() {
				return g.failure(param, 'equivalence requires matching immutable scalar parameters')
			}
		}
	}
	if spec.body.len != 1 || g.a.node(spec.body[0]).kind != .return_stmt
		|| g.a.node(spec.body[0]).children_count != 1 {
		return error('the reference must be a single return expression')
	}
	g.reference_expression(g.a.child(g.a.node(spec.body[0]), 0), spec.parameters)!
	g.reference = reference
	g.implementation = implementation
	// Exclude vacuous equivalence through panics or divergence.
	g.policies[implementation] << 'total'
}

fn (mut g Generator) evaluate_reference(target Function, path string) !string {
	spec := g.functions[g.reference]
	mut state := State{ path: path }
	for i, p in spec.parameters {
		state.bindings[p.name] = g.entry_bindings[target.parameters[i].name]
	}
	ret := g.a.node(spec.body[0])
	value := g.expression(g.a.child(ret, 0), mut state)!
	return g.convert_value(ret, value, spec.result_type, '')!.term
}
