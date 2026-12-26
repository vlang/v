module verify

import v.flat

fn is_proof_block(node &flat.Node) bool {
	return node.kind == .comptime_if && node.value.trim_space() in ['v_proof?', 'v_proof ?']
}

// Verify a pure proof script even when its compile-time flag is disabled.
// Work with a separate environment so a proof can never change executable
// bindings or eliminate a path through the surrounding function.
fn (mut g Generator) proof_block(node &flat.Node, state State) ! {
	if node.children_count != 1 || g.a.child_node(node, 0).kind != .block {
		return g.failure(node, 'a proof block cannot have an else branch')
	}
	g.proof_steps(g.a.children_of(g.a.child_node(node, 0)), state)!
}

fn (mut g Generator) proof_steps(ids []flat.NodeId, state State) ! {
	mut proof := State{ path: state.path, bindings: state.bindings.clone() }
	for id in ids {
		step := g.a.node(id)
		if step.kind == .expr_stmt && step.children_count == 1 {
			g.apply_lemma(g.a.child_node(step, 0), mut proof)!
			continue
		}
		if step.kind == .for_in_stmt {
			g.universal_step(id, proof)!
			continue
		}
		if step.kind == .decl_assign && step.children_count == 2 {
			name := g.a.child_node(step, 0)
			if name.kind != .ident || name.value in proof.bindings || name.value == '_' || name.is_mut || step.is_mut {
				return g.failure(step, 'expected a fresh immutable proof binding')
			}
			value := g.proof_expression(g.a.child(step, 1), mut proof)!
			proof.bindings[name.value] = Binding{ value: value }
			continue
		}
		if step.kind != .assert_stmt || step.children_count !in [1, 2] {
			return g.failure(step, 'expected an immutable binding, assertion, lemma call or range proof')
		}
		value := g.proof_expression(g.a.child(step, 0), mut proof)!
		if value.typ != .boolean { return g.failure(step, 'expected a Boolean proof goal') }
		mut label := 'proof'
		if step.children_count == 2 {
			message := g.a.child_node(step, 1)
			if message.kind != .string_literal {
				return g.failure(step, 'expected a literal proof label')
			}
			label = message.value
		}
		g.obligation(step, '${label}: ${g.source_text(step)}', value.term, proof.path)
		if label.starts_with('hole:') {
			last := g.obligations.len - 1
			g.obligations[last] = &Obligation{ ...g.obligations[last], open_hole: true, edit: g.hole_edit(step), candidate: 'assert ${g.source_text(g.a.child_node(step, 0))}' }
		} else {
			g.record_fact(value.term, g.a.child_node(step, 0))
			proof.path = g.path_and(proof.path, value.term)
		}
	}
}

// A lemma may contribute facts only after proving that it returns normally.
// Require a real dependency so a recursive or abstract call cannot be an axiom.
fn (mut g Generator) apply_lemma(node &flat.Node, mut proof State) ! {
	if node.kind != .call || node.children_count == 0 {
		return g.failure(node, 'expected a direct lemma call')
	}
	callee := g.a.child_node(node, 0)
	name := callee.value
	if callee.kind != .ident || name in proof.bindings || name in g.abstract_targets
		|| name !in g.functions[g.function_name].calls || 'total' !in g.policies[name] {
		return g.failure(node, 'a lemma must be a separate verified total function')
	}
	lemma := g.functions[name]
	if lemma.result_type != .void || lemma.ensures.len == 0
		|| lemma.parameters.any(!it.typ.is_scalar() || it.is_mut) {
		return g.failure(node, 'a lemma requires immutable scalar inputs, a postcondition and no return value')
	}
	for arg in g.a.children_of(node)[1..] {
		g.validate_proof_expression(arg, proof)!
	}
	g.call(node, mut proof)!
}

fn (mut g Generator) proof_expression(id flat.NodeId, mut state State) !Value {
	g.validate_proof_expression(id, state)!
	return g.expression(id, mut state)
}

fn (g &Generator) validate_proof_expression(id flat.NodeId, state State) ! {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return error('missing proof expression') }
	node := g.a.node(id)
	match node.kind {
		.ident {
			binding := state.bindings[node.value] or { return g.failure(node, 'unknown proof binding') }
			if !binding.value.typ.is_scalar() && !binding.value.typ.is_float() {
				return g.failure(node, 'proof expressions require scalar bindings')
			}
		}
		.int_literal, .float_literal, .bool_literal, .paren, .prefix, .infix {}
		.index, .selector {
			if (node.kind == .index && node.children_count != 2)
				|| (node.kind == .selector && (node.value != 'len' || node.children_count != 1)) {
				return g.failure(node, 'proofs support indexed reads and lengths')
			}
			owner := g.a.child_node(node, 0)
			binding := state.bindings[owner.value] or { return g.failure(node, 'expected a sequence binding') }
			if owner.kind != .ident || binding.value.typ !in [.array, .text] || (binding.value.typ == .array
				&& !binding.value.element_type.is_scalar()) {
				return g.failure(node, 'expected a scalar sequence')
			}
			if node.kind == .index { g.validate_proof_expression(g.a.child(node, 1), state)! }
			return
		}
		else { return g.failure(node, 'unsupported expression in proof block') }
	}
	for child in g.a.children_of(node) { g.validate_proof_expression(child, state)! }
}

// A counterexample may choose any index in the interval. No expansion or
// induction is needed because proof steps cannot modify the outer bindings.
fn (mut g Generator) universal_step(id flat.NodeId, state State) ! {
	node := g.a.node(id)
	children := g.a.children_of(node)
	if node.op != .none || node.is_mut || node.value !in ['3', '4'] || children.len < node.value.int()
		|| children[1] != flat.empty_node || g.a.formatter_sources[int(id)] == '...' {
		return g.failure(node, 'expected a proof over an exclusive integer range')
	}
	key := g.loop_binding(children[0], state)!
	header := node.value.int()
	mut bounds_ids := children[2..header].clone()
	if header == 3 {
		interval := g.a.node(children[2])
		if interval.kind != .range || interval.children_count != 2 {
			return g.failure(node, 'expected a proof over an integer range')
		}
		bounds_ids = g.a.children_of(interval)
	}
	low := g.stable_range_bound(bounds_ids[0], [], state)!
	high := g.stable_range_bound(bounds_ids[1], [], state)!
	index := g.fresh_scalar('proof index ${key}', .integer)
	bounds := '(and (bvsle ${low.term} ${index.term}) (bvslt ${index.term} ${high.term}))'
	mut inner := State{ bindings: state.bindings.clone(), path: g.path_and(state.path, bounds) }
	inner.bindings[key] = Binding{ value: index }
	g.proof_steps(children[header..], inner)!
}
