module verify

import v.flat

fn (mut g Generator) invariant_loop(node &flat.Node, mut state State) ! {
	saved := g.in_induction
	g.in_induction = true
	defer { g.in_induction = saved }
	parts := g.a.children_of(node)
	if parts.len >= 3 && node.value in ['', 'c_style'] && (node.value == 'c_style'
		|| g.a.node(parts[0]).kind != .empty
		|| g.a.node(parts[1]).kind == .empty || g.a.node(parts[2]).kind != .empty) {
		// `for {}` and `for init; condition; post {}` without invariants are
		// expanded like a conditional loop.
		g.in_induction = saved
		g.c_style_loop(node, parts, mut state)!
		return
	}
	if parts.len == 3 && node.value == '' && !g.contains_value_branch(parts[1]) {
		// `for condition {}` waits.
		g.in_induction = saved
		g.arbitrary_loop(node, ArbitraryLoop{
			form:      .conditional
			condition: parts[1]
		}, 'a loop without a body is unsupported here', mut state)!
		return
	}
	if parts.len < 4 || node.value != '' || g.a.node(parts[0]).kind != .empty
		|| g.a.node(parts[1]).kind == .empty || g.a.node(parts[2]).kind != .empty
		|| g.contains_value_branch(parts[1]) {
		return g.failure(node, 'unsupported loop, expected a condition and a leading invariant')
	}
	mut measure := ''
	mut end := 3
	for end < parts.len {
		clause := g.a.node(parts[end])
		if clause.kind != .assert_stmt || clause.children_count != 2 { break }
		message := g.a.child_node(clause, 1)
		if message.kind != .string_literal || message.value !in ['invariant', 'decreases'] { break }
		if message.value == 'decreases' {
			expr := g.a.child_node(clause, 0)
			if measure != '' || expr.kind != .infix || expr.op != .ge || expr.children_count != 2
				|| g.a.child_node(expr, 0).kind != .ident || g.a.child_node(expr, 1).kind != .int_literal
				|| g.a.child_node(expr, 1).value != '0' {
				return g.failure(clause, "expected one loop measure: assert n >= 0, 'decreases'")
			}
			measure = g.a.child_node(expr, 0).value
			if measure !in state.bindings || !state.bindings[measure].value.typ.is_integer() {
				return g.failure(clause, 'loop measure must be an integer binding')
			}
		}
		if g.contains_value_branch(g.a.child(clause, 0)) {
			return g.failure(clause, 'value branches in loop invariants are unsupported')
		}
		end++
	}
	if end == 3 {
		g.in_induction = saved
		g.expanded_loop(node, parts[1], parts[3..], mut state)!
		return
	}
	if 'total' in g.policies[g.function_name] && measure == '' {
		return g.failure(node, 'total functions require a decreasing measure for invariant loops')
	}
	// Jumps out of an induction body are not modeled.
	g.loop_frames << LoopFrame{}
	defer { g.loop_frames.delete_last() }
	invariants := parts[3..end]
	body := parts[end..]
	g.loop_conditions(invariants, 'entry', mut state)!

	// Forget the initial values of all possible writes, including conditional
	// and nested ones. Entry facts still refer to the original SSA symbols.
	mut writes := map[string]bool{}
	for id in body { g.loop_writes(id, mut writes) }
	for name, binding in state.bindings.clone() {
		if !binding.is_mut { continue }
		value := binding.value
		// Element writes are recorded as `name[]`, map writes included.
		if value.typ == .dictionary && (writes[name] || writes['${name}[]']) {
			return g.failure(node, 'map mutation in an invariant loop is unsupported')
		}
		if value.typ == .record {
			mut fields := value.fields.clone()
			for leaf in g.record_leaves(value.record_name, '', 0) {
				top := leaf.key.all_before('.')
				if writes[name] || writes['${name}.${top}'] {
					g.store_fresh_leaf(mut fields, leaf, 'loop ${name}.${leaf.key}')
				}
			}
			state.bindings[name] = Binding{ is_mut: true, value: Value{ ...value, fields: fields } }
		} else if value.typ in [.array, .text] {
			if writes[name] || writes['${name}[]'] {
				fresh := g.loop_sequence(name, value, writes[name], mut state)
				state.bindings[name] = Binding{ is_mut: true, value: fresh }
			}
		} else if writes[name] {
			state.bindings[name] = Binding{ is_mut: true, value: g.fresh_scalar('loop ${name}', value.typ) }
		}
	}
	// The head stands for any iteration, after any writes of the body.
	g.memory_epoch++
	if g.shares_locals { g.refresh_shared(node, mut state)! }
	g.loop_conditions(invariants, 'assume', mut state)!
	guard := g.expression(parts[1], mut state)!
	if guard.typ != .boolean { return g.failure(node, 'loop condition must have type bool') }
	mut iteration := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, guard.term)
	}
	g.statements(body, mut iteration)!
	// Recheck in the loop head's scope, even when a body local hides a constant.
	for name in iteration.bindings.keys() {
		if name !in state.bindings { iteration.bindings.delete(name) }
	}
	g.loop_conditions(invariants, 'preservation', mut iteration)!
	if measure != '' {
		before := state.bindings[measure].value
		after := iteration.bindings[measure].value
		op := if before.typ.is_unsigned() { 'bvult' } else { 'bvslt' }
		g.obligation(node, 'loop decreases `${measure}`', '(${op} ${after.term} ${before.term})', iteration.path)
	}
	// Only a failed guard reaches the continuation. Early returns were
	// checked in the iteration, and do not have to re-establish the invariant.
	state.path = g.path_and(state.path, negate(guard.term))
}

fn (mut g Generator) loop_conditions(ids []flat.NodeId, phase string, mut state State) ! {
	saved_contract := g.in_contract
	saved_assume := g.assume_safety
	g.in_contract = true
	g.assume_safety = phase == 'assume'
	defer {
		g.in_contract = saved_contract
		g.assume_safety = saved_assume
	}
	for id in ids {
		clause := g.a.node(id)
		condition := g.assertion_condition(g.a.child(clause, 0), mut state)!
		if condition.typ != .boolean {
			return g.failure(clause, 'loop invariant must have type bool')
		}
		if !g.assume_safety {
			g.obligation(clause, 'loop invariant ${phase}: ${g.source_text(clause)}', condition.term, state.path)
		}
		state.path = g.path_and(state.path, condition.term)
	}
}

fn (g &Generator) loop_writes(id flat.NodeId, mut writes map[string]bool) {
	if id == flat.empty_node { return }
	node := g.a.node(id)
	if node.kind == .index_assign && node.children_count == 2 {
		index := g.a.child_node(node, 0)
		if index.kind == .index && index.children_count == 2 {
			owner := g.a.child_node(index, 0)
			if owner.kind == .selector && owner.children_count == 1 {
				// An element of a struct's array field changes that field.
				writes['${g.a.child_node(owner, 0).value}.${owner.value}'] = true
			} else {
				writes['${owner.value}[]'] = true
			}
		}
	}
	if node.kind == .expr_stmt && node.children_count == 1 {
		expr := g.a.child_node(node, 0)
		if is_append(expr) { writes[g.a.child_node(expr, 0).value] = true }
		if expr.kind == .postfix && expr.op in [.inc, .dec] && expr.children_count == 1 {
			target := g.a.child_node(expr, 0)
			if target.kind == .selector && target.children_count == 1 {
				writes['${g.a.child_node(target, 0).value}.${target.value}'] = true
			} else {
				writes[target.value] = true
			}
		}
	}
	if node.kind == .call && node.children_count > 0 {
		// `mut` arguments and method receivers can be changed by the callee.
		callee := g.a.child_node(node, 0)
		if callee.kind == .selector && callee.children_count == 1 {
			writes[g.a.child_node(callee, 0).value] = true
		}
		for child in g.a.children_of(node)[1..] {
			argument := g.a.node(child)
			if argument.is_mut { writes[argument.value] = true }
			// The callee can write through an address.
			if argument.kind == .prefix && argument.op == .amp && argument.children_count == 1 {
				writes[g.a.child_node(argument, 0).value] = true
			}
		}
	}
	if node.kind == .asm_stmt {
		// Conservatively treat every asm operand as written, including inputs.
		for child in g.a.children_of(node) { writes[g.a.node(child).value] = true }
	}
	if node.kind in [.assign, .selector_assign] && node.children_count == 2 {
		lhs := g.a.child_node(node, 0)
		if lhs.kind == .ident {
			writes[lhs.value] = true
		} else if lhs.kind == .selector && lhs.children_count == 1 {
			writes['${g.a.child_node(lhs, 0).value}.${lhs.value}'] = true
		}
	}
	// `a, b = x, y` lists its targets at even positions, and `a, b = f()` as
	// the first child and the children after the call.
	count := node.value.int()
	if node.kind == .assign && count >= 2 && node.value == count.str() {
		children := g.a.children_of(node)
		targets := if children.len == count + 1 {
			mut ids := [children[0]]
			ids << children[2..]
			ids
		} else {
			mut ids := []flat.NodeId{}
			for i := 0; i < children.len; i += 2 {
				ids << children[i]
			}
			ids
		}
		for target in targets {
			lhs := g.a.node(target)
			if lhs.kind == .ident { writes[lhs.value] = true }
		}
	}
	for child in g.a.children_of(node) { g.loop_writes(child, mut writes) }
}
