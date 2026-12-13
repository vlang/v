module verify

import v.flat

fn is_literal_error(a &flat.FlatAst, node &flat.Node) bool {
	return node.kind == .call && node.children_count == 2 && a.child_node(node, 0).kind == .ident
		&& a.child_node(node, 0).value == 'error' && a.child_node(node, 1).kind == .string_literal
}

// The payload is never observed on failure, but needs a well-sorted term
// for the conditional that joins the exits of an expanded call.
fn (g &Generator) absent(typ Scalar) Value {
	term := if typ == .boolean { 'false' } else { '(_ bv0 ${g.width(typ)})' }
	return Value{ typ: typ, term: term, present: 'false' }
}

fn (mut g Generator) fallible_return(node &flat.Node, mut state State) ! {
	if node.children_count != 1 { return g.failure(node, 'expected one option or result value') }
	id := g.a.child(node, 0)
	expr := g.a.node(id)
	if (g.return_mode == '?' && expr.kind == .none_expr)
		|| (g.return_mode == '!' && is_literal_error(g.a, expr) && 'error' !in g.functions && 'error' !in state.bindings) {
		g.check_return(node, g.absent(g.return_type), state)!
		return
	}
	value := g.expression(id, mut state)!
	payload := g.convert_value(node, value, g.return_type, '')!
	g.check_return(node, Value{ ...payload, present: 'true' }, state)!
}

// Only the immediate handler can see the presence flag. Ordinary expressions
// cannot accidentally use the dummy payload of a failed call or lookup.
fn (mut g Generator) outcome(id flat.NodeId, mut state State) !Value {
	node := g.a.node(id)
	if g.in_contract || g.constant_stack.len > 0 || node.is_mut {
		return g.failure(node, 'unsupported fallible expression')
	}
	if node.kind == .index && node.children_count == 2 && node.op == .none && node.value == '' {
		owner := g.expression(g.a.child(node, 0), mut state)!
		if owner.typ == .dictionary {
			return g.map_lookup(owner, g.a.child(node, 1), mut state)
		}
	}
	if node.kind == .call && node.children_count > 0 {
		mut outputs := []Value{}
		value := g.call_with_results(node, mut state, false, false, mut outputs)!
		if value.present != '' { return value }
	}
	return g.failure(node, 'expected a fallible call or map lookup')
}

// An implicit err binding must never resolve to an outer variable or constant.
fn (g &Generator) reject_error_access(id flat.NodeId) ! {
	if id == flat.empty_node { return }
	node := g.a.node(id)
	if node.kind == .ident && node.value == 'err' {
		return g.failure(node, 'inspecting error details is unsupported')
	}
	for child in g.a.children_of(node) { g.reject_error_access(child)! }
}

fn (mut g Generator) handle_outcome(node &flat.Node, mut state State) !Value {
	if node.children_count != 2 { return g.failure(node, 'unsupported failure handler') }
	source := g.a.child_node(node, 0)
	value := g.outcome(g.a.child(node, 0), mut state)!
	payload := Value{ ...value, present: '' }
	handler := g.a.child_node(node, 1)
	mut failed := State{ bindings: state.bindings.clone(), path: g.path_and(state.path, negate(value.present)) }
	success := State{ bindings: state.bindings.clone(), path: g.path_and(state.path, value.present) }
	if node.value != '' {
		if node.value != g.return_mode || g.in_defer || handler.kind != .empty || source.kind != .call
			|| g.a.child_node(source, 0).kind != .ident || g.functions[g.a.child_node(source, 0).value].return_mode != node.value {
			return g.failure(node, 'propagation requires a matching option or result function')
		}
		g.check_return(node, g.absent(g.return_type), failed)!
		state.path = success.path
		return payload
	}
	if handler.kind != .block || handler.children_count != 1 {
		return g.failure(handler, 'expected one fallback expression or return')
	}
	g.reject_error_access(g.a.child(node, 1))!
	if g.a.child_node(handler, 0).kind == .return_stmt {
		g.statement(g.a.child(node, 1), mut failed)!
		state.path = success.path
		return payload
	}
	fallback := g.value_branch(g.a.child(node, 1), mut failed)!
	other := g.convert_value(node, fallback, payload.typ, '')!
	g.merge_states(node, value.present, success, failed, mut state)!
	return g.define('(ite ${value.present} ${payload.term} ${other.term})', payload.typ)
}
