module verify

import v.flat

// A worker receives scalar snapshots and cannot access caller storage. Keep
// its completion path private until wait, including postcondition assumptions.
fn (mut g Generator) spawn_worker(node &flat.Node, mut state State) !Value {
	g.check_local_effect(node)!
	if node.value != 'spawn' || node.children_count != 1 || node.is_detached_spawn() {
		return g.failure(node, 'expected a named spawn handle')
	}
	call := g.a.child_node(node, 0)
	if call.kind != .call || call.children_count == 0 {
		return g.failure(node, 'expected a direct worker call')
	}
	callee := g.a.child_node(call, 0)
	function := g.functions[callee.value] or { return g.failure(node, 'unknown worker') }
	if callee.kind != .ident || callee.value in state.bindings || function.parameters.any(!it.typ.is_scalar())
		|| !function.result_type.is_scalar() {
		return g.failure(node, 'workers require scalar value parameters and a scalar result')
	}
	for id in g.a.children_of(call)[1..] {
		if g.contains_value_branch(id) || g.can_change(id) {
			return g.failure(node, 'use explicit locals for spawn arguments with branches or effects')
		}
	}
	mut worker := State{ bindings: state.bindings.clone(), path: state.path }
	mut outputs := []Value{}
	payload := g.call_with_results(call, mut worker, false, true, mut outputs)!
	return Value{ typ: .worker, term: payload.term, element_type: payload.typ, joined: 'false', completion: worker.path }
}

fn (mut g Generator) wait_worker(callee &flat.Node, mut state State) !Value {
	owner := g.a.child_node(callee, 0)
	worker := g.handle(owner, .worker, state)!
	available := negate(worker.joined)
	g.safety(callee, 'thread has not been joined', available, mut state)
	state.path = g.path_and(g.path_and(state.path, available), worker.completion)
	state.bindings[owner.value] = Binding{ value: Value{ ...worker, joined: 'true' } }
	return Value{ typ: worker.element_type, term: worker.term }
}
