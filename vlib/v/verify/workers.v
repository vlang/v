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

// spawn_statement translates `spawn f(mut x, y)` without a handle. The thread is
// unseen code that keeps every argument.
fn (mut g Generator) spawn_statement(node &flat.Node, mut state State) ! {
	g.check_local_effect(node)!
	call := if node.children_count == 1 { g.a.child_node(node, 0) } else { node }
	if call.kind != .call || call.children_count == 0 {
		return g.failure(node, 'expected a direct worker call')
	}
	callee := g.a.child_node(call, 0)
	if callee.kind != .ident || callee.children_count != 0 || callee.value in state.bindings {
		return g.failure(node, 'expected a spawned function')
	}
	signature := g.signatures[callee.value] or { return g.failure(node, 'unknown worker') }
	if signature.ambiguous || signature.has_requires || g.takes_checked_type(signature)
		|| g.conditional_functions[callee.value] {
		return g.failure(node, 'a spawned function with preconditions, range or invariant parameters is unsupported')
	}
	arguments := g.a.children_of(call)[1..]
	if arguments.len > 1 && arguments.any(g.can_change(it)) {
		return g.failure(node, 'use explicit locals for spawn arguments with branches or effects')
	}
	for argument in arguments { g.hand_over(argument, mut state)! }
	g.unseen_effect(node, true, mut state)!
}

// spawned_value translates `s.thread = spawn f(x)`: the thread is not modeled.
fn (mut g Generator) spawned_value(node &flat.Node, mut state State) !Value {
	if g.in_contract || g.constant_stack.len > 0 {
		return g.failure(node, 'expected a direct worker call')
	}
	g.spawn_statement(node, mut state)!
	return Value{
		typ: .opaque
	}
}

// A bare wait or a direct return of wait consumes the same handle as an
// assignment. Leave user-defined methods named wait to ordinary call resolution.
fn (g &Generator) is_worker_wait(call &flat.Node, state State) bool {
	if call.kind != .call || call.children_count != 1 || int(g.a.child(call, 0)) in g.method_targets {
		return false
	}
	callee := g.a.child_node(call, 0)
	if callee.kind != .selector || callee.value != 'wait' || callee.children_count != 1 {
		return false
	}
	owner := g.a.child_node(callee, 0)
	return owner.kind == .ident && state.bindings[owner.value].value.typ == .worker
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
