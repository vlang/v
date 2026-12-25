module verify

import v.flat

// is_modeled_worker reports whether the proof can follow the result of a thread.
fn (g &Generator) is_modeled_worker(node &flat.Node, state State) bool {
	if g.in_contract || g.constant_stack.len > 0 || node.value != 'spawn'
		|| node.children_count != 1 || node.is_detached_spawn() {
		return true
	}
	call := g.a.child_node(node, 0)
	if call.kind != .call || call.children_count == 0 { return true }
	callee := g.a.child_node(call, 0)
	if callee.kind != .ident || callee.children_count != 0 { return false }
	function := g.functions[callee.value] or { return callee.value !in g.signatures }
	return callee.value in state.bindings || (function.parameters.all(it.typ.is_scalar())
		&& function.result_type.is_scalar())
}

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
	arguments := g.a.children_of(call)[1..]
	if callee.kind == .selector && callee.children_count == 1 {
		// `spawn server.run()` of a local `server`: the thread keeps the receiver too.
		receiver := g.a.child(callee, 0)
		root := g.address_root(receiver) or { '' }
		if root !in state.bindings || g.can_change(receiver) || g.declares_checked_types() {
			return g.failure(node, 'expected a spawned function')
		}
		for name, signature in g.signatures {
			if name.ends_with('.${callee.value}') && (signature.has_requires
				|| g.takes_checked_type(signature) || g.conditional_functions[name]) {
				return g.failure(node, 'expected a spawned function')
			}
		}
		g.forget_value(receiver, mut state)!
		g.expose_place(callee, receiver, state)!
		if g.a.node(receiver).kind == .ident {
			g.share_targets(callee, '', false, [root], true, state)!
		}
	} else {
		mut name := callee.value
		if g.is_computed_callee(callee) && callee.kind in [.fn_literal, .index] {
			// `spawn fn [ch] (x int) { ... }(1)`
			literal := if callee.kind == .index { g.a.child(callee, 0) } else { g.a.child(call, 0) }
			g.forget_value(literal, mut state)!
			name = ''
		} else if callee.kind == .index && callee.children_count > 0
			&& g.a.child_node(callee, 0).kind == .ident {
			// `spawn handle[A, X](mut conn)`
			name = g.a.child_node(callee, 0).value
		} else if callee.kind != .ident || callee.children_count != 0 {
			return g.failure(node, 'expected a spawned function')
		}
		if name in state.bindings { return g.failure(node, 'expected a spawned function') }
		if name != '' {
			signature := g.signatures[name] or { return g.failure(node, 'unknown worker') }
			if signature.ambiguous || signature.has_requires || g.takes_checked_type(signature)
				|| g.conditional_functions[name] {
				return g.failure(node, 'a spawned function with preconditions, range or invariant parameters is unsupported')
			}
		}
	}
	active := arguments.len > 1 && arguments.any(g.can_change(it))
	mut marks := [g.order_mark(active, state)]
	for index, argument in arguments {
		if active { restart_operand(marks, mut state) }
		g.hand_over(argument, mut state)!
		if callee.kind != .selector || callee.children_count != 1
			|| g.a.child_node(callee, 0).value == 'C' || g.can_take_address(callee.value, index + 1) {
			g.expose_argument(argument, callee, index, state)!
		}
		if active { marks << g.order_mark(true, state) }
	}
	if active {
		g.join_operands(arguments, marks, mut state)
		g.check_operand_goals(arguments, marks, state)!
	}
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
