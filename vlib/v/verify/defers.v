module verify

import v.flat

// contains_defer finds a `defer`, also in a nested block, that can run after a
// `return` read its value.
fn (g &Generator) contains_defer(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .defer_stmt { return true }
	if node.kind in [.fn_literal, .lambda_expr] { return false }
	return g.a.children_of(node).any(g.contains_defer(it))
}

struct DeferredBlock {
	body  flat.NodeId
	names []string
}

// Keep the reference's source location so constant lookup uses its original
// defining scope, including references in imported function contracts.
struct DeferredConstant {
	node flat.Node
	name string
}

fn (mut g Generator) register_defer(node &flat.Node, mut state State) ! {
	if node.value != '' || node.children_count != 1 {
		return g.failure(node, 'only ordinary direct function-body defer is supported')
	}
	body := g.a.child(node, 0)
	if int(body) < 0 || int(body) >= g.a.nodes.len || g.a.node(body).kind != .block {
		return g.failure(node, 'unsupported defer body')
	}
	g.validate_defer(body, state)!
	g.deferred << DeferredBlock{
		body:  body
		names: state.bindings.keys()
	}
}

// Validate even unreachable declarations, but keep the scratch translation
// out of the actual proof stream. In particular, never export unconstrained
// call results or cache constant values that refer to discarded symbols.
fn (mut g Generator) validate_defer(body flat.NodeId, state State) ! {
	input_start := g.inputs.len
	definition_start := g.definitions.len
	obligation_start := g.obligations.len
	saved_arrays := g.uses_arrays
	saved_constants := g.constant_values.clone()
	g.validation_constants = []DeferredConstant{}
	g.validating_defer = true
	mut validation := State{
		bindings: state.bindings.clone()
		path:     'false'
	}
	g.defer_body(body, mut validation) or {
		g.validating_defer = false
		return err
	}
	g.validating_defer = false
	g.inputs = g.inputs[..input_start].clone()
	g.definitions = g.definitions[..definition_start].clone()
	g.obligations = g.obligations[..obligation_start].clone()
	// Deliberately keep the range expansion budget consumed by validation:
	// it limits all translation work, including scratch passes and exits.
	g.uses_arrays = saved_arrays
	g.constant_values = saved_constants.clone()
	// Snapshots and element ranges of the scratch pass name discarded symbols. A
	// new epoch hides the snapshots, and symbols are never reused.
	g.memory_epoch++

	// Constant initializers are checked unconditionally, even for references
	// in an unreachable defer. Replay only the new outermost constant lookups
	// so their real definitions, safety obligations and cache entries survive.
	constants := g.validation_constants.clone()
	g.validation_constants = []DeferredConstant{}
	for reference in constants {
		g.constant_value(&reference.node, reference.name)!
	}
}

fn (mut g Generator) defer_body(body flat.NodeId, mut state State) ! {
	saved := g.in_defer
	g.in_defer = true
	defer {
		g.in_defer = saved
	}
	g.statement(body, mut state)!
}

fn (mut g Generator) run_defers(state State) !State {
	return g.run_defers_from(0, state)
}

// nested_defer registers a `defer` of a nested block, whose statements after it are
// `rest`. A jump out of the block would run it too.
fn (mut g Generator) nested_defer(node &flat.Node, rest []flat.NodeId, mut state State) ! {
	if g.in_induction || g.in_contract || g.in_value_branch || g.in_defer || g.inline_exit.active {
		return g.failure(node, 'unsupported defer block in this context')
	}
	if rest.any(g.contains_jump(it)) {
		return g.failure(node, 'break or continue after a defer block is unsupported')
	}
	g.register_defer(node, mut state)!
}

// run_defers_from runs the registered defers from the last one down to `first`.
fn (mut g Generator) run_defers_from(first int, state State) !State {
	mut after := State{
		bindings: state.bindings.clone()
		path:     state.path
	}
	for i := g.deferred.len - 1; i >= first; i-- {
		block := g.deferred[i]
		// Later declarations and return-site branch locals are not visible
		// in the lexical scope of an earlier defer.
		mut visible := State{
			path: after.path
		}
		for name in block.names {
			visible.bindings[name] = after.bindings[name] or {
				return g.failure(g.a.node(block.body), 'missing deferred binding ${name}')
			}
		}
		g.defer_body(block.body, mut visible)!
		for name in block.names {
			after.bindings[name] = visible.bindings[name] or {
				return g.failure(g.a.node(block.body), 'lost deferred binding ${name}')
			}
		}
		after.path = visible.path
	}
	return after
}
