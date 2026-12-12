module verify

import v.flat

struct DeferredBlock {
	body flat.NodeId
	names []string
}

fn (mut g Generator) register_defer(node &flat.Node, mut state State) ! {
	if node.value != '' || node.children_count != 1 {
		return g.failure(node, 'only ordinary direct function-body defer is supported')
	}
	body := g.a.child(node, 0)
	if int(body) < 0 || int(body) >= g.a.nodes.len || g.a.node(body).kind != .block {
		return g.failure(node, 'unsupported defer body')
	}
	// Validate unreachable deferred code too. The false path ensures that
	// validation does not assert that the block executes at registration.
	mut validation := State{
		bindings: state.bindings.clone()
		path: 'false'
	}
	g.defer_body(body, mut validation)!
	g.deferred << DeferredBlock{
		body: body
		names: state.bindings.keys()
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
	mut after := State{
		bindings: state.bindings.clone()
		path: state.path
	}
	for i := g.deferred.len - 1; i >= 0; i-- {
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
