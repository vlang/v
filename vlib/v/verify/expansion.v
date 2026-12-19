module verify

import v.flat

// A conditional loop without invariants is expanded for at most this many
// iterations, within the function's shared expansion budget. A separate goal
// proves that no execution reaches another iteration.
const max_expanded_loop_steps = 8

// LoopFrame collects the states that leave an expanded iteration early.
// Other loops push an inactive frame, so their jumps remain unsupported.
struct LoopFrame {
	active bool
mut:
	breaks    []State
	continues []State
}

// expanded_loop translates `for condition { body }` by guarded expansion:
// each iteration evaluates the condition and runs the body on the paths where
// it holds. Exits by a false condition or `break` merge after the loop.
// An obligation shows that the condition is false after the last expansion,
// so the expansion covers every execution. This is a bounded termination
// argument, not induction; loops needing more iterations require invariants.
fn (mut g Generator) expanded_loop(node &flat.Node, condition_id flat.NodeId, body []flat.NodeId, mut state State) ! {
	if g.contains_value_branch(condition_id) {
		return g.failure(node, 'value branches in loop conditions are unsupported')
	}
	steps := if g.range_steps_left < max_expanded_loop_steps {
		g.range_steps_left
	} else {
		max_expanded_loop_steps
	}
	if steps == 0 { return g.failure(node, 'loop expansion budget exceeded') }
	g.range_steps_left -= steps
	outer_names := state.bindings.keys()
	mut exits := []State{}
	mut current := State{
		bindings: state.bindings.clone()
		path:     state.path
	}
	for _ in 0 .. steps {
		guard := g.expression(condition_id, mut current)!
		if guard.typ != .boolean { return g.failure(node, 'loop condition must have type bool') }
		exits << State{
			bindings: current.bindings.clone()
			path:     g.path_and(current.path, negate(guard.term))
		}
		mut iteration := State{
			bindings: current.bindings.clone()
			path:     g.path_and(current.path, guard.term)
		}
		g.loop_frames << LoopFrame{ active: true }
		g.statements(body, mut iteration) or {
			g.loop_frames.delete_last()
			return err
		}
		frame := g.loop_frames.pop()
		exits << frame.breaks
		mut next := iteration
		for jumped in frame.continues {
			next = g.join_states(node, outer_names, jumped, next)!
		}
		current = State{
			bindings: map[string]Binding{}
			path:     next.path
		}
		for name in outer_names {
			current.bindings[name] = next.bindings[name] or {
				return g.failure(node, 'lost loop binding `${name}`')
			}
		}
	}
	guard := g.expression(condition_id, mut current)!
	if guard.typ != .boolean { return g.failure(node, 'loop condition must have type bool') }
	g.obligation(node, 'loop exits within ${steps} iterations: ${g.source_text(g.a.node(condition_id))}',
		negate(guard.term), current.path)
	// The goal above excludes further iterations on this path.
	exits << State{
		bindings: current.bindings.clone()
		path:     g.path_and(current.path, negate(guard.term))
	}
	mut merged := exits[0]
	for exit in exits[1..] {
		merged = g.join_states(node, outer_names, exit, merged)!
	}
	for name in outer_names {
		state.bindings[name] = merged.bindings[name] or {
			return g.failure(node, 'lost loop binding `${name}`')
		}
	}
	state.path = merged.path
}

// join_states merges two states with disjoint paths, keeping the outer names.
fn (mut g Generator) join_states(node &flat.Node, names []string, first State, second State) !State {
	if first.path == 'false' { return second }
	if second.path == 'false' { return first }
	mut joined := State{}
	for name in names {
		joined.bindings[name] = second.bindings[name] or {
			return g.failure(node, 'lost loop binding `${name}`')
		}
	}
	g.merge_states(node, first.path, first, second, mut joined)!
	return joined
}

// loop_jump records an unlabelled `break` or `continue` of an expanded loop.
fn (mut g Generator) loop_jump(node &flat.Node, mut state State) ! {
	if node.value != '' || node.children_count != 0 {
		return g.failure(node, 'labelled loop jumps are unsupported')
	}
	if g.loop_frames.len == 0 || !g.loop_frames.last().active || g.in_defer
		|| g.in_value_branch {
		return g.failure(node, 'loop jumps are supported only in expanded loops')
	}
	jumped := State{
		bindings: state.bindings.clone()
		path:     state.path
	}
	index := g.loop_frames.len - 1
	if node.kind == .break_stmt {
		g.loop_frames[index].breaks << jumped
	} else {
		g.loop_frames[index].continues << jumped
	}
	state.path = 'false'
}

// increment translates `x++` and `x--` on a mutable integer local, including
// its overflow obligation.
fn (mut g Generator) increment(node &flat.Node, mut state State) ! {
	target := g.a.child_node(node, 0)
	if node.children_count == 1 && target.kind == .selector {
		return g.increment_field(node, target, mut state)
	}
	if node.children_count != 1 || target.kind != .ident {
		return g.failure(node, 'increment requires a local variable')
	}
	previous := state.bindings[target.value] or {
		return g.failure(target, 'unknown variable `${target.value}`')
	}
	if !previous.is_mut || !previous.value.typ.is_integer() {
		return g.failure(target, 'increment requires a mutable integer variable')
	}
	one := Value{
		term: '(_ bv1 ${g.width(previous.value.typ)})'
		typ:  previous.value.typ
	}
	op := if node.op == .inc { flat.Op.plus } else { flat.Op.minus }
	result := g.binary(node, op, previous.value, one, mut state)!
	state.bindings[target.value] = Binding{
		value:  g.stored_value(Value{ ...result, typ: previous.value.typ })
		is_mut: true
	}
}
