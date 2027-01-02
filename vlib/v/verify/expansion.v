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
	// The label before the loop, or ''.
	label string
	// How many defers were registered before the iteration.
	defers int
mut:
	breaks    []State
	continues []State
}

// JumpScope is a scope that gives `name` another value, such as the arm of a smart-cast.
// A jump out of it restores the outer one.
struct JumpScope {
	name  string
	outer Binding
	loops int
}

// loop_frame returns the frame for one iteration of the loop `node`.
fn (g &Generator) loop_frame(node &flat.Node) LoopFrame {
	return LoopFrame{
		active: true
		label:  g.loop_labels[u64(voidptr(node))]
		defers: g.deferred.len
	}
}

// expanded_loop translates `for condition { body }` by guarded expansion:
// each iteration evaluates the condition and runs the body on the paths where
// it holds. Exits by a false condition or `break` merge after the loop.
// An obligation shows that the condition is false after the last expansion,
// so the expansion covers every execution. This is a bounded termination
// argument, not induction; loops needing more iterations require invariants.
fn (mut g Generator) expanded_loop(node &flat.Node, condition_id flat.NodeId, body []flat.NodeId, mut state State) ! {
	g.expanded_loop_with_post(node, condition_id, flat.empty_node, body, mut state)!
}

// c_style_loop translates `for init; condition; post { body }` and `for { body }`:
// `init` runs once in the loop's scope, a missing condition is `true`, and
// `post` runs after the body and after every `continue`.
fn (mut g Generator) c_style_loop(node &flat.Node, parts []flat.NodeId, mut state State) ! {
	for clause in parts[3..] {
		statement := g.a.node(clause)
		if statement.kind == .assert_stmt && statement.children_count == 2
			&& g.a.child_node(statement, 1).value == 'invariant' {
			return g.failure(node, 'invariants of C-style loops are unsupported')
		}
	}
	// A loop without a condition must leave through `break` or `return`.
	if g.a.node(parts[1]).kind == .empty && !parts[3..].any(g.can_leave_loop(it, 0)) {
		// Nothing after it runs.
		outer := state.bindings.keys()
		if g.a.node(parts[0]).kind != .empty { g.statement(parts[0], mut state)! }
		g.arbitrary_loop(node, ArbitraryLoop{
			form:      .conditional
			body:      parts[3..]
			condition: parts[1]
			post:      parts[2]
		}, 'an endless loop is unsupported here', mut state)!
		for name in state.bindings.keys() {
			if name !in outer { state.bindings.delete(name) }
		}
		state.path = 'false'
		return
	}
	outer_names := state.bindings.keys()
	if g.a.node(parts[0]).kind != .empty { g.statement(parts[0], mut state)! }
	g.expanded_loop_with_post(node, parts[1], parts[2], parts[3..], mut state)!
	// The loop variable of `init` is local to the loop.
	for name in state.bindings.keys() {
		if name !in outer_names { state.bindings.delete(name) }
	}
}

fn (mut g Generator) loop_guard(node &flat.Node, condition_id flat.NodeId, mut state State) !Value {
	if g.a.node(condition_id).kind == .empty {
		return Value{
			typ:  .boolean
			term: 'true'
		}
	}
	mut guard := g.known_condition(node, g.expression(condition_id, mut state)!)
	if guard.typ == .opaque && guard.pointer && guard.present == '' && !g.in_contract {
		// C accepts `for row := C.next(); row; row = C.next() {`.
		guard = g.fresh_scalar('loop condition', .boolean)
	}
	if guard.typ != .boolean { return g.failure(node, 'loop condition must have type bool') }
	return guard
}

fn (mut g Generator) expanded_loop_with_post(node &flat.Node, condition_id flat.NodeId, post_id flat.NodeId, body []flat.NodeId, mut state State) ! {
	loop := ArbitraryLoop{
		form:      .conditional
		body:      body
		condition: condition_id
		post:      post_id
	}
	if g.contains_value_branch(condition_id) {
		g.arbitrary_loop(node, loop, 'value branches in loop conditions are unsupported', mut state)!
		return
	}
	steps := if g.range_steps_left < max_expanded_loop_steps {
		g.range_steps_left
	} else {
		max_expanded_loop_steps
	}
	if steps == 0 || g.prefers_arbitrary(body, false) {
		g.arbitrary_loop(node, loop, 'loop expansion budget exceeded', mut state)!
		return
	}
	start := g.checkpoint(state)
	g.range_steps_left -= steps
	outer_names := state.bindings.keys()
	mut exits := []State{}
	mut current := State{
		bindings: state.bindings.clone()
		path:     state.path
	}
	for _ in 0 .. steps {
		guard := g.loop_guard(node, condition_id, mut current)!
		exits << State{
			bindings: current.bindings.clone()
			path:     g.path_and(current.path, negate(guard.term))
		}
		mut iteration := State{
			bindings: current.bindings.clone()
			path:     g.path_and(current.path, guard.term)
		}
		g.loop_frames << g.loop_frame(node)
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
		if post_id != flat.empty_node && g.a.node(post_id).kind != .empty {
			// Names declared in the body are gone before `post` runs.
			for name in next.bindings.keys() {
				if name !in outer_names { next.bindings.delete(name) }
			}
			g.statement(post_id, mut next)!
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
	guard := g.loop_guard(node, condition_id, mut current)!
	arbitrary := g.translates_arbitrary(node, loop, start, g.path_and(current.path, guard.term), mut state)
	if !arbitrary {
		g.obligation(node, 'loop exits within ${steps} iterations: ${g.source_text(g.a.node(condition_id))}',
			negate(guard.term), current.path)
	}
	if g.with_context {
		g.suggest_loop_edit(node, g.a.node(condition_id), body, arbitrary, state)
	}
	if arbitrary { return }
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

fn (mut g Generator) suggest_loop_edit(node &flat.Node, guard &flat.Node, body []flat.NodeId, arbitrary bool, state State) {
	if guard.kind != .infix || guard.op !in [.lt, .gt] { return }
	left := g.a.child_node(guard, 0)
	right := g.a.child_node(guard, 1)
	if left.kind != .ident || right.kind !in [.ident, .int_literal] { return }
	op := if guard.op == .lt { '<=' } else { '>=' }
	candidate := "assert ${left.value} ${op} ${g.source_text(right)}, 'invariant'"
	edit := g.loop_edit(node, guard, body, candidate)
	if arbitrary {
		// There is no bounded exit goal. Remember the symbolic counter at exit
		// so a later comparison can suggest the edit until the counter changes.
		counter := state.bindings[left.value] or { return }
		if edit.kind == 'loop' && counter.value.term != '' {
			g.loop_repairs[counter.value.term] = edit
		}
		// The goals about the distance to the end, if there are any, come last.
		for last := g.obligations.len - 1; last >= 0; last-- {
			if !g.obligations[last].description.starts_with(closer_claim) { break }
			g.obligations[last] = &Obligation{ ...g.obligations[last], candidate: candidate, edit: edit }
		}
		return
	}
	last := g.obligations.len - 1
	g.obligations[last] = &Obligation{ ...g.obligations[last], candidate: candidate, edit: edit }
}

fn (mut g Generator) suggest_counter_edit(test &flat.Node, state State) {
	if test.kind != .infix || test.op !in [.eq, .ne, .lt, .le, .gt, .ge] { return }
	for id in g.a.children_of(test) {
		operand := g.a.node(id)
		if operand.kind != .ident { continue }
		binding := state.bindings[operand.value] or { continue }
		edit := g.loop_repairs[binding.value.term] or { continue }
		last := g.obligations.len - 1
		g.obligations[last] = &Obligation{
			...g.obligations[last]
			candidate: edit.replacement.trim_space()
			edit:      edit
		}
		return
	}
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

// GotoFrame collects the states of the jumps to a label that a list of statements
// reaches later.
struct GotoFrame {
	label string
	ids   []flat.NodeId
	// What was open where the label is.
	defers int
	errors int
	scopes int
mut:
	jumps []State
}

fn (mut g Generator) open_labels(ids []flat.NodeId) {
	for id in ids {
		if int(id) < 0 || int(id) >= g.a.nodes.len || g.a.node(id).kind != .label_stmt { continue }
		g.goto_frames << GotoFrame{
			label:  g.a.node(id).value
			ids:    ids
			defers: g.deferred.len
			errors: g.err_scopes.len
			scopes: g.jump_scopes.len
		}
	}
}

// jump_to_label translates a `goto` to a label further down, in the same list of
// statements or in one around it. A jump back is a loop, which is unsupported.
fn (mut g Generator) jump_to_label(node &flat.Node, mut state State) ! {
	mut index := g.goto_frames.len - 1
	for index >= 0 && (g.goto_frames[index].label != node.value
		|| !g.goto_frames[index].ids.any(g.contains_node(it, voidptr(node)))) {
		index--
	}
	if index < 0 || g.in_defer || g.deferred.len != g.goto_frames[index].defers {
		return g.failure(node, 'a goto to an earlier label or out of a block with a defer is unsupported')
	}
	mut jumped := State{
		bindings: state.bindings.clone()
		path:     state.path
	}
	for i := g.err_scopes.len - 1; i >= g.goto_frames[index].errors; i-- {
		restore_err(mut jumped, g.err_scopes[i].had, g.err_scopes[i].outer)
	}
	for i := g.jump_scopes.len - 1; i >= g.goto_frames[index].scopes; i-- {
		jumped.bindings[g.jump_scopes[i].name] = g.jump_scopes[i].outer
	}
	g.goto_frames[index].jumps << jumped
	state.path = 'false'
}

// reach_label joins the jumps to a label with the statements before it.
fn (mut g Generator) reach_label(node &flat.Node, mut state State) ! {
	mut index := g.goto_frames.len - 1
	for index >= 0 && (g.goto_frames[index].label != node.value
		|| !g.goto_frames[index].ids.any(g.contains_node(it, voidptr(node)))) {
		index--
	}
	if index < 0 { return }
	jumps := g.goto_frames[index].jumps.clone()
	g.goto_frames.delete(index)
	names := state.bindings.keys()
	for jumped in jumps {
		if jumped.path == 'false' { continue }
		mut arrived := State{
			path: jumped.path
		}
		for name in names {
			// A jump over the declaration of a variable leaves it without a value.
			arrived.bindings[name] = jumped.bindings[name] or {
				return g.failure(node, 'a goto jumps over the declaration of `${name}`')
			}
		}
		joined := g.join_states(node, names, arrived, state)!
		state.bindings = joined.bindings.clone()
		state.path = joined.path
	}
	if jumps.len > 0 { g.memory_epoch++ }
}

// labels_loop reports whether a statement is the label of the loop after it, and
// records the label for the jumps to this loop.
fn (mut g Generator) labels_loop(ids []flat.NodeId, index int) bool {
	label := g.a.node(ids[index])
	if label.kind != .label_stmt || index + 1 >= ids.len { return false }
	loop := g.a.node(ids[index + 1])
	if loop.kind !in [.for_stmt, .for_in_stmt] { return false }
	g.loop_labels[u64(voidptr(loop))] = label.value
	return true
}

// loop_jump records a `break` or `continue` of an expanded loop, which can name an outer
// loop by its label.
fn (mut g Generator) loop_jump(node &flat.Node, mut state State) ! {
	if node.children_count != 0 { return g.failure(node, 'unsupported loop jump') }
	mut index := g.loop_frames.len - 1
	for index >= 0 && node.value != '' && g.loop_frames[index].label != node.value {
		if !g.loop_frames[index].active { break }
		index--
	}
	if index < 0 || !g.loop_frames[index].active || g.in_defer {
		return g.failure(node, 'loop jumps are supported only in expanded loops')
	}
	mut jumped := State{
		bindings: state.bindings.clone()
		path:     state.path
	}
	leaves_arm := g.jump_scopes.any(it.loops > index)
	if g.deferred.len > g.loop_frames[index].defers {
		// The jump leaves the blocks of these defers, which run now.
		if leaves_arm {
			return g.failure(node, 'a jump that runs a defer cannot leave a smart-cast match arm')
		}
		jumped = g.run_defers_from(g.loop_frames[index].defers, jumped)!
	}
	for i := g.err_scopes.len - 1; i >= 0; i-- {
		scope := g.err_scopes[i]
		if scope.loops <= index { break }
		restore_err(mut jumped, scope.had, scope.outer)
	}
	for i := g.jump_scopes.len - 1; i >= 0; i-- {
		scope := g.jump_scopes[i]
		if scope.loops <= index { break }
		jumped.bindings[scope.name] = scope.outer
	}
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
	if node.children_count == 1 && (g.is_global_target(g.a.child(node, 0), state)
		|| (target.kind == .selector && g.writes_unmodeled_memory(g.a.child(node, 0), state))
		|| (target.kind == .index && target.children_count == 2
			&& g.opaque_operand(g.a.child(target, 0), state) != none)
		|| g.is_unknown_place(g.a.child(node, 0), state)) {
		g.unmodeled_update(node, mut state)!
		return
	}
	if node.children_count == 1 && target.kind == .selector && target.children_count == 1
		&& g.selects_element(g.a.child(target, 0)) {
		g.assign_element_field(node, g.a.child(target, 0), mut state)!
		return
	}
	if node.children_count == 1 && target.kind == .selector {
		return g.increment_field(node, target, mut state)
	}
	if node.children_count == 1 && target.kind == .index && target.children_count == 2
		&& target.value == '' && g.a.child_node(target, 0).kind == .ident
		&& g.a.child_node(target, 0).value in state.bindings {
		g.increment_element(node, target, mut state)!
		return
	}
	if node.children_count == 1 && target.kind == .index && target.children_count == 2
		&& target.value == '' && g.a.child_node(target, 0).kind == .index && !g.in_contract {
		// `rows[i][k]++`: the rows are not modeled.
		g.unmodeled_update(node, mut state)!
		return
	}
	if node.children_count == 1 && target.kind == .index && target.children_count == 2
		&& target.value == '' && target.op == .none && g.a.child_node(target, 0).kind == .selector
		&& !g.in_contract {
		g.increment_field_element(node, target, mut state)!
		return
	}
	if node.children_count != 1 || target.kind != .ident {
		return g.failure(node, 'increment requires a local variable')
	}
	previous := state.bindings[target.value] or {
		return g.failure(target, 'unknown variable `${target.value}`')
	}
	if !previous.is_mut && previous.value.typ != .opaque {
		// V lets `unsafe` code step an immutable pointer.
		return g.failure(target, 'increment requires a mutable integer variable')
	}
	if previous.value.typ == .opaque {
		// What was read through the old pointer is not what the new one names.
		g.memory_epoch++
	}
	state.bindings[target.value] = Binding{
		value:  g.stepped(node, previous.value, mut state)!
		is_mut: true
	}
}

// can_leave_loop reports whether a statement can end the loop it is in: a
// `break` of that loop, not of a nested one, or a `return`.
fn (g &Generator) can_leave_loop(id flat.NodeId, depth int) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind in [.return_stmt, .goto_stmt] { return true }
	// A label can name this loop.
	if node.kind == .break_stmt && (depth == 0 || node.value != '') { return true }
	nested := if node.kind in [.for_stmt, .for_in_stmt] { depth + 1 } else { depth }
	return g.a.children_of(node).any(g.can_leave_loop(it, nested))
}
