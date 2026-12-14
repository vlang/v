module eval

import v.flat

fn (e &Eval) statement_label_index(stmts []flat.NodeId, label string) ?int {
	for i, id in stmts {
		if int(id) >= 0 {
			node := e.node(id)
			if node.kind == .label_stmt && node.value == label { return i }
		}
	}
	return none
}

fn (mut e Eval) prepare_active_goto(stmts []flat.NodeId, from int, target int) {
	if e.scopes.len == 0 { return }
	scope_idx := e.scopes.len - 1
	if target <= from { e.scopes[scope_idx].goto_reentered = true }
	// Ordinary native defers are emitted according to their lexical position.
	// A jump past one activates it; a jump before it removes it until revisited.
	// defer(fn) registrations are dynamic and survive either direction.
	for i, id in stmts {
		if int(id) < 0 { continue }
		node := e.node(id)
		if node.kind != .defer_stmt || node.value == 'function' { continue }
		if i < target {
			if id !in e.scopes[scope_idx].defer_stmts {
				e.scopes[scope_idx].defer_stmts << id
			}
		} else {
			e.scopes[scope_idx].defer_stmts = e.scopes[scope_idx].defer_stmts.filter(it != id)
		}
	}
}

fn (e &Eval) contains_goto_label(stmts []flat.NodeId, label string) bool {
	for id in stmts {
		if int(id) < 0 { continue }
		node := e.node(id)
		if node.kind in [.fn_decl, .fn_literal, .lambda_expr] { continue }
		if node.kind == .label_stmt && node.value == label { return true }
		if e.contains_goto_label(e.children(node), label) { return true }
	}
	return false
}

fn (e &Eval) unresolved_goto_error(stmts []flat.NodeId, label string, boundary string) IError {
	if e.contains_goto_label(stmts, label) {
		return error('v.eval: goto into inactive scope at label `${label}` is not supported in `${boundary}`')
	}
	return error('v.eval: unknown goto label `${label}` in `${boundary}`')
}

fn (mut e Eval) close_scope_for_flow(signal FlowSignal) ! {
	if signal.kind == .goto_ {
		// Native goto skips ordinary scoped defers on scopes it exits. Function
		// defers already reside in the enclosing call scope and remain registered.
		if e.scopes.len > 0 { e.scopes.delete(e.scopes.len - 1) }
		return
	}
	e.close_scope()!
}

fn (e &Eval) deferred_execution_order(stmts []flat.NodeId) []flat.NodeId {
	mut scoped := []flat.NodeId{}
	mut function_sites := []flat.NodeId{}
	mut counts := map[flat.NodeId]int{}
	for id in stmts {
		node := e.node(id)
		if node.value != 'function' {
			scoped << id
			continue
		}
		if id !in counts {
			mut index := function_sites.len
			for index > 0 {
				previous_id := function_sites[index - 1]
				previous := e.node(previous_id)
				before := if node.pos.id == previous.pos.id {
					node.pos.offset < previous.pos.offset
				} else {
					int(id) < int(previous_id)
				}
				if !before { break }
				index--
			}
			function_sites.insert(index, id)
		}
		counts[id] = (counts[id] or { 0 }) + 1
	}
	mut ordered := []flat.NodeId{cap: stmts.len}
	// Native function-defer cleanup groups each site's registrations and runs
	// the sites in reverse source order before ordinary function-scope cleanup.
	for i := function_sites.len; i > 0; i-- {
		id := function_sites[i - 1]
		for _ in 0 .. counts[id] { ordered << id }
	}
	for i := scoped.len; i > 0; i-- { ordered << scoped[i - 1] }
	return ordered
}
