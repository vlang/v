module fix

import v.flat

// WaitgroupGoFixer modernizes `wg.add(1)` followed by an immediate
// `go`/`spawn fn [mut wg] () { ...; wg.done() }()` into
// `wg.go(fn [mut wg] () { ... })`.
// wg.go performs the add(1) and calls done() when the callback returns.
struct WaitgroupGoFixer {}

fn (f WaitgroupGoFixer) name() string {
	return 'waitgroup_go'
}

fn (f WaitgroupGoFixer) edits(a &flat.FlatAst, source string) []Edit {
	mut out := []Edit{}
	for raw_id in a.file_node_ids {
		collect_waitgroup_edits(a, source, flat.NodeId(raw_id), mut out)
	}
	return out
}

fn collect_waitgroup_edits(a &flat.FlatAst, source string, id flat.NodeId, mut out []Edit) {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return
	}
	node := a.node(id)
	stmts := a.children_of(node)
	// Function bodies attach statements directly; other blocks use a `.block`
	// node. Checking child lists on every node covers both shapes.
	if stmts.len >= 2 {
		for i in 0 .. stmts.len - 1 {
			if edit := waitgroup_edit_at(a, source, stmts[i], stmts[i + 1]) {
				out << edit
			}
		}
	}
	for child in stmts {
		collect_waitgroup_edits(a, source, child, mut out)
	}
}

// waitgroup_edit_at checks one pair of adjacent statements in a block.
fn waitgroup_edit_at(a &flat.FlatAst, source string, add_stmt flat.NodeId, spawn_stmt flat.NodeId) ?Edit {
	add_call := a.node(expr_of(a, add_stmt))
	if add_call.kind != .call || add_call.children_count != 2 {
		return none
	}
	sel := a.node(a.child(add_call, 0))
	if sel.kind != .selector || sel.value != 'add' || sel.children_count != 1 {
		return none
	}
	arg := a.node(a.child(add_call, 1))
	if arg.kind != .int_literal || arg.value != '1' || sel.pos.id != add_call.pos.id {
		return none
	}
	add_start, add_end := int(add_call.pos.offset), int(add_call.pos.end)
	sel_end := int(sel.pos.end)
	if add_start < 0 || sel_end < add_start || add_end > source.len || sel_end > add_end {
		return none
	}
	// Keep only simple identifier chains such as `wg` or `pool.wg`.
	recv := source[add_start..sel_end].all_before_last('.')
	if !is_simple_receiver(recv) {
		return none
	}
	add_args_text := source[sel_end..add_end]
	if add_args_text.contains('//') || add_args_text.contains('/*') {
		return none
	}

	spawn_expr := a.node(expr_of(a, spawn_stmt))
	if spawn_expr.kind != .spawn_expr || spawn_expr.value !in ['go', 'spawn'] {
		return none
	}
	if spawn_expr.children_count != 1 || spawn_expr.pos.id != add_call.pos.id {
		return none
	}
	spawn_start, spawn_end := int(spawn_expr.pos.offset), int(spawn_expr.pos.end)
	if spawn_start < add_end || spawn_end > source.len {
		return none
	}
	if source[add_end..spawn_start].trim_space() != '' {
		return none
	}

	call_expr := a.node(a.child(spawn_expr, 0))
	if call_expr.kind != .call || call_expr.children_count != 1 || call_expr.pos.id != add_call.pos.id {
		return none
	}
	fn_lit := a.node(a.child(call_expr, 0))
	if fn_lit.kind != .fn_literal || fn_lit.value != '' || fn_lit.pos.id != add_call.pos.id {
		return none
	}
	fn_start, fn_end := int(fn_lit.pos.offset), int(fn_lit.pos.end)
	if fn_start < spawn_start || fn_end > spawn_end {
		return none
	}
	keyword_end := spawn_start + spawn_expr.value.len
	call_tail := source[fn_end..spawn_end].trim_space()
	if keyword_end > fn_start || source[keyword_end..fn_start].trim_space() != ''
		|| call_tail != '()' {
		return none
	}

	body_stmts := a.children_of(fn_lit)
	if body_stmts.len == 0 {
		return none
	}
	for child in body_stmts {
		if a.node(child).kind == .param {
			return none
		}
	}
	last_expr := expr_of(a, body_stmts[body_stmts.len - 1])
	done_call := find_single_wg_done(a, source, recv, body_stmts) or { return none }
	if done_call != last_expr {
		return none
	}
	done_node := a.node(done_call)
	done_start, done_end := int(done_node.pos.offset), int(done_node.pos.end)
	if done_start < fn_start || done_end > fn_end {
		return none
	}

	fn_text := source[fn_start..fn_end]
	before_done := fn_text[0..done_start - fn_start].trim_right(' \t\r\n')
	after_done := fn_text[done_end - fn_start..]
	new_fn := before_done + after_done
	return Edit{
		start:       add_start
		end:         spawn_end
		replacement: '${recv}.go(${new_fn})'
		message:     'replace `${recv}.add(1)` + `${spawn_expr.value}` with `${recv}.go`'
	}
}

// find_single_wg_done verifies that the closure has no early returns, defers or
// other add/done calls on `recv`, and returns the sole `<recv>.done()` call.
fn find_single_wg_done(a &flat.FlatAst, source string, recv string, stmts []flat.NodeId) ?flat.NodeId {
	mut found := flat.empty_node
	for id in stmts {
		found = scan_wg_node(a, source, recv, id, found) or { return none }
	}
	if found == flat.empty_node {
		return none
	}
	return found
}

fn scan_wg_node(a &flat.FlatAst, source string, recv string, id flat.NodeId, found flat.NodeId) ?flat.NodeId {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return none
	}
	node := a.node(id)
	if node.kind in [.return_stmt, .defer_stmt, .goto_stmt] {
		return none
	}
	mut current := found
	if node.kind == .call && node.children_count >= 1 && node.pos.id == a.node(a.child(node, 0)).pos.id {
		sel := a.node(a.child(node, 0))
		if sel.kind == .selector && sel.value in ['add', 'done'] {
			start, end := int(sel.pos.offset), int(sel.pos.end)
			if start >= 0 && end <= source.len && end >= start {
				if source[start..end].all_before_last('.') == recv {
					if sel.value == 'add' || current != flat.empty_node || node.children_count != 1 {
						return none
					}
					current = id
				}
			}
		}
	}
	for child in a.children_of(node) {
		current = scan_wg_node(a, source, recv, child, current) or { return none }
	}
	return current
}

// is_simple_receiver accepts dotted identifiers, and rejects calls or
// expressions whose evaluation could have side effects.
fn is_simple_receiver(s string) bool {
	if s.len == 0 {
		return false
	}
	for part in s.split('.') {
		if part.len == 0 {
			return false
		}
		for i, c in part {
			ok := (c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`) || c == `_`
				|| (i > 0 && c >= `0` && c <= `9`)
			if !ok {
				return false
			}
		}
	}
	return true
}
