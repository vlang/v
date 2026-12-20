module ssa

import v.flat

// initialize_deferred_stmts collects every defer body of a function, in
// document order, and gives it an i1 activation slot. The slot records whether
// the defer statement was reached; scoped emission resets it after the body
// ran, so a defer in a loop runs once per iteration.
fn (mut b Builder) initialize_deferred_stmts(body_ids []flat.NodeId) {
	mut pending := []flat.NodeId{}
	for i := body_ids.len; i > 0; i-- {
		pending << body_ids[i - 1]
	}
	zero := b.m.get_or_add_const(b.i1_type, '0')
	for pending.len > 0 {
		id := pending.pop()
		if !b.valid_node_id(id) {
			continue
		}
		node := b.a.nodes[int(id)]
		if node.kind in [.fn_decl, .fn_literal, .lambda_expr] {
			continue
		}
		if node.kind == .defer_stmt {
			if node.children_count > 0 {
				body_id := b.a.child(&node, 0)
				if body_id !in b.defer_active_slots {
					active := b.emit0(.alloca, b.m.type_store.get_ptr(b.i1_type))
					b.emit2(.store, b.void_type, zero, active)
					b.defer_body_ids << body_id
					b.defer_active_slots[body_id] = active
				}
			}
			continue
		}
		for i := node.children_count; i > 0; i-- {
			pending << b.a.child(&node, i - 1)
		}
	}
	b.initialize_panic_slots()
}

// push_defer_scope starts a lexical scope. Deferred statements registered from
// now on are emitted when the scope ends.
fn (mut b Builder) push_defer_scope() {
	b.defer_scope_markers << b.defer_registrations.len
}

// pop_defer_scope ends the innermost scope. A scope that falls through runs its
// deferred blocks in reverse order; a terminated one already ran them on the
// return, break or continue edge, so its registrations are dropped.
fn (mut b Builder) pop_defer_scope(emit bool) {
	if b.defer_scope_markers.len == 0 {
		return
	}
	start := b.defer_scope_markers.pop()
	if emit {
		b.emit_defer_registrations_from(start)
	}
	for b.defer_registrations.len > start {
		b.defer_registrations.pop()
	}
}

// activate_deferred_stmt marks a defer statement as reached and remembers it
// for the exit of the enclosing scope. A function-scoped `defer(fn)` is not
// registered in the lexical scope: it runs only on the function-return path.
fn (mut b Builder) activate_deferred_stmt(body_id flat.NodeId, function_scoped bool) {
	if active := b.defer_active_slots[body_id] {
		b.defer_body_enabled[body_id] = true
		one := b.m.get_or_add_const(b.i1_type, '1')
		b.emit2(.store, b.void_type, one, active)
		if !function_scoped {
			b.defer_registrations << body_id
		}
	}
}

// emit_deferred_stmts runs every still-active defer of the function, newest
// first. It is the function-return path.
fn (mut b Builder) emit_deferred_stmts() {
	for i := b.defer_body_ids.len; i > 0; i-- {
		b.emit_deferred_body(b.defer_body_ids[i - 1])
	}
}

// emit_defer_registrations_from runs, newest first, the deferred blocks
// registered at or after start.
fn (mut b Builder) emit_defer_registrations_from(start int) {
	for i := b.defer_registrations.len; i > start; i-- {
		b.emit_deferred_body(b.defer_registrations[i - 1])
	}
}

// emit_defer_registrations_down_to runs the deferred blocks of every scope at
// or inside index, innermost first, without ending those scopes. A break or
// continue edge leaves them, but the loop body is built once, so its end of
// iteration emission still exists and the activation slots keep a block from
// running twice.
fn (mut b Builder) emit_defer_registrations_down_to(index int) {
	if index >= b.defer_scope_markers.len {
		return
	}
	b.emit_defer_registrations_from(b.defer_scope_markers[index])
}

// emit_deferred_body runs one deferred block, guarded by its activation slot.
fn (mut b Builder) emit_deferred_body(body_id flat.NodeId) {
	if !b.defer_body_enabled[body_id] {
		return
	}
	active_slot := b.defer_active_slots[body_id] or { return }
	b.defer_emission_depth++
	defer {
		b.defer_emission_depth--
	}
	active := b.emit1(.load, b.i1_type, active_slot)
	run_block := b.m.add_block(b.cur_func, 'defer_run')
	next_block := b.m.add_block(b.cur_func, 'defer_next')
	b.emit3(.br, b.void_type, active, ValueID(run_block), ValueID(next_block))
	b.cur_block = run_block
	zero := b.m.get_or_add_const(b.i1_type, '0')
	b.emit2(.store, b.void_type, zero, active_slot)
	body := b.a.nodes[int(body_id)]
	if body.kind == .block {
		for j in 0 .. body.children_count {
			b.build_stmt(b.a.child(&body, j))
			if b.current_block_terminated() {
				break
			}
		}
	} else {
		b.build_stmt(body_id)
	}
	if !b.current_block_terminated() {
		b.emit1(.jmp, b.void_type, ValueID(next_block))
	}
	b.cur_block = next_block
}

// emit_defer_scope_and_drop runs the deferred blocks of the scope at index and
// below (inner first) and forgets them, for an edge that leaves them but keeps
// building their end: the moved post of a labeled loop follows this boundary,
// so the body end must not run them again. The C backend trims there too.
fn (mut b Builder) emit_defer_scope_and_drop(index int) {
	if index >= b.defer_scope_markers.len {
		return
	}
	start := b.defer_scope_markers[index]
	b.emit_defer_registrations_from(start)
	for b.defer_registrations.len > start {
		b.defer_registrations.pop()
	}
}
