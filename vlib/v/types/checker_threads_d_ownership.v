module types

import v.flat

enum ThreadRequirement {
	send
	sync
}

fn (tc &TypeChecker) ownership_checks_threads() bool {
	return !tc.autofree_mode && !tc.ownership_effects_disabled()
}

// Track each requirement separately. An Arc can revisit a type under Sync
// while the outer Send traversal is still in progress.
fn (tc &TypeChecker) ownership_thread_failure(typ Type, requirement ThreadRequirement, mut seen map[u64]bool) ?string {
	match typ {
		Alias, ResultType, OptionType {
			return tc.ownership_thread_failure(typ.base_type, requirement, mut seen)
		}
		Array, ArrayFixed {
			return tc.ownership_thread_failure(typ.elem_type, requirement, mut seen)
		}
		Channel {
			return tc.ownership_thread_failure(typ.elem_type, .send, mut seen)
		}
		Map {
			if bad := tc.ownership_thread_failure(typ.key_type, requirement, mut seen) {
				return bad
			}
			return tc.ownership_thread_failure(typ.value_type, requirement, mut seen)
		}
		MultiReturn {
			for item in typ.types {
				if bad := tc.ownership_thread_failure(item, requirement, mut seen) {
					return bad
				}
			}
		}
		Struct, SumType {
			name := typ.source_type_id()
			key := (u64(name) << 1) | u64(requirement)
			if seen[key] {
				return none
			}
			seen[key] = true
			if typ is SumType {
				for variant in tc.sum_types.type_ids(tc.sum_base_name(name)) or { return flat.source_type_name(name) } {
					concrete := tc.parse_type(tc.concrete_sum_variant_name(name, variant))
					if bad := tc.ownership_thread_failure(concrete, requirement, mut seen) {
						return bad
					}
				}
				return none
			}
			if tc.type_has_declaration_attribute(typ, 'no_${requirement}') {
				return flat.source_type_name(name)
			}
			if tc.type_has_declaration_attribute(typ, requirement.str()) {
				return none
			}
			syntax := flat.source_type_syntax(name)
			if syntax.application_valid() && tc.ownership_is_arc_wrapper(syntax.application_base()) {
				for arg in syntax.application_args() {
					payload := tc.parse_type(arg)
					if bad := tc.ownership_thread_failure(payload, .send, mut seen) {
						return bad
					}
					if bad := tc.ownership_thread_failure(payload, .sync, mut seen) {
						return '${bad} is not Sync'
					}
				}
				return none
			}
			if flat.source_type_query(name).has(.c_prefix) {
				return flat.source_type_name(name)
			}
			for field in tc.struct_fields_for_type(name) {
				if bad := tc.ownership_thread_failure(field.typ, requirement, mut seen) {
					return '${flat.source_type_name(name)}.${field.name} contains ${bad}'
				}
			}
		}
		Pointer, Interface, FnType {
			return typ.name()
		}
		else {}
	}
	return none
}

// A user-defined Arc must not inherit the standard library's guarantees.
fn (tc &TypeChecker) ownership_is_arc_wrapper(base u32) bool {
	if flat.source_type_name(base).all_after_last('.') !in ['Arc', 'Weak', 'Atomic'] {
		return false
	}
	idx := tc.first_type_declaration_ids[base] or { return false }
	file := tc.a.source_files[tc.a.nodes[idx].pos.id] or { return false }
	return file.name.replace('\\', '/').all_before_last('/') == tc.compiler_vroot.replace('\\', '/').trim_right('/') + '/vlib/sync/arc'
}

fn (mut tc TypeChecker) ownership_require_thread_type(id flat.NodeId, typ Type, requirement ThreadRequirement, context string) {
	if typ is Pointer && context in ['spawn argument', 'spawn receiver', 'channel send']
		&& tc.ownership_unsafe_thread_address(id) {
		// Do not extend the unsafe permission to pointers inside the pointee.
		mut checked := map[u64]bool{}
		for needed in [ThreadRequirement.send, .sync] {
			if bad := tc.ownership_thread_failure(typ.base_type, needed, mut checked) {
				tc.record_error_at(.thread_safety, '${context} requires ${needed.str().capitalize()}: ${bad}', id, tc.a.node(id).pos)
				return
			}
		}
		return
	}
	mut seen := map[u64]bool{}
	if bad := tc.ownership_thread_failure(typ, requirement, mut seen) {
		needed := if requirement == .send { 'Send' } else { 'Sync' }
		tc.record_error_at(.thread_safety, '${context} requires ${needed}: ${bad}', id, tc.a.node(id).pos)
	}
}

// Unlike an exclusive lock, a read lock allows several threads to access the payload at once.
fn (mut tc TypeChecker) ownership_check_read_lock(id flat.NodeId, mode u8) {
	if mode == `r` && tc.ownership_checks_threads() {
		tc.ownership_require_thread_type(id, tc.resolve_type(id), .sync, 'rlock')
	}
}

// An explicit unsafe address leaves lifetime and aliasing to the author.
// Only follow immutable bindings and still check the pointee's capabilities.
fn (tc &TypeChecker) ownership_unsafe_thread_address(id flat.NodeId) bool {
	mut source := tc.ownership_unwrap_expr(id)
	node := tc.a.node(source)
	if node.kind == .ident {
		if tc.ident_is_mutable_lvalue(node.value) {
			return false
		}
		source = tc.local_decl_rhs_before(node.value, source) or { return false }
	}
	source = tc.ownership_unwrap_expr(source)
	value := tc.ownership_unwrap_unsafe_value(source)
	if value == source || !tc.valid_node_id(value) {
		return false
	}
	address := tc.a.node(value)
	return address.kind == .prefix && address.op == .amp
}

fn (mut tc TypeChecker) ownership_check_thread_expr(id flat.NodeId, context string) {
	node := tc.a.node(tc.unwrap_paren_expr_id(id))
	if node.kind == .fn_literal {
		for i in 0 .. node.children_count {
			capture_id := tc.a.child(node, i)
			capture := tc.a.node(capture_id)
			if capture.kind != .ident {
				continue
			}
			typ := tc.cur_scope.lookup_id(capture.name_id()) or { continue }
			if capture.is_mut && capture.typ != checker_source_shared {
				tc.record_value_error(.thread_safety, 'mutable thread capture requires shared storage', capture_id)
			} else {
				tc.ownership_require_thread_type(capture_id, typ, .send, 'thread capture')
			}
		}
		return
	}
	if node.kind == .lambda_expr && node.children_count > 0 {
		mut params := map[string]bool{}
		for i in 0 .. node.children_count - 1 {
			params[tc.a.child_node(node, i).value] = true
		}
		mut names := map[string]flat.NodeId{}
		tc.ownership_collect_lambda_capture_names(tc.a.child(node, node.children_count - 1), params, mut names)
		for _, capture_id in names {
			typ := tc.cur_scope.lookup_id(tc.a.node(capture_id).name_id()) or { continue }
			tc.ownership_require_thread_type(capture_id, typ, .send, 'thread capture')
		}
		return
	}
	typ := tc.resolve_type(id)
	if typ is FnType && node.kind == .ident {
		if tc.cur_scope.lookup_id(node.name_id()) == none {
			return
		}
		if !tc.ident_is_mutable_lvalue(node.value) {
			if rhs := tc.local_decl_rhs_before(node.value, id) {
				if tc.a.node(rhs).kind in [.fn_literal, .lambda_expr] {
					tc.ownership_check_thread_expr(rhs, context)
					return
				}
			}
		}
	}
	tc.ownership_require_thread_type(id, typ, .send, context)
}

fn (mut tc TypeChecker) ownership_check_spawn(id flat.NodeId, call flat.Node) {
	if call.children_count == 0 {
		return
	}
	callee_id := tc.a.child(&call, 0)
	callee := tc.a.node(callee_id)
	info := tc.resolve_call_info(id, call) or { CallInfo{} }
	if info.has_receiver {
		if receiver := tc.generic_method_call_receiver_id(call) {
			tc.ownership_check_spawn_arg(receiver, info, 0, 'spawn receiver')
		}
	} else if callee.kind in [.fn_literal, .lambda_expr, .paren, .call]
		|| (callee.kind == .ident && tc.cur_scope.lookup_id(callee.name_id()) != none)
		|| (callee.kind == .selector && info.name == '') {
		tc.ownership_check_thread_expr(callee_id, 'spawn callable')
	}
	for i in 1 .. call.children_count {
		arg := tc.call_arg_value(tc.a.child(&call, i))
		tc.ownership_check_spawn_arg(arg, info, i - 1 + int(info.has_receiver), 'spawn argument')
	}
	tc.ownership_require_thread_type(id, tc.resolve_type(id), .send, 'spawn result')
}

fn (mut tc TypeChecker) ownership_check_spawn_arg(id flat.NodeId, info CallInfo, idx int, context string) {
	if call_param_is_shared(info, idx) || tc.expr_is_shared_arg(id) {
		tc.ownership_require_thread_type(id, tc.resolve_type(id), .send, context)
	} else if tc.a.node(id).is_mut || tc.call_param_is_mut(info, idx) {
		tc.record_value_error(.thread_safety, 'mutable ${context} requires shared storage', id)
	} else if idx < info.params.len && unalias_type(info.params[idx]) is Pointer {
		tc.ownership_require_thread_type(id, info.params[idx], .sync, context)
	} else {
		tc.ownership_check_thread_expr(id, context)
	}
}

// A generic body can send T before the declaration checker knows what T is.
// Recheck the boundary with the same concrete bindings as generic diagnostics.
fn (mut tc TypeChecker) ownership_check_generic_threads(call_id flat.NodeId, info CallInfo, inst GenericCompileErrorInstantiation) {
	decl := tc.a.node(inst.decl_id)
	mut stack := tc.a.children_of(decl).clone()
	for stack.len > 0 {
		id := stack.pop()
		node := tc.a.node(id)
		stack << tc.a.children_of(node)
		if node.kind == .infix && node.op == .arrow && node.children_count == 2 {
			tc.ownership_check_generic_transfer(call_id, tc.a.child(node, 1), info, inst, 'channel send')
		} else if node.kind == .spawn_expr && node.children_count > 0 {
			call_id_in_body := tc.a.child(node, 0)
			call := tc.node_of_kind(call_id_in_body, .call) or { continue }
			tc.ownership_check_generic_transfer(call_id, call_id_in_body, info, inst, 'spawn result')
			for i in 1 .. call.children_count {
				tc.ownership_check_generic_transfer(call_id, tc.call_arg_value(tc.a.child(call, i)), info, inst, 'spawn argument')
			}
			callee := tc.first_child_node(call) or { continue }
			if callee.kind == .selector && callee.children_count > 0 {
				tc.ownership_check_generic_transfer(call_id, tc.a.child(callee, 0), info, inst, 'spawn receiver')
			} else if callee.kind == .fn_literal {
				for capture in tc.a.children_of(callee) {
					if tc.a.node(capture).kind == .ident {
						tc.ownership_check_generic_transfer(call_id, capture, info, inst, 'thread capture')
					}
				}
			}
		} else if node.kind == .call && node.children_count == 2 {
			callee := tc.a.child_node(node, 0)
			if callee.kind == .selector && callee.value == 'try_push' && callee.children_count > 0 {
				receiver := tc.instantiated_generic_decl_expr_type(tc.a.child(callee, 0), *decl, info, inst)
				channel := unalias_and_unwrap_pointer_type(receiver)
				if channel is Channel {
					tc.ownership_require_thread_type(call_id, channel.elem_type, .send, 'channel send')
				}
			}
		}
	}
}

fn (mut tc TypeChecker) ownership_check_generic_transfer(call_id flat.NodeId, id flat.NodeId, info CallInfo, inst GenericCompileErrorInstantiation, context string) {
	typ := tc.instantiated_generic_decl_expr_type(id, *tc.a.node(inst.decl_id), info, inst)
	if typ !is FnType {
		tc.ownership_require_thread_type(call_id, typ, .send, context)
	}
}

// ThreadHandleBorrow is one local borrowed by a spawned thread handle. The handle must be
// joined with `.wait()` before the local leaves scope.
struct ThreadHandleBorrow {
	handle   string
	local    string
	spawn_id flat.NodeId
}

// ownership_record_thread_handle remembers a thread handle bound to a local, and the
// locals a spawned thread handle borrowed, so that a scope exit can reject a handle that
// is dropped without `.wait()` or that outlives them.
fn (mut tc TypeChecker) ownership_record_thread_handle(handle_name string, handle_id flat.NodeId, spawn_expr_id flat.NodeId, handle_type Type) {
	if handle_name.len == 0 || handle_name == '_' || !tc.valid_node_id(handle_id)
		|| tc.a.node(handle_id).kind != .ident {
		return
	}
	spawn_id := tc.ownership_unwrap_expr(spawn_expr_id)
	if !tc.valid_node_id(spawn_id) {
		return
	}
	// An elided `spawn` starts no thread, so its zero handle has nothing to join.
	if tc.a.node(spawn_id).kind == .spawn_expr && tc.a.node(spawn_id).children_count == 0 {
		return
	}
	mut st := tc.ownership_state()
	if st.cur_fn.len == 0 || st.scope_frames.len == 0 {
		return
	}
	key := '${st.cur_fn}\x01${handle_name}'
	if tc.ownership_type_is_thread_handle(handle_type) {
		st.thread_handles[key] = handle_id
	}
	if !tc.ownership_checks_threads() {
		return
	}
	borrowed := tc.ownership_spawn_borrowed_locals(spawn_id)
	if borrowed.len == 0 {
		return
	}
	mut entries := st.thread_borrows[key] or { []ThreadHandleBorrow{} }
	for local in borrowed {
		mut known := false
		for entry in entries {
			if entry.local == local {
				known = true
				break
			}
		}
		if !known {
			entries << ThreadHandleBorrow{
				handle:   handle_name
				local:    local
				spawn_id: spawn_id
			}
		}
	}
	st.thread_borrows[key] = entries
}

// ownership_type_is_thread_handle reports whether `typ` is a `thread T` handle, which owns
// the thread and the heap storage of its result until it is joined.
fn (tc &TypeChecker) ownership_type_is_thread_handle(typ Type) bool {
	clean := unalias_type(typ)
	if clean is Struct {
		name_id := clean.source_type_id()
		return name_id == checker_source_thread || flat.source_type_query(name_id).has(.thread_suffix)
			|| flat.source_type_shape(name_id).has(.thread_type)
	}
	return false
}

// ownership_spawn_borrowed_locals lists the locals whose storage a spawn call borrows through
// an explicit `&local` argument or through a pointer parameter that takes its address.
fn (mut tc TypeChecker) ownership_spawn_borrowed_locals(spawn_id flat.NodeId) []string {
	mut locals := []string{}
	spawn_node := tc.a.node(spawn_id)
	if spawn_node.kind != .spawn_expr || spawn_node.children_count == 0 {
		return locals
	}
	call_id := tc.a.child(spawn_node, 0)
	call := tc.a.node(call_id)
	if call.kind != .call || call.children_count == 0 {
		return locals
	}
	info := tc.resolve_call_info(call_id, *call) or { CallInfo{} }
	if info.has_receiver {
		if receiver := tc.generic_method_call_receiver_id(*call) {
			tc.ownership_collect_spawn_borrow(receiver, info, 0, mut locals)
		}
	}
	for i in 1 .. call.children_count {
		arg := tc.call_arg_value(tc.a.child(call, i))
		tc.ownership_collect_spawn_borrow(arg, info, i - 1 + int(info.has_receiver), mut locals)
	}
	return locals
}

// ownership_collect_spawn_borrow adds the local borrowed by one spawn argument, if any.
fn (mut tc TypeChecker) ownership_collect_spawn_borrow(id flat.NodeId, info CallInfo, idx int, mut locals []string) {
	if !tc.valid_node_id(id) {
		return
	}
	if tc.expr_is_shared_arg(id) || call_param_is_shared(info, idx) {
		return
	}
	node := tc.a.node(id)
	if node.is_mut || tc.call_param_is_mut(info, idx) {
		return
	}
	clean := tc.ownership_unwrap_unsafe_value(id)
	if !tc.valid_node_id(clean) {
		return
	}
	clean_node := tc.a.node(clean)
	mut name := ''
	if clean_node.kind == .prefix && clean_node.op == .amp && clean_node.children_count > 0 {
		name = tc.ownership_expr_ident_name(tc.a.child(clean_node, 0))
	} else if idx < info.params.len && unalias_type(info.params[idx]) is Pointer {
		name = tc.ownership_expr_ident_name(clean)
	}
	root := name.all_before('.').all_before('[')
	if root.len == 0 || root == '_' {
		return
	}
	if tc.ident_is_global_binding(root) || tc.ownership_autofree_name_outlives_fn(root)
		|| tc.cur_scope.lookup_id(flat.source_type_id(root)) == none {
		return
	}
	if root !in locals {
		locals << root
	}
}

// ownership_clear_waited_thread_handle releases a handle's recorded borrows when `.wait()`
// is resolved on it.
fn (mut tc TypeChecker) ownership_clear_waited_thread_handle(node flat.Node) {
	if tc.ownership == unsafe { nil } || node.kind != .call || node.children_count == 0 {
		return
	}
	callee := tc.a.child_node(&node, 0)
	if callee.kind != .selector || callee.value != 'wait' || callee.children_count == 0 {
		return
	}
	receiver := tc.ownership_unwrap_expr(tc.a.child(callee, 0))
	if !tc.valid_node_id(receiver) {
		return
	}
	receiver_node := tc.a.node(receiver)
	if receiver_node.kind != .ident {
		return
	}
	mut st := tc.ownership_state()
	key := '${st.cur_fn}\x01${receiver_node.value}'
	st.thread_borrows.delete(key)
	st.thread_handles.delete(key)
}

// ownership_check_unwaited_thread_handles rejects handles that leave scope without being
// joined or passed on. Nothing else would release the thread's result storage or the owned
// values stored in it.
fn (mut tc TypeChecker) ownership_check_unwaited_thread_handles(frame OwnershipScopeFrame, prefix string) {
	mut leaving := []string{}
	{
		st := tc.ownership_state()
		for key, _ in st.thread_handles {
			if !key.starts_with(prefix) {
				continue
			}
			handle := key[prefix.len..]
			if frame.is_fn_scope || handle in frame.names {
				leaving << key
			}
		}
	}
	for key in leaving {
		handle := key[prefix.len..]
		mut st := tc.ownership_state()
		handle_id := st.thread_handles[key] or { flat.NodeId(0) }
		st.thread_handles.delete(key)
		if !tc.valid_node_id(handle_id) {
			continue
		}
		tc.record_error_at(.thread_safety, 'thread handle `${handle}` is never waited; call `${handle}.wait()` or pass it on', handle_id, tc.a.node(handle_id).pos)
	}
}

// ownership_check_thread_scope_exit rejects a spawned thread handle that is still not joined
// when one of the locals it borrowed leaves scope, and a handle that leaves scope without
// being waited or passed on.
fn (mut tc TypeChecker) ownership_check_thread_scope_exit(frame OwnershipScopeFrame) {
	if tc.ownership == unsafe { nil } {
		return
	}
	prefix := '${frame.cur_fn}\x01'
	tc.ownership_check_unwaited_thread_handles(frame, prefix)
	if tc.autofree_mode {
		return
	}
	mut reported := []ThreadHandleBorrow{}
	{
		st := tc.ownership_state()
		for key, entries in st.thread_borrows {
			if !key.starts_with(prefix) {
				continue
			}
			handle := key[prefix.len..]
			for entry in entries {
				if frame.is_fn_scope || entry.local in frame.names {
					reported << ThreadHandleBorrow{
						handle:   handle
						local:    entry.local
						spawn_id: entry.spawn_id
					}
				}
			}
		}
	}
	for entry in reported {
		spawn_node := tc.a.node(entry.spawn_id)
		tc.record_error_at(.thread_safety, 'thread handle `${entry.handle}` outlives borrowed local `${entry.local}`; call `${entry.handle}.wait()` first', entry.spawn_id, spawn_node.pos)
	}
	mut cleared := map[string]bool{}
	for entry in reported {
		cleared['${entry.handle}\x01${entry.local}'] = true
	}
	mut st := tc.ownership_state()
	mut keys := []string{}
	for key, _ in st.thread_borrows {
		if key.starts_with(prefix) {
			keys << key
		}
	}
	for key in keys {
		handle := key[prefix.len..]
		if handle in frame.names {
			st.thread_borrows.delete(key)
			continue
		}
		entries := st.thread_borrows[key] or { continue }
		mut remaining := []ThreadHandleBorrow{}
		for entry in entries {
			if !cleared['${handle}\x01${entry.local}'] {
				remaining << entry
			}
		}
		if remaining.len == 0 {
			st.thread_borrows.delete(key)
		} else if remaining.len != entries.len {
			st.thread_borrows[key] = remaining
		}
	}
}

// ownership_thread_handle_escapes_return reports whether the use `id` of a thread handle
// is part of the value returned by the enclosing function. Wrappers of the returned value
// are followed; a call argument or a closure capture hands the handle to the receiver
// instead, so it is not an escape.
fn (tc &TypeChecker) ownership_thread_handle_escapes_return(id flat.NodeId) bool {
	mut current := id
	for _ in 0 .. 64 {
		parent_id := tc.direct_parent_id(current)
		if !tc.valid_node_id(parent_id) {
			return false
		}
		parent := tc.a.node(parent_id)
		match parent.kind {
			.return_stmt {
				return true
			}
			.if_expr {
				// The condition is not the returned value; the branches are.
				if parent.children_count > 0 && tc.a.child(parent, 0) == current {
					return false
				}
				current = parent_id
			}
			.match_stmt {
				// The subject is not the returned value; the branches are.
				if parent.children_count > 0 && tc.a.child(parent, 0) == current {
					return false
				}
				current = parent_id
			}
			.block {
				// Only the tail of a block is its value.
				if parent.children_count > 0
					&& tc.a.child(parent, int(parent.children_count) - 1) != current {
					return false
				}
				current = parent_id
			}
			.paren, .cast_expr, .as_expr, .expr_stmt, .field_init, .struct_init,
			.array_literal, .array_init, .map_init, .assoc, .or_expr {
				current = parent_id
			}
			.infix {
				// `threads << h` appends the handle to a container that carries it.
				if parent.op == .left_shift {
					return false
				}
				current = parent_id
			}
			.call {
				// A call argument hands the handle to the callee.
				if parent.children_count > 0 && tc.a.child(parent, 0) != current {
					return false
				}
				current = parent_id
			}
			.fn_literal, .lambda_expr {
				// A capture is copied into the closure context.
				return false
			}
			else {
				return false
			}
		}
	}
	return false
}

// ownership_thread_handle_stored_in_aggregate reports whether the use `id` writes a thread
// handle into a struct field or a container element, where the handle can outlive the join
// site without the checker following it. Assigning it to a plain local only renames it.
fn (tc &TypeChecker) ownership_thread_handle_stored_in_aggregate(id flat.NodeId) bool {
	parent_id := tc.direct_parent_id(id)
	if !tc.valid_node_id(parent_id) {
		return false
	}
	parent := tc.a.node(parent_id)
	if parent.kind !in [.assign, .decl_assign, .selector_assign, .index_assign] {
		return false
	}
	for i := 1; i < parent.children_count; i += 2 {
		if tc.a.child(parent, i) != id {
			continue
		}
		lhs := tc.a.node(tc.a.child(parent, i - 1))
		return lhs.kind != .ident || lhs.value.contains_any('.[')
	}
	return false
}

// ownership_thread_handle_escapes reports whether the use `id` of a thread handle lets it
// outlive the scope it was spawned in: it is returned, or written into aggregate storage.
fn (tc &TypeChecker) ownership_thread_handle_escapes(id flat.NodeId) bool {
	return tc.ownership_thread_handle_escapes_return(id)
		|| tc.ownership_thread_handle_stored_in_aggregate(id)
}

// ownership_release_passed_thread_handle stops tracking a spawned thread handle once its
// value is passed on: as a call argument, an assignment source, an appended element, a
// field value or a return value. Whoever receives it is then responsible for joining it.
// Returning it, or storing it into a field or element, is rejected instead: the handle
// would outlive the scope it was spawned in. Only `h.wait()` and a discarding `_ = h` keep
// the requirement on the local handle.
fn (mut tc TypeChecker) ownership_release_passed_thread_handle(id flat.NodeId, node flat.Node) {
	if tc.ownership == unsafe { nil } || node.kind != .ident {
		return
	}
	mut st := tc.ownership_state()
	if st.thread_borrows.len == 0 && st.thread_handles.len == 0 {
		return
	}
	key := '${st.cur_fn}\x01${node.value}'
	if key !in st.thread_borrows && key !in st.thread_handles {
		return
	}
	parent_id := tc.direct_parent_id(id)
	if tc.valid_node_id(parent_id) {
		parent := tc.a.node(parent_id)
		if parent.children_count > 0 && tc.a.child(parent, 0) == id {
			// `h.wait()` joins the handle; the call clears the record.
			if parent.kind == .selector && parent.value == 'wait' {
				return
			}
			// `h = ...` or `h := ...` writes the handle; it does not pass it on.
			if parent.kind in [.assign, .decl_assign] {
				return
			}
		}
		// `_ = h` discards the value without joining it.
		if parent.kind == .assign && parent.children_count == 2 && tc.a.child(parent, 1) == id {
			lhs := tc.a.node(tc.a.child(parent, 0))
			if lhs.kind == .ident && lhs.value == '_' {
				return
			}
		}
	}
	if !tc.ownership_effects_disabled() && tc.ownership_thread_handle_escapes(id) {
		tc.record_error_at(.thread_safety, 'thread handle `${node.value}` escapes its scope; join it with `${node.value}.wait()` before it leaves', id, node.pos)
	}
	st.thread_borrows.delete(key)
	st.thread_handles.delete(key)
}

// ownership_release_captured_thread_handle stops tracking a spawned thread handle that a
// fn literal captures: the closure receives a copy and is then responsible for joining it.
fn (mut tc TypeChecker) ownership_release_captured_thread_handle(name string) {
	if tc.ownership == unsafe { nil } {
		return
	}
	mut st := tc.ownership_state()
	if st.thread_borrows.len == 0 && st.thread_handles.len == 0 {
		return
	}
	key := '${st.cur_fn}\x01${name}'
	st.thread_borrows.delete(key)
	st.thread_handles.delete(key)
}
