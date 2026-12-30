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
		ResultType {
			if bad := tc.ownership_thread_failure(typ.base_type, requirement, mut seen) {
				return bad
			}
			// A result can also carry any implementation of IError. Its
			// success type alone cannot guarantee a transferable error.
			return 'result error type does not guarantee thread-safe implementations'
		}
		Alias, OptionType {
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
			if syntax.application_valid() {
				if tc.ownership_thread_library_type(name, 'sync/thread', [
					'sync.thread.SharedCallback',
					'thread.SharedCallback',
				]) {
					return none
				}
				if tc.ownership_thread_library_type(name, 'sync/thread', [
					'sync.thread.MutCallback',
					'thread.MutCallback',
				]) {
					if requirement == .sync {
						return 'thread.MutCallback requires exclusive access to its state'
					}
					return none
				}
				if tc.ownership_is_scoped_callback(typ) {
					return 'scoped callbacks require a checked invocation with a deferred join'
				}
				if requirement == .sync && tc.ownership_thread_library_payload(name, 'cell', ['cell.RefCell']) != none {
					return 'cell.RefCell has unsynchronized borrow state'
				}
				// Mutex serializes access to T. Only T itself must be movable.
				if payload := tc.ownership_thread_library_payload(name, 'sync/arc', [
					'arc.Mutex',
					'sync.arc.Mutex',
				]) {
					return tc.ownership_thread_failure(payload, .send, mut seen)
				}
			}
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
	if flat.source_type_name(base).all_after_last('.') !in ['Arc', 'Weak', 'Atomic', 'Once'] {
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
	declared := tc.resolve_call_info(id, call) or { CallInfo{} }
	spawn_id := tc.direct_parent_id(id)
	group := tc.ownership_scoped_thread_group(spawn_id)
	join_site := tc.ownership_scoped_thread_join_site(spawn_id) or {
		if entry := group { entry.wait_site } else { flat.empty_node }
	}
	error_count := tc.errors.len
	info := if tc.valid_node_id(join_site) {
		tc.specialized_plain_generic_call_info(call, declared)
	} else {
		declared
	}
	if info.has_receiver {
		if receiver := tc.generic_method_call_receiver_id(call) {
			tc.ownership_check_spawn_arg(receiver, info, 0, 'spawn receiver', join_site, group)
		}
	} else if callee.kind in [.fn_literal, .lambda_expr, .paren, .call]
		|| (callee.kind == .ident && tc.cur_scope.lookup_id(callee.name_id()) != none)
		|| (callee.kind == .selector && info.name == '') {
		tc.ownership_check_thread_expr(callee_id, 'spawn callable')
	}
	for i in 1 .. call.children_count {
		arg := tc.call_arg_value(tc.a.child(&call, i))
		tc.ownership_check_spawn_arg(arg, info, i - 1 + int(info.has_receiver), 'spawn argument', join_site, group)
	}
	tc.ownership_require_thread_type(id, tc.resolve_type(id), .send, 'spawn result')
	if tc.errors.len == error_count {
		if entry := group {
			tc.ownership_record_scoped_thread_call(call, info, entry.name, entry.wait_site)
		}
	}
}

fn (mut tc TypeChecker) ownership_check_spawn_arg(id flat.NodeId, info CallInfo, idx int, context string, join_site flat.NodeId, group ?ScopedThreadGroup) {
	if call_param_is_shared(info, idx) || tc.expr_is_shared_arg(id) {
		tc.ownership_require_thread_type(id, tc.resolve_type(id), .send, context)
	} else if tc.a.node(id).is_mut || tc.call_param_is_mut(info, idx) {
		tc.record_value_error(.thread_safety, 'mutable ${context} requires shared storage', id)
	} else if tc.ownership_check_scoped_spawn_arg(id, info, idx, join_site, group) {
		return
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

// The normal scope-exit check consumes handle records. At an early return
// only diagnose live borrows, preserving both maps for the continuing path.
fn (mut tc TypeChecker) ownership_check_return_thread_borrows() {
	if !tc.ownership_checks_threads() {
		return
	}
	st := tc.ownership_state()
	if st.thread_borrows.len == 0 {
		return
	}
	prefix := '${st.cur_fn}\x01'
	for key, entries in st.thread_borrows {
		if key.starts_with(prefix) {
			for entry in entries {
				tc.ownership_report_thread_borrow(entry)
			}
		}
	}
}

// Multiple exits can expose the same outstanding borrow.
fn (mut tc TypeChecker) ownership_report_thread_borrow(entry ThreadHandleBorrow) {
	msg := 'thread handle `${entry.handle}` outlives borrowed local `${entry.local}`; call `${entry.handle}.wait()` first'
	if !tc.has_type_error(.thread_safety, msg, entry.spawn_id) {
		tc.record_error_at(.thread_safety, msg, entry.spawn_id, tc.a.node(entry.spawn_id).pos)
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
		tc.ownership_report_thread_borrow(entry)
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

// ownership_release_passed_thread_handle stops tracking a spawned thread handle once its
// value is passed on: as a call argument, an assignment source, an appended element, a
// field value or a return value. Whoever receives it is then responsible for joining it.
// Only `h.wait()` and a discarding `_ = h` keep the requirement on the local handle.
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

// A shared payload may be dropped on a different thread, so shared values
// also have to support transfer.
fn (tc &TypeChecker) ownership_thread_bound_failure(typ Type, bound ThreadCapability) ?string {
	if bad := tc.ownership_thread_failure(typ, .send, mut map[u64]bool{}) {
		return bad
	}
	if bound == .share {
		return tc.ownership_thread_failure(typ, .sync, mut map[u64]bool{})
	}
	return none
}

fn (mut tc TypeChecker) ownership_check_channel_close_error(id flat.NodeId) {
	clean_id := tc.ownership_unwrap_expr(id)
	node := tc.a.node(clean_id)
	if node.kind == .call && node.children_count > 0 {
		callee := tc.a.child_node(node, 0)
		if callee.kind == .ident && !tc.ident_resolves_to_value(callee.value)
			&& tc.ownership_call_is_builtin_error_ctor(clean_id, tc.cur_module) {
			return
		}
	}
	if (node.kind != .ident || !tc.ident_resolves_to_value(node.value))
		&& (tc.ownership_expr_reads_message_error_const(clean_id)
			|| tc.ownership_expr_reads_error_sentinel(clean_id)) {
		return
	}
	tc.ownership_require_thread_type(id, tc.resolve_type(id), .send, 'channel close error')
}
