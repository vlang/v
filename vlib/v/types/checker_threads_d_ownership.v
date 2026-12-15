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
