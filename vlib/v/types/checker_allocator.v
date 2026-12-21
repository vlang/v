module types

import v.flat

// materialize_allocator_arguments turns context forwarding into ordinary call
// arguments before semantic checking. Only programs declaring @[allocator] need
// this pass; the remaining compiler pipeline keeps the ordinary V function ABI.
pub fn (mut tc TypeChecker) materialize_allocator_arguments(mut a flat.FlatAst) bool {
	tc.allocator_context_functions.clear()
	mut short_names := map[string]bool{}
	for index, _ in tc.declaration_attributes {
		if !tc.declaration_has_attribute(flat.NodeId(index), 'allocator') { continue }
		node := a.nodes[index]
		if node.kind != .fn_decl { continue }
		file := a.source_files[node.pos.id] or { continue }
		module_name := tc.file_modules[file.name] or { 'main' }
		name := checker_qualified_fn_name(module_name, node.value)
		mut parameter_index := -1
		for pi in 0 .. node.children_count {
			param := a.child_node(&node, pi)
			if param.kind != .param { break }
			if param.value == 'allocator' {
				parameter_index = pi
				break
			}
		}
		if parameter_index < 0 { continue }
		tc.allocator_context_functions[name] = parameter_index
		tc.allocator_context_functions[tc.cached_c_name(name)] = parameter_index
		short_names[node.value.all_after_last('.')] = true
	}
	if tc.allocator_context_functions.len == 0 { return false }
	saved_module := tc.cur_module
	saved_file := tc.cur_file
	tc.materializing_allocator_arguments = true
	tc.allocator_forwarding_allowed = true
	// Appending provider expressions changes the parsed function ranges. The
	// driver consequently uses ordinary serial checking for these programs.
	tc.scope_parallel_check_workers = false
	for index in tc.top_level_idx {
		node := a.nodes[index]
		if node.kind != .fn_decl { continue }
		file := a.source_files[node.pos.id] or { continue }
		tc.enter_file(file.name)
		tc.enter_module(tc.file_modules[file.name] or { 'main' })
		if tc.declaration_has_attribute(flat.NodeId(index), 'allocator')
			&& tc.fn_needs_implicit_veb_ctx(node) {
			tc.record_transform_error(flat.NodeId(index), node.pos,
				'@[allocator] cannot be combined with an implicit veb context; declare the veb context explicitly')
		}
		if tc.allocator_body_mentions_target(flat.NodeId(index), short_names) {
			tc.annotate_fn_node(flat.NodeId(index), node)
		}
	}
	tc.materializing_allocator_arguments = false
	tc.allocator_forwarding_allowed = false
	tc.enter_file(saved_file)
	tc.enter_module(saved_module)
	tc.extend_node_caches(a.nodes.len)
	tc.refresh_node_indexes(&a)
	return true
}

fn (tc &TypeChecker) allocator_body_mentions_target(id flat.NodeId, names map[string]bool) bool {
	node := tc.a.node(id)
	if node.kind == .call && node.children_count > 0 {
		mut callee := tc.a.child_node(node, 0)
		if callee.kind == .index && callee.children_count > 0 {
			callee = tc.a.child_node(callee, 0)
		}
		if callee.kind in [.ident, .selector] && names[callee.value.all_after_last('.')] {
			return true
		}
	}
	for i in 0 .. node.children_count {
		if tc.allocator_body_mentions_target(tc.a.child(node, i), names) { return true }
	}
	return false
}

fn allocator_context_type(typ &Type) bool {
	return unalias_type(typ).source_type_id() == flat.source_type_id('arena.Allocator')
}

// Reflection variables are bound only when the loop is expanded. Visit calls
// without annotating the loop's other expressions with premature unknown types.
fn (mut tc TypeChecker) materialize_allocator_comptime_calls(id flat.NodeId) {
	node := tc.a.nodes[int(id)]
	if node.kind in [.fn_literal, .lambda_expr] {
		return
	}
	if node.kind == .call {
		tc.materialize_allocator_call(id, node)
	}
	for i in 0 .. node.children_count {
		tc.materialize_allocator_comptime_calls(tc.a.child(&node, i))
	}
}

fn (mut tc TypeChecker) materialize_allocator_call(id flat.NodeId, node flat.Node) flat.Node {
	info := tc.resolve_call_info(id, node) or { return node }
	allocator_index := tc.allocator_context_functions[info.name] or { return node }
	if !info.params_known || allocator_index >= info.params.len { return node }
	receiver_count := if info.has_receiver { 1 } else { 0 }
	expected := info.params.len - receiver_count
	mut actual := node.children_count - 1 - info.arg_offset
	mut named_fields := 0
	for i in 1 + info.arg_offset .. node.children_count {
		if tc.a.child_node(&node, i).kind == .field_init { named_fields++ }
	}
	if named_fields > 0 { actual -= named_fields - 1 }
	if node.children_count > 1 + info.arg_offset && named_fields == 0 {
		last := tc.call_arg_value(tc.a.child(&node, node.children_count - 1))
		last_type := tc.resolve_type(last)
		if last_type is MultiReturn {
			actual += last_type.types.len - 1
		}
	}
	// The allocator is a fixed parameter, so a call that passes at least as many
	// arguments as the callee has parameters must have supplied it. A variadic
	// callee breaks that count: extra arguments may all belong to its variadic
	// tail, so there the allocator position is identified by type instead.
	if actual >= expected && !info.is_variadic { return node }
	argument_index := 1 + info.arg_offset + allocator_index - receiver_count
	if argument_index < 1 || argument_index > node.children_count { return node }
	// A supplied allocator remains explicit even when another argument is missing.
	if argument_index < node.children_count {
		argument := tc.call_arg_value(tc.a.child(&node, argument_index))
		if allocator_context_type(tc.resolve_type(argument)) { return node }
	}
	mut parent := tc.direct_parent_id(id)
	for tc.valid_node_id(parent) && tc.a.node(parent).kind == .paren {
		parent = tc.direct_parent_id(parent)
	}
	if tc.valid_node_id(parent) && tc.a.node(parent).kind == .spawn_expr {
		if tc.fn_context.generic_params.len == 0 {
			tc.record_transform_error(id, node.pos,
				'allocator contexts are not implicitly forwarded to spawned work; pass an `arena.Allocator` explicitly and keep its arena alive')
		}
		return node
	}
	provider := tc.cur_scope.lookup_before_id(flat.source_type_id('allocator'), tc.file_scope) or {
		// An open generic may discard this call in a compile-time branch. Its
		// checked concrete instance still requires the ordinary allocator argument.
		if tc.fn_context.generic_params.len == 0 {
			tc.record_transform_error(id, node.pos,
				'call to `${info.name}` requires an allocator; pass an `arena.Allocator` as its first argument or call from an @[allocator] function')
		}
		return node
	}
	if !tc.allocator_forwarding_allowed || !allocator_context_type(provider) {
		if tc.fn_context.generic_params.len == 0 {
			tc.record_transform_error(id, node.pos,
				'call to `${info.name}` requires a compatible allocator context; pass an `arena.Allocator` explicitly')
		}
		return node
	}
	// This pass runs before any parallel reader and owns the mutable AST.
	mut tree := unsafe { tc.a }
	argument := tree.add_node(flat.Node{
		kind:  .ident
		value: 'allocator'
		pos:   node.pos
	})
	mut children := []flat.NodeId{cap: int(node.children_count) + 1}
	for i in 0 .. node.children_count {
		if i == argument_index { children << argument }
		children << tree.child(&node, i)
	}
	if argument_index == node.children_count { children << argument }
	start := tree.children.len
	tree.children << children
	mut rewritten := node
	rewritten.children_start = start
	rewritten.children_count = flat.child_count(children.len)
	tree.set_node(id, rewritten)
	tc.extend_node_caches(tree.nodes.len)
	tc.invalidate_checked_expr_type(int(id))
	tc.remember_expr_type(argument, provider)
	return rewritten
}
