module types

import v.flat

// A function such as `fn make() Pred { return Leaf{text()} }` gives a variant literal as its sum
// type. Its return summary only names the fields of the literal, which are not paths of the sum,
// so by default `p := make()` stays unfreed under -autofree. The checker drops such a local only
// when each of its uses is on an allowlist of reads. The source of the function decides first
// whether the local can be tracked as an owner. ownership_prepare_sum_results then checks the
// types and the callees, and removes the drops of each local that is not proven.

// OwnershipSumResult is a local that is dropped when the result of `call` owns its storage, and
// the function `decl` only reads the local.
struct OwnershipSumResult {
	fn_name string
	name    string
	file    string
	decl    int
	assign  int
	call    int
	typ     u32
}

// OwnershipSumRead is the walk over the uses of one name.
struct OwnershipSumRead {
	name   string
	assign flat.NodeId // the declaration of the name
	// typed is true once the types and the callees of all bodies are known.
	typed bool
	depth int
	// moved_id is the only place where the value itself may be used: a field of a returned literal.
	moved_id flat.NodeId = flat.empty_node
}

// ownership_note_sum_result reports whether the local `name`, which gets the result of the call
// `call_id`, can be the owner of a returned variant literal, and records it for
// ownership_prepare_sum_results.
fn (mut tc TypeChecker) ownership_note_sum_result(name string, call_id flat.NodeId, callee string) bool {
	if !tc.autofree_mode || tc.comptime_for_body_depth > 0 || tc.ownership_cur_fn_is_manualfree() {
		return false
	}
	typ := tc.resolve_type(call_id)
	if unalias_type(typ) !is SumType || !tc.ownership_type_requires_destruction(typ) {
		return false
	}
	mut st := tc.ownership_state()
	if st.ownership_fn_return_descs[callee].len == 0
		&& (st.ownership_fn_return_param_descs[callee].len == 0
			|| tc.ownership_generic_result_borrows_argument(callee, call_id, flat.empty_node, '')) {
		return false
	}
	mut pointer_sums := map[u32]bool{}
	if tc.ownership_owned_storage_contains_pointer_sum(typ, 0, mut pointer_sums) { return false }
	assign := tc.direct_parent_id(call_id)
	if !tc.valid_node_id(assign) { return false }
	node := tc.a.node(assign)
	if node.kind != .decl_assign || node.value != '' || node.children_count != 2
		|| tc.a.child(node, 1) != call_id
		|| !tc.ownership_expr_names_local(tc.a.child(node, 0), name) {
		return false
	}
	mut decl := assign
	for tc.valid_node_id(decl) && tc.a.node(decl).kind != .fn_decl {
		if tc.a.node(decl).kind in [.fn_literal, .lambda_expr, .comptime_for] { return false }
		decl = tc.direct_parent_id(decl)
	}
	if !tc.valid_node_id(decl) || !tc.ownership_sum_body_only_reads(decl, OwnershipSumRead{
		name:   name
		assign: assign
	}) {
		return false
	}
	st.autofree_sum_results[int(assign)] = OwnershipSumResult{
		fn_name: st.cur_fn
		name:    name
		file:    tc.ownership_drop_source_file()
		decl:    int(decl)
		assign:  int(assign)
		call:    int(call_id)
		typ:     typ.source_type_id()
	}
	return true
}

// ownership_prepare_sum_results removes the drops of each recorded local whose value or uses are
// not proven. Such a local leaks.
fn (mut tc TypeChecker) ownership_prepare_sum_results() {
	mut unproven := map[string]bool{}
	for _, result in tc.ownership.autofree_sum_results {
		if !tc.ownership_call_gives_owned_sum(flat.NodeId(result.call), result.typ)
			|| !tc.ownership_sum_body_only_reads(flat.NodeId(result.decl), OwnershipSumRead{
				name:   result.name
				assign: flat.NodeId(result.assign)
				typed:  true
			}) {
			unproven['${result.fn_name}\x01${result.file}\x01${result.name}'] = true
		}
	}
	if unproven.len == 0 { return }
	ownership_remove_drops(mut tc.ownership.drop_at_fn_exit, unproven)
	ownership_remove_drops(mut tc.ownership.drop_at_returns, unproven)
	ownership_remove_drops(mut tc.ownership.drop_at_return_nodes, unproven)
	ownership_remove_drops(mut tc.ownership.drop_at_propagations, unproven)
	ownership_remove_drops(mut tc.ownership.drop_at_loop_controls, unproven)
	ownership_remove_drops(mut tc.ownership.drop_at_loop_iterations, unproven)
	ownership_remove_drops(mut tc.ownership.drop_at_scope_exit, unproven)
}

// ownership_remove_drops removes the drops of `names` (`fn\x01file\x01local`). The key of a list
// starts with the same function and file. An empty list stays, because lowering asks whether the
// checker saw the exit.
fn ownership_remove_drops(mut lists map[string][]OwnershipDropEntry, names map[string]bool) {
	mut changed := map[string][]OwnershipDropEntry{}
	for key, entries in lists {
		parts := key.split('\x01')
		if parts.len < 2 { continue }
		prefix := '${parts[0]}\x01${parts[1]}\x01'
		if entries.any(names[prefix + it.name]) {
			changed[key] = entries.filter(!names[prefix + it.name])
		}
	}
	for key, entries in changed {
		lists[key] = entries
	}
}

// ownership_call_gives_owned_sum reports a call of a function where each return gives a value of
// the type `typ` that shares no storage with another owner.
fn (mut tc TypeChecker) ownership_call_gives_owned_sum(call_id flat.NodeId, typ u32) bool {
	name := tc.resolved_call_name(call_id) or { return false }
	target := tc.visible_mutation_fn_decl(name, '') or { return false }
	decl_id := flat.NodeId(target.idx)
	decl := *tc.a.node(decl_id)
	if decl.kind != .fn_decl || decl.skip_ownership_drops()
		|| tc.infer_decl_generic_param_ids(decl).len > 0
		|| tc.subtree_contains_kind(decl_id, .defer_stmt) {
		return false
	}
	mut returns := []flat.NodeId{}
	tc.ownership_collect_returns(&decl, false, mut returns)
	for value in returns {
		if !tc.valid_node_id(value) { return false }
		payload := tc.ownership_sum_constructor_payload(value) or { tc.ownership_unwrap_expr(value) }
		if !tc.ownership_value_has_independent_storage(payload, typ, [decl_id], 0)
			&& !tc.ownership_returned_variant_owns_fields(decl_id, payload, returns) {
			return false
		}
	}
	return returns.len > 0
}

// ownership_returned_variant_owns_fields reports a returned struct literal `id` where each field
// has its own storage, or takes a string local that the function only reads otherwise.
fn (mut tc TypeChecker) ownership_returned_variant_owns_fields(decl_id flat.NodeId, id flat.NodeId, returns []flat.NodeId) bool {
	node := *tc.a.node(id)
	typ := unalias_type(tc.resolve_type(id))
	if node.kind != .struct_init || typ !is Struct || typ.source_type_id() in tc.unions {
		return false
	}
	fields := tc.struct_fields_for_type(typ.source_type_id())
	// A literal that omits a field takes a default value, which is not checked here.
	if fields.len == 0 || node.children_count != fields.len { return false }
	for i in 0 .. node.children_count {
		field := tc.a.child_node(&node, i)
		if field.kind != .field_init || field.children_count != 1 { return false }
		field_name := if field.value != '' { field.value } else { fields[i].name }
		field_type := tc.struct_field_type_name(typ.source_type_id(), field_name) or { return false }
		value := tc.a.child(field, 0)
		if !tc.ownership_value_has_independent_storage(value, field_type, [decl_id], 1)
			&& !tc.ownership_field_takes_string_local(decl_id, value, returns) {
			return false
		}
	}
	return true
}

fn (mut tc TypeChecker) ownership_field_takes_string_local(decl_id flat.NodeId, value flat.NodeId, returns []flat.NodeId) bool {
	id := tc.ownership_unwrap_expr(value)
	node := tc.a.node(id)
	if node.kind != .ident || tc.resolve_type(id) !is String { return false }
	// One return takes the local. A second one, or a second field, is not followed.
	mut returned := 0
	for ret in returns {
		if tc.ownership_expr_mentions_name(ret, node.value) { returned++ }
	}
	if returned != 1 { return false }
	assign := tc.ownership_declaration_of_local(decl_id, node.value) or { return false }
	return tc.ownership_value_has_independent_storage(tc.a.child(tc.a.node(assign), 1), flat.source_type_string, [
		decl_id,
	], 1) && tc.ownership_sum_body_only_reads(decl_id, OwnershipSumRead{
		name:     node.value
		assign:   assign
		typed:    true
		moved_id: id
	})
}

// ownership_declaration_of_local returns the first `name := value` below `id`.
fn (tc &TypeChecker) ownership_declaration_of_local(id flat.NodeId, name string) ?flat.NodeId {
	node := tc.a.node(id)
	if node.kind == .decl_assign && node.value == '' && node.children_count == 2
		&& tc.ownership_expr_names_local(tc.a.child(node, 0), name) {
		return id
	}
	if node.kind in [.fn_literal, .lambda_expr] { return none }
	for i in 0 .. node.children_count {
		child := tc.a.child(node, i)
		if !tc.valid_node_id(child) { continue }
		if found := tc.ownership_declaration_of_local(child, name) { return found }
	}
	return none
}

// ownership_sum_body_only_reads reports whether the body of `decl` only reads the name of `read`.
fn (tc &TypeChecker) ownership_sum_body_only_reads(decl flat.NodeId, read OwnershipSumRead) bool {
	node := tc.a.node(decl)
	if node.skip_ownership_drops() || tc.infer_decl_generic_param_ids(*node).len > 0 {
		return false
	}
	for i in 0 .. node.children_count {
		child := tc.a.child(node, i)
		if !tc.valid_node_id(child) { continue }
		if tc.a.node(child).kind == .param {
			// Without a declaration, the name is the one of a parameter.
			if tc.valid_node_id(read.assign) && tc.a.node(child).value == read.name { return false }
			continue
		}
		if !tc.ownership_sum_only_reads(child, read) { return false }
	}
	return true
}

// ownership_sum_only_reads is the allowlist: it reports whether each mention of the name below
// `id` is a read that cannot keep a part of its storage. Any other use returns false.
fn (tc &TypeChecker) ownership_sum_only_reads(id flat.NodeId, read OwnershipSumRead) bool {
	if id == read.moved_id || !tc.ownership_expr_mentions_name(id, read.name) { return true }
	node := tc.a.node(id)
	mut first := 0
	match node.kind {
		.block, .expr_stmt, .paren, .for_stmt, .return_stmt, .match_branch, .struct_init,
		.field_init {
		}
		.if_expr, .match_stmt {
			// `if p.ok {` and `match p {`
			subject := tc.a.child(node, 0)
			if tc.ownership_projects_name(subject, read.name) {
				if node.kind == .if_expr && !tc.ownership_sum_operand_is_read(subject, read) {
					return false
				}
				first = 1
			}
		}
		.is_expr {
			return tc.ownership_projects_name(tc.a.child(node, 0), read.name)
		}
		.for_in_stmt {
			for first < node.children_count && first < node.value.int() {
				if tc.ownership_expr_mentions_name(tc.a.child(node, first), read.name) {
					return false
				}
				first++
			}
		}
		.decl_assign {
			if id == read.assign {
				return !tc.ownership_expr_mentions_name(tc.a.child(node, 1), read.name)
			}
			if node.value != '' { return false }
		}
		.assign {}
		.prefix {
			if node.op !in [.not, .minus, .bit_not] { return false }
			return tc.ownership_sum_operand_is_read(tc.a.child(node, 0), read)
		}
		.infix, .string_interp {
			if node.kind == .infix && node.op !in [.plus, .minus, .mul, .div, .mod, .eq, .ne, .lt,
				.gt, .le, .ge, .logical_and, .logical_or] {
				return false
			}
			if node.kind == .string_interp && !tc.ownership_string_interp_allocates(id) {
				return false
			}
			for i in 0 .. node.children_count {
				mut part := tc.a.child(node, i)
				part_node := tc.a.node(part)
				if part_node.kind == .directive && part_node.value_text() == 'string_interp_format'
					&& part_node.children_count == 1 {
					part = tc.a.child(part_node, 0)
				}
				if !tc.ownership_sum_operand_is_read(part, read) { return false }
			}
			return true
		}
		.selector {
			// `p.s.len`, and `p.type_name().len`
			if node.value != 'len' || node.children_count != 1 { return false }
			base := tc.a.child(node, 0)
			if !tc.ownership_projects_name(base, read.name) {
				return tc.ownership_sum_only_reads(base, read)
			}
			if !read.typed { return true }
			base_type := unalias_type(tc.resolve_type(base))
			return base_type is String || base_type is Array || base_type is Map
		}
		.call {
			return tc.ownership_sum_call_only_reads(id, node, read)
		}
		else {
			return false
		}
	}
	for i in first .. node.children_count {
		if !tc.ownership_sum_only_reads(tc.a.child(node, i), read) { return false }
	}
	return true
}

// ownership_projects_name reports `name`, or a field, an element or an `as` cast of it.
fn (tc &TypeChecker) ownership_projects_name(id flat.NodeId, name string) bool {
	mut cur := id
	for tc.valid_node_id(cur) {
		node := tc.a.node(cur)
		if node.kind == .ident { return node.value == name }
		if node.children_count == 0 { return false }
		match node.kind {
			.selector, .paren, .as_expr {}
			.index {
				if node.children_count != 2 || node.value == 'range' || node.op == .gated_index
					|| tc.ownership_expr_mentions_name(tc.a.child(node, 1), name) {
					return false
				}
			}
			else {
				return false
			}
		}
		cur = tc.a.child(node, 0)
	}
	return false
}

// ownership_sum_operand_is_read reports an operand of an operator, a part of an interpolation or a
// condition. A string or a number of the variant is only read there.
fn (tc &TypeChecker) ownership_sum_operand_is_read(id flat.NodeId, read OwnershipSumRead) bool {
	if !tc.ownership_projects_name(id, read.name) { return tc.ownership_sum_only_reads(id, read) }
	if !read.typed { return true }
	// An alias can have its own operators and its own `str`.
	typ := tc.resolve_type(id)
	return typ is String || typ is Primitive || typ is Char || typ is Rune
}

// ownership_sum_call_only_reads reports a call that only reads each argument that comes from the
// name: a method of a part of it, or a plain function with a parameter that does not escape.
fn (tc &TypeChecker) ownership_sum_call_only_reads(id flat.NodeId, node &flat.Node, read OwnershipSumRead) bool {
	callee := tc.a.child_node(node, 0)
	mut receiver := flat.empty_node
	if tc.ownership_expr_mentions_name(tc.a.child(node, 0), read.name) {
		if callee.kind != .selector || callee.children_count != 1 { return false }
		receiver = tc.a.child(callee, 0)
		if !tc.ownership_projects_name(receiver, read.name) {
			// `p.size().str()`
			if !tc.ownership_sum_only_reads(receiver, read) { return false }
			receiver = flat.empty_node
		}
	}
	mut args := []int{}
	for i in 1 .. node.children_count {
		arg := tc.a.child(node, i)
		if !tc.ownership_expr_mentions_name(arg, read.name) { continue }
		if tc.a.node(arg).is_mut { return false }
		if tc.ownership_projects_name(arg, read.name) {
			args << i
		} else if !tc.ownership_sum_only_reads(arg, read) {
			return false
		}
	}
	if tc.valid_node_id(receiver) {
		// A method such as `Box.add` can store its argument.
		if args.len > 0 { return false }
		if callee.value == 'type_name' && node.children_count == 1
			&& tc.a.node(receiver).kind == .ident {
			return !read.typed || (unalias_type(tc.resolve_type(receiver)) is SumType
				&& tc.visible_mutation_fn_decl(tc.resolved_call_name(id) or { '' }, '') == none)
		}
		if !read.typed { return true }
		if callee.value == 'join' && node.children_count == 2
			&& tc.ownership_expr_creates_owned_value(id) {
			receiver_type := tc.resolve_type(receiver)
			return receiver_type is Array && *receiver_type.elem_type is String
		}
	}
	if !tc.valid_node_id(receiver) && args.len == 0 { return true }
	name := if read.typed {
		tc.resolved_call_name(id) or { return false }
	} else {
		tc.ownership_call_name(id)
	}
	params := tc.fn_param_types[name] or { return false }
	target := tc.visible_mutation_fn_decl(name, '') or { return false }
	decl := tc.a.node(flat.NodeId(target.idx))
	if tc.fn_variadic[name] || tc.infer_decl_generic_param_ids(*decl).len > 0 { return false }
	if !tc.valid_node_id(receiver) {
		// Only a plain function: `obj.f(p)` can store `p` in `obj`.
		if params.len != node.children_count - 1 { return false }
		if tc.ownership_state().ownership_fn_returns_param[name].len > 0
			|| tc.ownership_state().ownership_fn_return_param_descs[name].len > 0 {
			return false
		}
		if !read.typed { return true }
	} else {
		return params.len == node.children_count
			&& tc.ownership_sum_param_is_read(name, target.idx, 0, params[0], receiver, read)
	}
	for i in args {
		if !tc.ownership_sum_param_is_read(name, target.idx, i - 1, params[i - 1], tc.a.child(node, i),
			read)
		{
			return false
		}
	}
	return true
}

fn (tc &TypeChecker) ownership_sum_param_is_read(name string, decl int, index int, param Type, arg flat.NodeId, read OwnershipSumRead) bool {
	if tc.resolve_type(arg).source_type_id() != param.source_type_id() || read.depth > 8 {
		return false
	}
	if unalias_type(param) !is SumType {
		return tc.ownership_parameter_borrows_temporary(name, index, param, flat.empty_node)
	}
	// The proof for other types does not follow the variant of a sum type.
	fn_node := tc.a.node(flat.NodeId(decl))
	mut current := 0
	for i in 0 .. fn_node.children_count {
		child := tc.a.child_node(fn_node, i)
		if child.kind != .param { continue }
		if current == index {
			return !child.is_mut && child.op != .amp
				&& tc.ownership_sum_body_only_reads(flat.NodeId(decl), OwnershipSumRead{
					name:   child.value
					assign: flat.empty_node
					typed:  true
					depth:  read.depth + 1
				})
		}
		current++
	}
	return false
}
