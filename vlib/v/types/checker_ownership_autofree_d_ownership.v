module types

import os
import v.flat

// Under -autofree, a string or an array of scalars only becomes an owner when it is the
// result of `.clone()` or some other expression the ownership analysis already tracks, and
// an array of scalars is never destroyed. A local that holds a freshly allocated string or
// array (an interpolation, a concatenation, an array literal, or the result of a function
// that always returns such a value) was therefore never freed.
//
// Ownership moves under -autofree keep V's aliasing semantics: a moved-from local can still
// be read. So a fresh local is only made an owner when every use of it is a plain read that
// can neither keep the storage alive nor hand it to another owner. Such a local is never
// moved, so it is destroyed exactly once, when its scope ends. Any other use leaves it to
// the existing rules, which leak it as before.

const autofree_contained_string_methods = ['contains', 'contains_any', 'contains_u8', 'starts_with',
	'ends_with', 'index', 'index_any', 'index_u8', 'last_index', 'last_index_u8', 'count', 'int',
	'i8', 'i16', 'i32', 'i64', 'u8', 'u16', 'u32', 'u64', 'f32', 'f64', 'bool', 'is_upper', 'is_lower',
	'is_blank', 'len_utf8', 'hash', 'compare', 'clone']

const autofree_contained_array_methods = ['contains', 'index', 'last_index', 'sort', 'sort_with_compare',
	'reverse_in_place', 'clear', 'insert', 'prepend', 'delete', 'delete_last', 'delete_many', 'trim',
	'first', 'last', 'pop', 'pop_left', 'any', 'all', 'count', 'clone', 'reverse', 'sorted', 'filter',
	'map', 'str', 'bytestr', 'hex']

struct AutofreeUse {
	fn_node      flat.Node
	name         string
	is_string    bool
	allow_return bool
}

const autofree_contained_print_fns = ['println', 'print', 'eprintln', 'eprint', 'panic']

// autofree_tracked_type reports a type whose destruction releases only its own buffer: a
// string, or an array whose elements own nothing.
fn (tc &TypeChecker) autofree_tracked_type(typ Type) bool {
	clean := unalias_type(typ)
	if clean is String {
		return true
	}
	if clean is Array {
		return !tc.ownership_type_requires_destruction(*clean.elem_type)
	}
	return false
}

fn autofree_param_key(fn_name string, param_idx int) string {
	return '${fn_name}\x01${param_idx}'
}

fn (tc &TypeChecker) autofree_is_ident(id flat.NodeId, name string) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	return node.kind == .ident && node.value == name
}

fn (tc &TypeChecker) autofree_subtree_mentions(id flat.NodeId, name string, depth int) bool {
	if !tc.valid_node_id(id) || depth > 256 {
		return depth > 256
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .ident && node.value == name {
		return true
	}
	for i in 0 .. node.children_count {
		if tc.autofree_subtree_mentions(tc.a.child(&node, i), name, depth + 1) {
			return true
		}
	}
	return false
}

// ownership_prescan_autofree_fresh records, for every function, which string and scalar
// array parameters never escape the call, and which functions always return a fresh string
// or scalar array. Both start optimistic and only shrink, so recursion converges.
fn (mut tc TypeChecker) ownership_prescan_autofree_fresh(items []OwnershipFnScanItem, budget int) {
	if !tc.autofree_mode || items.len == 0 {
		return
	}
	// Tests shrink the budget to check that an unfinished fixpoint stays conservative.
	test_rounds := os.getenv('V3_TEST_AUTOFREE_PRESCAN_ROUNDS')
	max_rounds := if test_rounds.len > 0 { test_rounds.int() } else { budget }
	saved_file := tc.cur_file
	saved_module := tc.cur_module
	defer {
		tc.cur_file = saved_file
		tc.cur_module = saved_module
	}
	mut st := tc.ownership_state()
	for item in items {
		st.autofree_fn_items[item.name] = true
		node := tc.a.nodes[item.idx]
		mut param_idx := 0
		for i in 0 .. node.children_count {
			child := tc.a.child_node(&node, i)
			if child.kind != .param {
				continue
			}
			if child.value.len > 0 && !child.is_mut && child.op != .amp
				&& tc.autofree_tracked_type(tc.parse_type(child.typ)) {
				st.autofree_param_contained[autofree_param_key(item.name, param_idx)] = true
			}
			param_idx++
		}
		if node.typ != 0 && tc.autofree_tracked_type(tc.parse_type(node.typ)) {
			st.autofree_fresh_fns[item.name] = true
		}
	}
	mut converged := false
	for _ in 0 .. max_rounds {
		mut changed := false
		for item in items {
			node := tc.a.nodes[item.idx]
			tc.cur_file = item.file
			tc.cur_module = item.module
			mut param_idx := 0
			for i in 0 .. node.children_count {
				child := tc.a.child_node(&node, i)
				if child.kind != .param {
					continue
				}
				key := autofree_param_key(item.name, param_idx)
				param_idx++
				if !(st.autofree_param_contained[key] or { false }) {
					continue
				}
				if !tc.autofree_body_uses_ok(node, AutofreeUse{
					fn_node:   node
					name:      child.value
					is_string: unalias_type(tc.parse_type(child.typ)) is String
				}) {
					st.autofree_param_contained[key] = false
					changed = true
				}
			}
		}
		if !changed {
			converged = true
			break
		}
	}
	if !converged {
		// The summaries start optimistic, so an unfinished fixpoint can still claim that a
		// parameter is contained when a longer call chain lets it escape. Drop them all.
		for key in st.autofree_param_contained.keys() {
			st.autofree_param_contained[key] = false
		}
	}
	converged = false
	for _ in 0 .. max_rounds {
		mut changed := false
		for item in items {
			if !(st.autofree_fresh_fns[item.name] or { false }) {
				continue
			}
			node := tc.a.nodes[item.idx]
			tc.cur_file = item.file
			tc.cur_module = item.module
			if !tc.autofree_fn_returns_fresh(node) {
				st.autofree_fresh_fns[item.name] = false
				changed = true
			}
		}
		if !changed {
			converged = true
			break
		}
	}
	if !converged {
		for name in st.autofree_fresh_fns.keys() {
			st.autofree_fresh_fns[name] = false
		}
	}
}

// autofree_body_uses_ok walks the statements of a function (skipping its parameters).
fn (mut tc TypeChecker) autofree_body_uses_ok(fn_node flat.Node, u AutofreeUse) bool {
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(&fn_node, i)
		if tc.a.nodes[int(child_id)].kind == .param {
			continue
		}
		if !tc.autofree_uses_ok(child_id, u, 0) {
			return false
		}
	}
	return true
}

// autofree_uses_ok reports whether every use of `name` below `id` only reads the value in
// place. An identifier reached in any context that is not explicitly allowed escapes.
fn (mut tc TypeChecker) autofree_uses_ok(id flat.NodeId, u AutofreeUse, depth int) bool {
	if !tc.valid_node_id(id) {
		return true
	}
	if depth > 256 {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.ident {
			return node.value != u.name
		}
		.fn_literal, .lambda_expr, .spawn_expr, .defer_stmt, .lock_expr, .sql_expr, .asm_stmt,
		.comptime_for, .select_stmt, .prefix, .dump_expr, .goto_stmt {
			return !tc.autofree_subtree_mentions(id, u.name, 0)
		}
		.selector {
			if node.children_count > 0 && tc.autofree_is_ident(tc.a.child(&node, 0), u.name) {
				return node.value in ['len', 'cap']
			}
		}
		.index {
			if node.children_count > 0 && tc.autofree_is_ident(tc.a.child(&node, 0), u.name) {
				if node.value != '' {
					// A range is a view into the same storage.
					return false
				}
				for i in 1 .. node.children_count {
					if !tc.autofree_uses_ok(tc.a.child(&node, i), u, depth + 1) {
						return false
					}
				}
				return true
			}
		}
		.infix {
			if node.op in [.eq, .ne, .lt, .gt, .le, .ge, .plus, .left_shift] {
				for i in 0 .. node.children_count {
					child_id := tc.a.child(&node, i)
					if tc.autofree_is_ident(child_id, u.name) {
						// `a << x` grows `a` in place; `x << a` would store it.
						if node.op == .left_shift && i != 0 {
							return false
						}
						continue
					}
					if !tc.autofree_uses_ok(child_id, u, depth + 1) {
						return false
					}
				}
				return true
			}
		}
		.in_expr, .string_interp, .assert_stmt {
			for i in 0 .. node.children_count {
				child_id := tc.a.child(&node, i)
				if tc.autofree_is_ident(child_id, u.name) {
					continue
				}
				child := tc.a.nodes[int(child_id)]
				if child.kind == .directive && child.children_count > 0
					&& tc.autofree_is_ident(tc.a.child(&child, 0), u.name) {
					continue
				}
				if !tc.autofree_uses_ok(child_id, u, depth + 1) {
					return false
				}
			}
			return true
		}
		.match_stmt {
			// The subject of a match is only compared.
			for i in 0 .. node.children_count {
				child_id := tc.a.child(&node, i)
				if i == 0 && tc.autofree_is_ident(child_id, u.name) {
					continue
				}
				if !tc.autofree_uses_ok(child_id, u, depth + 1) {
					return false
				}
			}
			return true
		}
		.for_in_stmt {
			header := node.value.int()
			for i in 0 .. node.children_count {
				child_id := tc.a.child(&node, i)
				// The loop variables are declarations, and the iterated value is only read.
				if i < header && tc.autofree_is_ident(child_id, u.name) {
					continue
				}
				if !tc.autofree_uses_ok(child_id, u, depth + 1) {
					return false
				}
			}
			return true
		}
		.decl_assign {
			for i in 0 .. node.children_count {
				child_id := tc.a.child(&node, i)
				if i == 0 && node.children_count == 2 && tc.autofree_is_ident(child_id, u.name) {
					continue
				}
				if !tc.autofree_uses_ok(child_id, u, depth + 1) {
					return false
				}
			}
			return true
		}
		.return_stmt {
			if u.allow_return && node.children_count == 1
				&& tc.autofree_is_ident(tc.ownership_unwrap_expr(tc.a.child(&node, 0)), u.name) {
				return true
			}
		}
		.call {
			return tc.autofree_call_uses_ok(id, node, u, depth)
		}
		else {}
	}
	for i in 0 .. node.children_count {
		if !tc.autofree_uses_ok(tc.a.child(&node, i), u, depth + 1) {
			return false
		}
	}
	return true
}

fn (mut tc TypeChecker) autofree_call_uses_ok(id flat.NodeId, node flat.Node, u AutofreeUse, depth int) bool {
	if node.children_count == 0 {
		return true
	}
	fn_id := tc.a.child(&node, 0)
	fn_node := tc.a.nodes[int(fn_id)]
	mut module_call := ''
	if fn_node.kind == .selector && fn_node.children_count > 0 {
		recv_id := tc.a.child(&fn_node, 0)
		if tc.autofree_is_ident(recv_id, u.name) {
			allowed := if u.is_string {
				fn_node.value in autofree_contained_string_methods
			} else {
				fn_node.value in autofree_contained_array_methods
			}
			if !allowed {
				return false
			}
		} else {
			recv := tc.a.nodes[int(recv_id)]
			if recv.kind == .ident {
				if mod_name := tc.resolve_import_alias(recv.value) {
					module_call = '${mod_name}.${fn_node.value}'
				}
			}
			if module_call == '' && !tc.autofree_uses_ok(recv_id, u, depth + 1) {
				return false
			}
		}
	} else if !tc.autofree_uses_ok(fn_id, u, depth + 1) {
		return false
	}
	for i in 1 .. node.children_count {
		arg_id := tc.a.child(&node, i)
		value_id := tc.call_arg_value(arg_id)
		if !tc.autofree_is_ident(value_id, u.name) {
			if !tc.autofree_uses_ok(arg_id, u, depth + 1) {
				return false
			}
			continue
		}
		if tc.a.nodes[int(value_id)].is_mut || tc.a.nodes[int(arg_id)].is_mut {
			return false
		}
		if fn_node.kind == .selector && module_call == '' {
			// A method can keep its argument in the receiver.
			return false
		}
		if !tc.autofree_call_param_contained(id, fn_node, module_call, i - 1, u.fn_node) {
			return false
		}
	}
	return true
}

fn (mut tc TypeChecker) autofree_call_param_contained(call_id flat.NodeId, fn_node flat.Node, module_call string, param_idx int, caller flat.Node) bool {
	st := tc.ownership_state()
	mut candidates := []string{}
	if module_call.len > 0 {
		candidates << module_call
	} else if fn_node.kind == .ident {
		if fn_node.value in st.ownership_fn_value_vars
			|| tc.autofree_name_is_local(caller, fn_node.value) {
			return false
		}
		// The resolved name is canonical (`mod.f`, or bare for main and builtin), so a
		// same-named function in another module never supplies the summary.
		resolved := tc.ownership_call_name(call_id)
		candidates << if resolved.len > 0 {
			resolved
		} else {
			ownership_qualify_name(tc.cur_module, fn_node.value)
		}
	}
	for name in candidates {
		if name !in st.autofree_fn_items {
			continue
		}
		if name in autofree_contained_print_fns {
			return true
		}
		return st.autofree_param_contained[autofree_param_key(name, param_idx)] or { false }
	}
	return false
}

// autofree_fn_returns_fresh reports whether every return of a string or scalar array
// function yields storage that the caller can own outright.
fn (mut tc TypeChecker) autofree_fn_returns_fresh(fn_node flat.Node) bool {
	ret_type := tc.parse_type(fn_node.typ)
	mut returns := []flat.NodeId{}
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(&fn_node, i)
		if tc.a.nodes[int(child_id)].kind == .param {
			continue
		}
		if !tc.autofree_collect_returns(child_id, mut returns, 0) {
			return false
		}
	}
	if returns.len == 0 {
		return false
	}
	for ret_id in returns {
		ret := tc.a.nodes[int(ret_id)]
		if ret.children_count != 1 {
			return false
		}
		if !tc.autofree_returned_expr_is_fresh(fn_node, tc.a.child(&ret, 0), ret_type, 0) {
			return false
		}
	}
	return true
}

fn (tc &TypeChecker) autofree_collect_returns(id flat.NodeId, mut returns []flat.NodeId, depth int) bool {
	if !tc.valid_node_id(id) {
		return true
	}
	if depth > 256 {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.return_stmt {
			returns << id
			return true
		}
		.fn_literal, .lambda_expr {
			return true
		}
		else {}
	}
	for i in 0 .. node.children_count {
		if !tc.autofree_collect_returns(tc.a.child(&node, i), mut returns, depth + 1) {
			return false
		}
	}
	return true
}

// autofree_name_is_local reports a parameter or local of `fn_node` named `name`, such as a
// function value that shadows a function of the same name.
fn (tc &TypeChecker) autofree_name_is_local(fn_node flat.Node, name string) bool {
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(&fn_node, i)
		child := tc.a.nodes[int(child_id)]
		if child.kind == .param {
			if child.value == name {
				return true
			}
			continue
		}
		mut decls := []flat.NodeId{}
		tc.autofree_collect_decls(child_id, name, mut decls, 0)
		if decls.len > 0 {
			return true
		}
	}
	return false
}

// autofree_expr_allocates reports an expression that always evaluates to new storage of
// the tracked type `typ` (a string literal is static, and freeing it does nothing).
fn (mut tc TypeChecker) autofree_expr_allocates(fn_node flat.Node, id flat.NodeId, typ Type, allow_literal bool) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.nodes[int(clean_id)]
	clean := unalias_type(typ)
	match node.kind {
		.string_literal {
			return allow_literal && clean is String
		}
		.string_interp {
			return clean is String
		}
		.infix {
			// An alias can overload `+` with a result that shares an operand.
			return typ is String && node.op == .plus && tc.resolve_type(clean_id) !is Alias
		}
		.array_literal, .array_init {
			return clean is Array
		}
		.call {
			if node.children_count == 0 {
				return false
			}
			callee := tc.a.child_node(&node, 0)
			if callee.kind == .selector && callee.value == 'clone' && callee.children_count > 0 {
				recv := unalias_type(unwrap_pointer(tc.resolve_type(tc.a.child(callee, 0))))
				return (recv is String || recv is Array) && node.children_count == 1
			}
			st := tc.ownership_state()
			mut candidates := []string{}
			if callee.kind == .ident {
				if callee.value in st.ownership_fn_value_vars
					|| tc.autofree_name_is_local(fn_node, callee.value) {
					return false
				}
				resolved := tc.ownership_call_name(clean_id)
				if resolved.len > 0 {
					candidates << resolved
				}
				candidates << ownership_qualify_name(tc.cur_module, callee.value)
				candidates << callee.value
			} else if callee.kind == .selector && callee.children_count > 0 {
				recv := tc.a.child_node(callee, 0)
				if recv.kind == .ident {
					if mod_name := tc.resolve_import_alias(recv.value) {
						candidates << '${mod_name}.${callee.value}'
					}
				}
			}
			for name in candidates {
				if name in st.autofree_fn_items {
					return st.autofree_fresh_fns[name] or { false }
				}
			}
			return false
		}
		else {}
	}
	return false
}

fn (mut tc TypeChecker) autofree_returned_expr_is_fresh(fn_node flat.Node, id flat.NodeId, ret_type Type, depth int) bool {
	if depth > 8 {
		return false
	}
	if tc.autofree_expr_allocates(fn_node, id, ret_type, true) {
		return true
	}
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.nodes[int(clean_id)]
	if node.kind != .ident {
		return false
	}
	name := node.value
	for i in 0 .. fn_node.children_count {
		child := tc.a.child_node(&fn_node, i)
		if child.kind == .param && child.value == name {
			return false
		}
	}
	mut decls := []flat.NodeId{}
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(&fn_node, i)
		if tc.a.nodes[int(child_id)].kind != .param {
			tc.autofree_collect_decls(child_id, name, mut decls, 0)
		}
	}
	if decls.len != 1 {
		return false
	}
	decl := tc.a.nodes[int(decls[0])]
	if !tc.autofree_returned_expr_is_fresh(fn_node, tc.a.child(&decl, 1), ret_type, depth + 1) {
		return false
	}
	return tc.autofree_body_uses_ok(fn_node, AutofreeUse{
		fn_node:      fn_node
		name:         name
		is_string:    unalias_type(ret_type) is String
		allow_return: true
	})
}

fn (tc &TypeChecker) autofree_collect_decls(id flat.NodeId, name string, mut decls []flat.NodeId, depth int) {
	if !tc.valid_node_id(id) || depth > 256 {
		return
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .decl_assign && node.children_count >= 2
		&& tc.autofree_is_ident(tc.a.child(&node, 0), name) {
		if node.children_count == 2 {
			decls << id
		} else {
			// A multi-value declaration never counts as a single fresh declaration.
			decls << id
			decls << id
		}
	}
	for i in 0 .. node.children_count {
		tc.autofree_collect_decls(tc.a.child(&node, i), name, mut decls, depth + 1)
	}
}

// autofree_mark_fresh_local makes `lhs_name := rhs` an owner when it holds fresh storage
// that every later use only reads in place.
fn (mut tc TypeChecker) autofree_mark_fresh_local(lhs_name string, rhs_id flat.NodeId, lhs_type Type, assign_id flat.NodeId) {
	if !tc.autofree_mode || lhs_name.len == 0 || lhs_name == '_' || lhs_name.contains_any('.[') {
		return
	}
	mut st := tc.ownership_state()
	key := '${st.cur_fn}\x01${lhs_name}'
	st.autofree_fresh_locals.delete(key)
	typ := if lhs_type is Unknown || lhs_type is Void { tc.resolve_type(rhs_id) } else { lhs_type }
	if !tc.autofree_tracked_type(typ) || lhs_name in st.moved_vars {
		return
	}
	if tc.fn_context.node_id < 0 || tc.fn_context.node_id >= tc.a.nodes.len {
		return
	}
	fn_node := tc.a.nodes[tc.fn_context.node_id]
	if fn_node.kind != .fn_decl {
		return
	}
	if !tc.autofree_expr_allocates(fn_node, rhs_id, typ, false) {
		return
	}
	if !tc.autofree_body_uses_ok(fn_node, AutofreeUse{
		fn_node:   fn_node
		name:      lhs_name
		is_string: unalias_type(typ) is String
	}) {
		return
	}
	tc.ownership_mark_owned(lhs_name, typ, assign_id)
	st.autofree_fresh_locals[key] = true
}

// autofree_fresh_local_drop_target gives a fresh scalar array local the destructor that
// releases its buffer.
fn (tc &TypeChecker) autofree_fresh_local_drop_target(name string, type_name u32) ?OwnershipDropTarget {
	if !tc.autofree_mode || tc.ownership == unsafe { nil }
		|| '${tc.ownership.cur_fn}\x01${name}' !in tc.ownership.autofree_fresh_locals {
		return none
	}
	if unalias_type(tc.parse_type(type_name)) is Array {
		return OwnershipDropTarget{
			type_name: type_name
		}
	}
	return none
}
