module types

import v.flat

// Builtin methods that store an argument in their array or channel.
const ownership_storing_builtin_methods = ['insert', 'prepend', 'push_many', 'try_insert', 'try_push']

// Methods whose result has none of the storage of the receiver.
const ownership_copying_methods = ['bytes', 'clone', 'keys', 'str']

// OwnershipGenericArgState holds what the source bodies of generic functions do with their
// by-value parameters. The facts of recursive functions grow until a round adds none.
struct OwnershipGenericArgState {
mut:
	facts map[u64]OwnershipGenericArgFact
	// done has the parameters whose facts are final.
	done    map[u64]bool
	visited map[u64]bool
	changed bool
	// decls maps the last part of the name of each generic function to its declarations. A call
	// in a generic body can lack a resolved callee.
	decls map[string][]int
	// copying_methods has the last part of the name of each method that no generic, builtin or
	// `@[manualfree]` function has too, and that never returns a reference.
	copying_methods map[string]bool
	decls_ready     bool
}

struct OwnershipGenericArgFact {
	stored   bool // the callee may keep the argument, or a part of it, after the call
	returned bool // the result may be the argument, or a part of it
}

// OwnershipGenericArgScan is the scan of one body for one parameter.
struct OwnershipGenericArgScan {
mut:
	names      map[string]bool // the parameter and the locals that may share its storage
	stored     bool
	returned   bool
	mut_params []string // the `mut x T` parameters, which take a copy (see copy_generic_mut_params)
}

// ownership_generic_arg_is_copied reports whether an argument of the generic parameter
// `param` of `decl` needs a copy: the callee may store or return it, or a part of it. The body
// of a generic function has no ownership checks, so it stores a `T` without a copy. Any other
// callee copies what it keeps.
fn (tc &TypeChecker) ownership_generic_arg_is_copied(decl int, param int, mut state OwnershipGenericArgState) bool {
	key := ownership_generic_arg_key(decl, param)
	if !state.done[key] {
		for {
			state.changed = false
			state.visited = map[u64]bool{}
			tc.ownership_generic_arg_fact(decl, param, mut state)
			if !state.changed { break }
		}
		for visited, _ in state.visited {
			state.done[visited] = true
		}
	}
	fact := state.facts[key]
	return fact.stored || fact.returned
}

fn ownership_generic_arg_key(decl int, param int) u64 {
	return (u64(decl) << 32) | u64(u32(param))
}

fn (tc &TypeChecker) ownership_generic_arg_fact(decl int, param int, mut state OwnershipGenericArgState) OwnershipGenericArgFact {
	key := ownership_generic_arg_key(decl, param)
	if state.done[key] || state.visited[key] { return state.facts[key] }
	state.visited[key] = true
	fn_node := tc.a.node(flat.NodeId(decl))
	mut name := ''
	mut mut_params := []string{}
	mut current := 0
	for i in 0 .. fn_node.children_count {
		child := tc.a.child_node(fn_node, i)
		if child.kind != .param { continue }
		if tc.ownership_param_is_generic_mut_value(child) { mut_params << child.value }
		if current == param { name = child.value }
		current++
	}
	old := state.facts[key]
	mut scan := OwnershipGenericArgScan{
		names:      {
			name: true
		}
		stored:     old.stored || name == ''
		returned:   old.returned
		mut_params: mut_params
	}
	for i in 0 .. fn_node.children_count {
		child := tc.a.child(fn_node, i)
		if tc.a.node(child).kind != .param {
			tc.ownership_generic_arg_scan(child, mut scan, mut state)
		}
	}
	if tc.ownership_generic_result_shares_nothing(tc.parse_type(fn_node.typ)) {
		scan.returned = false
	}
	if scan.stored != old.stored || scan.returned != old.returned {
		state.changed = true
		state.facts[key] = OwnershipGenericArgFact{
			stored:   scan.stored
			returned: scan.returned
		}
	}
	return state.facts[key]
}

// ownership_generic_result_shares_nothing reports a declared result type without storage, such as
// `int` or `!bool`: a function that returns `value.n` as an `int` returns no part of `value`.
fn (tc &TypeChecker) ownership_generic_result_shares_nothing(typ Type) bool {
	clean := unalias_type(typ)
	if clean is ResultType { return tc.ownership_generic_result_shares_nothing(clean.base_type) }
	if clean is OptionType { return tc.ownership_generic_result_shares_nothing(clean.base_type) }
	return clean is Primitive || clean is Void || clean is Enum || clean is Rune || clean is Char
}

// ownership_generic_arg_scan reports whether the value of `id` may share storage with the
// scanned parameter, and records in `scan` each place below `id` that stores or returns such a
// value.
fn (tc &TypeChecker) ownership_generic_arg_scan(id flat.NodeId, mut scan OwnershipGenericArgScan, mut state OwnershipGenericArgState) bool {
	if !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	match node.kind {
		.ident {
			return scan.names[node.value]
		}
		.fn_literal, .lambda_expr, .spawn_expr, .sql_expr, .asm_stmt {
			for name, _ in scan.names {
				if tc.ownership_expr_mentions_name(id, name) { scan.stored = true }
			}
			return false
		}
		.call {
			return tc.ownership_generic_arg_scan_call(id, mut scan, mut state)
		}
		.decl_assign {
			for i in 0 .. node.children_count {
				if i % 2 == 0 && node.children_count > 1 && node.children_count % 2 == 0 {
					continue
				}
				if !tc.ownership_generic_arg_scan(tc.a.child(node, i), mut scan, mut state) {
					continue
				}
				local := tc.a.child_node(node, 0)
				if node.children_count == 2 && node.value != 'static' && local.kind == .ident {
					scan.names[local.value] = true
				} else {
					scan.stored = true
				}
			}
			return false
		}
		.for_in_stmt {
			for i in 2 .. node.children_count {
				if tc.ownership_generic_arg_scan(tc.a.child(node, i), mut scan, mut state) && i == 2 {
					for j in 0 .. 2 {
						variable := tc.a.child_node(node, j)
						if variable.kind == .ident { scan.names[variable.value] = true }
					}
				}
			}
			return false
		}
		else {}
	}
	mut shares := false
	last := int(node.children_count) - 1
	for i in 0 .. node.children_count {
		if !tc.ownership_generic_arg_scan(tc.a.child(node, i), mut scan, mut state) { continue }
		match node.kind {
			.return_stmt {
				scan.returned = true
			}
			.field_init, .array_literal, .array_init, .map_init, .struct_init, .assoc {
				scan.stored = true
			}
			.assign, .selector_assign, .index_assign {
				if i % 2 == 1 {
					target := tc.a.child_node(node, i - 1)
					value := tc.a.node(tc.ownership_unwrap_expr(tc.a.child(node, i)))
					if target.kind != .ident || target.value !in scan.mut_params
						|| value.kind !in [.ident, .selector, .index] {
						scan.stored = true
					}
				}
			}
			.infix {
				if node.op in [.left_shift, .arrow] {
					if i == 1 { scan.stored = true }
				} else if node.op !in [.eq, .ne, .lt, .gt, .le, .ge, .logical_and, .logical_or] {
					shares = true
				}
			}
			.selector {
				shares = shares || (i == 0 && node.value != 'len')
			}
			.index {
				shares = shares || i == 0
			}
			.if_expr, .match_stmt {
				shares = shares || i > 0
			}
			.block, .match_branch {
				shares = shares || i == last
			}
			.cast_expr {
				// A number cast from the argument shares nothing with it.
				target := unalias_type(tc.parse_type(node.source_value_id()))
				shares = target !is Primitive && target !is Rune && target !is Char
			}
			.string_interp, .in_expr, .is_expr, .typeof_expr, .sizeof_expr {}
			else {
				shares = true
			}
		}
	}
	return shares
}

fn (tc &TypeChecker) ownership_generic_arg_scan_call(id flat.NodeId, mut scan OwnershipGenericArgScan, mut state OwnershipGenericArgState) bool {
	node := tc.a.node(id)
	mut callee := tc.a.child_node(node, 0)
	// `f[T](x)` has an index as its callee.
	for callee.kind == .index && callee.children_count > 0 {
		callee = tc.a.child_node(callee, 0)
	}
	mut receiver := false
	if callee.kind == .selector && callee.children_count > 0 {
		receiver = tc.ownership_generic_arg_scan(tc.a.child(callee, 0), mut scan, mut state)
	}
	mut args := []int{}
	for i in 1 .. node.children_count {
		if tc.ownership_generic_arg_scan(tc.a.child(node, i), mut scan, mut state) { args << i }
	}
	resolved := tc.resolved_call_name(id) or { '' }
	if resolved == '' && callee.value in ownership_copying_methods { receiver = false }
	if !receiver && args.len == 0 { return false }
	if callee.kind == .selector && args.len > 0
		&& callee.value in ownership_storing_builtin_methods {
		scan.stored = true
	}
	mut decls := []int{}
	if checker_is_raw_collection_method_name(resolved, 'array.') {
		// A builtin method such as `x.first()` can return an element of the receiver.
	} else if decl := tc.visible_mutation_fn_decl(resolved, '') {
		decls << decl.idx
	} else {
		decls = tc.ownership_generic_decls_named(callee.value.all_after_last('.'), mut state)
	}
	mut shares := false
	for decl in decls {
		fn_node := tc.a.node(flat.NodeId(decl))
		is_method := fn_node.children_count > 0 && tc.a.child_node(fn_node, 0).kind == .param
			&& tc.a.child_node(fn_node, 0).op == .dot
		if receiver && is_method && tc.ownership_checked_param_is_generic(decl, 0) {
			fact := tc.ownership_generic_arg_fact(decl, 0, mut state)
			scan.stored = scan.stored || fact.stored
			shares = shares || fact.returned
		}
		for i in args {
			param := if is_method { i } else { i - 1 }
			checked := tc.ownership_generic_arg_param(decl, param) or { continue }
			fact := tc.ownership_generic_arg_fact(decl, checked, mut state)
			scan.stored = scan.stored || fact.stored
			shares = shares || fact.returned
		}
	}
	if decls.len > 0 { return shares }
	// The method of a `T`, as in `value.name()`. A method that is not generic returns a copy of
	// what it reads from its receiver.
	if resolved == '' && callee.kind == .selector && state.copying_methods[callee.value] {
		return false
	}
	// A cast such as `T(x)`, or a builtin method.
	return true
}

// ownership_generic_arg_param returns the index of the generic parameter of `decl` that gets
// the argument `param_idx`, which can be one of the values of a variadic parameter.
fn (tc &TypeChecker) ownership_generic_arg_param(decl int, param_idx int) ?int {
	fn_node := tc.a.node(flat.NodeId(decl))
	mut current := -1
	mut is_generic := false
	for i in 0 .. fn_node.children_count {
		child := tc.a.child_node(fn_node, i)
		if child.kind != .param { continue }
		current++
		is_generic = tc.type_text_has_generic_placeholder(child.typ)
		if current == param_idx { break }
	}
	return if is_generic { current } else { none }
}

fn (tc &TypeChecker) ownership_generic_decls_named(name string, mut state OwnershipGenericArgState) []int {
	if !state.decls_ready {
		state.decls_ready = true
		mut others := map[string]bool{}
		for idx in tc.top_level_idx {
			node := tc.a.node(flat.NodeId(idx))
			if node.kind != .fn_decl { continue }
			short := node.value.all_after_last('.')
			mut is_generic := false
			for i in 0 .. node.children_count {
				child := tc.a.child_node(node, i)
				if child.kind == .param && tc.type_text_has_generic_placeholder(child.typ) {
					state.decls[short] << int(idx)
					is_generic = true
					break
				}
			}
			if is_generic || !tc.ownership_method_returns_a_copy(flat.NodeId(idx), node) {
				others[short] = true
			} else {
				state.copying_methods[short] = true
			}
		}
		for short, _ in others {
			state.copying_methods.delete(short)
		}
	}
	return state.decls[name]
}

fn (tc &TypeChecker) ownership_method_returns_a_copy(decl flat.NodeId, node &flat.Node) bool {
	if !node.value.contains('.') || node.skip_ownership_drops()
		|| tc.declaration_has_attribute(decl, 'manualfree') {
		return false
	}
	module_name := tc.ownership_node_module(*node, '')
	if module_name == 'builtin' || tc.ownership_fn_declared_in_builtin(node.value) { return false }
	if node.typ == 0 { return true }
	typ := tc.fn_ret_types[checker_qualified_fn_name(module_name, node.value)] or { return false }
	if type_contains_unknown(typ) || tc.type_text_has_generic_placeholder(typ.source_type_id()) {
		return false
	}
	// `fn (v &Value) view() View` can return a reference to `v`.
	receiver := tc.a.child_node(node, 0)
	mut visited := map[u32]bool{}
	return (!receiver.is_mut && receiver.op != .amp
		&& !flat.source_type_name(receiver.typ).starts_with('&'))
		|| !tc.type_contains_pointer(typ, mut visited)
}

// ownership_param_is_generic_mut_value reports whether `param` is a `mut x T` of a generic
// function. The caller keeps owning the value of such an argument.
pub fn (tc &TypeChecker) ownership_param_is_generic_mut_value(param &flat.Node) bool {
	return param.kind == .param && param.is_mut && param.op != .dot
		&& !flat.source_type_name(param.typ).contains('[')
		&& tc.type_text_has_generic_placeholder(param.typ)
}

// ownership_generic_body_copies_param reports whether the body of a generic function copies its
// by-value parameter `param` wherever it stores it (see ownership_generic_param_copies). `typ` is
// the type of the parameter in an instance of the function. The caller copies a struct or a sum
// type instead when it is the argument of a `T` (see ownership_generic_arg_is_copied).
pub fn (tc &TypeChecker) ownership_generic_body_copies_param(param &flat.Node, typ Type) bool {
	if !tc.autofree_mode || param.kind != .param || param.is_mut || param.op == .amp
		|| param.value == '' || flat.source_type_name(param.typ).starts_with('...') {
		return false
	}
	return match unalias_type(typ) {
		Array, Map { true }
		Struct, SumType { !tc.type_text_has_generic_placeholder(param.typ) }
		else { false }
	} && tc.ownership_autofree_value_can_be_copied(flat.empty_node, typ)
}

// ownership_generic_param_copies returns each read of a parameter in `names` by which the body of
// the generic function `decl` stores it in another value that the caller can get. `return items`
// is not one of them, because the caller knows that it gets its argument back.
pub fn (tc &TypeChecker) ownership_generic_param_copies(decl flat.NodeId, names map[string]bool) map[int]bool {
	fn_node := tc.a.node(decl)
	mut locals := map[string]bool{}
	for child in tc.a.children_of(fn_node) {
		tc.ownership_generic_stored_locals(child, false, mut locals)
	}
	mut copies := map[int]bool{}
	for child in tc.a.children_of(fn_node) {
		tc.ownership_generic_stored_reads(child, names, locals, false, false, mut copies)
	}
	return copies
}

// ownership_generic_child_is_stored reports whether child `i` of `node` becomes a part of the value
// of `node`, or of a target that `node` assigns. `stored` tells whether the value of `node` is
// stored itself.
fn ownership_generic_child_is_stored(node &flat.Node, i int, stored bool) bool {
	return match node.kind {
		.return_stmt { true }
		.infix { i == 1 && node.op == .left_shift }
		.assign, .selector_assign, .index_assign, .decl_assign { i % 2 == 1 }
		.if_expr, .match_stmt { stored && i > 0 }
		// The last statement is the value of a branch.
		.block, .match_branch { stored && i == node.children_count - 1 }
		.paren, .cast_expr, .expr_stmt, .or_expr, .comptime_if, .field_init, .array_literal,
		.map_init, .struct_init {
			stored
		}
		else { false }
	}
}

// ownership_generic_stored_locals adds each variable below `id` that is returned or stored to
// `locals`.
fn (tc &TypeChecker) ownership_generic_stored_locals(id flat.NodeId, stored bool, mut locals map[string]bool) {
	if !tc.valid_node_id(id) { return }
	node := tc.a.node(id)
	if node.kind == .ident && stored { locals[node.value] = true }
	for i, child in tc.a.children_of(node) {
		tc.ownership_generic_stored_locals(child, ownership_generic_child_is_stored(node, i, stored), mut
			locals)
	}
}

// ownership_generic_stored_reads adds each read of a parameter in `names` that becomes a part of
// another value to `copies`: an element or a field of a stored value (`in_value`), or the new
// value of an element or a field. A value in a local variable is only stored if the variable is in
// `locals`.
fn (tc &TypeChecker) ownership_generic_stored_reads(id flat.NodeId, names map[string]bool, locals map[string]bool, stored bool, in_value bool, mut copies map[int]bool) {
	if !tc.valid_node_id(id) { return }
	node := tc.a.node(id)
	if node.kind == .fn_literal {
		// A captured parameter has the same name in the body of a closure.
		mut inner := names.clone()
		for child in tc.a.children_of(node) {
			if tc.a.node(child).kind == .param { inner.delete(tc.a.node(child).value) }
		}
		for child in tc.a.children_of(node) {
			// The closure frees the values that it captures.
			is_capture := tc.a.node(child).kind == .ident && !tc.a.node(child).is_mut
			tc.ownership_generic_stored_reads(child, inner, locals, is_capture, is_capture, mut copies)
		}
		return
	}
	if node.kind == .ident {
		if stored && in_value && names[node.value] { copies[int(id)] = true }
		return
	}
	for i, child in tc.a.children_of(node) {
		mut child_stored := ownership_generic_child_is_stored(node, i, stored)
		mut child_in_value := in_value && child_stored
		if node.kind == .struct_init && child_stored
			&& tc.ownership_generic_field_is_borrowed(id, tc.a.child_node(node, i).value) {
			continue
		}
		match node.kind {
			.field_init, .array_literal, .map_init, .struct_init, .infix {
				child_in_value = child_stored
			}
			.assign, .selector_assign, .index_assign, .decl_assign {
				if child_stored {
					target := tc.a.child_node(node, i - 1)
					child_stored = target.kind != .ident || locals[target.value]
					child_in_value = target.kind != .ident && node.op == .assign
				}
			}
			else {}
		}
		tc.ownership_generic_stored_reads(child, names, locals, child_stored, child_in_value, mut
			copies)
	}
}

// ownership_type_can_be_copied_in_generic reports whether a generic body can copy a struct or a
// sum of the type `typ`.
pub fn (tc &TypeChecker) ownership_type_can_be_copied_in_generic(typ Type) bool {
	clean := unalias_type(typ)
	return (clean is Struct || clean is SumType)
		&& tc.ownership_autofree_value_can_be_copied(flat.empty_node, typ)
}

// ownership_generic_field_is_borrowed reports whether the type of the literal `init` has its own
// `free()`, which does not use the field `name`. Such a field refers to a value that something else
// owns, as in `arrays.ReverseIterator`, whose `next()` gives references to the elements of the
// caller. A copy of the value would break that, and nothing would free it.
fn (tc &TypeChecker) ownership_generic_field_is_borrowed(init flat.NodeId, name string) bool {
	if name == '' { return false }
	typ := unalias_type(tc.resolve_type(init))
	if typ !is Struct { return false }
	type_name := flat.source_type_name(typ.source_type_id()).all_before('[')
	mut module_name := ''
	mut found := false
	for idx in tc.top_level_idx {
		node := tc.a.nodes[idx]
		if node.kind == .module_decl { module_name = node.value }
		if node.kind != .fn_decl || node.children_count == 0 || !node.value.ends_with('.free') {
			continue
		}
		receiver := node.value.all_before_last('.').all_before('[')
		if receiver != type_name
			&& '${tc.ownership_node_module(node, module_name)}.${receiver}' != type_name {
			continue
		}
		if tc.ownership_reads_field(flat.NodeId(idx), name) { return false }
		found = true
	}
	return found
}

fn (tc &TypeChecker) ownership_reads_field(id flat.NodeId, name string) bool {
	if !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	return (node.kind == .selector && node.value == name)
		|| tc.a.children_of(node).any(tc.ownership_reads_field(it, name))
}
