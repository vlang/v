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
	decls       map[string][]int
	decls_ready bool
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
	if scan.stored != old.stored || scan.returned != old.returned {
		state.changed = true
		state.facts[key] = OwnershipGenericArgFact{
			stored:   scan.stored
			returned: scan.returned
		}
	}
	return state.facts[key]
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
		for idx in tc.top_level_idx {
			node := tc.a.node(flat.NodeId(idx))
			if node.kind != .fn_decl { continue }
			for i in 0 .. node.children_count {
				child := tc.a.child_node(node, i)
				if child.kind == .param && tc.type_text_has_generic_placeholder(child.typ) {
					state.decls[node.value.all_after_last('.')] << int(idx)
					break
				}
			}
		}
	}
	return state.decls[name]
}

// ownership_expr_root_name returns the variable that the field or element `id` is a part of.
fn (tc &TypeChecker) ownership_expr_root_name(id flat.NodeId) string {
	mut cur := id
	for tc.valid_node_id(cur) {
		node := tc.a.node(cur)
		if node.kind == .ident { return node.value }
		if node.kind !in [.selector, .index, .paren, .expr_stmt, .cast_expr, .prefix, .as_expr]
			|| node.children_count == 0 {
			return ''
		}
		cur = tc.a.child(node, 0)
	}
	return ''
}

// ownership_param_is_generic_mut_value reports whether `param` is a `mut x T` of a generic
// function. The caller keeps owning the value of such an argument.
pub fn (tc &TypeChecker) ownership_param_is_generic_mut_value(param &flat.Node) bool {
	return param.kind == .param && param.is_mut && param.op != .dot
		&& !flat.source_type_name(param.typ).contains('[')
		&& tc.type_text_has_generic_placeholder(param.typ)
}

// ownership_type_can_be_copied_in_generic reports whether a generic body can copy a struct or a
// sum of the type `typ`.
pub fn (tc &TypeChecker) ownership_type_can_be_copied_in_generic(typ Type) bool {
	clean := unalias_type(typ)
	return (clean is Struct || clean is SumType)
		&& tc.ownership_autofree_value_can_be_copied(flat.empty_node, typ)
}
