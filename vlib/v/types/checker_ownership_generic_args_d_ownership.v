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
	// returned_whole is true if the result may be something other than a read such as `x.field`
	// or `x[0]`, which an instance copies if its caller owns the result.
	returned_whole bool
}

// OwnershipGenericArgScan is the scan of one body for one parameter.
struct OwnershipGenericArgScan {
mut:
	names      map[string]bool // the parameter and the locals that may share its storage
	reads      map[string]bool // the locals of `names` that are only bound to a read of a parameter
	stored     bool
	returned   bool
	whole      bool
	params     []string
	mut_params []string // the `mut x T` parameters, which take a copy (see copy_generic_mut_params)
}

// ownership_generic_arg_is_copied reports whether `arg`, an argument of a generic parameter,
// needs a copy: the callee may store or return it, or a part of it. The body of a generic
// function has no ownership checks, so it stores a `T` without a copy. Any other callee copies
// what it keeps. The instance also copies a part that it returns, if the caller owns the result.
fn (tc &TypeChecker) ownership_generic_arg_is_copied(arg OwnershipCheckedArg, mut state OwnershipGenericArgState) bool {
	key := ownership_generic_arg_key(arg.decl, arg.param)
	if !state.done[key] {
		for {
			state.changed = false
			state.visited = map[u64]bool{}
			tc.ownership_generic_arg_fact(arg.decl, arg.param, mut state)
			if !state.changed { break }
		}
		for visited, _ in state.visited {
			state.done[visited] = true
		}
	}
	fact := state.facts[key]
	if fact.stored || !fact.returned { return fact.stored }
	// A pop with a fallback copies only the selected return. A caller-side copy
	// would leak whenever the function returns the removed element instead.
	if tc.ownership_generic_returns_removed_value(tc.a.nodes[arg.decl]) { return false }
	if fact.returned_whole { return true }
	result := tc.cached_expr_type(flat.NodeId(arg.call)) or { return true }
	return !tc.ownership_generic_result_is_copied(result)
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
	mut params := []string{}
	mut mut_params := []string{}
	mut current := 0
	for i in 0 .. fn_node.children_count {
		child := tc.a.child_node(fn_node, i)
		if child.kind != .param { continue }
		params << child.value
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
		whole:      old.returned_whole
		params:     params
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
		scan.whole = false
	}
	if scan.stored != old.stored || scan.returned != old.returned
		|| scan.whole != old.returned_whole {
		state.changed = true
		state.facts[key] = OwnershipGenericArgFact{
			stored:         scan.stored
			returned:       scan.returned
			returned_whole: scan.whole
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
					scan.reads[local.value] = tc.ownership_generic_reads_parameter(tc.a.child(node, i), scan)
						&& (local.value !in scan.names || scan.reads[local.value])
					scan.names[local.value] = true
					if scan.reads[local.value] && !tc.generated_projection_index_needs_clone(tc.a.child(node, i)) {
						scan.params << local.value
					}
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
						if variable.kind == .ident {
							scan.names[variable.value] = true
							scan.reads[variable.value] = false
						}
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
				if node.children_count != 1
					|| tc.ownership_generic_returns_whole(tc.a.child(node, i), mut scan, mut state) {
					scan.whole = true
				}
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

// ownership_generic_returns_whole reports whether the returned value `id` may share storage with
// the scanned parameter, except by a read that the instance copies. It follows the same branches
// as collect_result_values.
fn (tc &TypeChecker) ownership_generic_returns_whole(id flat.NodeId, mut scan OwnershipGenericArgScan, mut state OwnershipGenericArgState) bool {
	value_id := tc.ownership_generic_read_source(id)
	if !tc.valid_node_id(value_id) { return true }
	node := tc.a.node(value_id)
	first := match node.kind {
		.if_expr, .match_stmt { 1 }
		.block, .match_branch, .expr_stmt { int(node.children_count) - 1 }
		else { -1 }
	}
	if first < 0 {
		return tc.ownership_generic_arg_scan(id, mut scan, mut state)
			&& !(node.kind == .ident && scan.reads[node.value])
			&& !tc.ownership_generic_reads_parameter(id, scan)
	}
	for i in first .. node.children_count {
		if tc.ownership_generic_returns_whole(tc.a.child(node, i), mut scan, mut state) {
			return true
		}
	}
	return false
}

// ownership_generic_reads_parameter reports a field or an element read of a parameter, such as
// `x.names[0]` or `x[0]!`.
fn (tc &TypeChecker) ownership_generic_reads_parameter(id flat.NodeId, scan OwnershipGenericArgScan) bool {
	mut cur := tc.ownership_generic_read_source(id)
	mut reads := false
	for tc.valid_node_id(cur) {
		node := tc.a.node(cur)
		if node.kind == .ident { return reads && node.value in scan.params }
		is_read := node.kind == .selector || (node.kind == .index && node.value != 'range')
		if (!is_read && node.kind != .paren) || node.children_count == 0 { return false }
		reads = reads || is_read
		cur = tc.a.child(node, 0)
	}
	return false
}

fn (tc &TypeChecker) ownership_generic_read_source(id flat.NodeId) flat.NodeId {
	mut cur := id
	mut handled := false
	for tc.valid_node_id(cur) {
		node := tc.a.node(cur)
		if node.children_count == 0 || (node.kind != .paren && (handled || node.kind != .or_expr)) {
			break
		}
		handled = handled || node.kind == .or_expr
		cur = tc.a.child(node, 0)
	}
	return cur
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

// ownership_type_can_be_copied_in_generic reports whether a generic body can copy a struct or a
// sum of the type `typ`.
pub fn (tc &TypeChecker) ownership_type_can_be_copied_in_generic(typ Type) bool {
	clean := unalias_type(typ)
	return (clean is Struct || clean is SumType)
		&& tc.ownership_autofree_value_can_be_copied(flat.empty_node, typ)
}

// OwnershipGenericReturnScan holds the returned values of a generic function and what it stores
// in its locals.
struct OwnershipGenericReturnScan {
mut:
	params         []string
	mutable_params []string
	fallbacks      []string
	returned       []flat.NodeId
	stores         []flat.NodeId
	others         map[string]bool // the names that also get another value, such as a loop variable
	changed        map[string]bool // the names whose value a call or an assignment can change
}

// ownership_generic_returns_removed_value reports whether a returned local can outlive its
// source after a mutation. Every other successful return must also be a read the instance
// can copy, so the caller can release the result regardless of which branch ran.
pub fn (tc &TypeChecker) ownership_generic_returns_removed_value(fn_node flat.Node) bool {
	if !tc.type_text_has_generic_placeholder(fn_node.typ) { return false }
	mut scan := tc.ownership_generic_scan_body(fn_node)
	mut reads := OwnershipGenericArgScan{
		params: scan.params
	}
	if scan.returned.len == 0 || scan.mutable_params.len == 0 { return false }
	mut removed := map[string]bool{}
	mut locals := map[string]bool{}
	for id in scan.stores {
		node := tc.a.node(id)
		local := tc.a.child_node(node, 0)
		value_id := tc.a.child(node, 1)
		if local.kind != .ident { continue }
		if !tc.ownership_generic_reads_parameter(value_id, reads) {
			scan.others[local.value] = true
			continue
		}
		locals[local.value] = true
		source := tc.ownership_generic_read_source(value_id)
		if tc.ownership_generic_storage_root(source) in scan.mutable_params {
			removed[local.value] = true
		}
		if node.kind == .decl_assign
			&& !tc.generated_projection_index_needs_clone(source) {
			reads.params << local.value
			if removed[local.value] { scan.mutable_params << local.value }
		}
	}
	mut found := false
	for id in scan.returned {
		node := tc.a.node(id)
		if node.kind == .none_expr || tc.ownership_call_is_builtin_error_ctor(id, tc.cur_module) {
			continue
		}
		if tc.ownership_generic_reads_parameter(id, reads) { continue }
		if node.kind == .ident && node.value in scan.fallbacks { continue }
		if node.kind != .ident || !locals[node.value] || scan.others[node.value] { return false }
		found = found || removed[node.value]
	}
	return found
}

fn (tc &TypeChecker) ownership_generic_scan_body(fn_node flat.Node) OwnershipGenericReturnScan {
	mut scan := OwnershipGenericReturnScan{}
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(&fn_node, i)
		child := tc.a.node(child_id)
		if child.kind != .param {
			tc.ownership_generic_scan_returns(child_id, mut scan)
		} else {
			scan.params << child.value
			if child.is_mut {
				scan.mutable_params << child.value
			} else if child.typ == fn_node.typ && child.op != .amp {
				scan.fallbacks << child.value
			}
		}
	}
	scan.mutable_params = scan.mutable_params.filter(scan.changed[it])
	return scan
}

fn (tc &TypeChecker) ownership_generic_scan_returns(id flat.NodeId, mut scan OwnershipGenericReturnScan) {
	if !tc.valid_node_id(id) { return }
	node := tc.a.node(id)
	match node.kind {
		.fn_literal, .lambda_expr {
			return
		}
		.return_stmt {
			for i in 0 .. node.children_count {
				value_id := tc.ownership_generic_read_source(tc.a.child(node, i))
				scan.returned << if node.children_count == 1 { value_id } else { id }
			}
		}
		.call {
			callee := tc.a.child_node(node, 0)
			if callee.kind == .selector && callee.children_count > 0 {
				scan.changed[tc.ownership_generic_storage_root(tc.a.child(callee, 0))] = true
			}
			for i in 1 .. node.children_count {
				scan.changed[tc.ownership_generic_storage_root(tc.a.child(node, i))] = true
			}
		}
		.selector_assign, .index_assign {
			scan.changed[tc.ownership_generic_storage_root(tc.a.child(node, 0))] = true
		}
		.decl_assign, .assign {
			if node.kind == .assign {
				for i in 0 .. node.children_count {
					scan.changed[tc.ownership_generic_storage_root(tc.a.child(node, i))] = true
				}
			}
			if node.children_count == 2 && (node.kind == .decl_assign || node.op == .assign) {
				scan.stores << id
			} else {
				for i in 0 .. node.children_count {
					child := tc.a.child_node(node, i)
					if child.kind == .ident { scan.others[child.value] = true }
				}
			}
		}
		.for_in_stmt {
			for i in 0 .. 2 {
				variable := tc.a.child_node(node, i)
				if variable.kind == .ident { scan.others[variable.value] = true }
			}
		}
		else {}
	}
	for i in 0 .. node.children_count {
		tc.ownership_generic_scan_returns(tc.a.child(node, i), mut scan)
	}
}

// ownership_generic_storage_root returns the name `x` of `x`, `mut x`, `x.items` or `x[0]`.
fn (tc &TypeChecker) ownership_generic_storage_root(id flat.NodeId) string {
	mut cur := id
	for tc.valid_node_id(cur) {
		node := tc.a.node(cur)
		if node.kind == .ident { return node.value }
		if node.kind !in [.selector, .index, .paren, .prefix] || node.children_count == 0 {
			break
		}
		cur = tc.a.child(node, 0)
	}
	return ''
}
