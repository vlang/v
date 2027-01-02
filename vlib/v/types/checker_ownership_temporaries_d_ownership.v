module types

import os
import v.flat

// Builtin string methods that return a new string, also when they do not change it.
const ownership_copying_string_methods = [
	'string.after',
	'string.after_char',
	'string.all_after',
	'string.all_after_first',
	'string.all_after_last',
	'string.all_before',
	'string.all_before_last',
	'string.before',
	'string.capitalize',
	'string.expand_tabs',
	'string.find_between',
	'string.hex',
	'string.limit',
	'string.normalize_tabs',
	'string.replace',
	'string.replace_char',
	'string.replace_each',
	'string.replace_once',
	'string.reverse',
	'string.strip_margin',
	'string.strip_margin_custom',
	'string.substr',
	'string.substr_ni',
	'string.title',
	'string.trim',
	'string.trim_indent',
	'string.trim_left',
	'string.trim_right',
	'string.trim_space',
	'string.trim_space_left',
	'string.trim_space_right',
	'string.trim_string_left',
	'string.trim_string_right',
	'string.uncapitalize',
	'string.wrap',
]

// Builtin string methods that only read the receiver. The result is a scalar or a new
// array of copies. `substr_unsafe` and `runes_iterator` are not in these lists, because
// their results point into the receiver.
const ownership_reading_string_methods = [
	'string.bytes',
	'string.compare',
	'string.contains',
	'string.contains_any',
	'string.contains_any_substr',
	'string.contains_only',
	'string.contains_u8',
	'string.count',
	'string.ends_with',
	'string.f32',
	'string.f64',
	'string.fields',
	'string.hash',
	'string.i16',
	'string.i64',
	'string.i8',
	'string.index_after_',
	'string.index_any',
	'string.index_u8',
	'string.int',
	'string.is_blank',
	'string.is_capital',
	'string.is_lower',
	'string.is_title',
	'string.is_upper',
	'string.last_index_u8',
	'string.len_utf8',
	'string.rsplit',
	'string.rsplit_any',
	'string.rsplit_nth',
	'string.runes',
	'string.split',
	'string.split_any',
	'string.split_by_space',
	'string.split_into_lines',
	'string.split_n',
	'string.split_nth',
	'string.starts_with',
	'string.starts_with_capital',
	'string.u16',
	'string.u32',
	'string.u64',
	'string.u8',
]

struct OwnershipTemporarySummary {
mut:
	result_type        u32
	independent_result bool
	fresh_array_buffer bool
	// copies_result: see ownership_returns_copy_values
	copies_result bool
	// copies_loop_value: copies_result, and a return gives the value of a `for in` loop, or
	// a new array of such values
	copies_loop_value bool
	parameters        []OwnershipParameterProof
}

// OwnershipBorrowWalk is the position of a parameter borrow proof: how many calls and
// nested expressions it followed, and the state that all parts of the proof share.
struct OwnershipBorrowWalk {
	depth int
	state &OwnershipBorrowState = unsafe { nil }
	// reference is true when the checked name is a `&T`, so that a copy of the name copies
	// only the pointer.
	reference bool
}

// deeper returns the position one call or nested expression further.
fn (walk OwnershipBorrowWalk) deeper() OwnershipBorrowWalk {
	return OwnershipBorrowWalk{
		...walk
		depth: walk.depth + 1
	}
}

// OwnershipBorrowState holds the parameters that one top-level borrow proof visited. A
// parameter counts as borrowed while its own check runs, so that recursion does not refute
// the proof, and each function body is checked once per round. Such an assumption can only
// make a result too optimistic: `false` is final, and `true` needs a new round when
// an assumption that the proof used turned out to be wrong.
@[heap]
struct OwnershipBorrowState {
mut:
	entries []OwnershipBorrowEntry
	// last_entry maps a declaration to its last entry, which links to the previous one.
	last_entry map[int]int
	round      int
	// retry is true when this round used an assumption that was refuted later.
	retry bool
}

struct OwnershipBorrowEntry {
	index    int
	type_id  u32
	previous int = -1
mut:
	round   int  // the last round that checked this parameter
	assumed bool // that round used `borrowed` as the result without another check
	refuted bool
}

// find returns the entry of a parameter, or -1.
fn (state &OwnershipBorrowState) find(decl int, index int, type_id u32) int {
	mut i := state.last_entry[decl] or { return -1 }
	for i >= 0 {
		entry := state.entries[i]
		if entry.index == index && entry.type_id == type_id { return i }
		i = entry.previous
	}
	return -1
}

// known returns the result for a parameter that this proof already visited.
fn (mut state OwnershipBorrowState) known(decl int, index int, type_id u32) ?bool {
	i := state.find(decl, index, type_id)
	if i < 0 { return none }
	if state.entries[i].refuted { return false }
	if state.entries[i].round != state.round { return none }
	state.entries[i].assumed = true
	return true
}

// begin records that the check of a parameter starts, and returns its entry.
fn (mut state OwnershipBorrowState) begin(decl int, index int, type_id u32) int {
	mut i := state.find(decl, index, type_id)
	if i < 0 {
		i = state.entries.len
		state.entries << OwnershipBorrowEntry{
			index:    index
			type_id:  type_id
			previous: state.last_entry[decl] or { -1 }
		}
		state.last_entry[decl] = i
	}
	state.entries[i].round = state.round
	state.entries[i].assumed = false
	return i
}

// refute records that a parameter escapes.
fn (mut state OwnershipBorrowState) refute(entry int) {
	state.entries[entry].refuted = true
	if state.entries[entry].assumed { state.retry = true }
}

struct OwnershipParameterProof {
	type_id  u32
	borrowed bool
	// buffer_borrowed is true when the callee keeps no part of an array argument's
	// buffer, even if it keeps storage that the elements refer to (see
	// ownership_parameter_borrows_array_buffer). For a struct or sum type, the callee
	// keeps only copies, which can share the pointers in the argument (see
	// ownership_call_borrows_literal_fields).
	buffer_borrowed bool
}

// OwnershipCheckedArg names the generic or variadic parameter that an argument is passed to.
struct OwnershipCheckedArg {
	decl  int
	param int
	// struct_type is the parameter type when the string is a named argument, a field of it.
	struct_type u32
	// is_aggregate is true for a struct or sum type argument of a generic parameter.
	is_aggregate bool
}

// ownership_prepare_temporaries records source-level proofs before lowering rewrites calls
// and returns. A fresh array buffer need not own its elements. A recursive drop needs both.
pub fn (mut tc TypeChecker) ownership_prepare_temporaries() {
	if isnil(tc.ownership) { return }
	tc.ownership.temporaries_ready = false
	tc.ownership.temporary_summaries = map[int]OwnershipTemporarySummary{}
	tc.ownership.temporary_generic_results = map[u64]bool{}
	for name, params in tc.fn_param_types {
		decl := tc.visible_mutation_fn_decl(name, '') or { continue }
		if decl.idx in tc.ownership.temporary_summaries { continue }
		id := flat.NodeId(decl.idx)
		mut summary := OwnershipTemporarySummary{}
		if result := tc.fn_ret_types[name] {
			if tc.ownership_type_requires_destruction(result)
				&& !tc.type_text_has_generic_placeholder(result.source_type_id()) {
				summary.result_type = result.source_type_id()
				summary.independent_result, summary.fresh_array_buffer = tc.ownership_return_storage(id, summary.result_type, []flat.NodeId{})
				summary.copies_result = summary.independent_result
				if !summary.independent_result {
					summary.copies_result, summary.copies_loop_value = tc.ownership_returns_copy_values(id, summary.result_type)
				}
			}
		}
		for i, typ in params {
			if value_type := tc.ownership_reference_param_value(typ) {
				summary.parameters << OwnershipParameterProof{
					type_id:  typ.source_type_id()
					borrowed: tc.ownership_decl_parameter_does_not_escape(id, i, value_type, OwnershipBorrowWalk{})
				}
				continue
			}
			// An interface wrapper can own a concrete receiver even when the
			// implementation itself has no destructor.
			if typ is Unknown || unalias_type(typ) is Pointer
				|| (i != 0 && !tc.ownership_type_requires_destruction(typ))
				|| tc.type_text_has_generic_placeholder(typ.source_type_id()) {
				summary.parameters << OwnershipParameterProof{}
				continue
			}
			borrowed := tc.ownership_decl_parameter_does_not_escape(id, i, typ, OwnershipBorrowWalk{})
			mut buffer_borrowed := borrowed
			clean := unalias_type(typ)
			if !borrowed && ((clean is Array
				&& tc.ownership_type_requires_destruction(clean.elem_type))
				|| (tc.autofree_mode && (clean is Struct || clean is SumType))) {
				tc.ownership.buffer_proof = true
				buffer_borrowed = tc.ownership_decl_parameter_does_not_escape(id, i, typ, OwnershipBorrowWalk{})
				tc.ownership.buffer_proof = false
			}
			summary.parameters << OwnershipParameterProof{
				type_id:         typ.source_type_id()
				borrowed:        borrowed
				buffer_borrowed: buffer_borrowed
			}
		}
		tc.ownership.temporary_summaries[decl.idx] = summary
	}
	// A generic declaration can have a concrete return type at a checked call
	// even when the signature still contains a placeholder. Save these proofs
	// while the source bodies are intact, rather than inspecting lowered bodies.
	// Save swap and array-free candidates for the later pass. Field-drop
	// analysis needs the complete generic proofs before processing them.
	mut swap_candidates := []int{}
	for i, node in tc.a.nodes {
		if tc.autofree_mode && (node.kind == .call || (node.kind == .assign && node.children_count >= 4)) {
			swap_candidates << i
		}
		if node.kind != .call { continue }
		id := flat.NodeId(i)
		name := tc.resolved_call_name(id) or { continue }
		if tc.fn_generic_params[name].len == 0 { continue }
		decl := tc.visible_mutation_fn_decl(name, '') or { continue }
		result := tc.cached_expr_type(id) or { continue }
		typ := result.source_type_id()
		if typ == 0 || tc.type_text_has_generic_placeholder(typ)
			|| !tc.ownership_type_requires_destruction(result) {
			continue
		}
		if summary := tc.ownership.temporary_summaries[decl.idx] {
			if summary.result_type == typ { continue }
		}
		key := ownership_temporary_generic_result_key(flat.NodeId(decl.idx), typ)
		if key in tc.ownership.temporary_generic_results { continue }
		independent, _ := tc.ownership_return_storage(flat.NodeId(decl.idx), typ, []flat.NodeId{})
		tc.ownership.temporary_generic_results[key] = independent
	}
	// The checker decided from the source body of each free() whether a struct is cloned
	// structurally. Lowering rewrites those bodies, so later queries must get the same
	// answer, or a loop binding that the checker owns would not be cloned.
	tc.ownership.drop_frees_own_fields = map[u32]bool{}
	for type_id, _ in tc.ownership.drop_structs {
		typ := unalias_type(tc.parse_type(type_id))
		if typ is Struct {
			tc.ownership.drop_frees_own_fields[type_id] = tc.ownership_autofree_drop_frees_own_fields(typ)
		}
	}
	// A generic body stores a string as a `T`, without a copy, and a variadic parameter shares
	// the arguments. A named argument is stored in a struct that the callee gets. Copy the
	// argument at the call, unless the callee only reads it. A struct or a sum type is copied
	// when a generic callee may keep it.
	mut only_read := map[u64]bool{}
	mut generic_args := OwnershipGenericArgState{}
	for id, arg in tc.ownership.autofree_checked_args {
		if arg.is_aggregate {
			if tc.ownership_generic_arg_is_copied(arg.decl, arg.param, mut generic_args) {
				tc.ownership.borrowed_projection_actions[id] = .clone_value
			}
			continue
		}
		key := (u64(arg.decl) << 32) | u64(u32(arg.param))
		if key !in only_read {
			only_read[key] = tc.ownership_checked_param_is_read(arg)
		}
		if !only_read[key] {
			tc.ownership.borrowed_projection_actions[id] = .clone_value
		}
	}
	tc.ownership_prepare_sum_results()
	tc.ownership.temporaries_ready = true
	tc.ownership_prepare_field_drops()
	tc.ownership_prepare_swaps(swap_candidates)
}

fn (tc &TypeChecker) ownership_checked_param_is_read(arg OwnershipCheckedArg) bool {
	fn_node := tc.a.node(flat.NodeId(arg.decl))
	mut current := 0
	mut variadic := ''
	for i in 0 .. fn_node.children_count {
		child := tc.a.child_node(fn_node, i)
		if child.kind != .param {
			continue
		}
		if current == arg.param {
			if arg.struct_type != 0 {
				return !flat.source_type_name(child.typ).starts_with('...')
					&& !tc.type_text_has_generic_placeholder(child.typ)
					&& tc.ownership_decl_parameter_does_not_escape(flat.NodeId(arg.decl),
						arg.param, tc.parse_type(arg.struct_type), OwnershipBorrowWalk{})
			}
			if !flat.source_type_name(child.typ).starts_with('...') {
				return tc.ownership_decl_parameter_does_not_escape(flat.NodeId(arg.decl),
					arg.param, tc.parse_type(flat.source_type_string), OwnershipBorrowWalk{})
			}
			if tc.type_text_has_generic_placeholder(child.typ) {
				return false
			}
			variadic = child.value
		}
		current++
	}
	if variadic == '' {
		return false
	}
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(fn_node, i)
		if tc.a.node(child_id).kind != .param && tc.ownership_variadic_is_shared(child_id, variadic) {
			return false
		}
	}
	return true
}

// ownership_variadic_is_shared reports whether `id` uses the array of the variadic parameter
// `name` as a value, as in `return name`. Reading its length or one element, looping over it
// and searching or joining it do not share the strings in the array.
fn (tc &TypeChecker) ownership_variadic_is_shared(id flat.NodeId, name string) bool {
	node := tc.a.node(id)
	if node.kind == .ident {
		return node.value == name
	}
	for i in 0 .. node.children_count {
		child_id := tc.a.child(node, i)
		child := tc.a.node(child_id)
		if child.kind == .ident && child.value == name
			&& ((node.kind == .selector && node.value in ['len', 'join', 'contains', 'index', 'clone',
				'str'])
				|| (node.kind == .index && node.value != 'range' && i == 0)
				|| (node.kind == .for_in_stmt && i == 2) || node.kind == .in_expr) {
			continue
		}
		if tc.ownership_variadic_is_shared(child_id, name) {
			return true
		}
	}
	return false
}

fn ownership_temporary_generic_result_key(decl flat.NodeId, typ u32) u64 {
	return (u64(decl) << 32) | u64(typ)
}

// A partial ownership summary can name just one field. Require independent storage
// on every return path before dropping the entire temporary, including early returns
// nested in the result expression itself.
fn (mut tc TypeChecker) ownership_return_storage(id flat.NodeId, typ u32, visiting []flat.NodeId) (bool, bool) {
	if !tc.valid_node_id(id) || typ == 0 || visiting.len >= 24 {
		return false, false
	}
	decl := tc.a.node(id)
	if decl.kind != .fn_decl { return false, false }
	if id in visiting {
		// A recursive call returns what one of the other returns made, so it does not
		// change the answer. A generic function can call itself for another type.
		same := !tc.type_text_has_generic_placeholder(decl.typ)
		return same, same
	}
	mut returns := []flat.NodeId{}
	result := unalias_type(tc.parse_type(typ))
	payload := unalias_type(unwrap_option_or_result(result))
	tc.ownership_collect_returns(decl, payload is Struct || payload is String || payload is Array
		|| payload is Map, mut returns)
	mut path := visiting.clone()
	path << id
	mut independent := returns.len > 0
	// The buffer of `![]T` and `?[]T` is the buffer of the payload. A return of an
	// error or `none` has no buffer. A returned option or result (`return g()`,
	// `return r`) passes another value through, so it still needs a proof.
	wraps_payload := result !is Array
	mut buffer := independent && payload is Array
	for value in returns {
		cloned_param := tc.ownership_returned_mut_array_param(decl, value, payload)
		independent = independent
			&& (cloned_param || tc.ownership_value_has_independent_storage(value, typ, path, 0)
				|| tc.ownership_returned_local_array_is_independent(decl, value, payload, path)
				|| tc.ownership_returned_local_struct_is_independent(decl, value, payload, path))
		if buffer && wraps_payload && tc.ownership_return_is_error(value) {
			continue
		}
		buffer = buffer && (cloned_param || tc.ownership_fresh_array_buffer(value, false)
			|| (tc.autofree_mode && tc.ownership_expr_is_fixed_array_range(value))
			|| (result is Array && tc.ownership_returned_const_array_copy(value))
			|| tc.ownership_call_returns_fresh_buffer(value, path)
			|| tc.ownership_returned_local_fresh_buffer(decl, value, path))
		if !independent && !buffer { break }
	}
	return independent, buffer
}

// A direct constant array return gets its own buffer only if the checker
// requested a clone. An explicit unsafe view keeps borrowing the original.
fn (tc &TypeChecker) ownership_returned_const_array_copy(value flat.NodeId) bool {
	if !tc.autofree_mode || !tc.ownership_expr_is_borrowed_projection(value) {
		return false
	}
	id := tc.ownership_unwrap_expr(value)
	return tc.valid_node_id(id) && tc.a.node(id).kind in [.ident, .selector]
		&& tc.ownership_expr_reads_const_storage(id) && unalias_type(tc.resolve_type(id)) is Array
}

// ownership_returned_mut_array_param reports `return values` of a `mut values []T`
// parameter. With -autofree the return clones the array and its elements (see
// array_storage_source_is_mut_param in the transformer), so the result owns its storage.
fn (tc &TypeChecker) ownership_returned_mut_array_param(decl flat.Node, value flat.NodeId, payload Type) bool {
	if !tc.autofree_mode || payload !is Array || !tc.ownership_type_requires_destruction(payload) {
		return false
	}
	id := tc.ownership_unwrap_expr(value)
	if !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	if node.kind != .ident { return false }
	for i in 0 .. decl.children_count {
		param := tc.a.child_node(&decl, i)
		if param.kind == .param && param.value == node.value {
			// An explicit `mut values &[]T` keeps the identity of the caller's array.
			return param.is_mut && param.op != .amp
		}
	}
	return false
}

// ownership_returns_copy_values reports a function whose every return is independent
// storage, a projection such as `return t.columns[i]` for which the check of the body
// recorded a copy, or the value of a `for in` loop, which is a copy of the element (or a
// new array of such values). The second result reports whether a return gives such a loop
// value. Such a copy can share reference fields with its source. A default drop does not
// follow them, but a custom free() can, so the result must hold no type that has a custom
// free() without a clone().
fn (mut tc TypeChecker) ownership_returns_copy_values(id flat.NodeId, typ u32) (bool, bool) {
	if !tc.autofree_mode { return false, false }
	payload := unalias_type(unwrap_option_or_result(unalias_type(tc.parse_type(typ))))
	mut seen := map[u32]bool{}
	if !tc.ownership_type_requires_destruction(payload)
		|| tc.ownership_default_clone_missing_method(payload) != none
		|| tc.ownership_type_has_drop_without_clone(payload, mut seen) {
		return false, false
	}
	mut returns := []flat.NodeId{}
	tc.ownership_collect_returns(tc.a.node(id), true, mut returns)
	mut loop_value := false
	for value in returns {
		source := tc.ownership_unwrap_expr(value)
		if tc.valid_node_id(source) && tc.a.node(source).kind in [.ident, .selector, .index]
			&& tc.ownership_expr_is_borrowed_projection(source)
			&& unalias_type(tc.resolve_type(source)).source_type_id() == payload.source_type_id() {
			continue
		}
		if tc.ownership_loop_value_is_copy(id, source, payload)
			|| tc.ownership_returned_array_collects_copies(id, source, payload) {
			loop_value = true
			continue
		}
		if !tc.ownership_value_has_independent_storage(value, typ, [id], 0) { return false, false }
	}
	return returns.len > 0, loop_value
}

// ownership_loop_value_is_copy reports whether `value`, the operand of `return col` or of
// `out << col`, is the variable of a loop such as `for col in t.columns`, or the key of a
// loop such as `for k, _ in m`. That variable is a clone of the element or key, made before
// the body runs, and the statement moves it out. The rest
// of the body may only compare the variable, or return it: any other use could share its
// storage or replace it.
fn (tc &TypeChecker) ownership_loop_value_is_copy(decl flat.NodeId, value flat.NodeId, payload Type) bool {
	if !tc.valid_node_id(value) || tc.a.node(value).kind != .ident
		|| unalias_type(tc.resolve_type(value)).source_type_id() != payload.source_type_id()
		|| tc.ownership_proof_is_in_generic_body([decl]) {
		return false
	}
	name := tc.a.node(value).value
	mut id := tc.direct_parent_id(value)
	mut is_append := false
	for tc.valid_node_id(id) && id != decl {
		node := tc.a.node(id)
		if node.kind in [.fn_literal, .lambda_expr, .fn_decl] { return false }
		if node.kind == .infix && node.op == .left_shift { is_append = true }
		if node.kind == .for_in_stmt && node.children_count > 3 {
			key := tc.a.child(node, 0)
			val := tc.a.child(node, 1)
			if tc.ownership_expr_names_local(key, name) || tc.ownership_expr_names_local(val, name) {
				binding := if tc.valid_node_id(val) { val } else { key }
				// `for mut` and a range have no copied value.
				if node.value != '3' || node.op == .amp { return false }
				container := unalias_type(unwrap_pointer(tc.resolve_type(tc.a.child(node, 2))))
				is_key := !tc.ownership_expr_names_local(binding, name)
				// The index of an array has nothing to free, but a map key is a copy too.
				if is_key && container !is Map { return false }
				elem := match container {
					Array { *container.elem_type }
					ArrayFixed { *container.elem_type }
					Map {
						if is_key { *container.key_type } else { *container.value_type }
					}
					else { return false }
				}
				if unalias_type(elem).source_type_id() != payload.source_type_id() {
					return false
				}
				mut budget := 4096
				for i in 3 .. node.children_count {
					if !tc.ownership_loop_value_only_read(tc.a.child(node, i), name, value, mut budget) {
						return false
					}
				}
				return true
			}
		}
		// An inner loop can append the same value again.
		if is_append && node.kind in [.for_stmt, .for_in_stmt] { return false }
		id = tc.direct_parent_id(id)
	}
	return false
}

// ownership_loop_value_only_read reports whether the statement or condition `id` only
// compares the loop variable `name` or its fields, returns the variable, or appends its
// mention `moved` to an array.
fn (tc &TypeChecker) ownership_loop_value_only_read(id flat.NodeId, name string, moved flat.NodeId, mut budget int) bool {
	budget--
	if budget < 0 { return false }
	if !tc.valid_node_id(id) { return true }
	node := tc.a.node(id)
	if node.kind == .return_stmt && node.children_count == 1
		&& tc.ownership_expr_names_local(tc.a.child(node, 0), name) {
		return true
	}
	if node.kind == .infix && node.op == .left_shift && node.children_count == 2
		&& tc.ownership_unwrap_expr(tc.a.child(node, 1)) == moved
		&& !tc.ownership_expr_mentions_name(tc.a.child(node, 0), name) {
		return true
	}
	if node.kind in [.if_expr, .expr_stmt, .block, .paren]
		|| (node.kind == .prefix && node.op == .not)
		|| (node.kind == .infix && node.op in [.logical_and, .logical_or, .lt, .gt, .le, .ge]) {
		for i in 0 .. node.children_count {
			if !tc.ownership_loop_value_only_read(tc.a.child(node, i), name, moved, mut budget) {
				return false
			}
		}
		return true
	}
	return tc.ownership_loan_uses_safe(id, name, true, false, OwnershipLoanScan{}, 0, mut budget)
}

// ownership_returned_array_collects_copies reports `return out`, where `out` is a local that
// starts as `[]T{}` and to which the function only appends loop values that are copies (see
// ownership_loop_value_is_copy). So the array owns its buffer and all of its elements.
fn (tc &TypeChecker) ownership_returned_array_collects_copies(decl flat.NodeId, value flat.NodeId, payload Type) bool {
	if payload !is Array || !tc.valid_node_id(value) || tc.a.node(value).kind != .ident
		|| tc.resolve_type(value) !is Array {
		return false
	}
	elem := unalias_type(*payload.elem_type)
	name := tc.a.node(value).value
	fn_node := tc.a.node(decl)
	mut decls := 0
	for i in 0 .. fn_node.children_count {
		if !tc.ownership_array_only_collects_copies(decl, tc.a.child(fn_node, i), name, elem, mut decls) {
			return false
		}
	}
	return decls == 1
}

// ownership_array_only_collects_copies checks each mention of the local array `name` below
// `id`: its declaration, `name << loop_value`, `name.sort()`, `name.len` and `return name`.
fn (tc &TypeChecker) ownership_array_only_collects_copies(decl flat.NodeId, id flat.NodeId, name string, elem Type, mut decls int) bool {
	if !tc.valid_node_id(id) || !tc.ownership_expr_mentions_name(id, name) { return true }
	node := tc.a.node(id)
	first := if node.children_count > 0 { tc.a.child(node, 0) } else { flat.empty_node }
	match node.kind {
		.ident, .param, .fn_literal, .lambda_expr, .spawn_expr, .defer_stmt {
			return false
		}
		.decl_assign {
			if node.children_count == 2 && tc.ownership_expr_names_local(first, name) {
				decls++
				init := tc.a.node(tc.ownership_unwrap_expr(tc.a.child(node, 1)))
				return node.value == '' && init.kind == .array_init && init.children_count == 0
			}
		}
		.infix {
			if node.op == .left_shift && node.children_count == 2
				&& tc.ownership_expr_names_local(first, name) {
				return tc.ownership_loop_value_is_copy(decl, tc.ownership_unwrap_expr(tc.a.child(node, 1)), elem)
			}
		}
		.call {
			// The builtin sort only moves the elements. A comparison without a call cannot
			// keep one.
			callee := tc.a.node(first)
			if callee.kind == .selector && callee.value == 'sort' && callee.children_count == 1
				&& tc.ownership_expr_names_local(tc.a.child(callee, 0), name)
				&& (tc.resolved_call_name(id) or { 'array.sort' }) == 'array.sort' {
				for i in 1 .. node.children_count {
					arg := tc.a.child(node, i)
					if tc.subtree_contains_kind(arg, .call) || tc.ownership_expr_mentions_name(arg, name) {
						return false
					}
				}
				return true
			}
		}
		.selector {
			if node.value == 'len' && tc.ownership_expr_names_local(first, name) { return true }
		}
		.return_stmt {
			if node.children_count == 1 && tc.ownership_expr_names_local(first, name) {
				return true
			}
		}
		else {}
	}
	for i in 0 .. node.children_count {
		if !tc.ownership_array_only_collects_copies(decl, tc.a.child(node, i), name, elem, mut decls) {
			return false
		}
	}
	return true
}

// ownership_return_is_error reports whether a return value of a `![]T` or `?[]T`
// function is an error or `none`, which carries no array payload.
fn (mut tc TypeChecker) ownership_return_is_error(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	if tc.a.node(id).kind == .none_expr {
		return true
	}
	typ := unalias_type(tc.resolve_type(id))
	return typ is None || typ is Struct || typ is Interface || typ is Pointer
}

// ownership_returned_local_fresh_buffer reports `return name`, where name is a
// local of the function that starts as a new array buffer, and every other use
// of name only appends to it (`name << x`) or reads its length. Then the buffer
// that the function returns is new, whatever its elements are.
fn (mut tc TypeChecker) ownership_returned_local_fresh_buffer(decl flat.Node, value flat.NodeId, path []flat.NodeId) bool {
	id := tc.ownership_unwrap_expr(value)
	if !tc.valid_node_id(id) {
		return false
	}
	local := tc.a.node(id)
	if local.kind != .ident || local.value == '' {
		return false
	}
	mut decls := 0
	mut fresh := true
	for i in 0 .. decl.children_count {
		child := tc.a.child(&decl, i)
		if tc.a.node(child).kind == .param {
			if tc.a.node(child).value == local.value {
				return false
			}
			continue
		}
		if !tc.ownership_local_buffer_uses(child, local.value, path, mut decls, mut fresh) {
			return false
		}
	}
	// Two locals with the same name are in different blocks, so each one has all of its uses there.
	return (decls == 1 || (tc.autofree_mode && decls > 1)) && fresh
}

// ownership_returned_local_array_is_independent reports `return name`, where name is a local
// array with its own buffer, and each element in it has its own storage too.
fn (mut tc TypeChecker) ownership_returned_local_array_is_independent(decl flat.Node, value flat.NodeId, typ Type, path []flat.NodeId) bool {
	if typ !is Array || !tc.ownership_returned_local_fresh_buffer(decl, value, path) {
		return false
	}
	name := tc.a.node(tc.ownership_unwrap_expr(value)).value
	for i in 0 .. decl.children_count {
		if !tc.ownership_local_elements_are_independent(tc.a.child(&decl, i), name, typ, path) {
			return false
		}
	}
	return true
}

// ownership_local_elements_are_independent checks the first value of the local array `name` and
// each value that is appended to it below `id`.
fn (mut tc TypeChecker) ownership_local_elements_are_independent(id flat.NodeId, name string, typ Type, path []flat.NodeId) bool {
	if !tc.valid_node_id(id) || typ !is Array {
		return true
	}
	node := tc.a.node(id)
	if node.children_count == 2 && (node.kind == .decl_assign
		|| (node.kind == .infix && node.op == .left_shift))
		&& tc.ownership_expr_names_local(tc.a.child(node, 0), name) {
		value := tc.a.child(node, 1)
		mut expected := typ.source_type_id()
		if node.kind == .infix {
			// `name << x` appends one element, or all elements of an array.
			element := typ.elem_type.source_type_id()
			if unalias_type(tc.resolve_type(value)).source_type_id() != expected {
				expected = element
			}
		}
		return tc.ownership_value_has_independent_storage(value, expected, path, 0)
	}
	for i in 0 .. node.children_count {
		if !tc.ownership_local_elements_are_independent(tc.a.child(node, i), name, typ, path) {
			return false
		}
	}
	return true
}

// ownership_local_buffer_uses checks each mention of the local name below id:
// its one declaration (which must be a new array buffer), `name << x`,
// `name.len` and `return name`. Any other mention may share or replace the
// buffer.
fn (mut tc TypeChecker) ownership_local_buffer_uses(id flat.NodeId, name string, path []flat.NodeId, mut decls int, mut fresh bool) bool {
	if !tc.valid_node_id(id) {
		return true
	}
	node := tc.a.node(id)
	match node.kind {
		.ident {
			return node.value != name
		}
		.fn_literal, .lambda_expr, .spawn_expr {
			return !tc.ownership_expr_mentions_name(id, name)
		}
		.prefix {
			if node.op == .amp { return !tc.ownership_expr_mentions_name(id, name) }
		}
		.decl_assign {
			if node.children_count == 2 && tc.ownership_expr_names_local(tc.a.child(node, 0), name) {
				decls++
				init := tc.a.child(node, 1)
				fresh = fresh && (tc.ownership_fresh_array_buffer(init, false)
					|| tc.ownership_call_returns_fresh_buffer(init, path))
				return !tc.ownership_expr_mentions_name(init, name)
			}
		}
		.infix {
			if node.op == .left_shift && node.children_count == 2
				&& tc.ownership_expr_names_local(tc.a.child(node, 0), name) {
				return !tc.ownership_expr_mentions_name(tc.a.child(node, 1), name)
			}
			if tc.autofree_mode && node.op != .left_shift
				&& tc.ownership_expr_reads_numbers_of_local(id, name) {
				return true
			}
		}
		.call {
			if tc.ownership_call_reorders_local_array(node, name)
				|| (tc.ownership_expr_mentions_name(id, name)
					&& tc.ownership_call_keeps_local_storage(id, name, path)) {
				return true
			}
		}
		.index {
			if tc.autofree_mode && tc.ownership_expr_reads_numbers_of_local(id, name) {
				return true
			}
		}
		.selector {
			if tc.autofree_mode && tc.ownership_expr_reads_numbers_of_local(id, name) {
				return true
			}
			if node.value == 'len' && node.children_count == 1
				&& tc.ownership_expr_names_local(tc.a.child(node, 0), name) {
				return true
			}
		}
		.return_stmt {
			if node.children_count == 1 && tc.ownership_expr_names_local(tc.a.child(node, 0), name) {
				return true
			}
		}
		else {}
	}
	for i in 0 .. node.children_count {
		if !tc.ownership_local_buffer_uses(tc.a.child(node, i), name, path, mut decls, mut fresh) {
			return false
		}
	}
	return true
}

// ownership_type_holds_no_storage reports whether a value of `typ` has no heap storage and no
// pointer, such as a number, an option of a number, or a struct of them.
fn (tc &TypeChecker) ownership_type_holds_no_storage(typ Type) bool {
	clean := unalias_type(unwrap_option_or_result(unalias_type(typ)))
	if ownership_type_has_no_storage(clean) { return true }
	mut seen := map[u32]bool{}
	return !tc.ownership_type_requires_destruction(clean)
		&& tc.ownership_copy_has_independent_storage(clean, mut seen)
}

// ownership_expr_is_part_of_local reports the local `name`, or a field or an element of it. An
// index can only read numbers from the local.
fn (tc &TypeChecker) ownership_expr_is_part_of_local(id flat.NodeId, name string) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if tc.ownership_expr_names_local(clean_id, name) { return true }
	node := tc.a.node(clean_id)
	if node.kind == .selector && node.children_count == 1 {
		return tc.ownership_expr_is_part_of_local(tc.a.child(node, 0), name)
	}
	return node.kind == .index && node.children_count == 2 && node.value != 'range'
		&& tc.a.child_node(node, 1).kind != .range
		&& tc.ownership_expr_is_part_of_local(tc.a.child(node, 0), name)
		&& tc.ownership_expr_reads_numbers_of_local(tc.a.child(node, 1), name)
}

// ownership_expr_reads_numbers_of_local reports an expression that reads only parts of the local
// `name` that have no storage, or compares a part of it, such as `steps[i].name == 'x'`.
fn (tc &TypeChecker) ownership_expr_reads_numbers_of_local(id flat.NodeId, name string) bool {
	if !tc.valid_node_id(id) || !tc.ownership_expr_mentions_name(id, name) { return true }
	node := tc.a.node(id)
	match node.kind {
		.selector, .index {
			if node.kind == .selector && node.value == 'len' && node.children_count == 1 {
				owner := unalias_type(tc.resolve_type(tc.a.child(node, 0)))
				if (owner is Array || owner is Map || owner is String)
					&& tc.ownership_expr_is_part_of_local(tc.a.child(node, 0), name) {
					return true
				}
			}
			return tc.ownership_expr_is_part_of_local(id, name)
				&& tc.ownership_type_holds_no_storage(tc.resolve_type(id))
		}
		.paren, .infix, .prefix, .cast_expr {
			if node.kind == .prefix && node.op == .amp { return false }
			compares := node.kind == .infix && node.op in [.eq, .ne, .lt, .gt, .le, .ge]
			for i in 0 .. node.children_count {
				child := tc.a.child(node, i)
				if compares && tc.resolve_type(child) is String
					&& tc.ownership_expr_is_part_of_local(child, name) {
					continue
				}
				if !tc.ownership_expr_reads_numbers_of_local(child, name) { return false }
			}
			return true
		}
		else { return false }
	}
}

// ownership_call_keeps_local_storage reports a call that gets the local `name`, or a part of it,
// and does not share the storage of the local: a parameter that the function only borrows, or a
// `mut` parameter that the function only changes (see ownership_mut_param_keeps_storage).
fn (mut tc TypeChecker) ownership_call_keeps_local_storage(id flat.NodeId, name string, path []flat.NodeId) bool {
	node := tc.a.node(id)
	if !tc.autofree_mode || node.children_count == 0 { return false }
	callee := tc.a.child_node(node, 0)
	is_method := callee.kind == .selector && callee.children_count == 1
	if !is_method && tc.ownership_expr_mentions_name(tc.a.child(node, 0), name) { return false }
	fn_name := tc.resolved_call_name(id) or { return false }
	params := tc.fn_param_types[fn_name] or { return false }
	offset := params.len - int(node.children_count) + 1
	if tc.fn_variadic[fn_name] || (offset != 0 && (offset != 1 || !is_method)) { return false }
	decl := tc.visible_mutation_fn_decl(fn_name, '') or { return false }
	for i in 0 .. node.children_count {
		if i == 0 && (!is_method || offset == 0) { continue }
		arg := if i == 0 { tc.a.child(callee, 0) } else { tc.a.child(node, i) }
		if !tc.ownership_expr_mentions_name(arg, name) { continue }
		index := i - 1 + offset
		param := tc.visible_mutation_fn_param(decl, index) or { return false }
		if param.is_mut {
			if !tc.ownership_expr_names_local(arg, name) {
				tc.ownership_local_field_type(arg, name) or { return false }
			}
			if !tc.ownership_mut_param_keeps_storage(flat.NodeId(decl.idx), index, tc.resolve_type(arg), path) {
				return false
			}
			continue
		}
		if tc.ownership_expr_reads_numbers_of_local(arg, name) { continue }
		nested := tc.ownership_unwrap_expr(arg)
		if tc.a.node(nested).kind == .call
			&& tc.ownership_type_holds_no_storage(tc.resolve_type(nested))
			&& tc.ownership_call_keeps_local_storage(nested, name, path) {
			// The call only reads the local to make a value such as a number.
			continue
		}
		if !tc.ownership_expr_is_part_of_local(arg, name)
			|| tc.resolve_type(arg).source_type_id() != params[index].source_type_id()
			|| !tc.ownership_parameter_borrow(fn_name, index, params[index], flat.empty_node, OwnershipBorrowWalk{ depth: 1 }) {
			return false
		}
	}
	return true
}

// ownership_mut_param_keeps_storage reports whether the function `id` leaves its `mut` parameter
// `index` with storage that no other value shares. Each use of the parameter gets the check of a
// local that a function returns.
fn (mut tc TypeChecker) ownership_mut_param_keeps_storage(id flat.NodeId, index int, arg_type Type, path []flat.NodeId) bool {
	key := (u64(int(id)) << 8) | u64(index)
	if index > 255 || path.len >= 24 || !tc.valid_node_id(id) { return false }
	mut st := tc.ownership_state()
	if known := st.mut_param_storage[key] { return known }
	depth := path.index(id)
	if depth >= 0 {
		// A recursive call has the uses that are checked already.
		if depth < st.mut_param_recursion { st.mut_param_recursion = depth }
		return true
	}
	mut keeps := tc.ownership_mut_param_uses_keep_storage(id, index, arg_type, path)
	if st.mut_param_recursion >= path.len {
		st.mut_param_recursion = max_int
		st.mut_param_storage[key] = keeps
	} else if !keeps {
		st.mut_param_storage[key] = false
	}
	return keeps
}

fn (mut tc TypeChecker) ownership_mut_param_uses_keep_storage(id flat.NodeId, index int, arg_type Type, path []flat.NodeId) bool {
	decl := tc.a.node(id)
	typ := unalias_type(unwrap_pointer(arg_type))
	if decl.kind != .fn_decl || (typ !is Array && typ !is Struct)
		|| decl.skip_ownership_drops() || tc.declaration_has_attribute(id, 'manualfree')
		|| tc.infer_decl_generic_param_ids(*decl).len > 0 {
		return false
	}
	param := tc.visible_mutation_fn_param(VisibleMutationFnDecl{ idx: int(id) }, index) or { return false }
	if param.op == .amp || param.value == ''
		|| unalias_type(unwrap_pointer(tc.parse_type(param.typ))).source_type_id() != typ.source_type_id()
		|| tc.ownership_returns_name(id, param.value) {
		return false
	}
	mut inner := path.clone()
	inner << id
	mut decls := 0
	mut fresh := true
	for i in 0 .. decl.children_count {
		child := tc.a.child(decl, i)
		if tc.a.node(child).kind == .param { continue }
		if typ is Array {
			if !tc.ownership_local_buffer_uses(child, param.value, inner, mut decls, mut fresh)
				|| !tc.ownership_local_elements_are_independent(child, param.value, typ, inner) {
				return false
			}
		} else if !tc.ownership_local_struct_uses(child, param.value, typ, inner, mut decls) {
			return false
		}
	}
	return decls == 0
}

// ownership_returns_name reports a `return name` below `id`.
fn (tc &TypeChecker) ownership_returns_name(id flat.NodeId, name string) bool {
	if !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	for i in 0 .. node.children_count {
		child := tc.a.child(node, i)
		if (node.kind == .return_stmt && tc.ownership_expr_names_local(child, name))
			|| tc.ownership_returns_name(child, name) {
			return true
		}
	}
	return false
}

// ownership_call_reorders_local_array reports a builtin call such as `name.sort()`, which only
// changes the order of the elements of the local array `name`. The buffer stays the same.
fn (tc &TypeChecker) ownership_call_reorders_local_array(call &flat.Node, name string) bool {
	if call.children_count == 0 {
		return false
	}
	callee := tc.a.child_node(call, 0)
	if callee.kind != .selector || callee.children_count != 1
		|| callee.value !in ['reverse_in_place', 'sort', 'sort_with_compare'] {
		return false
	}
	receiver := tc.a.child(callee, 0)
	if !tc.ownership_expr_names_local(receiver, name)
		|| !tc.ownership_type_uses_builtin_array_method(tc.resolve_type(receiver), callee.value) {
		return false
	}
	for i in 1 .. call.children_count {
		if tc.ownership_expr_mentions_name(tc.a.child(call, i), name) {
			return false
		}
	}
	return true
}

// ownership_returned_local_struct_is_independent reports `return name`, where name is a local
// struct that starts as a new value, and the function only reads scalars from it or puts new
// values in its fields, such as `name.items << T{}` or `name.text = 'a'`.
fn (mut tc TypeChecker) ownership_returned_local_struct_is_independent(decl flat.Node, value flat.NodeId, typ Type, path []flat.NodeId) bool {
	if !tc.autofree_mode || typ !is Struct {
		return false
	}
	id := tc.ownership_unwrap_expr(value)
	if !tc.valid_node_id(id) {
		return false
	}
	local := tc.a.node(id)
	if local.kind != .ident || local.value == '' {
		return false
	}
	mut decls := 0
	for i in 0 .. decl.children_count {
		child := tc.a.child(&decl, i)
		if tc.a.node(child).kind == .param {
			if tc.a.node(child).value == local.value {
				return false
			}
			continue
		}
		if !tc.ownership_local_struct_uses(child, local.value, typ, path, mut decls) {
			return false
		}
	}
	return decls == 1
}

// ownership_local_struct_uses checks each mention of the local struct `name` below `id`. Any
// use that can share its storage, or put storage of another value in it, is not accepted.
fn (mut tc TypeChecker) ownership_local_struct_uses(id flat.NodeId, name string, typ Type, path []flat.NodeId, mut decls int) bool {
	if !tc.valid_node_id(id) {
		return true
	}
	node := tc.a.node(id)
	match node.kind {
		.ident {
			return node.value != name
		}
		.fn_literal, .lambda_expr, .spawn_expr {
			return !tc.ownership_expr_mentions_name(id, name)
		}
		.prefix {
			if node.op == .amp {
				return !tc.ownership_expr_mentions_name(id, name)
			}
		}
		.decl_assign {
			if node.children_count == 2 && tc.ownership_expr_names_local(tc.a.child(node, 0), name) {
				decls++
				init := tc.a.child(node, 1)
				return !tc.ownership_expr_mentions_name(init, name)
					&& tc.ownership_value_has_independent_storage(init, typ.source_type_id(), path, 0)
			}
		}
		.infix {
			// `name.field << x` appends one element, or all elements of an array.
			if node.op == .left_shift && node.children_count == 2 {
				field := tc.a.child(node, 0)
				if field_type := tc.ownership_local_field_type(field, name) {
					array := unalias_type(field_type)
					if array is Array {
						value := tc.a.child(node, 1)
						mut expected := array.source_type_id()
						if unalias_type(tc.resolve_type(value)).source_type_id() != expected {
							expected = array.elem_type.source_type_id()
						}
						return tc.ownership_local_struct_uses(value, name, typ, path, mut decls)
							&& tc.ownership_value_has_independent_storage(value, expected, path, 0)
					}
				}
			}
		}
		.assign, .selector_assign, .index_assign {
			if node.children_count == 2 {
				mut target := tc.ownership_unwrap_expr(tc.a.child(node, 0))
				mut index := flat.empty_node
				target_node := tc.a.node(target)
				if target_node.kind == .index && target_node.children_count == 2
					&& target_node.value != 'range' {
					index = tc.a.child(target_node, 1)
					target = tc.a.child(target_node, 0)
				}
				if field_type := tc.ownership_local_field_type(target, name) {
					mut stored := field_type
					if tc.valid_node_id(index) {
						array := unalias_type(field_type)
						if array !is Array
							|| !tc.ownership_local_struct_uses(index, name, typ, path, mut decls) {
							return false
						}
						stored = *(array as Array).elem_type
					}
					value := tc.a.child(node, 1)
					return tc.ownership_local_struct_uses(value, name, typ, path, mut decls)
						&& (ownership_type_has_no_storage(stored) || (node.op == .assign
							&& tc.ownership_value_has_independent_storage(value, stored.source_type_id(),
								path, 0)))
				}
			}
		}
		.call {
			if tc.ownership_expr_mentions_name(id, name)
				&& tc.ownership_call_keeps_local_storage(id, name, path) {
				return true
			}
		}
		.selector {
			if node.value == 'len' && node.children_count == 1 {
				if field_type := tc.ownership_local_field_type(tc.a.child(node, 0), name) {
					base := unalias_type(field_type)
					if base is Array || base is Map || base is String {
						return true
					}
				}
			}
			if field_type := tc.ownership_local_field_type(id, name) {
				return ownership_type_has_no_storage(field_type)
			}
		}
		.return_stmt {
			if node.children_count == 1 && tc.ownership_expr_names_local(tc.a.child(node, 0), name) {
				return true
			}
		}
		else {}
	}
	for i in 0 .. node.children_count {
		if !tc.ownership_local_struct_uses(tc.a.child(node, i), name, typ, path, mut decls) {
			return false
		}
	}
	return true
}

// ownership_local_field_type is the type of a field of the local struct `name`, such as
// `name.a` or `name.a.b`. A field that is reached through a pointer is not a part of the local.
fn (tc &TypeChecker) ownership_local_field_type(id flat.NodeId, name string) ?Type {
	field := tc.a.node(tc.ownership_unwrap_expr(id))
	if field.kind != .selector || field.children_count != 1 {
		return none
	}
	base := tc.a.child(field, 0)
	if !tc.ownership_expr_names_local(base, name) {
		tc.ownership_local_field_type(base, name) or { return none }
	}
	owner := unalias_type(tc.resolve_type(base))
	if owner !is Struct || owner.source_type_id() in tc.unions {
		return none
	}
	field_type := tc.struct_field_type_name(owner.source_type_id(), field.value) or { return none }
	return *tc.parse_type(field_type)
}

// ownership_call_returns_fresh_buffer reports whether `id` is a call (or `f()!`,
// `f()?`) of a function whose every return is a new array buffer.
fn (mut tc TypeChecker) ownership_call_returns_fresh_buffer(id flat.NodeId, path []flat.NodeId) bool {
	mut cur := id
	for tc.valid_node_id(cur) {
		node := tc.a.node(cur)
		if node.children_count == 0 {
			break
		}
		if node.kind == .paren
			|| (node.kind == .or_expr && (node.children_count < 2 || node.value in ['!', '?'])) {
			cur = tc.a.child(node, 0)
			continue
		}
		break
	}
	if !tc.valid_node_id(cur) || tc.a.node(cur).kind != .call {
		return false
	}
	name := tc.resolved_call_name(cur) or { return false }
	decl := tc.visible_mutation_fn_decl(name, '') or { return false }
	result := tc.fn_ret_types[name] or { return false }
	_, buffer := tc.ownership_return_storage(flat.NodeId(decl.idx), result.source_type_id(), path)
	return buffer
}

fn (tc &TypeChecker) ownership_collect_returns(parent &flat.Node, trace_local bool, mut returns []flat.NodeId) {
	for i in 0 .. parent.children_count {
		id := tc.a.child(parent, i)
		if !tc.valid_node_id(id) { continue }
		node := tc.a.node(id)
		if node.kind in [.fn_literal, .lambda_expr, .fn_decl] { continue }
		before := returns.len
		if node.kind == .return_stmt {
			returns << if node.children_count == 1 { tc.a.child(node, 0) } else { flat.empty_node }
		}
		if node.children_count > 0 {
			tc.ownership_collect_returns(node, trace_local, mut returns)
		}
		if trace_local && parent.kind in [.fn_decl, .block] {
			// A nested return can refer to a local declared outside its branch.
			for j in before .. returns.len {
				returns[j] = tc.ownership_returned_local_source(parent, i, returns[j])
			}
		}
		// The statements after a block that always returns never run. Such a block is
		// left by a resolved `$if`, as in `$if autofree { return s.clone() } return s`.
		// A `goto` can still reach a label after the block.
		if parent.kind in [.fn_decl, .block] && node.kind == .block && node.children_count > 0
			&& tc.a.child_node(node, node.children_count - 1).kind == .return_stmt
			&& !tc.ownership_label_follows(parent, i) {
			break
		}
	}
}

// ownership_label_follows reports whether a statement after child `index` of `parent` is or
// contains a label.
fn (tc &TypeChecker) ownership_label_follows(parent &flat.Node, index int) bool {
	for i in index + 1 .. parent.children_count {
		if tc.subtree_contains_kind(tc.a.child(parent, i), .label_stmt) { return true }
	}
	return false
}

// A branch may read the local or transfer it directly to the caller. Storage changes,
// captures and other escapes prevent reuse of the initializer's proof.
fn (tc &TypeChecker) ownership_local_use_preserves_storage(id flat.NodeId, name string, mut budget int) bool {
	budget--
	if budget < 0 || !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	if node.kind == .return_stmt && node.children_count == 1
		&& tc.ownership_expr_names_local(tc.a.child(node, 0), name) {
		return true
	}
	// A write to a plain scalar field cannot replace owned storage.
	if node.kind in [.assign, .selector_assign] && node.children_count == 2 {
		lhs := tc.a.child(node, 0)
		field := tc.a.node(lhs)
		if field.kind == .selector && field.children_count == 1
			&& tc.ownership_expr_names_local(tc.a.child(field, 0), name)
			&& tc.resolve_type(lhs) is Primitive
			&& !tc.ownership_expr_mentions_name(tc.a.child(node, 1), name) {
			return true
		}
	}
	if node.kind == .expr_stmt && node.children_count == 1 {
		expr := tc.a.node(tc.a.child(node, 0))
		if expr.kind == .infix && expr.op == .left_shift && expr.children_count == 2
			&& tc.ownership_expr_names_local(tc.a.child(expr, 0), name) {
			typ := unalias_type(tc.resolve_type(tc.a.child(expr, 0)))
			if typ is Array && !tc.ownership_type_requires_destruction(typ.elem_type)
				&& tc.ownership_loan_uses_safe(tc.a.child(expr, 1), name, true, false, OwnershipLoanScan{}, 0, mut budget) {
				return true
			}
		}
	}
	// A map index assignment keeps the local root fresh; inserted values are
	// cloned or moved by the ownership rules, not borrowed from the map.
	if node.kind == .index_assign && node.children_count == 2 {
		lhs := tc.a.child(node, 0)
		lhs_node := tc.a.node(lhs)
		if lhs_node.kind == .index && lhs_node.children_count >= 2 {
			base := tc.a.child(lhs_node, 0)
			typ := unalias_type(tc.resolve_type(base))
			if typ is Map && tc.ownership_expr_names_local(base, name)
				&& tc.ownership_loan_uses_safe(tc.a.child(lhs_node, 1), name, true, false, OwnershipLoanScan{}, 0, mut budget)
				&& tc.ownership_loan_uses_safe(tc.a.child(node, 1), name, true, false, OwnershipLoanScan{}, 0, mut budget) {
				return true
			}
		}
	}
	if node.kind in [.if_expr, .expr_stmt, .block] {
		for i in 0 .. node.children_count {
			if !tc.ownership_local_use_preserves_storage(tc.a.child(node, i), name, mut budget) {
				return false
			}
		}
		return true
	}
	return tc.ownership_loan_uses_safe(id, name, true, false, OwnershipLoanScan{}, 0, mut budget)
}

// ownership_or_expr_unwraps_call reports whether `id` is `f() or { ... }`, `f()!` or `f()?`.
// It gives the value of the call, or of its fallback.
fn (tc &TypeChecker) ownership_or_expr_unwraps_call(id flat.NodeId) bool {
	if !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	if node.kind != .or_expr || node.children_count == 0 { return false }
	operand := tc.ownership_unwrap_expr(tc.a.child(node, 0))
	return tc.valid_node_id(operand) && tc.a.node(operand).kind == .call
}

// ownership_or_expr_reads_element reports whether the or-expression `node` reads an array
// element, as `a[i] or { ... }` and `a[i]!` do. Such a read is not cloned: it gives the
// element itself, which the array still owns. A map read is cloned.
fn (tc &TypeChecker) ownership_or_expr_reads_element(node &flat.Node) bool {
	id := tc.ownership_unwrap_expr(tc.a.child(node, 0))
	if !tc.valid_node_id(id) { return false }
	index := tc.a.node(id)
	return index.kind == .index && index.children_count > 0
		&& unalias_type(tc.resolve_type(tc.a.child(index, 0))) !is Map
}

// A returned local transfers its initializer's storage if no intervening use
// could have replaced or shared it. Check the initializer's fields as usual.
fn (tc &TypeChecker) ownership_returned_local_source(parent &flat.Node, index int, value flat.NodeId) flat.NodeId {
	id := tc.ownership_unwrap_expr(value)
	if !tc.valid_node_id(id) { return value }
	local := tc.a.node(id)
	if local.kind != .ident { return value }
	mut budget := 4096
	if !tc.ownership_local_use_preserves_storage(tc.a.child(parent, index), local.value, mut budget) {
		return value
	}
	for i := index - 1; i >= 0; i-- {
		stmt := tc.a.child(parent, i)
		if !tc.ownership_expr_mentions_name(stmt, local.value) { continue }
		if tc.ownership_local_use_preserves_storage(stmt, local.value, mut budget) {
			continue
		}
		decl := tc.a.node(stmt)
		if decl.kind == .decl_assign && decl.value == '' && decl.children_count == 2
			&& tc.ownership_expr_names_local(tc.a.child(decl, 0), local.value) {
			init := tc.ownership_unwrap_expr(tc.a.child(decl, 1))
			if tc.valid_node_id(init) && tc.a.node(init).kind in [.struct_init, .call, .string_interp,
				.infix, .array_literal, .array_init, .map_init, .string_literal, .none_expr] {
				return init
			}
			if tc.ownership_or_expr_unwraps_call(init) {
				return init
			}
		}
		break
	}
	return value
}

fn (mut tc TypeChecker) ownership_independent_call_storage(id flat.NodeId, visiting []flat.NodeId) bool {
	name := tc.resolved_call_name(id) or {
		call := tc.a.node(id)
		if call.children_count > 0 {
			callee := tc.a.child_node(call, 0)
			if callee.kind == .selector && tc.ownership_builtin_fresh_copy_call(*call, callee.value) {
				return true
			}
		}
		// Generic templates can lack a resolved callee even when the
		// receiver already has a concrete builtin type.
		receiver := tc.ownership_clone_receiver_id(id)
		return tc.valid_node_id(receiver) && tc.resolve_type(receiver) is String
			&& tc.ownership_independent_builtin_call('string.clone', tc.resolve_type(id).source_type_id())
	}
	if tc.ownership_builtin_fresh_copy_call_name(name)
		|| tc.ownership_independent_builtin_call(name, tc.resolve_type(id).source_type_id()) {
		return true
	}
	decl := tc.visible_mutation_fn_decl(name, '') or { return false }
	key := ownership_temporary_generic_result_key(flat.NodeId(decl.idx), tc.resolve_type(id).source_type_id())
	if proof := tc.ownership.temporary_generic_results[key] { return proof }
	if proof := tc.ownership.temporary_summaries[decl.idx] {
		// The summary of a generic `!T` or `?T` result says nothing about this call's type.
		if tc.ownership.temporaries_ready || !tc.ownership_result_payload_is_unknown(proof.result_type) {
			return proof.independent_result
		}
	}
	// Recurse only during summary construction, while all bodies are intact.
	if tc.ownership.temporaries_ready || visiting.len == 0 { return false }
	result := tc.fn_ret_types[name] or { return false }
	mut result_type := result.source_type_id()
	if tc.type_text_has_generic_placeholder(result_type)
		|| tc.ownership_result_payload_is_unknown(result_type) {
		// A generic callee such as `arc.new[T]` is proven for the concrete
		// result type of this call, not for its placeholder signature.
		result_type = tc.resolve_type(id).source_type_id()
		if result_type == 0 || tc.type_text_has_generic_placeholder(result_type) { return false }
	}
	independent, _ := tc.ownership_return_storage(flat.NodeId(decl.idx), result_type, visiting)
	return independent
}

// ownership_builtin_string_reader reports a builtin string method that only
// reads its receiver and its string arguments, and returns a value that has no
// pointer to them, such as `s.starts_with(p)`. The proof cannot see this in
// their bodies, because they compare the bytes with C functions.
fn (tc &TypeChecker) ownership_builtin_string_reader(name string) bool {
	return name in ['string.starts_with', 'string.ends_with', 'string.contains', 'string.contains_any',
		'string.index', 'string.last_index', 'string.count', 'string.compare']
		&& tc.ownership_fn_declared_in_stdlib_module(name, 'builtin')
}

fn (tc &TypeChecker) ownership_independent_builtin_call(name string, typ u32) bool {
	if typ != flat.source_type_string { return false }
	if name in ['big.Integer.str', 'math.big.Integer.str'] {
		return tc.ownership_fn_declared_in_big_integer(name)
	}
	// `[]string.join` copies its strings into a new allocation (or returns a
	// literal). The call resolves to `[]string.join`, or to `array.join`.
	if name in ['array.join', '[]string.join'] {
		return tc.ownership_fn_declared_in_builtin('[]string.join')
	}
	module_name := if name in ['string.clone', 'string.clone_static', 'string.repeat', 'string.+',
		'string.plus', 'string_plus_many', 'string.to_upper', 'string.to_lower', 'string.to_upper_ascii',
		'string.to_lower_ascii'] || name in ownership_copying_string_methods {
		'builtin'
	} else if name in ['strings.repeat', 'strings.repeat_string'] {
		'strings'
	} else {
		return false
	}
	return tc.ownership_fn_declared_in_stdlib_module(name, module_name)
}

// ownership_builtin_returns_fresh_string reports a builtin such as `string.to_upper`,
// which always returns a new string, though its body does not prove it.
pub fn (tc &TypeChecker) ownership_builtin_returns_fresh_string(name string) bool {
	return tc.ownership_independent_builtin_call(name, flat.source_type_string)
}

fn (tc &TypeChecker) ownership_independent_clone(id flat.NodeId, typ Type) bool {
	if !tc.ownership_expr_is_borrowed_projection(id) || !tc.ownership_type_requires_destruction(typ)
		|| tc.ownership_default_clone_missing_method(typ) != none {
		return false
	}
	mut seen := map[u32]bool{}
	// A default clone never shares the buffer of the value that it copies. Only the
	// storage that pointers in the value refer to can stay shared. A handwritten
	// clone() gets a pointer into that buffer, which its result can keep.
	if tc.ownership.buffer_proof {
		return !tc.ownership_default_clone_calls_method(typ, mut seen)
	}
	return tc.ownership_copy_has_independent_storage(typ, mut seen)
}

// ownership_copy_can_be_dropped reports whether the caller can free a copy of `typ` that a
// function returns. Unlike ownership_independent_clone, the copy can share what a `&T` field
// refers to, because a default drop does not follow the field. That is only valid for the
// result of a call: an argument that the copy still refers to must stay alive. A handwritten
// clone() can point such a field into the copy itself, so it needs the stricter check.
fn (tc &TypeChecker) ownership_copy_can_be_dropped(typ Type) bool {
	if !tc.ownership_type_requires_destruction(typ)
		|| tc.ownership_default_clone_missing_method(typ) != none {
		return false
	}
	mut seen := map[u32]bool{}
	if tc.ownership_copy_has_independent_storage(typ, mut seen) { return true }
	if !tc.autofree_mode { return false }
	mut clone_seen := map[u32]bool{}
	if tc.ownership_default_clone_calls_method(typ, mut clone_seen) { return false }
	mut drop_seen := map[u32]bool{}
	return tc.ownership_copy_drop_is_independent(typ, mut drop_seen)
}

// ownership_default_clone_calls_method reports whether a clone of `typ` can call a
// handwritten clone() method, of `typ` itself or of a value inside it. Fields that own
// nothing count too, because the default clone also calls their clone() methods.
fn (tc &TypeChecker) ownership_default_clone_calls_method(typ Type, mut seen map[u32]bool) bool {
	if typ is Alias && tc.ownership_type_has_clone_method(typ) { return true }
	clean := unalias_type(typ)
	match clean {
		// A clone copies a pointer as it is.
		String, Primitive, Char, Rune, ISize, USize, Enum, FnType, Pointer { return false }
		OptionType, ResultType {
			return tc.ownership_default_clone_calls_method(clean.base_type, mut seen)
		}
		Array, ArrayFixed {
			return tc.ownership_default_clone_calls_method(clean.elem_type, mut seen)
		}
		Map {
			return tc.ownership_default_clone_calls_method(clean.key_type, mut seen)
				|| tc.ownership_default_clone_calls_method(clean.value_type, mut seen)
		}
		Struct {
			name_id := clean.source_type_id()
			if tc.ownership_type_has_clone_method(clean) || tc.type_text_has_generic_placeholder(name_id) {
				return true
			}
			if seen[name_id] { return false }
			seen[name_id] = true
			for field in tc.struct_fields_for_type(name_id) {
				if tc.ownership_default_clone_calls_method(field.typ, mut seen) { return true }
			}
			return false
		}
		SumType {
			name_id := clean.source_type_id()
			if tc.ownership_type_has_clone_method(clean) { return true }
			if seen[name_id] { return false }
			seen[name_id] = true
			for variant in tc.sum_types.type_ids(tc.sum_base_name(name_id)) or { return true } {
				// The clone of a sum type also copies the value behind a pointer variant.
				concrete := unwrap_pointer(tc.parse_type(tc.concrete_sum_variant_name(name_id, variant)))
				if tc.ownership_default_clone_calls_method(concrete, mut seen) { return true }
			}
			return false
		}
		// An interface or an error can hold a value with its own clone().
		else { return true }
	}
}

// ownership_result_payload_is_unknown reports whether `typ` is an option or result of an
// unknown type, as the signature of a generic function that returns `!T` or `?T` has.
fn (tc &TypeChecker) ownership_result_payload_is_unknown(typ u32) bool {
	if typ == 0 { return false }
	result := unalias_type(tc.parse_type(typ))
	return (result is OptionType || result is ResultType)
		&& unalias_type(unwrap_option_or_result(result)) is Unknown
}

// ownership_proof_is_in_generic_body reports whether the innermost declaration of a
// return proof is generic. The checker marks a borrowed value to be cloned in the
// template, but an instance can lose that mark and return the borrowed value itself.
fn (tc &TypeChecker) ownership_proof_is_in_generic_body(visiting []flat.NodeId) bool {
	return visiting.len > 0 && tc.ownership_decl_is_generic(*tc.a.node(visiting.last()))
}

// ownership_decl_is_generic reports a generic function or a method of a generic type. An instance
// of it can return a borrowed value that the body of another function copies.
fn (tc &TypeChecker) ownership_decl_is_generic(decl flat.Node) bool {
	for param in tc.infer_decl_generic_param_ids(decl) {
		// A lifetime parameter makes no instances.
		if !flat.source_type_name(param).starts_with('^') { return true }
	}
	return false
}

fn (mut tc TypeChecker) ownership_value_has_independent_storage(id flat.NodeId, expected u32, visiting []flat.NodeId, depth int) bool {
	if !tc.valid_node_id(id) || depth >= 48 || expected == 0 {
		return false
	}
	node := tc.a.nodes[int(id)]
	mut typ := unalias_type(tc.parse_type(expected))
	if typ is Unknown || tc.type_text_has_generic_placeholder(expected) { return false }
	// A value of a variant that is stored as a sum type is boxed: the sum type holds a
	// copy of it on the heap, which owns the storage of the value. So the value gets the
	// check of its variant, such as `Data{...}` for a field of type `Data | int`.
	if typ is SumType {
		variant := unalias_type(tc.resolve_type(id))
		if variant !is SumType && variant !is Unknown && variant !is Pointer
			&& variant.source_type_id() in (tc.sum_types.type_ids(ownership_generic_base_type_name(typ.source_type_id())) or {
				[]u32{}
			}) {
			return tc.ownership_value_has_independent_storage(id, variant.source_type_id(),
				visiting, depth + 1)
		}
	}
	// `a * b` with a struct operator that returns a new value, as a call of that
	// operator method would.
	if node.kind == .infix && tc.ownership_fresh_operator_result(id) { return true }
	if typ is OptionType || typ is ResultType {
		if node.kind == .none_expr { return true }
		if node.kind == .call {
			name := tc.resolved_call_name(id) or { '' }
			if name in ['error', 'builtin.error', 'error_with_code', 'builtin.error_with_code'] {
				return tc.ownership_fn_declared_in_builtin(name)
			}
			// A function that returns an `IError`, such as `return my_error(msg)`, gives
			// an error, which has no payload, as `error()` does.
			if typ is ResultType && name != '' {
				if ret := tc.fn_ret_types[name] {
					clean_ret := unalias_type(ret)
					if clean_ret is Interface && clean_ret.source_type_id() in [
						ownership_source_ierror,
						ownership_source_builtin_ierror,
					] {
						return true
					}
				}
			}
		}
		// An error value, such as `return MyError{}`, has no payload.
		if typ is ResultType && node.kind == .struct_init {
			error_type := unalias_type(tc.resolve_type(id))
			payload_type := unalias_type(tc.parse_type(flat.source_type_syntax(expected).raw_base()))
			if error_type is Struct && error_type.source_type_id() in tc.ierror_impl_names()
				&& payload_type !is Interface && payload_type !is SumType
				&& error_type.source_type_id() != payload_type.source_type_id() {
				return true
			}
		}
		if node.kind == .struct_init && flat.source_type_shape(node.source_value_id()).has(.optional)
			&& !node.pos.is_valid() {
			mut success := false
			mut has_flag := false
			mut payload := flat.empty_node
			for i in 0 .. node.children_count {
				field := tc.a.child_node(&node, i)
				if field.kind != .field_init || field.children_count != 1 { return false }
				if field.value == 'ok' {
					has_flag = true
					flag := tc.a.child_node(field, 0)
					if flag.kind != .bool_literal { return false }
					success = flag.value == 'true'
				} else if field.value == 'value' {
					payload = tc.a.child(field, 0)
				} else if field.value != 'err' {
					return false
				}
			}
			return has_flag && (!success || tc.ownership_value_has_independent_storage(payload,
				flat.source_type_syntax(expected).raw_base(), visiting, depth + 1))
		}
		typ = unalias_type(tc.parse_type(flat.source_type_syntax(expected).raw_base()))
		// The payload of a generic signature can still own storage in an instance.
		if typ is Unknown { return false }
		// Unwrapping a borrowed optional interface clones the concrete payload.
		// The fallback and every implementation must also be independent.
		if typ is Interface && node.kind == .or_expr && node.children_count == 2
			&& tc.ownership_expr_is_borrowed_projection(tc.a.child(&node, 0))
			&& !tc.ownership_proof_is_in_generic_body(visiting) {
			impls := tc.interface_impl_names(typ.source_type_id())
			if impls.len == 0 { return false }
			for impl in impls {
				mut seen := map[u32]bool{}
				if !tc.ownership_copy_has_independent_storage(*tc.parse_type(impl), mut seen) {
					return false
				}
			}
			fallback := tc.a.child(&node, 1)
			return tc.stmt_definitely_returns(fallback)
				|| tc.ownership_value_has_independent_storage(fallback, expected, visiting, depth + 1)
		}
	}
	if node.kind == .prefix && node.value == '...' { return false }
	// A cast to a number, such as the element of `[u8(n)]`, makes a new value without storage.
	if node.kind == .cast_expr && ownership_type_has_no_storage(typ) {
		return true
	}
	if node.kind == .cast_expr && visiting.len == 0 && node.children_count == 1 {
		child := tc.a.child(&node, 0)
		if unalias_type(tc.resolve_type(child)).source_type_id() != typ.source_type_id() {
			return false
		}
		return tc.ownership_value_has_independent_storage(child, expected, visiting, depth + 1)
	}
	if typ is Pointer {
		return node.kind == .nil_literal || (node.kind == .int_literal && node.value == '0')
	}
	if !tc.ownership_type_requires_destruction(typ) { return true }
	// typ is the payload of an option or result.
	if node.kind in [.ident, .selector, .index, .as_expr] && tc.ownership_expr_is_borrowed_projection(id)
		&& tc.ownership_copy_can_be_dropped(typ) && !tc.ownership_proof_is_in_generic_body(visiting) {
		return true
	}
	match node.kind {
		.ident {
			// `return col` of a loop value gives the caller the copy that the loop made.
			mut seen := map[u32]bool{}
			return tc.autofree_mode && visiting.len > 0
				&& !tc.ownership_type_has_drop_without_clone(typ, mut seen)
				&& tc.ownership_copy_can_be_dropped(typ)
				&& tc.ownership_loop_value_is_copy(visiting.last(), id, typ)
		}
		.paren, .expr_stmt, .field_init {
			return node.children_count == 1 && tc.ownership_value_has_independent_storage(tc.a.child(&node, 0), expected, visiting, depth + 1)
		}
		.string_literal {
			return typ is String
		}
		.string_interp {
			return typ is String && tc.ownership_string_interp_allocates(id)
		}
		.infix {
			return typ is String && node.op == .plus
				&& tc.resolve_type(id) is String
		}
		.call {
			if tc.valid_node_id(tc.ownership_clone_receiver_id(id)) {
				// A clone allocates its own copy of the receiver's storage, so the
				// result is independent even when the return analysis cannot follow
				// the builtin clone body (#34981).
				return true
			}
			if visiting.len == 0 {
				return tc.ownership_fresh_argument(id, OwnershipTemporaryCallSpec{}) && tc.ownership_call_result_source_args(id).len == 0
			}
			return tc.ownership_independent_call_storage(id, visiting)
		}
		.map_init {
			if typ is Map {
				if node.children_count % 2 != 0 { return false }
				for i := 0; i < node.children_count; i += 2 {
					if !tc.ownership_value_has_independent_storage(tc.a.child(&node, i), typ.key_type.source_type_id(), visiting, depth + 1)
						|| !tc.ownership_value_has_independent_storage(tc.a.child(&node, i + 1), typ.value_type.source_type_id(), visiting, depth + 1) {
						return false
					}
				}
				return true
			}
			return false
		}
		.array_init, .array_literal {
			if typ !is Array && typ !is ArrayFixed { return false }
			element := if typ is Array {
				typ.elem_type.source_type_id()
			} else if typ is ArrayFixed {
				typ.elem_type.source_type_id()
			} else {
				u32(0)
			}
			mut has_init := false
			for i in 0 .. node.children_count {
				child_id := tc.a.child(&node, i)
				child := tc.a.nodes[int(child_id)]
				if node.kind == .array_init && child.kind == .field_init {
					if child.value in ['len', 'cap'] { continue }
					if child.value != 'init' || child.children_count != 1 { return false }
					has_init = true
				}
				if !tc.ownership_value_has_independent_storage(child_id, element, visiting, depth + 1) {
					return false
				}
			}
			return node.kind == .array_literal || has_init
				|| tc.ownership_default_has_independent_storage(element, visiting, depth + 1)
		}
		.struct_init {
			if typ !is Struct || typ.source_type_id() in tc.unions { return false }
			return tc.ownership_struct_has_independent_storage(node, typ.source_type_id(), visiting, depth + 1)
		}
		.assoc {
			if typ !is Struct || typ.source_type_id() in tc.unions
				|| node.children_count == 0 {
				return false
			}
			base := tc.a.child(&node, 0)
			if visiting.len == 0 && tc.a.node(tc.ownership_unwrap_expr(base)).kind == .call
				&& !tc.ownership_temporary_call_is_fresh(base, OwnershipTemporaryCallSpec{}) {
				return false
			}
			if unalias_type(tc.resolve_type(base)).source_type_id() != typ.source_type_id()
				|| !tc.ownership_value_has_independent_storage(base, expected, visiting, depth + 1) {
				return false
			}
			for i in 1 .. node.children_count {
				field := tc.a.child_node(&node, i)
				if field.kind != .field_init || field.children_count != 1 { return false }
				field_type := tc.struct_field_type_name(typ.source_type_id(), field.value) or { return false }
				if tc.ownership_type_requires_destruction(tc.parse_type(field_type))
					|| !tc.ownership_value_has_independent_storage(tc.a.child(field, 0), field_type, visiting, depth + 1) {
					return false
				}
			}
			return true
		}
		.block, .match_branch {
			return node.children_count > 0 && tc.ownership_value_has_independent_storage(tc.a.child(&node, node.children_count - 1), expected, visiting, depth + 1)
		}
		.or_expr {
			// `f() or { fallback }`, `f()!` and `f()?` give the value of the call, or of the
			// fallback when it does not return or panic.
			if node.children_count == 0 || tc.ownership_or_expr_reads_element(&node)
				|| !tc.ownership_value_has_independent_storage(tc.a.child(&node, 0), expected, visiting, depth + 1) {
				return false
			}
			if node.value in ['!', '?'] || node.children_count < 2 { return true }
			fallback := tc.a.child(&node, 1)
			return tc.stmt_definitely_returns(fallback)
				|| tc.ownership_value_has_independent_storage(fallback, expected, visiting, depth + 1)
		}
		.if_expr, .match_stmt {
			if node.children_count < if node.kind == .if_expr { 3 } else { 2 } { return false }
			for i in 1 .. node.children_count {
				if !tc.ownership_value_has_independent_storage(tc.a.child(&node, i), expected, visiting, depth + 1) {
					return false
				}
			}
			return true
		}
		else { return false }
	}
}

// ownership_struct_literal_fresh_fields is the fields of the struct literal `id`
// that own new storage, for a literal that is not fresh as a whole (another
// field borrows its value). After a call that does not keep its argument, the
// caller frees only these fields.
pub fn (mut tc TypeChecker) ownership_struct_literal_fresh_fields(id flat.NodeId) []string {
	fresh, _ := tc.ownership_struct_literal_field_kinds(id)
	return fresh
}

// ownership_struct_literal_shallow_fields is the fields of the struct literal `id`
// that are array literals of borrowed elements. After a call that does not keep
// its argument, the caller frees only the storage of these arrays.
pub fn (mut tc TypeChecker) ownership_struct_literal_shallow_fields(id flat.NodeId) []string {
	_, shallow := tc.ownership_struct_literal_field_kinds(id)
	return shallow
}

fn (mut tc TypeChecker) ownership_struct_literal_field_kinds(id flat.NodeId) ([]string, []string) {
	node := tc.a.node(tc.ownership_unwrap_expr(id))
	if node.kind != .struct_init {
		return []string{}, []string{}
	}
	typ := unalias_type(tc.resolve_type(id))
	if typ !is Struct || typ.source_type_id() in tc.unions
		|| tc.ownership_type_has_explicit_drop(typ.source_type_id()) {
		return []string{}, []string{}
	}
	fields := tc.struct_fields_for_type(typ.source_type_id())
	mut result := []string{}
	mut shallow := []string{}
	for i in 0 .. node.children_count {
		field := tc.a.child_node(node, i)
		if field.kind != .field_init || field.children_count != 1 {
			return []string{}, []string{}
		}
		name := if field.value != '' {
			field.value
		} else if i < fields.len {
			fields[i].name
		} else {
			return []string{}, []string{}
		}
		field_type := tc.struct_field_type_name(typ.source_type_id(), name) or { return []string{}, []string{} }
		if !tc.ownership_type_requires_destruction(tc.parse_type(field_type)) {
			continue
		}
		if tc.ownership_value_has_independent_storage(tc.a.child(field, 0), field_type, []flat.NodeId{},
			1) {
			result << name
		} else if tc.ownership_call_array_literal_borrows_elements(tc.a.child(field, 0), tc.parse_type(field_type)) {
			shallow << name
		}
	}
	return result, shallow
}

fn (mut tc TypeChecker) ownership_struct_has_independent_storage(node flat.Node, typ u32, visiting []flat.NodeId, depth int) bool {
	fields := tc.struct_fields_for_type(typ)
	if fields.len == 0 && typ !in tc.structs { return false }
	has_explicit_drop := tc.ownership_type_has_explicit_drop(typ)
	mut provided := map[string]bool{}
	for i in 0 .. node.children_count {
		field := tc.a.child_node(&node, i)
		if field.kind != .field_init || field.children_count != 1 { return false }
		name := if field.value != '' {
			field.value
		} else if i < fields.len {
			fields[i].name
		} else {
			return false
		}
		field_type := tc.struct_field_type_name(typ, name) or { return false }
		// The compiler never releases a pointer field itself. Only the explicit `drop()`
		// of the struct can, so constructing such a handle (e.g. `Arc{inner: &ArcInner{...}}`)
		// yields an owner by that type's contract.
		if has_explicit_drop && flat.source_type_shape(field_type).has(.pointer) {
			provided[name] = true
			continue
		}
		if !tc.ownership_value_has_independent_storage(tc.a.child(field, 0), field_type, visiting, depth + 1) {
			return false
		}
		provided[name] = true
	}
	for field in fields {
		if provided[field.name] { continue }
		field_type := tc.struct_field_type_name(typ, field.name) or { return false }
		if field.has_default {
			decl := tc.source_struct_decl_for_name(typ) or { return false }
			mut found := false
			for i in 0 .. decl.children_count {
				source := tc.a.child_node(&decl, i)
				if source.kind == .field_decl && source.value == field.name && source.children_count == 1 {
					value := tc.a.child(source, 0)
					found = !tc.ownership_field_default_shares_storage(value, field_type, depth + 1)
						&& tc.ownership_value_has_independent_storage(value, field_type, visiting, depth + 1)
					break
				}
			}
			if !found { return false }
		} else if !tc.ownership_default_has_independent_storage(field_type, visiting, depth + 1) {
			return false
		}
	}
	return true
}

// ownership_field_default_shares_storage reports whether a field default gives the
// storage of another value, such as a const. A literal that omits the field does not
// clone its default, unlike a value that is written in the literal.
fn (tc &TypeChecker) ownership_field_default_shares_storage(id flat.NodeId, expected u32, depth int) bool {
	if !tc.valid_node_id(id) || depth >= 48 { return true }
	if !tc.ownership_type_requires_destruction(tc.parse_type(expected)) { return false }
	node := tc.a.node(id)
	match node.kind {
		.ident, .selector, .index {
			typ := tc.resolve_type(id)
			return type_contains_unknown(&typ) || tc.ownership_type_requires_destruction(typ)
		}
		.call, .infix, .string_interp {
			// The result is a new value, or the caller's proof rejects it.
			return false
		}
		.block, .match_branch {
			return node.children_count > 0
				&& tc.ownership_field_default_shares_storage(tc.a.child(node, node.children_count - 1), expected, depth + 1)
		}
		else {
			// The first child of an `if` or `match` is only read.
			first := if node.kind in [.if_expr, .match_stmt] { 1 } else { 0 }
			for i in first .. node.children_count {
				if tc.ownership_field_default_shares_storage(tc.a.child(node, i), expected, depth + 1) {
					return true
				}
			}
			return false
		}
	}
}

fn (mut tc TypeChecker) ownership_default_has_independent_storage(typ u32, visiting []flat.NodeId, depth int) bool {
	if depth >= 48 { return false }
	clean := unalias_type(tc.parse_type(typ))
	if clean is Unknown || tc.type_text_has_generic_placeholder(typ) { return false }
	if !tc.ownership_type_requires_destruction(clean) { return true }
	if clean is String || clean is Array || clean is Map
		|| clean is OptionType || clean is ResultType {
		return true
	}
	if clean is ArrayFixed {
		return tc.ownership_default_has_independent_storage(clean.elem_type.source_type_id(), visiting, depth + 1)
	}
	if clean is Struct && clean.source_type_id() !in tc.unions {
		return tc.ownership_struct_has_independent_storage(flat.Node{}, clean.source_type_id(), visiting, depth + 1)
	}
	// The default of a sum type is the default of one of its variants.
	if clean is SumType {
		variants := tc.sum_types.type_ids(ownership_generic_base_type_name(clean.source_type_id())) or {
			return false
		}
		if variants.len == 0 { return false }
		for variant in variants {
			if !tc.ownership_default_has_independent_storage(variant, visiting, depth + 1) {
				return false
			}
		}
		return true
	}
	return false
}

// ownership_new_array_string_methods are the builtin string methods that return an array
// with a new buffer. Their bodies set up the buffer in ways that the proof does not follow.
const ownership_new_array_string_methods = ['string.bytes', 'string.fields', 'string.rsplit',
	'string.runes', 'string.split', 'string.split_any', 'string.split_by_space',
	'string.split_into_lines', 'string.split_n', 'string.split_nth']

// ownership_fresh_array_buffer requires every branch to allocate its result.
// A call's return type alone is insufficient: it may return a borrowed parameter.
pub fn (tc &TypeChecker) ownership_fresh_array_buffer(id flat.NodeId, allow_calls bool) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.array_literal, .array_init {
			return true
		}
		.paren, .expr_stmt {
			return node.children_count == 1
				&& tc.ownership_fresh_array_buffer(tc.a.child(&node, 0), allow_calls)
		}
		.block, .match_branch {
			return node.children_count > 0
				&& tc.ownership_fresh_array_buffer(tc.a.child(&node, node.children_count - 1), allow_calls)
		}
		.if_expr, .match_stmt {
			if node.children_count < if node.kind == .if_expr { 3 } else { 2 } {
				return false
			}
			for i in 1 .. node.children_count {
				if !tc.ownership_fresh_array_buffer(tc.a.child(&node, i), allow_calls) {
					return false
				}
			}
			return true
		}
		.call {
			if node.children_count == 0 { return false }
			// The builtin `map()` and `filter()` always allocate the array.
			if allow_calls && (tc.ownership_array_map_call_is_fresh(id)
				|| tc.ownership_array_filter_call_is_fresh(id)) {
				return true
			}
			name := tc.resolved_call_name(id) or { return false }
			if (name == 'array.clone' || name in ownership_new_array_string_methods)
				&& tc.ownership_fn_declared_in_builtin(name) {
				return true
			}
			if !allow_calls { return false }
			decl := tc.visible_mutation_fn_decl(name, '') or { return false }
			return tc.ownership.temporary_summaries[decl.idx].fresh_array_buffer
		}
		.or_expr {
			// `f()!` and `f()?` propagate an error, so the value is the result of
			// the call. An `or` block can give another value.
			return node.children_count > 0 && (node.children_count < 2
				|| node.value in ['!', '?'])
				&& tc.ownership_fresh_array_buffer(tc.a.child(&node, 0), allow_calls)
		}
		else {
			return false
		}
	}
}

// ownership_call_borrows_literal_fields reports that the call keeps none of the storage in
// the fields of the struct literal `id` that own a new value. The literal can also have a
// pointer field, which a copy of the argument shares. That pointer is never freed.
pub fn (mut tc TypeChecker) ownership_call_borrows_literal_fields(id flat.NodeId, name string, index int, typ Type) bool {
	if !tc.autofree_mode || isnil(tc.ownership)
		|| tc.ownership_fresh_argument(id, OwnershipTemporaryCallSpec{}) {
		return false
	}
	clean := unalias_type(typ)
	if clean !is Struct && clean !is SumType {
		return false
	}
	literal := tc.resolve_type(id).source_type_id()
	for field in tc.ownership_struct_literal_fresh_fields(id) {
		field_type := tc.struct_field_type_name(literal, field) or { return false }
		mut seen := map[u32]bool{}
		if !tc.ownership_copy_has_independent_storage(tc.parse_type(field_type), mut seen) {
			return false
		}
	}
	return tc.ownership_parameter_buffer_borrowed(name, index, typ)
}

// ownership_parameter_borrows_array_buffer reports whether the function `name` keeps no
// part of the buffer of its array parameter `index`. A temporary array of borrowed
// elements (such as `f([a, b])`) owns only its buffer, so the caller can free the
// buffer after the call even when the callee keeps clones of the elements that share
// storage through pointers.
pub fn (tc &TypeChecker) ownership_parameter_borrows_array_buffer(name string, index int, typ Type) bool {
	if isnil(tc.ownership) || unalias_type(typ) !is Array { return false }
	return tc.ownership_parameter_buffer_borrowed(name, index, typ)
}

fn (tc &TypeChecker) ownership_parameter_buffer_borrowed(name string, index int, typ Type) bool {
	target := tc.visible_mutation_fn_decl(name, '') or { return false }
	summary := tc.ownership.temporary_summaries[target.idx] or { return false }
	if index < 0 || index >= summary.parameters.len { return false }
	proof := summary.parameters[index]
	return proof.type_id != 0 && proof.type_id == typ.source_type_id() && proof.buffer_borrowed
}

// ownership_parameter_borrows_temporary proves that a call cannot retain the argument.
// A specialization may supply a concrete type absent from the original signature.
// Only an intact generic template can provide a missing proof after preparation.
pub fn (tc &TypeChecker) ownership_parameter_borrows_temporary(name string, index int, typ Type, template flat.NodeId) bool {
	return tc.ownership_parameter_borrow(name, index, typ, template, OwnershipBorrowWalk{})
}

// ownership_parameter_borrow also answers for a parameter that a function passes
// on to another call, so the functions known to only read a string are checked here.
fn (tc &TypeChecker) ownership_parameter_borrow(name string, index int, typ Type, template flat.NodeId, walk OwnershipBorrowWalk) bool {
	if typ is String {
		if index > 0 && name in ['strings.Builder.write_string', 'strings.Builder.write_string2'] {
			return tc.ownership_fn_declared_in_stdlib_module(name, 'strings')
		}
		if index == 0 && name in ['print', 'println', 'eprint', 'eprintln'] {
			return tc.ownership_fn_declared_in_builtin(name)
		}
	}
	// These pass the address of the bytes to C code that only hashes them.
	if index == 0 && ((name == 'hash.sum64_string' && typ is String)
		|| (name == 'hash.sum64' && unalias_type(typ) is Array)) {
		return tc.ownership_fn_declared_in_stdlib_module(name, 'hash')
	}
	// `b.hex()` only gives the address of the bytes to a function that reads them.
	if index == 0 && name in ['array.hex', '[]u8.hex'] && unalias_type(typ) is Array {
		return tc.ownership_fn_declared_in_builtin('[]u8.hex')
	}
	// The bodies of these are not compiled: a call stores the message in the new error without
	// a copy.
	if index == 0 && name in ['error', 'builtin.error', 'error_with_code', 'builtin.error_with_code']
		&& tc.ownership_fn_declared_in_builtin(name) {
		return false
	}
	if walk.depth > 16 || isnil(tc.ownership) || unalias_type(typ) is Pointer { return false }
	if typ is String && (tc.ownership_independent_builtin_call(name, flat.source_type_string)
		|| tc.ownership_builtin_string_reader(name)) {
		return true
	}
	if tc.ownership_big_integer_method_borrows(name) { return true }
	if index == 0 && typ is String && name in ownership_reading_string_methods
		&& tc.ownership_fn_declared_in_builtin(name) {
		return true
	}
	decl := if tc.valid_node_id(template) {
		template
	} else {
		target := tc.visible_mutation_fn_decl(name, '') or {
			tc.ownership_array_method_decl(name, index, typ) or {
				return tc.ownership_interface_parameter_borrow(name, index, typ, walk)
			}
		}
		flat.NodeId(target.idx)
	}
	// A recursive call passes the parameter to a function that is already being
	// checked. It cannot keep the argument in a way that the rest of that check
	// does not find, so the recursion itself does not refute the proof.
	if !isnil(walk.state) {
		mut state := unsafe { walk.state }
		if borrowed := state.known(int(decl), index, typ.source_type_id()) { return borrowed }
	}
	if summary := tc.ownership.temporary_summaries[int(decl)] {
		if index >= 0 && index < summary.parameters.len {
			proof := summary.parameters[index]
			if proof.type_id != 0 && proof.type_id == typ.source_type_id() {
				return proof.borrowed || (tc.ownership.buffer_proof && proof.buffer_borrowed)
			}
		}
	}
	if !tc.valid_node_id(template) && (walk.depth == 0 || tc.ownership.temporaries_ready) {
		return false
	}
	return tc.ownership_decl_parameter_does_not_escape(decl, index, typ, walk)
}

// ownership_array_method_decl finds the declaration of a method of one array type. A call of
// `bytestr` on a `[]u8` has the name `array.bytestr`, but the method is `[]u8.bytestr`.
fn (tc &TypeChecker) ownership_array_method_decl(name string, index int, typ Type) ?VisibleMutationFnDecl {
	clean := unalias_type(typ)
	if index != 0 || clean !is Array || !name.starts_with('array.') { return none }
	return tc.visible_mutation_fn_decl('${clean.name()}.${name.all_after_first('.')}', '')
}

// ownership_reference_param_value returns the type `T` of a `&T` parameter, if a `T` owns
// storage that a drop frees.
fn (tc &TypeChecker) ownership_reference_param_value(typ Type) ?Type {
	if typ !is Pointer { return none }
	value := *(typ as Pointer).base_type
	if value is Unknown || value is Void || unalias_type(value) is Pointer
		|| tc.type_text_has_generic_placeholder(value.source_type_id())
		|| !tc.ownership_type_requires_destruction(value) {
		return none
	}
	return value
}

// ownership_reference_parameter_borrows_temporary proves that a `&T` parameter only reads
// the value that it points to, so the caller can free a temporary after the call.
pub fn (tc &TypeChecker) ownership_reference_parameter_borrows_temporary(name string, index int, typ Type, template flat.NodeId) bool {
	return tc.ownership_reference_parameter_borrow(name, index, typ, template, OwnershipBorrowWalk{})
}

fn (tc &TypeChecker) ownership_reference_parameter_borrow(name string, index int, typ Type, template flat.NodeId, walk OwnershipBorrowWalk) bool {
	if isnil(tc.ownership) { return false }
	value_type := tc.ownership_reference_param_value(typ) or { return false }
	decl := if tc.valid_node_id(template) {
		template
	} else {
		target := tc.visible_mutation_fn_decl(name, '') or { return false }
		flat.NodeId(target.idx)
	}
	// The proof registers a visited parameter under its value type.
	if !isnil(walk.state) {
		mut state := unsafe { walk.state }
		if borrowed := state.known(int(decl), index, value_type.source_type_id()) {
			return borrowed
		}
	}
	if summary := tc.ownership.temporary_summaries[int(decl)] {
		if index >= 0 && index < summary.parameters.len {
			proof := summary.parameters[index]
			if proof.type_id != 0 && proof.type_id == typ.source_type_id() {
				return proof.borrowed
			}
		}
	}
	if !tc.valid_node_id(template) && (walk.depth == 0 || tc.ownership.temporaries_ready) {
		return false
	}
	return tc.ownership_decl_parameter_does_not_escape(decl, index, value_type, walk)
}

// ownership_param_struct_comparison_reads reports operand i of a comparison of structs
// when the operator method that the comparison calls only reads the operand. Its
// result is a bool. `a != b` calls `a == b`, `a > b` calls `b < a`, `a <= b` calls
// `b < a` and `a >= b` calls `a < b`.
fn (tc &TypeChecker) ownership_param_struct_comparison_reads(node flat.Node, i int, typ Type, walk OwnershipBorrowWalk) bool {
	// The left operand selects the method, and an alias can declare its own operator, so
	// only two operands of the same plain struct are resolved here.
	left := tc.resolve_type(tc.a.child(&node, 0))
	if left !is Struct || typ !is Struct || typ.source_type_id() != left.source_type_id() {
		return false
	}
	op := if node.op in [.eq, .ne] { '==' } else { '<' }
	index := if node.op in [.gt, .le] { 1 - i } else { i }
	return tc.ownership_parameter_borrow('${typ.name()}.${op}', index, typ, flat.empty_node,
		walk.deeper())
}

// ownership_error_method_returns_copy reports whether `err.msg()` or `err.str()` returns a string
// that does not use the storage of the error. This applies only if it is true for each type of error.
pub fn (tc &TypeChecker) ownership_error_method_returns_copy(method string) bool {
	if method == 'str' { return tc.ownership_fn_returns_fresh_string('IError.str') }
	if !tc.autofree_mode || tc.ownership == unsafe { nil } { return false }
	impls := tc.ierror_impl_names()
	for impl in impls {
		name := tc.concrete_method_signature_key(impl, method) or { return false }
		if name in tc.ownership.ownership_fns || tc.ownership.fresh_string_returns[name] {
			continue
		}
		decl := tc.visible_mutation_fn_decl(name, '') or { return false }
		proof := tc.ownership.temporary_summaries[decl.idx] or { return false }
		if !proof.independent_result { return false }
	}
	return impls.len > 0
}

// ownership_interface_parameter_borrow reports whether the method `name` of an
// interface (such as `Store.put`) borrows its parameter `index`. The dispatch has
// no body, so it borrows the parameter when the method of each implementation does.
fn (tc &TypeChecker) ownership_interface_parameter_borrow(name string, index int, typ Type, walk OwnershipBorrowWalk) bool {
	if index < 1 || !name.contains('.') { return false }
	iface_id := flat.source_type_id(name.all_before_last('.'))
	if iface_id !in tc.interface_names
		|| iface_id in [ownership_source_ierror, ownership_source_builtin_ierror] {
		return false
	}
	impls := tc.interface_impl_names(iface_id)
	if impls.len == 0 { return false }
	method := name.all_after_last('.')
	for impl in impls {
		impl_method := tc.concrete_method_signature_key(impl, method) or { return false }
		if !tc.ownership_parameter_borrow(impl_method, index, typ, flat.empty_node, walk.deeper()) {
			return false
		}
	}
	return true
}

// ownership_decl_parameter_does_not_escape reports whether a function declaration borrows its
// parameter. Without a state in `walk` this is a new proof, otherwise a part of that proof.
fn (tc &TypeChecker) ownership_decl_parameter_does_not_escape(declaration flat.NodeId, param_index int, param_type Type, walk OwnershipBorrowWalk) bool {
	if isnil(walk.state) {
		mut state := &OwnershipBorrowState{}
		for {
			state.round++
			state.retry = false
			borrowed := tc.ownership_decl_parameter_does_not_escape(declaration, param_index,
				param_type, OwnershipBorrowWalk{ ...walk, state: state })
			// Each new round follows a refuted entry, and an entry stays refuted.
			if !borrowed || !state.retry { return borrowed }
		}
	}
	mut state := unsafe { walk.state }
	entry := state.begin(int(declaration), param_index, param_type.source_type_id())
	if !tc.ownership_decl_body_borrows_parameter(declaration, param_index, param_type, walk) {
		state.refute(entry)
		return false
	}
	return true
}

fn (tc &TypeChecker) ownership_decl_body_borrows_parameter(declaration flat.NodeId, param_index int, param_type Type, walk OwnershipBorrowWalk) bool {
	if walk.depth > 16 || int(declaration) < 0 || int(declaration) >= tc.a.nodes.len
		|| unalias_type(param_type) is Pointer {
		return false
	}
	fn_node := tc.a.node(declaration)
	if fn_node.skip_ownership_drops() {
		return false
	}
	// A `@[manualfree]` body makes no implicit copies, so it gets the stricter check of
	// ownership_manualfree_param_only_read.
	is_manualfree := tc.declaration_has_attribute(declaration, 'manualfree')
	mut parameter := ''
	mut reference := false
	mut current := 0
	for j in 0 .. fn_node.children_count {
		child := tc.a.child_node(fn_node, j)
		if child.kind != .param { continue }
		if current == param_index {
			if !child.is_mut && child.op != .amp { parameter = child.value }
			reference = tc.parse_type(child.typ) is Pointer
			break
		}
		current++
	}
	if parameter == '' { return false }
	body_walk := OwnershipBorrowWalk{
		...walk
		reference: reference
	}
	if is_manualfree {
		// An alias of `string` can define its own `clone` and operators, which can keep the
		// argument.
		if param_type !is String { return false }
		mut has_statement := false
		for j in 0 .. fn_node.children_count {
			body := tc.a.child(fn_node, j)
			if tc.a.node(body).kind == .param { continue }
			has_statement = true
			if !tc.ownership_manualfree_param_only_read(body, parameter) { return false }
		}
		return has_statement
	}
	mut has_body := false
	for j in 0 .. fn_node.children_count {
		body := tc.a.child(fn_node, j)
		if tc.a.node(body).kind == .param { continue }
		has_body = true
		if !tc.ownership_param_does_not_escape(body, parameter, param_type, body_walk) {
			return false
		}
		// The statements after a block that always returns never run (see
		// ownership_collect_returns).
		body_node := tc.a.node(body)
		if body_node.kind == .block && body_node.children_count > 0
			&& tc.a.child_node(body_node, body_node.children_count - 1).kind == .return_stmt {
			break
		}
	}
	return has_body
}

// ownership_manualfree_param_only_read reports a `@[manualfree]` body that only reads the
// string parameter: as a map key (`m[key]`, which a map copies when it stores a key), as the
// receiver of the builtin `key.clone()`, in a comparison with another `string`, or for `key.len`.
// Any other use of the parameter can keep it, also an operator that an alias type defines.
fn (tc &TypeChecker) ownership_manualfree_param_only_read(id flat.NodeId, parameter string) bool {
	if !tc.valid_node_id(id) || !tc.ownership_expr_mentions_name(id, parameter) {
		return true
	}
	node := tc.a.node(id)
	match node.kind {
		.ident {
			return false
		}
		.fn_literal, .lambda_expr, .spawn_expr {
			return false
		}
		.index {
			if node.children_count == 2 && node.value != 'range' {
				base_id := tc.a.child(node, 0)
				key := tc.a.child_node(node, 1)
				if key.kind == .ident && key.value == parameter
					&& unalias_type(tc.resolve_type(base_id)) is Map {
					return tc.ownership_manualfree_param_only_read(base_id, parameter)
				}
			}
		}
		.call {
			if node.children_count == 1 {
				callee := tc.a.child_node(node, 0)
				if callee.kind == .selector && callee.value == 'clone' && callee.children_count == 1 {
					recv := tc.a.child_node(callee, 0)
					if recv.kind == .ident && recv.value == parameter {
						// A generic template can leave the call unresolved. The receiver is
						// exactly `string`, so it still names the builtin method.
						if resolved := tc.resolved_call_name(id) {
							if resolved != 'string.clone' { return false }
						}
						return tc.ownership_fn_declared_in_builtin('string.clone')
					}
				}
			}
		}
		.selector {
			if node.value == 'len' && node.children_count == 1 {
				base := tc.a.child_node(node, 0)
				if base.kind == .ident && base.value == parameter {
					return true
				}
			}
		}
		.infix {
			if node.op in [.eq, .ne, .lt, .gt, .le, .ge] && node.children_count == 2 {
				for i in 0 .. 2 {
					operand := tc.a.child_node(node, i)
					if operand.kind == .ident && operand.value == parameter {
						other := tc.a.child(node, 1 - i)
						if tc.resolve_type(other) !is String { return false }
						continue
					}
					if !tc.ownership_manualfree_param_only_read(tc.a.child(node, i), parameter) {
						return false
					}
				}
				return true
			}
		}
		else {}
	}
	for i in 0 .. node.children_count {
		if !tc.ownership_manualfree_param_only_read(tc.a.child(node, i), parameter) {
			return false
		}
	}
	return true
}

// ownership_param_value_has_nothing_to_free reports a value that a drop does not
// free and that has no pointer to storage of the argument.
fn (tc &TypeChecker) ownership_param_value_has_nothing_to_free(typ Type) bool {
	clean := unalias_type(typ)
	return match clean {
		Primitive, Char, Rune, Enum { true }
		Struct, FnType { !tc.ownership_type_requires_destruction(typ) }
		// An option of such a value holds only the value and a flag.
		OptionType { tc.ownership_param_value_has_nothing_to_free(clean.base_type) }
		else { false }
	}
}

// ownership_param_struct_operator_reads reports a struct operator, such as `p.n * k`, that
// only reads each operand that comes from the parameter.
fn (tc &TypeChecker) ownership_param_struct_operator_reads(id flat.NodeId, parameter string, param_type Type, walk OwnershipBorrowWalk) bool {
	node := tc.a.node(id)
	if node.kind != .infix || node.children_count != 2 { return false }
	op := match node.op {
		.plus { '+' }
		.minus { '-' }
		.mul { '*' }
		.div { '/' }
		.mod { '%' }
		else { return false }
	}
	// An alias can declare its own operator, so only a plain struct is resolved here.
	left := tc.resolve_type(tc.a.child(node, 0))
	if left !is Struct { return false }
	for i in 0 .. 2 {
		operand := tc.a.child(node, i)
		if !tc.ownership_expr_mentions_name(operand, parameter) { continue }
		if typ := tc.ownership_param_projection_type(operand, parameter, param_type) {
			if typ.source_type_id() != left.source_type_id()
				|| !tc.ownership_parameter_borrow('${left.name()}.${op}', i, typ, flat.empty_node, walk.deeper()) {
				return false
			}
			continue
		}
		if !tc.ownership_param_does_not_escape(operand, parameter, param_type, walk) {
			return false
		}
	}
	return true
}

// ownership_param_local_reference_reads reports `r := &parameter`, when the function only
// reads `r`. The reference then gets the same check as the parameter itself.
fn (tc &TypeChecker) ownership_param_local_reference_reads(id flat.NodeId, parameter string, param_type Type, walk OwnershipBorrowWalk) bool {
	node := tc.a.node(id)
	if node.kind != .decl_assign || node.value != '' || node.children_count != 2 { return false }
	local := tc.a.child_node(node, 0)
	reference := tc.a.child_node(node, 1)
	if local.kind != .ident || local.is_mut || local.value in ['', '_', parameter] {
		return false
	}
	// `x := p.f or { ... }` names the value of an option field of the parameter. The
	// value gets the same check as the parameter, and the `or` block its own check.
	if reference.kind == .or_expr && reference.children_count > 0 {
		option := tc.ownership_param_projection_type(tc.a.child(reference, 0), parameter,
			param_type) or { return false }
		if unalias_type(option) !is OptionType { return false }
		for i in 1 .. reference.children_count {
			if !tc.ownership_param_does_not_escape(tc.a.child(reference, i), parameter,
				param_type, walk) {
				return false
			}
		}
		declaration := tc.diagnostic_enclosing_fn(id)
		if !tc.valid_node_id(declaration) { return false }
		return tc.ownership_local_reference_does_not_escape(declaration, id, local.value,
			unwrap_option_or_result(option), OwnershipBorrowWalk{ ...walk, reference: false })
	}
	if reference.kind != .prefix || reference.op != .amp || reference.children_count != 1
		|| unalias_type(param_type) !is Struct {
		return false
	}
	target := tc.a.child_node(reference, 0)
	if target.kind != .ident || target.value != parameter { return false }
	declaration := tc.diagnostic_enclosing_fn(id)
	if !tc.valid_node_id(declaration) { return false }
	return tc.ownership_local_reference_does_not_escape(declaration, id, local.value, param_type,
		OwnershipBorrowWalk{ ...walk, reference: true })
}

fn (tc &TypeChecker) ownership_local_reference_does_not_escape(id flat.NodeId, decl flat.NodeId, local string, typ Type, walk OwnershipBorrowWalk) bool {
	if id == decl || !tc.ownership_expr_mentions_name(id, local) { return true }
	node := tc.a.node(id)
	if node.kind in [.fn_decl, .block, .if_expr] {
		for i in 0 .. node.children_count {
			if !tc.ownership_local_reference_does_not_escape(tc.a.child(node, i), decl, local, typ, walk) {
				return false
			}
		}
		return true
	}
	return tc.ownership_param_does_not_escape(id, local, typ, walk)
}

fn (tc &TypeChecker) ownership_builtin_string_read(id flat.NodeId, parameter string, param_type Type) bool {
	node := tc.a.node(id)
	callee := tc.a.child_node(node, 0)
	if callee.kind != .selector || callee.children_count != 1 { return false }
	name := tc.resolved_call_name(id) or { return false }
	if !name.starts_with('string.') || !tc.ownership_fn_declared_in_builtin(name) { return false }
	receiver := tc.ownership_param_projection_type(tc.a.child(callee, 0), parameter, param_type) or {
		return false
	}
	result := unalias_type(unwrap_option_or_result(tc.resolve_type(id)))
	return receiver is String && ownership_scalar_cannot_retain_storage(result)
}

// ownership_param_branch_projection_type is the type of an `if` or `match`
// expression that gives a part of the parameter, or a value that does not
// mention the parameter, in each branch. For example,
// `if p.name == '' { default_name } else { p.name }`. A callee that borrows an
// argument of this type then borrows the part of the parameter.
fn (tc &TypeChecker) ownership_param_branch_projection_type(id flat.NodeId, parameter string, param_type Type, walk OwnershipBorrowWalk) ?Type {
	if walk.depth >= 16 { return none }
	node := tc.a.node(tc.ownership_unwrap_expr(id))
	if node.kind !in [.if_expr, .match_stmt] { return none }
	if node.children_count < if node.kind == .if_expr { 3 } else { 2 } { return none }
	if !tc.ownership_param_does_not_escape(tc.a.child(node, 0), parameter, param_type, walk.deeper()) {
		return none
	}
	typ := tc.resolve_type(id)
	for i in 1 .. node.children_count {
		branch := tc.a.child_node(node, i)
		if branch.kind !in [.block, .match_branch] || branch.children_count == 0 { return none }
		last := branch.children_count - 1
		for j in 0 .. last {
			if !tc.ownership_param_does_not_escape(tc.a.child(branch, j), parameter, param_type, walk.deeper()) {
				return none
			}
		}
		value := tc.ownership_unwrap_expr(tc.a.child(branch, last))
		if !tc.ownership_expr_mentions_name(value, parameter) { continue }
		value_type := tc.ownership_param_projection_type(value, parameter, param_type) or {
			tc.ownership_param_branch_projection_type(value, parameter, param_type, walk.deeper()) or {
				return none
			}
		}
		if value_type.source_type_id() != typ.source_type_id() { return none }
	}
	return typ
}

fn (tc &TypeChecker) ownership_param_projection_type(id flat.NodeId, parameter string, param_type Type) ?Type {
	mut node := tc.a.node(tc.ownership_unwrap_expr(id))
	// `unsafe { p.f }` (needed to read a union field) is the same projection as `p.f`.
	for node.kind == .block && node.value == 'unsafe' && node.children_count == 1 {
		node = tc.a.node(tc.ownership_unwrap_expr(tc.a.child(node, 0)))
	}
	if node.kind == .ident && node.value == parameter { return param_type }
	// An element of an array of the parameter, such as `p.items[i]`. A range
	// `p.items[1..]` shares the buffer of the parameter, and a gated index is
	// an option, so neither has the element type.
	if node.kind == .index && node.children_count == 2 {
		if node.value == 'range' || node.op == .gated_index {
			return none
		}
		base := unalias_type(tc.ownership_param_projection_type(tc.a.child(node, 0), parameter, param_type) or { return none })
		if base is Array {
			return *base.elem_type
		}
		return none
	}
	// `p.items.first()` and `p.items.last()` read an element, as `p.items[i]` does.
	if node.kind == .call && node.children_count == 1 {
		callee := tc.a.child_node(node, 0)
		if callee.kind == .selector && callee.children_count == 1
			&& callee.value in ['first', 'last'] {
			// An alias of an array type can have its own `first` or `last` method.
			base := tc.ownership_param_projection_type(tc.a.child(callee, 0), parameter, param_type) or {
				return none
			}
			if base is Array {
				return *base.elem_type
			}
		}
		return none
	}
	if node.kind != .selector || node.children_count != 1 { return none }
	mut base := unalias_type(tc.ownership_param_projection_type(tc.a.child(node, 0), parameter, param_type) or { return none })
	if base is SumType {
		// After `match p { T { .. } }` or `if p is T`, `p.f` is a field of the variant.
		base = unalias_type(tc.resolve_type(tc.a.child(node, 0)))
	}
	if base is Struct {
		field_type := tc.struct_field_type_name(base.source_type_id(), node.value) or { return none }
		return *tc.parse_type(field_type)
	}
	if node.value == 'len' && (base is String || base is Array || base is Map) {
		return Type(int_)
	}
	return none
}

// ownership_param_selects_branch reports a `match` or an `is` whose subject is a part of the
// parameter, when the selection of the branch only reads the subject. Only the type patterns
// of a sum type do, because another pattern can call an operator method.
fn (tc &TypeChecker) ownership_param_selects_branch(node &flat.Node, parameter string, param_type Type) bool {
	if node.kind !in [.match_stmt, .is_expr] || node.children_count == 0 { return false }
	typ := tc.ownership_param_projection_type(tc.a.child(node, 0), parameter, param_type) or {
		return false
	}
	if node.kind == .is_expr || typ is String { return true }
	if unalias_type(typ) !is SumType { return false }
	for i in 1 .. node.children_count {
		branch := tc.a.child_node(node, i)
		if branch.kind != .match_branch { return false }
		for j in 0 .. block_body_start(branch) {
			tc.match_type_pattern(tc.a.child_node(branch, j)) or { return false }
		}
	}
	return true
}

// ownership_param_only_in_literal reports an argument such as `T{s}`, where each part of the
// parameter is the value of a field. A callee that borrows its argument then
// borrows the parameter too.
fn (tc &TypeChecker) ownership_param_only_in_literal(id flat.NodeId, expected Type, parameter string, param_type Type, walk OwnershipBorrowWalk) bool {
	if walk.depth >= 16 { return false }
	clean := tc.ownership_unwrap_expr(id)
	node := tc.a.node(clean)
	if node.kind != .struct_init { return false }
	typ := unalias_type(tc.resolve_type(clean))
	if typ !is Struct || tc.ownership_type_has_explicit_drop(typ.source_type_id())
		|| (unalias_type(expected) !is SumType
			&& typ.source_type_id() != expected.source_type_id()) {
		return false
	}
	for i in 0 .. node.children_count {
		field := tc.a.child_node(node, i)
		if field.kind != .field_init || field.children_count != 1 { return false }
		value := tc.a.child(field, 0)
		if !tc.ownership_expr_mentions_name(value, parameter) { continue }
		if _ := tc.ownership_param_projection_type(value, parameter, param_type) { continue }
		if !tc.ownership_param_does_not_escape(value, parameter, param_type, walk.deeper())
			&& !tc.ownership_param_only_in_literal(value, tc.resolve_type(value), parameter, param_type, walk.deeper()) {
			return false
		}
	}
	return true
}

// ownership_calls_builtin_array_method reports whether the call `id` of the method
// `name` on an array of type `receiver` runs the builtin array method. A user can
// declare a method of the same name on the array type or on an alias of it.
fn (tc &TypeChecker) ownership_calls_builtin_array_method(id flat.NodeId, receiver Type, name string) bool {
	if tc.alias_declares_method(receiver, name) {
		return false
	}
	resolved := tc.resolved_call_name(id) or { return true }
	return resolved == 'array.${name}'
}

// ownership_param_projection_only_reads reports a chain of fields and elements that starts
// at the parameter, such as `p.data.data` or `p.rows[i].len`. Its index expressions must
// not keep the parameter either. A chain that contains a call, such as `m.f(p).n`, does
// not count, because the callee can keep the parameter.
fn (tc &TypeChecker) ownership_param_projection_only_reads(id flat.NodeId, parameter string, param_type Type, walk OwnershipBorrowWalk) bool {
	node := tc.a.node(tc.ownership_unwrap_expr(id))
	if node.kind == .ident { return node.value == parameter }
	if node.kind == .selector && node.children_count == 1 {
		return tc.ownership_param_projection_only_reads(tc.a.child(node, 0), parameter, param_type, walk)
	}
	if node.kind != .index || node.children_count != 2 || node.value == 'range'
		|| node.op == .gated_index {
		return false
	}
	// An index of any other type can be a call of an index method.
	base := unalias_type(tc.resolve_type(tc.a.child(node, 0)))
	if base !is Array && base !is ArrayFixed && base !is Map && base !is String {
		return false
	}
	return tc.ownership_param_projection_only_reads(tc.a.child(node, 0), parameter, param_type, walk)
		&& tc.ownership_param_does_not_escape(tc.a.child(node, 1), parameter, param_type, walk)
}

// ownership_param_strings_map_clone reports `p.f.map(it.clone())`, where `p.f` is a
// `[]string` of the parameter. The result is a new array of new strings, so it
// shares no storage with the parameter.
fn (tc &TypeChecker) ownership_param_strings_map_clone(id flat.NodeId, node flat.Node, callee flat.Node, parameter string, param_type Type) bool {
	if node.children_count != 2 || callee.kind != .selector || callee.value != 'map'
		|| callee.children_count != 1 {
		return false
	}
	typ := tc.ownership_param_projection_type(tc.a.child(&callee, 0), parameter, param_type) or {
		return false
	}
	clean := unalias_type(typ)
	if clean !is Array || unalias_type(*(clean as Array).elem_type) !is String
		|| !tc.ownership_calls_builtin_array_method(id, typ, 'map') {
		return false
	}
	arg := tc.a.node(tc.ownership_unwrap_expr(tc.a.child(&node, 1)))
	if arg.kind != .call || arg.children_count != 1 {
		return false
	}
	clone := tc.a.child_node(arg, 0)
	if clone.kind != .selector || clone.value != 'clone' || clone.children_count != 1 {
		return false
	}
	it := tc.a.child_node(clone, 0)
	return it.kind == .ident && it.value == 'it'
		&& tc.ownership_fn_declared_in_builtin('string.clone')
}

// ownership_param_array_map_copies reports `p.f.map(expr)`, where `p.f` is an array
// of the parameter and `expr` does not let `it` (an element of `p.f`) escape, such
// as `p.f.map(T{it.name.clone()})`. The result is a new array, and its elements
// share no storage with the parameter. `p.f.any(expr)` and `p.f.all(expr)` only
// read the elements: their result is a bool.
fn (tc &TypeChecker) ownership_param_array_map_copies(id flat.NodeId, node flat.Node, callee flat.Node, parameter string, param_type Type, walk OwnershipBorrowWalk) bool {
	if walk.depth >= 16 || node.children_count != 2 || callee.kind != .selector
		|| callee.value !in ['map', 'any', 'all'] || callee.children_count != 1 || parameter == 'it' {
		return false
	}
	typ := tc.ownership_param_projection_type(tc.a.child(&callee, 0), parameter, param_type) or {
		return false
	}
	clean := unalias_type(typ)
	if clean !is Array || !tc.ownership_calls_builtin_array_method(id, typ, callee.value) {
		return false
	}
	mapped := tc.ownership_unwrap_expr(tc.a.child(&node, 1))
	mapped_kind := tc.a.node(mapped).kind
	if mapped_kind in [.fn_literal, .lambda_expr, .ident] {
		return false
	}
	return tc.ownership_param_does_not_escape(mapped, 'it', *(clean as Array).elem_type,
		walk.deeper()) && tc.ownership_param_does_not_escape(mapped, parameter, param_type, walk.deeper())
}

// ownership_param_fresh_array_method reports `x.map(expr)`, `x.filter(expr)`,
// `x.any(expr)` or `x.all(expr)`, where `x` is an array that does not let the
// parameter escape, such as `p.runes()`, and `expr` does not let it escape. Then
// each element of the result is an element of `x` or a value of `expr`, and
// shares no storage with the parameter.
fn (tc &TypeChecker) ownership_param_fresh_array_method(node flat.Node, callee flat.Node, parameter string, param_type Type, walk OwnershipBorrowWalk) bool {
	if walk.depth > 16 || node.children_count != 2 || callee.kind != .selector
		|| callee.value !in ['map', 'filter', 'any', 'all'] || callee.children_count != 1
		|| parameter == 'it' {
		return false
	}
	receiver := tc.a.child(&callee, 0)
	if !tc.ownership_type_uses_builtin_array_method(tc.resolve_type(receiver), callee.value) {
		return false
	}
	// A function value or `it` itself is not checked here.
	mapped := tc.ownership_unwrap_expr(tc.a.child(&node, 1))
	if tc.a.node(mapped).kind in [.fn_literal, .lambda_expr, .ident] {
		return false
	}
	next := walk.deeper()
	return tc.ownership_param_does_not_escape(receiver, parameter, param_type, next)
		&& tc.ownership_param_does_not_escape(mapped, parameter, param_type, next)
}

// ownership_param_for_in_reads_elements returns where the loop body starts when
// iterating over a parameter or one of its fields. The body must not let any
// array or map element or string byte escape.
fn (tc &TypeChecker) ownership_param_for_in_reads_elements(node flat.Node, parameter string, param_type Type, walk OwnershipBorrowWalk) ?int {
	if node.value != '3' || node.op == .amp || node.children_count < 3 {
		return none
	}
	container := tc.a.child(node, 2)
	if tc.a.node(container).kind !in [.ident, .selector] { return none }
	projection := tc.ownership_param_projection_type(container, parameter, param_type) or { return none }
	clean := unalias_type(projection)
	mut var_types := []Type{}
	// `for v in parameter` has only the value variable, in the place of the key.
	if tc.a.child_node(node, 1).kind == .empty {
		if clean is Array {
			var_types << *clean.elem_type
		} else if clean is String {
			var_types << builtin_u8_type
		} else {
			return none
		}
	} else if clean is Map {
		var_types << *clean.key_type
		var_types << *clean.value_type
	} else if clean is Array {
		var_types << builtin_int_type
		var_types << *clean.elem_type
	} else if clean is String {
		var_types << builtin_int_type
		var_types << builtin_u8_type
	} else {
		return none
	}
	for i in 0 .. var_types.len {
		var := tc.a.child_node(node, i)
		if var.kind != .ident {
			return none
		}
		if var.value in ['', '_'] {
			continue
		}
		if var.value == parameter {
			return none
		}
		var_type := var_types[i]
		clean_var := unalias_type(var_type)
		// The body gets the same check for a variable that owns storage as for the
		// parameter itself, such as `kept << T{v.s.clone()}`.
		if clean_var !is String && clean_var !is Struct && clean_var !is Array && clean_var !is Map
			&& !tc.ownership_param_value_has_nothing_to_free(var_type) {
			return none
		}
		for j in 3 .. node.children_count {
			if !tc.ownership_loop_value_does_not_escape(tc.a.child(node, j), var.value, var_type,
				OwnershipBorrowWalk{ ...walk, reference: false }) {
				return none
			}
		}
	}
	return 3
}

// ownership_param_projects_element reports whether the projection `id` goes through an
// element of a container: `p[i].n`, `p.first().n` or `p.last().n`. All of them address
// the storage of the container.
fn (tc &TypeChecker) ownership_param_projects_element(id flat.NodeId) bool {
	mut cur := id
	for tc.valid_node_id(cur) {
		if tc.ownership_expr_has_index_projection(cur) { return true }
		node := tc.a.node(cur)
		if node.kind == .call && node.children_count == 1 {
			callee := tc.a.child_node(node, 0)
			return callee.kind == .selector && callee.value in ['first', 'last']
		}
		if node.kind !in [.selector, .index, .paren, .cast_expr, .expr_stmt]
			|| node.children_count == 0 {
			return false
		}
		cur = tc.a.child(node, 0)
	}
	return false
}

// ownership_loop_value_does_not_escape checks a variable of a loop over a parameter. The caller
// still owns the elements, so `out << v` stores a copy of the string or struct.
fn (tc &TypeChecker) ownership_loop_value_does_not_escape(id flat.NodeId, value string, typ Type, walk OwnershipBorrowWalk) bool {
	if !tc.ownership_expr_mentions_name(id, value) { return true }
	node := tc.a.node(id)
	if node.kind in [.block, .if_expr, .expr_stmt] {
		for i in 0 .. node.children_count {
			if !tc.ownership_loop_value_does_not_escape(tc.a.child(node, i), value, typ, walk) {
				return false
			}
		}
		return true
	}
	if node.kind == .infix && node.op == .left_shift && node.children_count == 2
		&& tc.ownership_expr_names_local(tc.a.child(node, 1), value)
		&& !tc.ownership_expr_mentions_name(tc.a.child(node, 0), value) {
		target := unalias_type(tc.resolve_type(tc.a.child(node, 0)))
		if target is Array && (typ is String || typ is Struct)
			&& target.elem_type.source_type_id() == typ.source_type_id() {
			return true
		}
	}
	return tc.ownership_param_does_not_escape(id, value, typ, walk)
}

// A scalar array element is addressable. Returning it as &T, or storing it
// in a ?&T slot, borrows the array even though the element itself owns nothing.
fn (tc &TypeChecker) ownership_index_projection_is_copy(id flat.NodeId) bool {
	mut seen := map[u32]bool{}
	mut parent := tc.direct_parent_id(id)
	for tc.valid_node_id(parent) {
		node := tc.a.node(parent)
		match node.kind {
			.paren, .expr_stmt, .if_expr, .match_stmt, .match_branch, .block {
				parent = tc.direct_parent_id(parent)
			}
			.return_stmt {
				parent = tc.diagnostic_enclosing_fn(parent)
			}
			.fn_decl {
				return !tc.ownership_type_reaches_reference(tc.parse_type(node.typ), mut seen)
			}
			.field_init {
				owner := tc.direct_parent_id(parent)
				if !tc.valid_node_id(owner) { return false }
				if tc.a.node(owner).kind == .array_init {
					return node.value != 'init'
						|| !tc.ownership_type_reaches_reference(tc.resolve_type(owner), mut seen)
				}
				if node.value.len == 0 {
					// A positional field, as in `T{a[i], b}`, has the type of the field at
					// its position, as check_struct_init_shape matches them.
					owner_node := tc.a.node(owner)
					fields := tc.struct_fields_for_init(tc.resolve_type(owner).source_type_id())
					for i in 0 .. owner_node.children_count {
						if tc.a.child(owner_node, i) == parent {
							return i < fields.len
								&& !tc.ownership_type_reaches_reference(fields[i].typ, mut seen)
						}
					}
					return false
				}
				field := tc.struct_field_type_name(tc.resolve_type(owner).source_type_id(), node.value) or {
					return false
				}
				return !tc.ownership_type_reaches_reference(tc.parse_type(field), mut seen)
			}
			.assign, .selector_assign, .index_assign, .decl_assign {
				return node.children_count == 2
					&& !tc.ownership_type_reaches_reference(tc.resolve_type(tc.a.child(node, 0)), mut seen)
			}
			.in_expr {
				// A scalar comparison cannot retain the element's storage.
				return ownership_scalar_cannot_retain_storage(tc.resolve_type(id))
			}
			.infix {
				// An append stores the element in the array, so its element type is the
				// destination. An append itself has no value type.
				mut dest := tc.resolve_type(parent)
				if node.op == .left_shift && node.children_count == 2 {
					left := unalias_type(unwrap_pointer(tc.resolve_type(tc.a.child(node, 0))))
					if left is Array {
						dest = *left.elem_type
					}
				}
				return !tc.ownership_type_reaches_reference(dest, mut seen)
			}
			.array_literal, .map_init, .cast_expr, .prefix {
				return !tc.ownership_type_reaches_reference(tc.resolve_type(parent), mut seen)
			}
			.call {
				// A scalar element passed by value to a call is a copy, so it cannot
				// keep the array's storage alive.
				return ownership_scalar_cannot_retain_storage(tc.resolve_type(id))
					&& tc.ownership_index_projection_call_arg_is_value(parent, id)
			}
			.selector {
				call_id := tc.direct_parent_id(parent)
				if !tc.valid_node_id(call_id) { return false }
				call_node := tc.a.node(call_id)
				if call_node.kind != .call || tc.a.child(call_node, 0) != parent {
					return false
				}
				return ownership_scalar_cannot_retain_storage(tc.resolve_type(id))
					&& tc.ownership_index_projection_call_arg_is_value(call_id, id)
			}
			else { return false }
		}
	}
	return false
}

// ownership_index_projection_call_arg_is_value reports whether `id` reaches `call_id` through
// a formal parameter that takes a copy of a scalar (not a reference). Such an argument cannot
// retain the storage it was projected from.
fn (tc &TypeChecker) ownership_index_projection_call_arg_is_value(call_id flat.NodeId, id flat.NodeId) bool {
	node := tc.a.node(call_id)
	if node.children_count == 0 { return false }
	callee := tc.a.child_node(node, 0)
	name := tc.resolved_call_name(call_id) or { return false }
	params := tc.fn_param_types[name] or { return false }
	offset := params.len - int(node.children_count) + 1
	if tc.fn_variadic[name]
		|| (offset != 0 && !(offset == 1 && callee.kind == .selector && callee.children_count == 1)) {
		return false
	}
	mut arg_idx := -1
	for i in 1 .. node.children_count {
		if tc.ownership_unwrap_expr(tc.a.child(node, i)) == id {
			arg_idx = i - 1 + offset
			break
		}
	}
	if arg_idx < 0 && offset == 1 && callee.kind == .selector && callee.children_count == 1
		&& tc.ownership_unwrap_expr(tc.a.child(callee, 0)) == id {
		arg_idx = 0
	}
	if arg_idx < 0 || arg_idx >= params.len { return false }
	return ownership_scalar_cannot_retain_storage(params[arg_idx])
}

// ownership_interp_str_reads_value reports whether an interpolation only reads a value of
// type `typ`: the value is formatted by its own `str` method, and that method only reads
// its receiver. A `str` promoted from an embedded struct does not count: the generated
// `str` of the outer struct formats every field.
fn (tc &TypeChecker) ownership_interp_str_reads_value(typ Type, walk OwnershipBorrowWalk) bool {
	name := resolve_type_name_for_method(&typ)
	if name == 0 { return false }
	method := tc.concrete_method_signature_key(name, 'str') or { return false }
	params := tc.fn_param_types[method] or { return false }
	if params.len != 1 || params[0] is Pointer
		|| params[0].source_type_id() != typ.source_type_id()
		|| (tc.fn_type_modules[method] or { '' }) == 'builtin' {
		return false
	}
	return tc.ownership_parameter_borrow(method, 0, params[0], flat.empty_node, walk.deeper())
}

fn (tc &TypeChecker) ownership_param_does_not_escape(id flat.NodeId, parameter string, param_type Type, walk OwnershipBorrowWalk) bool {
	if !tc.ownership_expr_mentions_name(id, parameter) { return true }
	node := tc.a.node(id)
	if walk.reference {
		// The name of a `&T` is a pointer. A destination that owns other values, such as a
		// sum type with a `&T` variant, copies the pointer and still refers to the argument.
		if node.kind == .ident {
			return false
		}
		// `*p` reads the value, so it gets the check of a value.
		if node.kind == .prefix && node.op == .mul && node.children_count == 1 {
			value := tc.a.child(node, 0)
			if tc.a.node(tc.ownership_unwrap_expr(value)).kind == .ident {
				return tc.ownership_independent_clone(id, param_type)
					|| tc.ownership_independent_clone(value, param_type)
			}
		}
	}
	if node.kind in [.ident, .selector, .index] {
		if typ := tc.ownership_param_projection_type(id, parameter, param_type) {
			if tc.ownership_independent_clone(id, typ) {
				return true
			}
			// A value that a drop does not free (a scalar, a struct that owns
			// nothing, or a function value) shares nothing with the argument when
			// it is copied.
			if tc.ownership_param_value_has_nothing_to_free(typ) {
				return !tc.ownership_param_projects_element(id) || tc.ownership_index_projection_is_copy(id)
			}
		}
	}
	// A byte of a string, such as `s[i]`, is a copy, unless its destination is a `&u8` or a
	// `?&u8`. Such a destination borrows the storage of the string.
	if node.kind == .index && node.children_count == 2 && node.value != 'range'
		&& node.op != .gated_index {
		if typ := tc.ownership_param_projection_type(tc.a.child(node, 0), parameter, param_type) {
			if unalias_type(typ) is String {
				return tc.ownership_index_projection_is_copy(id)
					&& tc.ownership_param_does_not_escape(tc.a.child(node, 1), parameter,
						param_type, walk.deeper())
			}
		}
	}
	// A map lookup `m[key]` only reads its key, so the parameter does not escape
	// through the key. The map itself must not come from the parameter.
	if node.kind == .index && node.children_count == 2 {
		base_id := tc.a.child(node, 0)
		if unalias_type(tc.resolve_type(base_id)) is Map
			&& !tc.ownership_expr_mentions_name(base_id, parameter) {
			key_id := tc.a.child(node, 1)
			if typ := tc.ownership_param_projection_type(key_id, parameter, param_type) {
				if unalias_type(typ) is String || tc.ownership_param_value_has_nothing_to_free(typ) {
					return true
				}
			} else {
				// Any other key, such as `m[key.clone()]`, is checked as a value.
				return tc.ownership_param_does_not_escape(key_id, parameter, param_type, walk.deeper())
			}
		}
	}
	// An index or a slice bound of another array or string, such as `counts[p.n]`, is only a number.
	// So is an index of a pointer to numbers, such as `buf[p.len]` for a `&u8`.
	// An alias can have its own `[]` method, so it is not accepted.
	if node.kind == .index && node.children_count > 1 {
		base_id := tc.a.child(node, 0)
		base_type := tc.resolve_type(base_id)
		base := unwrap_pointer(base_type)
		if (base is Array || base is ArrayFixed || base is String
			|| (base_type is Pointer && (base is Primitive || base is Char)))
			&& !tc.ownership_expr_mentions_name(base_id, parameter) {
			for i in 1 .. node.children_count {
				if !tc.ownership_param_does_not_escape(tc.a.child(node, i), parameter, param_type,
					walk.deeper()) {
					return false
				}
			}
			return true
		}
	}
	// `&T{...}` puts a new struct on the heap. It keeps only what its fields
	// keep, as `T{...}` does.
	if node.kind == .prefix && node.op == .amp && node.children_count == 1
		&& tc.a.child_node(node, 0).kind == .struct_init {
		return tc.ownership_param_does_not_escape(tc.a.child(node, 0), parameter, param_type,
			walk)
	}
	if tc.ownership_param_local_reference_reads(id, parameter, param_type, walk) {
		return true
	}
	// `match p.f { .. }` and `p.f is T` only read the value to select a branch.
	if tc.ownership_param_selects_branch(node, parameter, param_type) {
		for i in 1 .. node.children_count {
			if !tc.ownership_param_does_not_escape(tc.a.child(node, i), parameter, param_type,
				walk) {
				return false
			}
		}
		return true
	}
	if node.kind in [.fn_literal, .lambda_expr, .spawn_expr, .asm_stmt, .sql_expr]
		|| (node.kind == .prefix && node.op == .amp) {
		return false
	}
	// A builtin concatenation or an interpolation of several parts copies its string
	// operands into a new buffer, so a string operand is only read.
	if (node.kind == .infix && node.op == .plus && node.children_count == 2
		&& tc.resolve_type(id) is String)
		|| (node.kind == .string_interp && tc.ownership_string_interp_allocates(id)) {
		for i in 0 .. node.children_count {
			mut part := tc.a.child(node, i)
			part_node := tc.a.node(part)
			if part_node.kind == .directive && part_node.value_text() == 'string_interp_format'
				&& part_node.children_count == 1 {
				part = tc.a.child(part_node, 0)
			}
			if typ := tc.ownership_param_projection_type(part, parameter, param_type) {
				if typ is String { continue }
				// A value of another type is formatted by its `str` method, which makes a
				// new string.
				if tc.ownership_interp_str_reads_value(typ, walk) { continue }
			}
			if !tc.ownership_param_does_not_escape(part, parameter, param_type, walk) {
				return false
			}
		}
		return true
	}
	if node.kind == .call && node.children_count > 0 {
		callee := tc.a.child_node(node, 0)
		// `p.key.bytestr()` copies the bytes into a new string.
		if node.children_count == 1 && callee.kind == .selector && callee.value == 'bytestr'
			&& callee.children_count == 1 {
			resolved := tc.resolved_call_name(id) or { '' }
			if resolved in ['array.bytestr', '[]u8.bytestr']
				&& tc.ownership_fn_declared_in_builtin('[]u8.bytestr') {
				if typ := tc.ownership_param_projection_type(tc.a.child(callee, 0), parameter,
					param_type)
				{
					clean := unalias_type(typ)
					if clean is Array && !tc.ownership_type_requires_destruction(clean.elem_type) {
						return true
					}
				}
			}
		}
		// `p.bytes()` copies the bytes of a string into a new array.
		if node.children_count == 1 && callee.kind == .selector && callee.value == 'bytes'
			&& callee.children_count == 1 {
			if resolved := tc.resolved_call_name(id) {
				if resolved == 'string.bytes' && tc.ownership_fn_declared_in_builtin('string.bytes') {
					if typ := tc.ownership_param_projection_type(tc.a.child(callee, 0), parameter,
						param_type)
					{
						if unalias_type(typ) is String {
							return true
						}
					}
				}
			}
		}
		if tc.ownership_param_c_noescape_call(id, node, parameter, param_type, walk) {
			return true
		}
		if tc.ownership_param_strings_map_clone(id, node, callee, parameter, param_type)
			|| tc.ownership_param_array_map_copies(id, node, callee, parameter, param_type, walk)
			|| tc.ownership_param_fresh_array_method(node, callee, parameter, param_type, walk) {
			return true
		}
		mut receiver := flat.empty_node
		if node.children_count == 1 && callee.kind == .selector && callee.value == 'clone'
			&& callee.children_count == 1 {
			receiver = tc.a.child(callee, 0)
		} else if node.children_count == 2 && callee.kind == .ident
			&& callee.value in ['string.clone', 'string__clone'] {
			receiver = tc.a.child(node, 1)
		}
		if int(receiver) >= 0 {
			// A generic template can leave selector dispatch unresolved until its
			// parameter has a concrete type. An exact String projection still names
			// the builtin method below; an identifier can name a shadowing function.
			mut resolved_name := ''
			mut builtin_clone := true
			if resolved := tc.resolved_call_name(id) {
				// The `clone` method of a type is checked below as any other method: its
				// receiver must not escape its body.
				if resolved !in ['string.clone', 'array.clone'] {
					builtin_clone = false
				}
				resolved_name = resolved
			} else if callee.kind != .selector {
				return false
			}
			if !builtin_clone {
			} else if typ := tc.ownership_param_projection_type(receiver, parameter, param_type) {
				if typ is String && resolved_name != 'array.clone' {
					return tc.ownership_fn_declared_in_builtin('string.clone')
				}
				// A clone of an array of scalars (or of structs that own nothing)
				// copies all of its storage. The clone of other arrays can share
				// the storage of the elements.
				clean := unalias_type(typ)
				if resolved_name == 'array.clone' && clean is Array {
					return (ownership_type_has_no_storage(*clean.elem_type)
						|| (unalias_type(*clean.elem_type) is Struct
							&& !tc.ownership_type_requires_destruction(*clean.elem_type)))
						&& tc.ownership_fn_declared_in_builtin('array.clone')
				}
			}
			if resolved_name == 'array.clone' { return false }
		}
		// Forwarding a borrowed parameter is safe only when the resolved callee
		// also reads or copies it. Bound recursion so recursive calls stay conservative.
		if name := tc.resolved_call_name(id) {
			if walk.depth >= 16 { return false }
			params := tc.fn_param_types[name] or { return false }
			offset := params.len - int(node.children_count) + 1
			if !tc.fn_variadic[name] && (offset == 0 || (offset == 1 && callee.kind == .selector && callee.children_count == 1)) {
				mut safe := true
				first := if offset == 1 { 0 } else { 1 }
				if first == 1 && tc.ownership_expr_mentions_name(tc.a.child(node, 0), parameter) {
					safe = false
				}
				for i in first .. node.children_count {
					arg := if i == 0 { tc.a.child(callee, 0) } else { tc.a.child(node, i) }
					if !tc.ownership_expr_mentions_name(arg, parameter) { continue }
					index := i - 1 + offset
					if tc.ownership_param_only_in_literal(arg, params[index], parameter, param_type,
						walk.deeper())
					{
						if tc.ownership_parameter_borrow(name, index, params[index],
							flat.empty_node, walk.deeper())
						{
							continue
						}
						safe = false
						break
					}
					arg_type := tc.ownership_param_projection_type(arg, parameter, param_type) or {
						// A constructor may already have copied this source parameter, or only
						// the condition of an `if` or `match` argument reads it. The argument
						// then holds no part of the parameter, so the callee may keep it.
						if tc.ownership_param_does_not_escape(arg, parameter, param_type, walk.deeper()) {
							continue
						}
						tc.ownership_param_branch_projection_type(arg, parameter, param_type, walk.deeper()) or {
							safe = false
							break
						}
					}
					if value_type := tc.ownership_reference_param_value(params[index]) {
						if arg_type.source_type_id() == value_type.source_type_id()
							&& tc.ownership_reference_parameter_borrow(name, index, params[index],
								flat.empty_node, walk.deeper()) {
							continue
						}
					}
					if arg_type.source_type_id() != params[index].source_type_id()
						|| !tc.ownership_parameter_borrow(name, index, params[index], flat.empty_node, walk.deeper()) {
						safe = false
						break
					}
				}
				if safe { return true }
			}
		}
	}
	// A range of a string (`s[a..b]`) is a copy of that part, unless its address is taken.
	if node.kind == .index && node.value == 'range' && node.op != .gated_index
		&& node.children_count > 0 && !tc.ownership_string_range_is_borrowed(id) {
		if typ := tc.ownership_param_projection_type(tc.a.child(node, 0), parameter, param_type) {
			if typ is String {
				for i in 1 .. node.children_count {
					if !tc.ownership_param_does_not_escape(tc.a.child(node, i), parameter, param_type, walk) {
						return false
					}
				}
				return true
			}
		}
	}
	// A builtin string method with a scalar result, such as `index_after` or
	// `contains`, only reads its receiver.
	if node.kind == .call && node.children_count > 0 && tc.ownership_builtin_string_read(id, parameter, param_type) {
		for i in 1 .. node.children_count {
			if !tc.ownership_param_does_not_escape(tc.a.child(node, i), parameter, param_type, walk) {
				return false
			}
		}
		return true
	}
	// A struct operator is a call of its method, such as `p.n * k`.
	if tc.ownership_param_struct_operator_reads(id, parameter, param_type, walk) {
		return true
	}
	// A builtin comparison of strings only reads them, and its result is a bool. So
	// does a builtin `==` of arrays of strings or scalars (see
	// ownership_param_array_comparison_reads), a comparison of an option with `none`, which only reads its state, a
	// comparison of structs whose operator method only reads them, and a comparison of
	// pointers (such as `p.data.data == ptr`) or of values that own nothing.
	if node.kind == .infix && node.op in [.eq, .ne, .lt, .gt, .le, .ge]
		&& node.children_count == 2 {
		for i in 0 .. node.children_count {
			operand := tc.a.child(node, i)
			other := tc.a.child_node(node, 1 - i)
			if typ := tc.ownership_param_projection_type(operand, parameter, param_type) {
				if typ is String { continue }
				if tc.ownership_param_struct_comparison_reads(node, i, typ, walk) { continue }
				if node.op in [.eq, .ne] && tc.ownership_param_array_comparison_reads(node, typ) {
					continue
				}
				if node.op in [.eq, .ne] && other.kind == .none_expr && unalias_type(typ) is OptionType {
					continue
				}
			}
			// A field of a builtin type, such as the `data` pointer of an array, is
			// not a projection that ownership_param_projection_type knows.
			if tc.ownership_param_projection_only_reads(operand, parameter, param_type, walk) {
				typ := tc.resolve_type(operand)
				if unalias_type(typ) is Pointer || tc.ownership_param_value_has_nothing_to_free(typ) {
					continue
				}
			}
			if !tc.ownership_param_does_not_escape(operand, parameter, param_type, walk) {
				return false
			}
		}
		return true
	}
	// An append of an array of values that own nothing (such as `buf << p.data`
	// for a `[]u8`) copies the values into the buffer of the destination.
	if node.kind == .infix && node.op == .left_shift && node.children_count == 2 {
		if typ := tc.ownership_param_projection_type(tc.a.child(node, 1), parameter, param_type) {
			clean := unalias_type(typ)
			dest := unalias_type(unwrap_pointer(tc.resolve_type(tc.a.child(node, 0))))
			if clean is Array && dest is Array
				&& clean.elem_type.source_type_id() == dest.elem_type.source_type_id()
				&& tc.ownership_param_value_has_nothing_to_free(*clean.elem_type)
				&& tc.ownership_param_projection_only_reads(tc.a.child(node, 1), parameter, param_type, walk) {
				return tc.ownership_param_does_not_escape(tc.a.child(node, 0), parameter, param_type,
					walk)
			}
		}
	}
	// `x in p.items` only compares x with the elements (or the keys of a map), and its
	// result is a bool. Elements with an `==` method are not builtin comparisons.
	if node.kind == .in_expr && node.children_count == 2 {
		if typ := tc.ownership_param_projection_type(tc.a.child(node, 1), parameter, param_type) {
			clean := unalias_type(typ)
			compared := match clean {
				Array { unalias_type(*clean.elem_type) }
				Map { unalias_type(*clean.key_type) }
				else { Type(void_) }
			}
			if compared is String || ownership_scalar_cannot_retain_storage(compared) {
				left := tc.a.child(node, 0)
				if left_type := tc.ownership_param_projection_type(left, parameter, param_type) {
					if left_type is String || ownership_scalar_cannot_retain_storage(left_type) {
						return true
					}
				}
				return tc.ownership_param_does_not_escape(left, parameter, param_type, walk)
			}
		}
	}
	// A builtin container length cannot carry a reference to its storage, even
	// though an arbitrary machine-sized integer can encode an address.
	if node.kind == .selector && node.value == 'len' && node.children_count == 1 {
		if base := tc.ownership_param_projection_type(tc.a.child(node, 0), parameter, param_type) {
			clean := unalias_type(base)
			if clean is String || clean is Array || clean is Map { return true }
		}
	}
	// The length of a call result, such as `s.runes().len`, depends only on the call,
	// which is checked below.
	if node.kind in [.ident, .selector, .index] && !tc.ownership_is_length_of_call(id) {
		typ := tc.ownership_param_projection_type(id, parameter, param_type) or { return false }
		return ownership_scalar_cannot_retain_storage(typ)
	}
	if node.kind == .for_in_stmt {
		if body_start := tc.ownership_param_for_in_reads_elements(node, parameter, param_type,
			walk)
		{
			for i in body_start .. node.children_count {
				if !tc.ownership_param_does_not_escape(tc.a.child(node, i), parameter, param_type,
					walk) {
					return false
				}
			}
			return true
		}
	}
	for i in 0 .. node.children_count {
		if !tc.ownership_param_does_not_escape(tc.a.child(node, i), parameter, param_type, walk) {
			return false
		}
	}
	return true
}

fn (tc &TypeChecker) ownership_is_length_of_call(id flat.NodeId) bool {
	node := tc.a.node(id)
	return tc.ownership_projection_is_container_length(id)
		&& tc.a.node(tc.ownership_unwrap_expr(tc.a.child(node, 0))).kind == .call
}

// ownership_param_array_comparison_reads reports an operand of type typ of an array
// comparison when the builtin `==` compares the arrays and only reads the elements:
// strings, numbers, booleans, characters or enums. Its result is a bool, so it cannot
// keep the storage of the array. An alias can declare its own operator, which can keep
// its operands, so both operands must be plain arrays and aliases are not resolved.
fn (tc &TypeChecker) ownership_param_array_comparison_reads(node flat.Node, typ Type) bool {
	if typ !is Array || tc.resolve_type(tc.a.child(&node, 0)) !is Array
		|| tc.resolve_type(tc.a.child(&node, 1)) !is Array {
		return false
	}
	elem := *(typ as Array).elem_type
	return elem is String || elem is Primitive || elem is Char || elem is Rune || elem is Enum
}

// ownership_param_c_noescape_call reports a call of a C function with `@[noescape]`
// parameters, where the parameter is only passed as the buffer pointer (`.data` of an
// array, `.str` of a string) to a noescape parameter, and does not escape through
// the other arguments. The memory functions in builtin are handled like such C functions.
fn (tc &TypeChecker) ownership_param_c_noescape_call(id flat.NodeId, node flat.Node, parameter string, param_type Type, walk OwnershipBorrowWalk) bool {
	name := tc.resolved_call_name(id) or { return false }
	mut copies := true
	summary := if name in ['vmemcpy', 'vmemmove', 'vmemcmp', 'builtin.vmemcpy', 'builtin.vmemmove',
		'builtin.vmemcmp'] && tc.ownership_fn_declared_in_builtin(name) {
		copies = !name.ends_with('vmemcmp')
		// The result of a copy is its destination.
		[!copies, true, false]
	} else {
		// An external noescape function can still copy the buffer's contents.
		tc.c_noescape_params[name] or { return false }
	}
	if node.children_count != summary.len + 1 {
		return false
	}
	for i in 1 .. node.children_count {
		arg := tc.a.child(node, i)
		if summary[i - 1] && tc.ownership_param_buffer_pointer(arg, parameter, param_type, copies,
			walk) {
			continue
		}
		if !tc.ownership_param_does_not_escape(arg, parameter, param_type, walk) {
			return false
		}
	}
	return true
}

// ownership_param_buffer_pointer reports the `.data` of an array or the `.str` of a
// string that the parameter projects, also in a cast such as `&char(s.str)` or with an
// offset such as `s.str + i`. With `copies`, the bytes of the buffer are copied, so its
// elements must not own storage, which the copy would share.
fn (tc &TypeChecker) ownership_param_buffer_pointer(id flat.NodeId, parameter string, param_type Type, copies bool, walk OwnershipBorrowWalk) bool {
	mut cur := tc.ownership_unwrap_expr(id)
	for tc.valid_node_id(cur) {
		node := tc.a.node(cur)
		if node.kind in [.cast_expr, .paren] && node.children_count == 1 {
			cur = tc.ownership_unwrap_expr(tc.a.child(node, 0))
			continue
		}
		if node.kind == .infix && node.op == .plus && node.children_count == 2
			&& tc.ownership_param_does_not_escape(tc.a.child(node, 1), parameter, param_type, walk) {
			cur = tc.ownership_unwrap_expr(tc.a.child(node, 0))
			continue
		}
		break
	}
	if !tc.valid_node_id(cur) {
		return false
	}
	node := tc.a.node(cur)
	if node.kind != .selector || node.children_count != 1 || node.value !in ['data', 'str'] {
		return false
	}
	base := unalias_type(tc.ownership_param_projection_type(tc.a.child(node, 0), parameter,
		param_type) or { return false })
	if copies && base is Array && !tc.ownership_param_value_has_nothing_to_free(*base.elem_type) {
		return false
	}
	return (node.value == 'data' && base is Array) || (node.value == 'str' && base is String)
}

// ownership_scalar_cannot_retain_storage excludes scalars that can encode an address.
fn ownership_scalar_cannot_retain_storage(typ Type) bool {
	clean := unalias_type(typ)
	return match clean {
		Primitive {
			bits := if clean.size == 0 { platform_int_bits() } else { int(clean.size) }
			!clean.props.has(.float) && (!clean.props.has(.integer) || bits < platform_int_bits())
		}
		Char { true }
		Rune { platform_int_bits() > 32 }
		else { false }
	}
}

// ownership_field_is_plain_number reports a scalar field that can be read out of a
// temporary before the temporary is freed. A float, an enum and a signed integer are numbers.
// Only an unsigned integer, such as `usize`, and `isize` can hold the address of the storage.
fn ownership_field_is_plain_number(typ Type) bool {
	if ownership_scalar_cannot_retain_storage(typ) { return true }
	clean := unalias_type(typ)
	return match clean {
		Enum { true }
		Primitive {
			clean.props.has(.float)
				|| (clean.props.has(.integer) && !clean.props.has(.unsigned))
		}
		else { false }
	}
}

// ownership_temporary_call_is_fresh requires a complete, independent result.
// A fallback must exit or create its own owner.
pub fn (mut tc TypeChecker) ownership_temporary_call_is_fresh(id flat.NodeId, spec OwnershipTemporaryCallSpec) bool {
	mut source := id
	for tc.valid_node_id(source) {
		node := tc.a.node(source)
		if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
			source = tc.a.child(node, 0)
			continue
		}
		if node.kind == .or_expr && node.children_count > 1 {
			fallback := tc.a.child(node, 1)
			if node.value !in ['!', '?'] && !tc.stmt_definitely_returns(fallback)
				&& !tc.ownership_temporary_fallback_is_fresh(fallback) {
				return false
			}
			source = tc.a.child(node, 0)
			continue
		}
		if node.kind != .call { return false }
		if spec.name != '' && spec.call == source {
			return tc.ownership_specialized_temporary_call_is_fresh(source, spec)
		}
		if tc.ownership_type_requires_destruction(tc.resolve_type(source))
			&& tc.ownership_call_result_source_args(source).len == 0
			&& (tc.ownership_array_filter_call_is_fresh(source)
				|| tc.ownership_array_map_call_is_fresh(source)
				|| tc.ownership_string_split_call_is_fresh(source)
				|| tc.ownership_independent_call_storage(source, []flat.NodeId{})) {
			return true
		}
		name := tc.resolved_call_name(source) or { return false }
		if tc.ownership_independent_builtin_call(name, tc.resolve_type(source).source_type_id()) {
			// The builtin is known to allocate fresh storage (string.to_lower and
			// friends), so the return-parameter summary of its body cannot make
			// the temporary look borrowed from its receiver (#34974).
			return true
		}
		if tc.ownership_call_result_owned_as_local(source, name) { return true }
		if tc.ownership_checked_fresh_interface_string(source, name) { return true }
		return (tc.ownership_fn_returns_fresh_owned(name)
			|| tc.ownership_expr_creates_owned_value(source)
			|| tc.ownership_fn_returns_fresh_string(name))
			&& ((tc.ownership_call_result_source_args(source).len == 0
				&& (tc.ownership_independent_call_storage(source, []flat.NodeId{})
					|| tc.ownership_call_result_copies_loop_value(source, name)))
				|| tc.ownership_call_result_copies_params(source, name))
	}
	return false
}

// ownership_call_result_owned_as_local reports a call whose whole result `x := f()` owns without a
// copy, because the summaries of the function name no parameter and no single part of the result.
// `f()` that is used directly gives the same value, so the caller can free it too.
fn (tc &TypeChecker) ownership_call_result_owned_as_local(id flat.NodeId, name string) bool {
	if !tc.autofree_mode || isnil(tc.ownership) { return false }
	st := tc.ownership
	owner := tc.fn_ownership_names[name] or { name }
	return owner in st.ownership_fns && tc.ownership_fn_returns_fresh_owned(name)
		&& st.ownership_fn_return_shared_descs[owner].len == 0
		&& st.ownership_fn_return_descs[owner].len == 0
		&& tc.ownership_type_requires_destruction(tc.resolve_type(id))
		&& tc.ownership_call_result_source_args(id).len == 0
}

// The transformer supplies the exact specialization identity, never an inferred
// name for an unresolved function value. Prefer the checked, immutable facts.
// A specialization discovered during lowering may use an intact generic template
// just as the borrowing query does; a rewritten template is not evidence.
fn (mut tc TypeChecker) ownership_specialized_temporary_call_is_fresh(id flat.NodeId, spec OwnershipTemporaryCallSpec) bool {
	if isnil(tc.ownership) || !tc.valid_node_id(spec.template) || spec.result_type == 0
		|| tc.type_text_has_generic_placeholder(spec.result_type)
		|| !tc.ownership_type_requires_destruction(tc.parse_type(spec.result_type)) {
		return false
	}
	// A generic field initialized from a parameter can specialize to a
	// scalar copy. Still require independent storage for the whole result.
	for arg in tc.ownership_call_result_source_args(id) {
		if tc.resolve_type(arg) !is Primitive || tc.parse_type(spec.result_type) !is Struct
			|| tc.ownership_type_has_explicit_drop(spec.result_type) {
			return false
		}
	}
	name := tc.resolved_call_name(id) or { spec.name }
	if !tc.ownership_fn_returns_fresh_owned(name) && !tc.ownership_fn_returns_fresh_string(name)
		&& !tc.ownership_expr_creates_owned_value(id) {
		return false
	}
	if summary := tc.ownership.temporary_summaries[int(spec.template)] {
		if summary.result_type == spec.result_type { return summary.independent_result }
	}
	key := ownership_temporary_generic_result_key(spec.template, spec.result_type)
	if proof := tc.ownership.temporary_generic_results[key] { return proof }
	if !spec.template_intact { return false }
	independent, _ := tc.ownership_return_storage(spec.template, spec.result_type, []flat.NodeId{})
	return independent
}

fn (mut tc TypeChecker) ownership_temporary_fallback_is_fresh(id flat.NodeId) bool {
	if !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	if node.kind in [.block, .paren, .expr_stmt] && node.children_count > 0 {
		return tc.ownership_temporary_fallback_is_fresh(tc.a.child(node, node.children_count - 1))
	}
	if node.kind == .string_literal || tc.ownership_checked_fresh_string(id) { return true }
	// A literal fallback, such as `Column{}` in `(f() or { Column{} }).typ`, is a new
	// value when nothing in it is shared.
	if node.kind in [.array_literal, .array_init, .map_init, .struct_init] {
		return tc.ownership_value_has_independent_storage(id, tc.resolve_type(id).source_type_id(),
			[]flat.NodeId{}, 0)
	}
	return tc.ownership_temporary_call_is_fresh(id, OwnershipTemporaryCallSpec{})
}

// ownership_fresh_argument reports whether a temporary can own the argument's storage.
// A dynamic function value can shadow a declaration with a fresh-return summary.
pub fn (mut tc TypeChecker) ownership_fresh_argument(id flat.NodeId, spec OwnershipTemporaryCallSpec) bool {
	if tc.ownership_unwrapped_fresh_string(id) || tc.ownership_fresh_operator_result(id) {
		return true
	}
	// An explicit sum constructor shares its payload's storage just like an implicit
	// conversion. Only drop the temporary when the payload owns that storage.
	if payload := tc.ownership_innermost_sum_payload(id) {
		typ := unalias_type(tc.resolve_type(payload))
		if typ is Struct || typ is String {
			return tc.ownership_fresh_argument(payload, spec)
		}
	}
	mut source := id
	for tc.valid_node_id(source) {
		node := tc.a.node(source)
		if node.kind in [.paren, .expr_stmt, .cast_expr] && node.children_count > 0 {
			source = tc.a.child(node, 0)
			continue
		}
		// `f()!` and `f()?` propagate an error, so the value is the result of the
		// call, which is fresh when the call is.
		if node.kind == .or_expr && node.children_count > 0
			&& (node.children_count < 2 || node.value in ['!', '?']) {
			return tc.ownership_fresh_argument(tc.a.child(node, 0), spec)
		}
		// `f() or { ... }` is also the value of the block, unless the block leaves.
		if node.kind == .or_expr && node.children_count == 2
			&& tc.ownership_or_expr_unwraps_call(source) {
			fallback := tc.a.child(node, 1)
			return (tc.ownership_fresh_argument(tc.a.child(node, 0), spec)
				|| tc.ownership_call_returns_new_option_string(tc.a.child(node, 0)))
				&& (tc.ownership_stmt_definitely_exits_statement_sequence(fallback)
					|| tc.ownership_temporary_fallback_is_fresh(fallback))
		}
		if node.kind in [.array_literal, .array_init, .map_init, .struct_init, .assoc] {
			return tc.ownership_value_has_independent_storage(id, tc.resolve_type(id).source_type_id(), []flat.NodeId{}, 0)
		}
		if node.kind == .call {
			// The new array of `names.map(it.id())` or `names.filter(it != '')`.
			if tc.ownership_array_map_call_is_fresh(source)
				|| tc.ownership_array_filter_call_is_fresh(source) {
				return true
			}
			if spec.name != '' && spec.call == source {
				// A generic result needs the same whole-result proof as a receiver.
				return tc.ownership_temporary_call_is_fresh(source, spec)
			}
			if tc.resolved_call_name(source) == none {
				// The builtin `.str()` of a number is not resolved to a declaration,
				// but it always returns a new string.
				callee := tc.a.child_node(node, 0)
				if callee.kind == .selector && tc.ownership_builtin_fresh_copy_call(*node, callee.value) {
					return true
				}
				return tc.ownership_autofree_array_removal(source)
			}
			if unalias_type(tc.resolve_type(source)) is Struct {
				return tc.ownership_temporary_call_is_fresh(source, OwnershipTemporaryCallSpec{})
			}
			// The value in a `?T` or `!T` result is as new as the whole result.
			if unalias_type(tc.resolve_type(source)) in [OptionType, ResultType]
				&& tc.ownership_temporary_call_is_fresh(source, OwnershipTemporaryCallSpec{}) {
				return true
			}
		}
		break
	}
	return tc.ownership_checked_fresh_string(source) || tc.ownership_expr_creates_owned_value(id)
}

// ownership_call_returns_new_option_string reports a call of a function that returns a `?string`
// or a `!string`, and only returns new strings or literals in it.
fn (tc &TypeChecker) ownership_call_returns_new_option_string(id flat.NodeId) bool {
	if !tc.autofree_mode || isnil(tc.ownership) { return false }
	name := tc.resolved_call_name(tc.ownership_unwrap_expr(id)) or { return false }
	return tc.ownership.option_string_returns[tc.fn_ownership_names[name] or { name }]
}

// A builtin concatenation, an interpolation of several parts, and a resolved call
// whose every return is such a string or a literal allocate the string they produce.
// A literal's free is a no-op, so the caller can release the result after the call.
fn (tc &TypeChecker) ownership_checked_fresh_string(id flat.NodeId) bool {
	if !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	match node.kind {
		.string_interp {
			return tc.ownership_string_interp_allocates(id)
		}
		.infix {
			// An overloaded `+` of a string alias has the alias as its result type.
			return node.op == .plus && node.children_count == 2
				&& tc.resolve_type(id) is String
		}
		.call {
			if tc.resolve_type(id) !is String { return false }
			name := tc.resolved_call_name(id) or { return false }
			return tc.ownership_fn_returns_fresh_string(name)
				|| tc.ownership_checked_fresh_interface_string(id, name)
		}
		else {
			return false
		}
	}
}

// ownership_checked_fresh_interface_string reports a call of the interface method `name`, such as
// `err.msg()`, if each implementation returns a new string.
fn (tc &TypeChecker) ownership_checked_fresh_interface_string(id flat.NodeId, name string) bool {
	return tc.resolve_type(id) is String
		&& tc.ownership_interface_method_returns_new_value(name)
}

// ownership_independent_literal checks every field before dropping a literal receiver.
pub fn (mut tc TypeChecker) ownership_independent_literal(id flat.NodeId, typ u32) bool {
	return tc.ownership_value_has_independent_storage(id, typ, []flat.NodeId{}, 0)
}

// ownership_call_map_literal_borrows_values selects shallow cleanup for a map literal of
// named values, such as `{'a': v}`. The map has its own copy of each key.
fn (tc &TypeChecker) ownership_call_map_literal_borrows_values(id flat.NodeId, typ Map) bool {
	value_type := unalias_type(*typ.value_type)
	if (value_type !is Struct && value_type !is String)
		|| !tc.ownership_type_requires_destruction(value_type)
		|| (*typ.key_type !is String && tc.ownership_type_requires_destruction(*typ.key_type)) {
		return false
	}
	node := tc.a.node(tc.ownership_unwrap_expr(id))
	if node.kind != .map_init || node.children_count == 0 || node.children_count % 2 != 0 {
		return false
	}
	mut has_ident := false
	for i := 0; i < node.children_count; i += 2 {
		key := tc.a.node(tc.ownership_unwrap_expr(tc.a.child(node, i))).kind
		if key !in [.string_literal, .ident, .int_literal, .char_literal, .bool_literal, .enum_val] {
			return false
		}
		value := tc.a.child(node, i + 1)
		kind := tc.a.node(tc.ownership_unwrap_expr(value)).kind
		if kind == .string_literal && value_type is String {
			continue
		}
		if kind != .ident
			|| unalias_type(tc.resolve_type(value)).source_type_id() != value_type.source_type_id()
			|| tc.ownership_expr_is_borrowed_projection(value) {
			return false
		}
		has_ident = true
	}
	return has_ident
}

// ownership_call_literal_borrows_elements selects shallow cleanup for an array or map
// literal of named elements.
pub fn (tc &TypeChecker) ownership_call_literal_borrows_elements(id flat.NodeId, typ Type) bool {
	if typ is Map {
		return tc.ownership_call_map_literal_borrows_values(id, typ)
	}
	return tc.ownership_call_array_literal_borrows_elements(id, typ)
}

// ownership_call_array_literal_borrows_elements selects shallow cleanup for an array
// literal of named elements whose lexical owners retain their storage.
pub fn (tc &TypeChecker) ownership_call_array_literal_borrows_elements(id flat.NodeId, typ Type) bool {
	if typ !is Array || !tc.ownership_type_requires_destruction(typ.elem_type) {
		return false
	}
	element_type := unalias_type(*typ.elem_type)
	if element_type !is Struct && element_type !is String && element_type !is Map {
		return false
	}
	node := tc.a.node(tc.ownership_unwrap_expr(id))
	if node.kind != .array_literal || node.children_count == 0 { return false }
	mut has_ident := false
	for i in 0 .. node.children_count {
		element := tc.a.child(node, i)
		kind := tc.a.node(tc.ownership_unwrap_expr(element)).kind
		// A string literal is static, so the array can borrow it too.
		if kind == .string_literal && element_type is String {
			continue
		}
		if unalias_type(tc.resolve_type(element)).source_type_id() != element_type.source_type_id() {
			return false
		}
		// An element of a map or an array, such as `features[name]`, is read without a copy.
		// Its container still owns it.
		if tc.ownership_array_literal_element_is_read(element) {
			has_ident = true
			continue
		}
		if kind != .ident || tc.ownership_expr_is_borrowed_projection(element) {
			return false
		}
		has_ident = true
	}
	return has_ident
}

fn (tc &TypeChecker) ownership_fn_declared_in_big_integer(name string) bool {
	if tc.compiler_vroot == '' { return false }
	declared_file := tc.fn_type_files[name] or { return false }
	expected_file := os.join_path(tc.compiler_vroot, 'vlib', 'math', 'big', 'integer.v')
	return os.real_path(declared_file) == os.real_path(expected_file)
}

// ownership_big_integer_method_borrows reports the operators of big.Integer and its str().
// They write the digits of the result through `unsafe` code, so their bodies do not prove
// that they only read the operands. The result is always a new digit array.
fn (tc &TypeChecker) ownership_big_integer_method_borrows(name string) bool {
	if !name.starts_with('big.Integer.') && !name.starts_with('math.big.Integer.') {
		return false
	}
	return name.all_after_last('.') in ['+', '-', '*', '/', '%', '==', '<', 'str']
		&& tc.ownership_fn_declared_in_big_integer(name)
}

// ownership_fresh_operator_result reports `a + b` with a struct operator that returns
// storage that is independent of its operands.
pub fn (tc &TypeChecker) ownership_fresh_operator_result(id flat.NodeId) bool {
	if isnil(tc.ownership) || !tc.valid_node_id(id) { return false }
	node := tc.a.node(tc.ownership_unwrap_expr(id))
	if node.kind != .infix || node.children_count != 2 { return false }
	op := match node.op {
		.plus { '+' }
		.minus { '-' }
		.mul { '*' }
		.div { '/' }
		.mod { '%' }
		else { return false }
	}
	// An alias can declare its own operator, so only a plain struct is resolved here.
	left := tc.resolve_type(tc.a.child(node, 0))
	if left !is Struct || !tc.ownership_type_requires_destruction(tc.resolve_type(id)) {
		return false
	}
	name := '${left.name()}.${op}'
	if tc.ownership_big_integer_method_borrows(name) { return true }
	decl := tc.visible_mutation_fn_decl(name, '') or { return false }
	return tc.ownership.temporary_summaries[decl.idx].independent_result
}

// ownership_array_literal_element_is_read reports `m[k]` or `a[i]`, where `m` is a map or `a`
// an array, read without `or`, a range or a gate.
fn (tc &TypeChecker) ownership_array_literal_element_is_read(id flat.NodeId) bool {
	node := tc.a.node(tc.ownership_unwrap_expr(id))
	if node.kind != .index || node.children_count != 2 || node.value == 'range'
		|| node.op == .gated_index {
		return false
	}
	base := unalias_type(unwrap_pointer(tc.resolve_type(tc.a.child(node, 0))))
	return base is Map || base is Array
}

// ownership_lowered_string_is_fresh handles calls introduced after source checking,
// such as the numeric conversion in println(i).
pub fn (tc &TypeChecker) ownership_lowered_string_is_fresh(name string) bool {
	if name in ['big.Integer.str', 'math.big.Integer.str'] {
		return tc.ownership_fn_declared_in_big_integer(name)
	}
	normalized := name.replace('__', '.')
	// `[]string.str` and `v_map_str` (the C helper behind the str() of a map)
	// build their result in a new string.
	return normalized in ['string.plus', 'string.clone', 'string.str', 'strconv.format_int',
		'strconv.format_uint', '[]string.str', 'v_map_str']
		|| (normalized.ends_with('.str') && ownership_primitive_string_receiver(normalized.all_before_last('.')))
}

fn ownership_primitive_string_receiver(name string) bool {
	return name in ['i8', 'i16', 'i32', 'int', 'i64', 'isize', 'u8', 'byte', 'u16', 'u32', 'u64',
		'uint', 'f32', 'f64', 'rune', 'bool', 'int_literal', 'float_literal']
}

// ownership_literal_fields_allocate reports whether every owning value inside the
// literal `id` is built by the literal itself: a string literal, an interpolation, a
// concatenation, a call or a nested literal. A projection such as `xs[0].s` or `it.s`
// names storage that another value still owns, so it does not qualify.
fn (tc &TypeChecker) ownership_literal_fields_allocate(id flat.NodeId, depth int) bool {
	if !tc.valid_node_id(id) || depth >= 48 { return false }
	node := tc.a.node(id)
	match node.kind {
		.paren, .expr_stmt, .field_init {
			return node.children_count == 1
				&& tc.ownership_literal_fields_allocate(tc.a.child(node, 0), depth + 1)
		}
		.struct_init, .array_literal, .array_init, .map_init {
			for i in 0 .. node.children_count {
				if !tc.ownership_literal_fields_allocate(tc.a.child(node, i), depth + 1) {
					return false
				}
			}
			return true
		}
		.string_literal, .string_interp, .infix, .call, .none_expr, .nil_literal {
			return true
		}
		else {
			return !tc.ownership_type_requires_destruction(tc.resolve_type(id))
		}
	}
}

// ownership_mapped_value_is_fresh determines whether the result array needs a copy.
pub fn (mut tc TypeChecker) ownership_mapped_value_is_fresh(id flat.NodeId, input u32) bool {
	source := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(source) { return false }
	node := tc.a.node(source)
	if node.kind == .string_literal || (node.kind != .call && tc.ownership_checked_fresh_string(source)) {
		return true
	}
	// A struct literal whose fields own new storage, such as `T{it.name.clone()}`, is
	// fresh. A clone of it would only copy that storage again. A field that projects
	// an existing value, such as `T{xs[0].s}`, still shares that value's storage.
	if node.kind == .struct_init && tc.ownership_literal_fields_allocate(source, 0)
		&& tc.ownership_independent_literal(source, tc.resolve_type(source).source_type_id()) {
		return true
	}
	if node.kind != .call { return tc.ownership_expr_creates_owned_value(source) }
	// Primitive str conversions are compiler intrinsics and may not have a
	// source declaration recorded (for example, literal receiver types).
	if node.children_count == 1 {
		callee := tc.a.child_node(node, 0)
		if callee.kind == .selector && callee.value == 'str' && callee.children_count == 1 {
			receiver := tc.a.child_node(callee, 0)
			if receiver.kind == .ident && receiver.value == 'it'
				&& ownership_primitive_string_receiver(flat.source_type_name(input)) {
				return true
			}
		}
	}
	if name := tc.resolved_call_name(source) {
		if tc.ownership_call_result_source_args(source).len > 0 { return false }
		if tc.ownership_builtin_fresh_copy_call_name(name) { return true }
	} else {
		// The implicit map variable may lack a checked receiver type until
		// lowering. Resolve only builtin copying methods from the source
		// element type, never a same-named free function or custom method.
		if node.children_count != 1 { return false }
		callee := tc.a.child_node(node, 0)
		if callee.kind != .selector || callee.children_count != 1
			|| callee.value !in ['str', 'bytes'] {
			return false
		}
		receiver := tc.a.child_node(callee, 0)
		if receiver.kind == .ident && receiver.value == 'it' {
			name := '${flat.source_type_name(input)}.${callee.value}'
			return tc.ownership_builtin_fresh_copy_call_name(name)
		}
		return tc.ownership_builtin_fresh_copy_call(*node, callee.value)
	}
	if unalias_type(tc.resolve_type(source)) is Struct {
		return tc.ownership_independent_call_storage(source, []flat.NodeId{})
	}
	return tc.ownership_checked_fresh_string(source) || tc.ownership_expr_creates_owned_value(source)
		|| tc.ownership_independent_call_storage(source, []flat.NodeId{})
}

// ownership_call_result_copies_params reports a function that returns parts of its
// by-value parameters, such as `return t.columns[i]`, and whose every return path gives
// the caller a value that it can free (see ownership_returns_copy_values).
fn (tc &TypeChecker) ownership_call_result_copies_params(id flat.NodeId, name string) bool {
	if isnil(tc.ownership) || !tc.autofree_mode { return false }
	key := tc.fn_ownership_names[name] or { name }
	st := tc.ownership
	if st.ownership_fn_returns_param[key].len > 0 || st.ownership_fn_return_params[key].len > 0
		|| st.ownership_fn_return_param_descs[key].len == 0 || !st.ownership_fns[key]
		|| 0 !in st.ownership_fn_return_slots[key] {
		return false
	}
	decl := tc.visible_mutation_fn_decl(name, '') or { return false }
	summary := st.temporary_summaries[decl.idx] or { return false }
	return summary.copies_result && summary.result_type == tc.resolve_type(id).source_type_id()
}

// ownership_call_result_copies_loop_value reports a function with an owned result that
// returns the value of a loop, as `for col in t.columns { ... return col }` does, and whose
// every return path gives the caller a value that it can free.
fn (tc &TypeChecker) ownership_call_result_copies_loop_value(id flat.NodeId, name string) bool {
	if !tc.autofree_mode || !tc.ownership_fn_returns_fresh_owned(name) { return false }
	decl := tc.visible_mutation_fn_decl(name, '') or { return false }
	summary := tc.ownership.temporary_summaries[decl.idx] or { return false }
	return summary.copies_loop_value && summary.result_type == tc.resolve_type(id).source_type_id()
}

// ownership_discarded_call_is_owned requires a positive return proof. A destructible
// type alone says nothing about who still owns the returned storage.
pub fn (tc &TypeChecker) ownership_discarded_call_is_owned(id flat.NodeId, name string) bool {
	if isnil(tc.ownership) { return false }
	if tc.ownership_autofree_array_removal(id) { return true }
	if name == '' { return false }
	key := tc.fn_ownership_names[name] or { name }
	st := tc.ownership
	if st.ownership_fn_returns_param[key].len > 0 || st.ownership_fn_return_params[key].len > 0 {
		return false
	}
	// Under -autofree a function that returns a part of a by-value parameter
	// returns a copy of it. When the result is owned (as an assignment of it
	// is), the discarded result is freed too.
	if st.ownership_fn_return_param_descs[key].len > 0 && !(tc.autofree_mode
		&& st.ownership_fns[key] && 0 in st.ownership_fn_return_slots[key]) {
		return false
	}
	// A struct or a wrapped payload may own only a subset of its fields.
	// Require the same whole-result proof as a temporary receiver.
	checked := tc.resolve_type(id)
	result := unalias_type(checked)
	if result !is Struct && result !is OptionType && result !is ResultType
		&& (tc.ownership_fn_returns_fresh_string(name) || tc.ownership_fn_returns_fresh_owned(name)
			|| tc.ownership_builtin_fresh_copy_call_name(name)) {
		return true
	}
	decl := tc.visible_mutation_fn_decl(name, '') or { return false }
	key_result := ownership_temporary_generic_result_key(flat.NodeId(decl.idx), checked.source_type_id())
	if proof := st.temporary_generic_results[key_result] { return proof }
	return st.temporary_summaries[decl.idx].independent_result
}

fn (tc &TypeChecker) ownership_call_declaration(call flat.NodeId) int {
	if !tc.valid_node_id(call) || tc.a.node(call).kind != .call { return -1 }
	name := tc.resolved_call_name(call) or { return -1 }
	decl := tc.visible_mutation_fn_decl(name, '') or { return -1 }
	return decl.idx
}

// ownership_collect_fresh_errors records in fresh_error_decls whether every error that a
// function can return is a new value that nothing else keeps, so an `or` block that only
// reads `err` can free it. It reads the body as it was written, so it must run before any body is
// lowered: the first transform collects every function, then calls
// ownership_finish_fresh_errors.
pub fn (mut tc TypeChecker) ownership_collect_fresh_errors(decl flat.NodeId) {
	if isnil(tc.ownership) || tc.ownership.fresh_errors_ready { return }
	node := tc.a.node(decl)
	if node.kind in [.lambda_expr, .cast_expr] {
		typ := unalias_type(tc.resolve_type(decl))
		if typ is FnType {
			signature := tc.ownership_fn_type_signature(typ) or { return }
			if node.kind == .cast_expr && node.children_count > 0 {
				// `Handler(handler)` is recorded where `handler` is declared.
				from := unalias_type(tc.resolve_type(tc.a.child(node, 0)))
				if from is FnType {
					if source := tc.ownership_fn_type_signature(from) {
						if source.params == signature.params && source.result == signature.result
							&& '?' !in source.params && source.result != '?' {
							return
						}
					}
				}
			}
			if node.kind == .lambda_expr && node.children_count > 0 {
				tc.ownership.fresh_error_decls[int(decl)] = tc.ownership_returned_errors_are_fresh(tc.a.child(node, int(node.children_count) - 1),
					signature.result == 'error', [int(decl)])
			}
			tc.ownership.fresh_error_values << OwnershipFnValue{int(decl), signature}
		} else if node.kind == .lambda_expr {
			// The body is the last child.
			tc.ownership.fresh_error_values << OwnershipFnValue{int(decl), OwnershipFnSignature{[]string{len: int(node.children_count) - 1, init: '?'}, '?'}}
		}
		return
	}
	tc.ownership.fresh_error_decls[int(decl)] = tc.ownership_fresh_errors_decl(int(decl))
	tc.ownership_note_fn_value(decl, node)
}

// OwnershipErrorSource is a function that a function can get an error from: a declaration, or, if
// `decl` is -1, every function that a function value of the type `signature` can be.
struct OwnershipErrorSource {
	decl      int
	signature OwnershipFnSignature
	method    string // If a method of an interface is called, only methods with this name count.
}

// OwnershipFnSignature describes a function type that can give an error. Types that are not simple
// have a common name, so a function can match more function values than it can be, but not fewer.
struct OwnershipFnSignature {
	params []string
	result string
}

// OwnershipFnValue is a function or a function literal that a function value can be.
struct OwnershipFnValue {
	decl      int
	signature OwnershipFnSignature
}

fn (a OwnershipFnSignature) matches(b OwnershipFnSignature) bool {
	if a.params.len != b.params.len || (a.result != b.result && '?' !in [a.result, b.result]) {
		return false
	}
	for i, param in a.params {
		if param != b.params[i] && '?' !in [param, b.params[i]] { return false }
	}
	return true
}

// ownership_signature_type_name gives the same name to a reference, a `mut` parameter and a value.
// `?` is a type that can be any other type.
fn (tc &TypeChecker) ownership_signature_type_name(typ Type) string {
	clean := unalias_type(unwrap_all_pointers(unalias_type(typ)))
	if clean is Void && typ !is Void { return '?' }
	if type_contains_unknown(clean) || tc.type_text_has_generic_placeholder(clean.source_type_id()) {
		return '?'
	}
	return if clean is Primitive || clean is String || clean is Void || clean is Struct
		|| clean is SumType || clean is Interface {
		clean.name()
	} else {
		'*'
	}
}

// ownership_signature_result_name returns none for a type that cannot give an error.
fn (tc &TypeChecker) ownership_signature_result_name(typ Type) ?string {
	clean := unalias_type(typ)
	if clean is ResultType { return tc.ownership_signature_type_name(clean.base_type) }
	if type_contains_unknown(clean) || tc.type_text_has_generic_placeholder(clean.source_type_id()) {
		return 'error'
	}
	if tc.ownership_type_is_error(clean) { return 'error' }
	return none
}

fn (tc &TypeChecker) ownership_fn_type_signature(typ FnType) ?OwnershipFnSignature {
	result := tc.ownership_signature_result_name(*typ.return_type)?
	return OwnershipFnSignature{typ.params.map(tc.ownership_signature_type_name(*it.typ)), result}
}

// ownership_note_fn_value records what a function value of the type of `node` can be. A method
// is recorded with and without its receiver, because `value.method` is a function value too.
fn (mut tc TypeChecker) ownership_note_fn_value(decl flat.NodeId, node &flat.Node) {
	if node.typ == 0 { return }
	name := checker_qualified_fn_name(tc.ownership_node_module(*node, ''), node.value)
	result_type := if node.kind == .fn_decl {
		tc.fn_ret_types[name] or { tc.parse_type(node.typ) }
	} else {
		*tc.parse_type(node.typ)
	}
	result := tc.ownership_signature_result_name(result_type) or { return }
	types := if node.kind == .fn_decl { tc.fn_param_types[name] or { []Type{} } } else { []Type{} }
	mut params := []string{}
	for i in 0 .. node.children_count {
		param := tc.child_of_kind(node, i, .param) or {
			// The captured variables of a function literal come first.
			if params.len == 0 && tc.a.child_node(node, i).kind == .ident { continue }
			break
		}
		params << if i < types.len {
			tc.ownership_signature_type_name(types[i])
		} else if param.typ == 0 {
			'?'
		} else {
			tc.ownership_signature_type_name(tc.parse_type(param.typ))
		}
	}
	tc.ownership.fresh_error_values << OwnershipFnValue{int(decl), OwnershipFnSignature{params, result}}
	if node.kind == .fn_decl && params.len > 0 && node.value.contains('.') {
		tc.ownership.fresh_error_values << OwnershipFnValue{int(decl), OwnershipFnSignature{params[1..], result}}
	}
}

// ownership_error_source_is_fresh reports whether `source` only gives new errors.
fn (tc &TypeChecker) ownership_error_source_is_fresh(source OwnershipErrorSource) bool {
	st := tc.ownership
	if source.decl >= 0 { return st.fresh_error_decls[source.decl] }
	mut found := false
	for value in st.fresh_error_values {
		if !value.signature.matches(source.signature) { continue }
		if source.method != '' && tc.a.node(flat.NodeId(value.decl)).value.all_after_last('.') != source.method {
			continue
		}
		if !st.fresh_error_decls[value.decl] { return false }
		found = true
	}
	return found
}

// ownership_fn_value_error_source returns the source of the errors of a call of a function value.
fn (tc &TypeChecker) ownership_fn_value_error_source(typ Type) ?OwnershipErrorSource {
	clean := unalias_type(unwrap_pointer(typ))
	if clean !is FnType { return none }
	return OwnershipErrorSource{
		decl:      -1
		signature: tc.ownership_fn_type_signature(clean as FnType)?
	}
}

// ownership_called_value_error_source returns the source of the errors of a call that has no
// declaration: of a function value, or of a method of an interface.
fn (tc &TypeChecker) ownership_called_value_error_source(call flat.NodeId) ?OwnershipErrorSource {
	node := tc.a.node(call)
	if node.kind != .call || node.children_count == 0 { return none }
	name := tc.resolved_call_name(call) or {
		return tc.ownership_fn_value_error_source(tc.expr_type(tc.a.child(node, 0))?)
	}
	params := tc.fn_param_types[name] or { return none }
	if params.len == 0 || unalias_type(unwrap_pointer(params[0])) !is Interface { return none }
	result := tc.ownership_signature_result_name(tc.fn_ret_types[name] or { return none })?
	return OwnershipErrorSource{
		decl:      -1
		signature: OwnershipFnSignature{params[1..].map(tc.ownership_signature_type_name(it)), result}
		method:    name.all_after_last('.')
	}
}

// ownership_fn_value_returns_fresh_errors reports a function type of which every function in the
// program returns only new errors.
pub fn (tc &TypeChecker) ownership_fn_value_returns_fresh_errors(typ Type) bool {
	if !tc.ownership_fresh_errors_ready() { return false }
	source := tc.ownership_fn_value_error_source(typ) or { return false }
	return tc.ownership_error_source_is_fresh(source)
}

// ownership_finish_fresh_errors marks the collected answers as complete. After it they are
// only read.
pub fn (mut tc TypeChecker) ownership_finish_fresh_errors() {
	if isnil(tc.ownership) || tc.ownership.fresh_errors_ready { return }
	mut st := tc.ownership_state()
	// An error starts in one of the functions, also if they call each other. So a function is
	// only wrong if it, or a function that it gets an error from, is wrong itself.
	for {
		mut changed := false
		for decl, sources in st.fresh_error_deps {
			if st.fresh_error_decls[decl]
				&& sources.any(!tc.ownership_error_source_is_fresh(it)) {
				st.fresh_error_decls[decl] = false
				changed = true
			}
		}
		if !changed { break }
	}
	st.fresh_errors_ready = true
}

// adopt_fresh_errors_from takes over the answers that `fork`, a transform fork of this checker,
// collected with ownership_collect_fresh_errors. The maps are shared, because the answers are
// only read after ownership_finish_fresh_errors, so `fork` must outlive the transform.
pub fn (mut tc TypeChecker) adopt_fresh_errors_from(fork &TypeChecker) {
	if isnil(tc.ownership) || !fork.ownership_fresh_errors_ready() { return }
	// A plain map assignment needs `unsafe`, because both states then use the same storage.
	unsafe {
		tc.ownership.fresh_error_decls = fork.ownership.fresh_error_decls
	}
	tc.ownership.fresh_errors_ready = true
}

// ownership_fresh_errors_ready reports whether ownership_finish_fresh_errors was called.
pub fn (tc &TypeChecker) ownership_fresh_errors_ready() bool {
	return !isnil(tc.ownership) && tc.ownership.fresh_errors_ready
}

// ownership_call_returns_fresh_errors reports a call of a function whose errors are new
// values (see ownership_collect_fresh_errors).
pub fn (tc &TypeChecker) ownership_call_returns_fresh_errors(call flat.NodeId) bool {
	if !tc.ownership_fresh_errors_ready() { return false }
	decl := tc.ownership_call_declaration(call)
	if decl >= 0 { return tc.ownership.fresh_error_decls[decl] }
	source := tc.ownership_called_value_error_source(call) or { return false }
	return tc.ownership_error_source_is_fresh(source)
}

// ownership_decl_returns_fresh_errors is ownership_call_returns_fresh_errors for a declaration,
// such as the generic function that a call specializes.
pub fn (tc &TypeChecker) ownership_decl_returns_fresh_errors(decl int) bool {
	return decl >= 0 && tc.ownership_fresh_errors_ready() && tc.ownership.fresh_error_decls[decl]
}

// ownership_fresh_errors_decl checks the errors that `decl` makes itself, and records in
// fresh_error_deps the functions that it gets other errors from. The body of a generic function
// does not tell the type of each value: in `fn fail[T](e T) !int { return e }` that depends on T.
// ownership_returned_errors_are_fresh rejects such a value.
fn (mut tc TypeChecker) ownership_fresh_errors_decl(decl int) bool {
	if !tc.valid_node_id(flat.NodeId(decl)) { return false }
	fn_node := tc.a.node(flat.NodeId(decl))
	if fn_node.kind !in [.fn_decl, .fn_literal] || fn_node.skip_ownership_drops()
		|| fn_node.typ == 0
		|| (fn_node.kind == .fn_decl
			&& tc.declaration_has_attribute(flat.NodeId(decl), 'manualfree')) {
		return false
	}
	clean := unalias_type(tc.parse_type(fn_node.typ))
	returns_error := tc.ownership_type_is_error(clean)
	if clean !is ResultType && !returns_error { return false }
	mut fresh := false
	for j in 0 .. fn_node.children_count {
		child := tc.a.child(fn_node, j)
		if tc.a.node(child).kind == .param { continue }
		fresh = true
		if !tc.ownership_errors_are_fresh(child, returns_error, [decl]) { return false }
	}
	return fresh
}

// ownership_generic_body_called_name returns the `f` of a call `f(x)` in the body of a generic
// function. The checker does not resolve the calls there.
fn (tc &TypeChecker) ownership_generic_body_called_name(call flat.NodeId, path []int) ?string {
	node := tc.a.node(call)
	if node.kind != .call || node.children_count == 0 || tc.resolved_call_name(call) != none
		|| !tc.ownership_proof_is_in_generic_body([flat.NodeId(path[0])]) {
		return none
	}
	callee := tc.a.child_node(node, 0)
	// A parameter or a variable with the name can hold any function.
	if callee.kind != .ident || tc.ownership_prescan_name_is_local(call, callee.value) or { true } {
		return none
	}
	return callee.value
}

fn (tc &TypeChecker) ownership_generic_body_call_declaration(call flat.NodeId, path []int) int {
	called := tc.ownership_generic_body_called_name(call, path) or { return -1 }
	// The errors of these depend on the message (see ownership_error_value_is_fresh).
	if called in ['error', 'error_with_code'] { return -1 }
	name := checker_qualified_fn_name(tc.ownership_node_module(*tc.a.node(call), ''), called)
	decl := tc.visible_mutation_fn_decl(name, '') or { return -1 }
	return decl.idx
}

// ownership_interp_has_text reports an interpolation with a part that is not a value, such as
// `'row \${i}'`. It always makes a new string.
fn (tc &TypeChecker) ownership_interp_has_text(node &flat.Node) bool {
	for i in 0 .. node.children_count {
		part := tc.a.child_node(node, i)
		if part.kind == .string_literal && part.value != '' { return true }
	}
	return false
}

// ownership_generic_body_calls_error reports a call of the builtin `error()` or
// `error_with_code()` in the body of a generic function.
fn (tc &TypeChecker) ownership_generic_body_calls_error(call flat.NodeId, path []int) bool {
	name := tc.ownership_generic_body_called_name(call, path) or { return false }
	return name in ['error', 'error_with_code'] && tc.ownership_fn_declared_in_builtin(name)
}

fn (mut tc TypeChecker) ownership_fresh_errors_call(call flat.NodeId, path []int) bool {
	mut decl := tc.ownership_call_declaration(call)
	if decl < 0 { decl = tc.ownership_generic_body_call_declaration(call, path) }
	mut source := OwnershipErrorSource{
		decl: decl
	}
	if decl < 0 {
		node := tc.a.node(call)
		if node.kind != .call || node.children_count == 0 { return false }
		source = tc.ownership_called_value_error_source(call) or { return false }
	}
	mut st := tc.ownership_state()
	st.fresh_error_deps[path[0]] << source
	return true
}

// ownership_note_called_value keeps the type of the function value that `call` calls, because the
// check of the errors runs after the scopes are closed.
fn (mut tc TypeChecker) ownership_note_called_value(call flat.NodeId) {
	if !tc.autofree_mode || isnil(tc.ownership) || tc.resolved_call_name(call) != none { return }
	node := tc.a.node(call)
	if node.kind != .call || node.children_count == 0 { return }
	callee := tc.a.child(node, 0)
	if tc.expr_type(callee) != none { return }
	typ := tc.resolve_type(callee)
	clean := unalias_type(unwrap_pointer(typ))
	if clean is FnType && tc.ownership_signature_result_name(*clean.return_type) != none {
		tc.remember_expr_type(callee, typ)
	}
}

// ownership_type_is_error reports the `IError` interface, a type that implements it, or a
// pointer to one of these.
fn (tc &TypeChecker) ownership_type_is_error(typ Type) bool {
	direct := unwrap_pointer(typ)
	clean := unwrap_pointer(unalias_type(direct))
	// A value of another interface can become an `IError` too.
	if clean is Interface { return true }
	// An alias can implement `IError` when its base type does not.
	impls := tc.ierror_impl_names()
	return direct.source_type_id() in impls || clean.source_type_id() in impls
}

// ownership_type_can_hold_error reports an option, or a sum type with an error variant.
fn (tc &TypeChecker) ownership_type_can_hold_error(typ Type) bool {
	clean := unalias_type(unwrap_pointer(unalias_type(typ)))
	if clean is OptionType { return true }
	if clean !is SumType { return false }
	variants := tc.sum_exhaustive_leaf_variants(clean.source_type_id(), 0)
	return variants.len == 0 || variants.any(tc.ownership_type_is_error(tc.parse_type(it)))
}

// ownership_errors_are_fresh checks each error that the statements at id return or
// propagate: `error()` or `error_with_code()` with a new message, a literal of an error
// type that shares nothing, or a call of a function whose errors are fresh.
fn (mut tc TypeChecker) ownership_errors_are_fresh(id flat.NodeId, returns_error bool, path []int) bool {
	if !tc.valid_node_id(id) { return true }
	node := tc.a.node(id)
	// A function literal is checked where it is called.
	if node.kind in [.fn_literal, .lambda_expr] { return true }
	if node.kind in [.spawn_expr, .comptime_if, .comptime_for, .asm_stmt] { return false }
	if node.kind == .or_expr && node.children_count > 0 {
		if node.value == '?' { return false }
		if node.value == '!' && !tc.ownership_fresh_errors_call(tc.a.child(node, 0), path) {
			return false
		}
	}
	if node.kind == .return_stmt && node.children_count == 1 {
		return tc.ownership_returned_errors_are_fresh(tc.a.child(node, 0), returns_error, path)
	}
	return tc.ownership_child_errors_are_fresh(node, returns_error, path)
}

fn (mut tc TypeChecker) ownership_child_errors_are_fresh(node &flat.Node, returns_error bool, path []int) bool {
	for i in 0 .. node.children_count {
		if !tc.ownership_errors_are_fresh(tc.a.child(node, i), returns_error, path) {
			return false
		}
	}
	return true
}

// ownership_returned_errors_are_fresh checks a returned value: it can be an error, a call
// whose result is forwarded with its error, an `if` or `match` that gives one of these, or
// a success value. A value of an unknown type can be any of them.
fn (mut tc TypeChecker) ownership_returned_errors_are_fresh(id flat.NodeId, returns_error bool, path []int) bool {
	value := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(value) { return false }
	node := tc.a.node(value)
	if node.kind in [.if_expr, .match_stmt] {
		if node.children_count < if node.kind == .if_expr { 3 } else { 2 } { return false }
		if !tc.ownership_child_errors_are_fresh(node, returns_error, path) {
			return false
		}
		for i in 1 .. node.children_count {
			branch := tc.a.child(node, i)
			tail := if tc.valid_node_id(branch) && tc.a.node(branch).kind == .if_expr {
				branch
			} else {
				tc.branch_tail_expr_id(branch)
			}
			// A branch without a value, such as one that ends in a `return`, was checked above.
			if tc.valid_node_id(tail) && tc.a.node(tail).kind != .return_stmt
				&& !tc.ownership_returned_errors_are_fresh(tail, returns_error, path) {
				return false
			}
		}
		return true
	}
	if node.kind == .block {
		// `return unsafe { f() }` returns the last expression of the block.
		tail := tc.branch_tail_expr_id(value)
		return tail != value && tc.ownership_child_errors_are_fresh(node, returns_error, path)
			&& tc.ownership_returned_errors_are_fresh(tail, returns_error, path)
	}
	if node.kind == .lock_expr { return false }
	typ := tc.resolve_type(value)
	// The type here is the declared one. After a smartcast such as `if o != none`, or `if s is
	// MyErr`, an option or a sum type can hold an error that someone else owns.
	if tc.ownership_type_can_hold_error(typ) { return false }
	// `return TextErr(s)` returns an error, though `s` itself is only a string.
	// In a generic body, the type of `error(...)` and of the `err` of an `or` block is not known.
	if returns_error || tc.ownership_type_is_error(typ)
		|| tc.ownership_type_is_error(tc.resolve_type(id))
		|| (node.kind == .ident && node.value == 'err' && tc.ownership_or_of_error(value) != none)
		|| tc.ownership_generic_body_calls_error(value, path) {
		return tc.ownership_error_value_is_fresh(value, path)
	}
	if type_contains_unknown(&typ) || tc.type_text_has_generic_placeholder(typ.source_type_id()) {
		return false
	}
	// The value itself can propagate an error, as in `return f()!`, so check it and not only
	// its children.
	if !tc.ownership_errors_are_fresh(value, returns_error, path) { return false }
	if unalias_type(typ) is ResultType {
		return tc.ownership_fresh_errors_call(value, path)
	}
	return true
}

// ownership_or_of_error returns the `f() or { ... }` that declares the `err` at `value`.
fn (tc &TypeChecker) ownership_or_of_error(value flat.NodeId) ?&flat.Node {
	mut id := value
	for {
		parent := tc.direct_parent_id(id)
		if !tc.valid_node_id(parent) { return none }
		node := tc.a.node(parent)
		if node.kind == .or_expr && node.children_count == 2 && node.value == ''
			&& tc.a.child(node, 1) == id {
			return node
		}
		// An `else` of an `if` that unwraps a value has its own `err`.
		if node.kind in [.fn_decl, .fn_literal, .lambda_expr]
			|| (node.kind == .if_expr && node.children_count > 0
				&& tc.a.child_node(node, 0).kind == .decl_assign) {
			return none
		}
		id = parent
	}
	return none
}

// ownership_or_error_only_leaves reports whether an `or` block only returns `err`, or reads its
// message or code. `is_value` is false for the base of a method call.
fn (tc &TypeChecker) ownership_or_error_only_leaves(id flat.NodeId, is_value bool) bool {
	if !tc.valid_node_id(id) { return true }
	node := tc.a.node(id)
	if node.kind == .ident && node.value == 'err' { return !is_value }
	if node.kind == .return_stmt && node.children_count == 1 {
		value := tc.a.child_node(node, 0)
		if value.kind == .ident && value.value == 'err' { return true }
	}
	for i in 0 .. node.children_count {
		child := tc.a.child(node, i)
		reads := i == 0 && (node.kind == .is_expr
			|| (node.kind == .selector && node.value in ['msg', 'code']))
		if !tc.ownership_or_error_only_leaves(child, !reads) { return false }
	}
	return true
}

fn (mut tc TypeChecker) ownership_error_value_is_fresh(id flat.NodeId, path []int) bool {
	value := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(value) { return false }
	node := tc.a.node(value)
	// An operand can propagate another error, as in `return MyErr{code: f()!}`.
	if !tc.ownership_child_errors_are_fresh(node, false, path) { return false }
	if node.kind == .prefix && node.op == .amp && node.children_count == 1
		&& tc.a.child_node(node, 0).kind == .struct_init {
		return tc.ownership_error_value_is_fresh(tc.a.child(node, 0), path)
	}
	if node.kind == .ident {
		if node.value == 'err' {
			if or_expr := tc.ownership_or_of_error(value) {
				return tc.ownership_or_error_only_leaves(tc.a.child(or_expr, 1), true)
					&& tc.ownership_fresh_errors_call(tc.a.child(or_expr, 0), path)
			}
		}
	}
	if node.kind == .struct_init {
		// The bodies are not lowered yet, so the check can look into the functions that
		// the literal calls, such as a helper that builds one of its fields.
		return tc.ownership_value_has_independent_storage(value, tc.resolve_type(value).source_type_id(),
			path.map(flat.NodeId(it)), 0)
	}
	if node.kind != .call || node.children_count < 2 { return false }
	if tc.ownership_generic_body_calls_error(value, path) {
		// The type of a value is not known here, and `'\${text}'` can be `text` itself. So the
		// message must be a new string for each type.
		message := tc.a.node(tc.call_arg_value(tc.a.child(node, 1)))
		return message.kind == .string_literal
			|| (message.kind == .string_interp && tc.ownership_interp_has_text(message))
	}
	name := tc.resolved_call_name(value) or { '' }
	if name in ['error', 'builtin.error', 'error_with_code', 'builtin.error_with_code'] {
		if !tc.ownership_fn_declared_in_builtin(name) { return false }
		// The error keeps its message, so the message must be a new string.
		message := tc.call_arg_value(tc.a.child(node, 1))
		return match tc.a.node(message).kind {
			.string_literal { true }
			.string_interp { tc.ownership_string_interp_allocates(message) }
			.ident { tc.ownership_local_error_message_is_fresh(message, path) }
			else {
				tc.ownership_fresh_argument(message, OwnershipTemporaryCallSpec{})
					&& tc.ownership_call_result_source_args(message).len == 0
			}
		}
	}
	return tc.ownership_fresh_errors_call(value, path)
}

// ownership_local_error_message_is_fresh reports whether the message in `return error(message)` is
// a local variable that owns a new string, and that nothing else in the function keeps.
fn (mut tc TypeChecker) ownership_local_error_message_is_fresh(message flat.NodeId, path []int) bool {
	if path.len == 0 { return false }
	name := tc.a.node(message).value
	mut scope := flat.NodeId(path.last())
	mut value := flat.empty_node
	// Follow the blocks from the function down to the message.
	for scope != message {
		mut next := flat.empty_node
		node := tc.a.node(scope)
		for i in 0 .. node.children_count {
			child := tc.a.child(node, i)
			if !tc.valid_node_id(child) { continue }
			if child == message || tc.ownership_node_contains(child, message, 0) {
				next = child
				continue
			}
			child_node := tc.a.node(child)
			if child_node.kind == .param && child_node.value == name { return false }
			if value == flat.empty_node && child_node.kind == .decl_assign
				&& child_node.children_count == 2 {
				local := tc.a.child_node(child_node, 0)
				if local.kind == .ident && local.value == name && !local.is_mut {
					value = tc.a.child(child_node, 1)
					continue
				}
			}
			if value != flat.empty_node
				&& !tc.ownership_param_does_not_escape(child, name, Type(string_), OwnershipBorrowWalk{}) {
				return false
			}
		}
		if next == flat.empty_node { return false }
		scope = next
	}
	return value != flat.empty_node && tc.ownership_value_has_independent_storage(value,
		tc.resolve_type(message).source_type_id(), path.map(flat.NodeId(it)), 0)
}

// ownership_temporary_projection_root identifies an independent owner that can be
// released after a projection is read or cloned.
pub fn (mut tc TypeChecker) ownership_temporary_projection_root(id flat.NodeId, spec OwnershipTemporaryCallSpec) ?flat.NodeId {
	mut source := id
	mut has_field := false
	for tc.valid_node_id(source) {
		node := tc.a.node(source)
		if node.kind == .selector && node.children_count == 1 {
			has_field = true
			source = tc.a.child(node, 0)
			continue
		}
		// An element of an array or a byte of a string, such as `f()[0]`.
		if node.kind == .index && node.children_count == 2 && node.value != 'range'
			&& node.op != .gated_index {
			base := unalias_type(tc.resolve_type(tc.a.child(node, 0)))
			if base is Array || base is String {
				has_field = true
				source = tc.a.child(node, 0)
				continue
			}
		}
		if node.kind == .paren && node.children_count == 1 {
			source = tc.a.child(node, 0)
			continue
		}
		break
	}
	if !has_field || !tc.ownership_temporary_call_is_fresh(source, spec) {
		return none
	}
	owner_type := unalias_type(tc.resolve_type(source))
	value_type := unalias_type(tc.resolve_type(id))
	if owner_type is Pointer || !tc.ownership_type_requires_destruction(owner_type) {
		return none
	}
	if tc.ownership_type_requires_destruction(value_type) {
		if value_type is Pointer
			|| tc.ownership_default_clone_missing_method(value_type) != none {
			return none
		}
	} else if !ownership_field_is_plain_number(value_type) && !tc.ownership_projection_is_container_length(id) {
		// Pointer and method-value projections can keep their owner's storage alive.
		return none
	}
	return source
}

fn (tc &TypeChecker) ownership_projection_is_container_length(id flat.NodeId) bool {
	node := tc.a.node(tc.ownership_unwrap_expr(id))
	if node.kind != .selector || node.value != 'len' || node.children_count != 1 {
		return false
	}
	base := unalias_type(tc.resolve_type(tc.a.child(node, 0)))
	return base is String || base is Array || base is Map || base is ArrayFixed
}

// ownership_independent_call_result checks the complete return value before receiver cleanup.
pub fn (mut tc TypeChecker) ownership_independent_call_result(id flat.NodeId) bool {
	return tc.ownership_independent_call_storage(id, []flat.NodeId{})
}

// ownership_type_has_no_storage reports whether a value of typ has no heap storage,
// so a byte copy of it is independent.
fn ownership_type_has_no_storage(typ Type) bool {
	return match unalias_type(typ) {
		Primitive, Char, Rune, Enum { true }
		else { false }
	}
}
