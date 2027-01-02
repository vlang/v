module transform

import v.flat { NodeId, Node }
import v.types

// Preserve earlier call effects only in a frame where consuming a narrow Result
// can remove the ordinary returned-provenance path. Scan the whole frame first:
// a call that retains a source before the consuming reader appears still needs
// the conservative pass.
enum ScalarResultReach {
	none
	narrow
	provenance
}

// scalar_result_reach classifies the narrow-scalar Result unwraps under `id`.
// `provenance` marks one whose source call can carry provenance from the caller;
// `narrow` marks one that cannot (see scalar_result_call_has_provenance).
fn (t &Transformer) scalar_result_reach(id NodeId) ScalarResultReach {
	node := t.a.node(id)
	if is_function_node(node.kind) { return .none }
	mut reach := t.scalar_result_unwrap_reach(id, node)
	if reach == .provenance { return .provenance }
	for i in 0 .. node.children_count {
		child_reach := t.scalar_result_reach(t.child(node, i))
		if child_reach == .provenance { return .provenance }
		if child_reach == .narrow { reach = .narrow }
	}
	return reach
}

// scalar_result_unwrap_reach classifies the node `id` alone: a narrow-scalar
// unwrap of a Result call, or `none`.
fn (t &Transformer) scalar_result_unwrap_reach(id NodeId, node &Node) ScalarResultReach {
	if node.kind !in [.or_expr, .cast_expr] || node.children_count == 0 { return .none }
	source := t.unwrap_parens(t.first_child(node))
	if t.a.node(source).kind != .call { return .none }
	result := types.unalias_type(t.tc.resolve_type(source))
	consumable := if result is types.Unknown {
		true
	} else if result is types.ResultType {
		success := t.tc.resolve_type(id)
		success is types.Unknown || (escape_call_result_is_scalar(success)
			&& !escape_scalar_result_can_encode_address(success))
	} else {
		false
	}
	if !consumable { return .none }
	return if t.scalar_result_call_has_provenance(source) {
		ScalarResultReach.provenance
	} else {
		ScalarResultReach.narrow
	}
}

// A resolved zero-argument function has no inputs whose provenance this unwrap
// could discard. Function values may hold captures, and methods have a receiver;
// an unresolved declaration must keep the conservative frame scan.
fn (t &Transformer) scalar_result_call_has_provenance(id NodeId) bool {
	call := t.a.node(id)
	if call.children_count != 1 {
		return true
	}
	summary := t.scalar_result_call_summary(id) or { return true }
	return summary.len != 0
}

// call_definitely_retains_any reports whether the callee of `id` may keep a
// pointer it is given. Only a V body that provably keeps every argument inside
// its own frame (or a known non-retaining C helper) answers false; an unresolved
// callee, an interface method, or any other opaque C call keeps the conservative
// frame-wide scan.
fn (mut t Transformer) call_definitely_retains_any(id NodeId, call Node) bool {
	if isnil(t.tc) || call.children_count == 0 { return false }
	name := t.call_name_for_node(id, call)
	mut param_types := t.call_param_types_for_node(name, call)
	mut is_variadic := t.call_is_variadic_for_node(name, call)
	if concrete := t.concrete_generic_call_param_types(id, call) {
		param_types = concrete.clone()
		is_variadic = is_variadic || t.concrete_generic_call_is_variadic(id, call)
	}
	offset := if t.call_is_selector_form(call) && t.concrete_generic_call_is_method(id) {
		1
	} else {
		t.call_param_offset_for_node(name, call, param_types)
	}
	callee := t.first_child_node(call)
	if is_selector(callee) && offset == 1 {
		receiver := t.first_child(callee)
		if !t.callee_base_is_not_a_runtime_value(receiver)
			&& t.call_definitely_retains_param(id, 0, 0) {
			return true
		}
	}
	for i in 1 .. call.children_count {
		arg_type := types.unalias_type(t.tc.resolve_type(t.child(call, i)))
		// An integer wide enough to hold an address (e.g. `u64(voidptr(&x))`)
		// can still carry the pointer into the callee.
		if arg_type !is types.Unknown && escape_type_is_scalar_value(arg_type)
			&& !escape_scalar_result_can_encode_address(arg_type) {
			continue
		}
		index := t.call_argument_param_index(call, i, offset, param_types.len, is_variadic)
		if index < 0 || t.call_definitely_retains_param(id, index, 0) {
			return true
		}
	}
	return false
}

// C helpers that read or fill the memory they are given but never keep a
// pointer to it. Every other C function may retain its pointer arguments.
const call_provenance_non_retaining_c_fns = ['memset', 'memcmp', 'strlen', 'strcmp', 'strncmp']

// call_definitely_retains_param reports whether parameter `index` of the callee
// of `id` may be kept somewhere that outlives the callee's frame. It answers
// false only for a V body (reachable in this AST) that stores, returns,
// captures, appends or hands the parameter nowhere, and memoizes each
// (declaration, parameter) pair. Anything it cannot read counts as retaining.
fn (mut t Transformer) call_definitely_retains_param(id NodeId, index int, depth int) bool {
	if isnil(t.tc) || index < 0 || depth > 8 { return true }
	call := t.a.node(id)
	name := t.call_name_for_node(id, *call)
	if name.starts_with('C.') {
		return name[2..] !in call_provenance_non_retaining_c_fns
	}
	decl := t.fixed_array_call_param_ref(name, *call, 0) or { return true }
	if !t.valid_node_id(NodeId(decl.decl)) { return true }
	fn_node := t.a.node(NodeId(decl.decl))
	if fn_node.kind != .fn_decl { return true }
	key := call_provenance_param_key(decl.decl, index)
	if cached := t.definite_retain_cache[key] { return cached }
	param := t.decl_param_name(decl.decl, index)
	if param.len == 0 { return true }
	mut retains := false
	mut has_body := false
	for j in 0 .. fn_node.children_count {
		body := t.child(fn_node, j)
		if t.a.node(body).kind == .param { continue }
		has_body = true
		if t.call_provenance_body_retains(body, param, depth) {
			retains = true
			break
		}
	}
	if !has_body {
		// A declaration without a V body (e.g. one implemented elsewhere) is opaque.
		retains = true
	}
	t.definite_retain_cache[key] = retains
	return retains
}

fn (t &Transformer) decl_param_name(decl int, index int) string {
	fn_node := t.a.node(NodeId(decl))
	mut current := 0
	for i in 0 .. fn_node.children_count {
		param := t.a.child_node(fn_node, i)
		if param.kind != .param { continue }
		if current == index { return param.value }
		current++
	}
	return ''
}

// call_provenance_body_retains walks one callee body looking for any way `param`
// can outlive the callee's frame. Every store, append or return of a value that
// can carry the parameter's address counts, whatever its target: a `mut` or
// reference parameter, the receiver, a pointer copied into a local, a channel,
// or a local that is later stored elsewhere can all reach storage that outlives
// the call.
fn (t &Transformer) call_provenance_body_retains(id NodeId, param string, depth int) bool {
	if !t.valid_node_id(id) || depth > 8 { return true }
	node := t.a.node(id)
	match node.kind {
		.assign, .selector_assign, .index_assign {
			if node.children_count == 2 {
				_, rhs_id := t.operands(node)
				if t.call_provenance_value_can_carry_param(rhs_id, param) {
					return true
				}
			}
		}
		.decl_assign {
			for i := 0; i + 1 < node.children_count; i += 2 {
				if t.call_provenance_value_can_carry_param(t.child(node, i + 1), param) {
					return true
				}
			}
		}
		.infix {
			// `arr << p` appends the pointer into an array that may outlive the call;
			// `ch <- p` (also as a `select` send arm) hands it to another thread.
			if node.op in [.left_shift, .arrow] && node.children_count == 2 {
				_, rhs_id := t.operands(node)
				if t.call_provenance_value_can_carry_param(rhs_id, param) {
					return true
				}
			}
		}
		.return_stmt {
			for i := 0; i < node.children_count; i++ {
				if t.call_provenance_value_can_carry_param(t.child(node, i), param) {
					return true
				}
			}
		}
		.fn_literal, .lambda_expr {
			// A nested body is another frame: only a capture keeps the pointer.
			return t.escape_fn_literal_capture_names(id).contains(param)
		}
		.spawn_expr {
			// The new thread (`spawn`/`go`) outlives the callee's frame: any use of
			// the parameter inside it keeps the pointer alive.
			if t.fixed_array_expr_mentions_param(id, param) { return true }
		}
		.call {
			if t.call_provenance_call_hands_param(id, param, depth) { return true }
		}
		else {}
	}
	for i := 0; i < node.children_count; i++ {
		if t.call_provenance_body_retains(t.child(node, i), param, depth) {
			return true
		}
	}
	return false
}

// call_provenance_value_can_carry_param reports whether the value of the
// expression may hold the parameter's address: it mentions the parameter and
// its type is not a scalar too narrow to encode an address. A narrow field read
// such as `p.flag` copies a number, but `usize(p)` or `u64(voidptr(p))` keeps it.
fn (t &Transformer) call_provenance_value_can_carry_param(id NodeId, param string) bool {
	if !t.fixed_array_expr_mentions_param(id, param) { return false }
	typ := types.unalias_type(t.tc.resolve_type(id))
	if typ is types.Unknown { return true }
	return !escape_type_is_scalar_value(typ) || escape_scalar_result_can_encode_address(typ)
}

// call_provenance_call_hands_param follows a call inside a callee body: the
// parameter reaches it as a receiver, an argument, or part of one.
fn (t &Transformer) call_provenance_call_hands_param(id NodeId, param string, depth int) bool {
	call := t.a.node(id)
	if call.children_count == 0 { return false }
	name := t.call_name_for_node(id, *call)
	mut param_types := t.call_param_types_for_node(name, *call)
	mut is_variadic := t.call_is_variadic_for_node(name, *call)
	if concrete := t.concrete_generic_call_param_types(id, *call) {
		param_types = concrete.clone()
		is_variadic = is_variadic || t.concrete_generic_call_is_variadic(id, *call)
	}
	offset := if t.call_is_selector_form(*call) && t.concrete_generic_call_is_method(id) {
		1
	} else {
		t.call_param_offset_for_node(name, *call, param_types)
	}
	callee := t.first_child_node(call)
	if is_selector(callee) {
		receiver := t.first_child(callee)
		if !t.callee_base_is_not_a_runtime_value(receiver)
			&& t.call_provenance_value_can_carry_param(receiver, param)
			&& t.call_definitely_retains_param(id, 0, depth + 1) {
			return true
		}
	}
	for i := 1; i < call.children_count; i++ {
		if !t.call_provenance_value_can_carry_param(t.child(call, i), param) { continue }
		index := t.call_argument_param_index(*call, i, offset, param_types.len, is_variadic)
		if index < 0 || t.call_definitely_retains_param(id, index, depth + 1) {
			return true
		}
	}
	return false
}

// These summaries rule out retaining a parameter's provenance through effects.
// An aggregate producer may return aliases: its caller still tracks that result.
// A narrow scalar Result can discard them only after handling its error locally.
// Storage-only borrow summaries cannot certify aliases held inside a value.
fn (mut t Transformer) prepare_call_provenance_borrow_params(summarised int, items []BorrowDeclItem, prescanned []CallProvenanceDeclSummary) {
	if summarised > 0 {
		for decl, summary in t.tc.transform_call_provenance_borrow_params {
			t.call_provenance_borrow_params[decl] = summary
		}
	}
	mut pending_decls := []int{}
	mut pending := []CallProvenancePending{}
	for i, item in items {
		// A summary reads nothing but its own declaration, so the helper threads
		// of the borrow prescan have made it already when they ran.
		if i < prescanned.len {
			t.call_provenance_borrow_params[item.decl.idx] = prescanned[i].borrows.clone()
			for entry in prescanned[i].pending {
				pending_decls << item.decl.idx
				pending << entry
			}
			continue
		}
		summary := t.call_provenance_decl_summary(item)
		t.call_provenance_borrow_params[item.decl.idx] = summary.borrows
		for entry in summary.pending {
			pending_decls << item.decl.idx
			pending << entry
		}
	}
	if pending.len > 0 {
		t.prove_call_provenance_pending(pending_decls, pending)
	}
}

// prove_call_provenance_pending proves the parameters whose only unproven uses
// were calls into other summaries, once those summaries are proven. Recursion
// leaves its parameters unproven: this is the least fixed point. Each entry
// counts its open dependencies on other pending entries, and proving an entry
// releases the entries waiting for it, so every edge is visited once.
fn (mut t Transformer) prove_call_provenance_pending(decls []int, pending []CallProvenancePending) {
	mut entry_of := map[u64]int{}
	for j, entry in pending {
		entry_of[call_provenance_param_key(decls[j], entry.index)] = j
	}
	mut dependents := [][]int{len: pending.len}
	mut remaining := []int{len: pending.len}
	mut queue := []int{}
	for j, entry in pending {
		for dependency in entry.dependencies {
			if target := entry_of[call_provenance_param_key(dependency.decl, dependency.index)] {
				dependents[target] << j
				remaining[j]++
				continue
			}
			if !t.call_provenance_dependency_proven(dependency) {
				// Neither proven nor pending: it never will be.
				remaining[j] = -1
				break
			}
		}
		if remaining[j] == 0 {
			queue << j
		}
	}
	for qi := 0; qi < queue.len; qi++ {
		j := queue[qi]
		mut summary := t.call_provenance_borrow_params[decls[j]] or { continue }
		if pending[j].index < summary.len {
			summary[pending[j].index] = true
			t.call_provenance_borrow_params[decls[j]] = summary
		}
		for dependent in dependents[j] {
			if remaining[dependent] <= 0 { continue }
			remaining[dependent]--
			if remaining[dependent] == 0 {
				queue << dependent
			}
		}
	}
}

fn call_provenance_param_key(decl int, index int) u64 {
	return (u64(u32(decl)) << 32) | u64(u32(index))
}

fn (t &Transformer) call_provenance_dependency_proven(dependency BorrowParamRef) bool {
	summary := t.call_provenance_borrow_params[dependency.decl] or { return false }
	return dependency.index >= 0 && dependency.index < summary.len && summary[dependency.index]
}

// CallProvenancePending is a parameter that is proven once the callee
// parameters it is handed to are: its other uses are all proven already.
struct CallProvenancePending {
	index        int
	dependencies []BorrowParamRef
}

// CallProvenanceDeclSummary is the call-provenance summary of one declaration.
struct CallProvenanceDeclSummary {
	borrows []bool
	pending []CallProvenancePending
}

// call_provenance_decl_summary is the summary of one declaration: for each
// parameter, whether its provenance cannot be retained through an effect.
// Parameters passed to other calls wait for their callees' summaries.
fn (mut t Transformer) call_provenance_decl_summary(item BorrowDeclItem) CallProvenanceDeclSummary {
	fn_node := t.a.node(NodeId(item.decl.idx))
	ret := t.parse_decl_param_type(fn_node.typ, item.decl.module, item.decl.file)
	returns_aliases := !scalar_result_is_narrow(ret)
	mut summary := []bool{len: item.nparams}
	mut pending := []CallProvenancePending{}
	mut index := 0
	for i in 0 .. fn_node.children_count {
		param := t.a.child_node(fn_node, i)
		if param.kind != .param { continue }
		if index >= summary.len { break }
		t.begin_borrow_param_mentions(BorrowCandidate{ decl: item.decl.idx, index: index, nparams: item.nparams, name: param.value }, fn_node)
		mut has_body := false
		mut proven := true
		mut dependencies := []BorrowParamRef{}
		for j in 0 .. fn_node.children_count {
			body := t.child(fn_node, j)
			if t.a.node(body).kind == .param { continue }
			has_body = true
			if !t.scalar_result_param_consumed(body, param.value, false, returns_aliases, mut
				dependencies)
			{
				proven = false
				break
			}
		}
		if has_body && proven {
			if dependencies.len == 0 {
				summary[index] = true
			} else {
				pending << CallProvenancePending{
					index:        index
					dependencies: dependencies
				}
			}
		}
		index++
	}
	return CallProvenanceDeclSummary{
		borrows: summary
		pending: pending
	}
}

fn scalar_result_is_narrow(typ types.Type) bool {
	ret := types.unalias_type(typ)
	if ret is types.ResultType {
		return escape_call_result_is_scalar(ret.base_type)
			&& !escape_scalar_result_can_encode_address(ret.base_type)
	}
	return false
}

// This deliberately bounded proof does not follow aliases or captures, and
// follows calls only into narrow Result callees or directly forwarded byte views.
// A producer may return aliases through a pure expression; callers track their
// provenance. Other uses only consume narrow reads or builtin container lengths.
fn (mut t Transformer) scalar_result_param_consumed(id NodeId, param string, storage bool, returns_aliases bool, mut dependencies []BorrowParamRef) bool {
	node := t.a.node(id)
	if !t.fixed_array_expr_mentions_param(id, param) { return true }
	if returns_aliases && node.kind == .return_stmt {
		if node.children_count == 1 {
			if receiver := t.forwarded_byte_view_receiver(t.first_child(node), param) {
				dependencies << receiver
				return true
			}
		}
		return t.scalar_result_return_is_pure(id, param, mut dependencies)
	}
	if returns_aliases && node.kind == .postfix && node.op in [.inc, .dec]
		&& node.children_count == 1 {
		target := t.first_child(node)
		typ := t.fixed_array_borrow_type(target) or { return false }
		return escape_type_is_scalar_value(typ)
			&& t.fixed_array_arg_hands_param_storage(target, param)
	}
	if node.kind in [.assign, .decl_assign, .selector_assign, .index_assign, .fn_literal, .lambda_expr,
		.spawn_expr, .for_stmt, .for_in_stmt, .comptime_for, .asm_stmt, .sql_expr, .lock_expr,
		.string_interp, .dump_expr, .in_expr] || (node.kind == .postfix && node.op in [
		.inc,
		.dec,
	]) {
		return false
	}
	if node.kind == .infix {
		typ := t.fixed_array_borrow_type(id) or { return false }
		if escape_call_result_is_scalar(typ) && !escape_scalar_result_can_encode_address(typ) {
			return t.scalar_result_return_is_pure(id, param, mut dependencies)
		}
	}
	if node.kind == .ident { return node.value != param || storage }
	if node.kind == .call {
		return t.scalar_result_call_consumes_param(id, param, mut dependencies)
	}
	if node.kind == .as_expr || node.kind == .struct_init
		|| node.kind == .assoc || node.kind == .array_literal || node.kind == .map_init {
		return false
	}
	if node.kind == .prefix && node.op == .amp { return false }
	if node.kind in [.selector, .index] || (node.kind == .prefix && node.op == .mul) {
		if node.children_count == 0 || node.value == 'range'
			|| (node.kind == .index && t.expr_is_overloaded_index_result(id)) {
			return false
		}
		if !storage {
			typ := t.fixed_array_borrow_type(id) or { return false }
			mut length := false
			if node.kind == .selector && node.value == 'len' {
				base := t.fixed_array_borrow_type(t.first_child(node)) or { return false }
				raw := types.unalias_type(types.unwrap_all_pointers(types.unalias_type(base)))
				length = raw is types.Array || raw is types.ArrayFixed || raw is types.String
					|| raw is types.Map
			}
			if !length && (!escape_type_is_scalar_value(typ)
				|| escape_scalar_result_can_encode_address(typ)) {
				return false
			}
		}
		if !t.scalar_result_param_consumed(t.first_child(node), param, true, returns_aliases, mut dependencies) {
			return false
		}
		for i in 1 .. node.children_count {
			if !t.scalar_result_param_consumed(t.child(node, i), param, false, returns_aliases, mut dependencies) {
				return false
			}
		}
		return true
	}
	if node.kind == .cast_expr {
		typ := t.fixed_array_borrow_type(id) or { return false }
		if typ is types.Alias || !escape_type_is_scalar_value(typ) || escape_scalar_result_can_encode_address(typ) {
			return false
		}
	}
	for i in 0 .. node.children_count {
		if !t.scalar_result_param_consumed(t.child(node, i), param, false, returns_aliases, mut dependencies) {
			return false
		}
	}
	return true
}

// A builtin byte view exposes the dynamic array's backing through the
// return value only. Restrict the proof to plain fields and integer offsets:
// user methods and calls computing an offset or length may retain the owner.
fn (t &Transformer) scalar_result_byte_view(id NodeId, call &Node, param string) bool {
	if call.children_count != 2 { return false }
	callee := t.first_child_node(call)
	if callee.kind != .selector || callee.value != 'vbytes' || callee.children_count != 1 {
		return false
	}
	name := t.tc.resolved_call_name(id) or { return false }
	if name !in ['byteptr.vbytes', 'byteptr__vbytes', 'u8.vbytes', 'u8__vbytes'] { return false }
	if !t.byte_view_count(t.child(call, 1), param) { return false }
	mut ptr := t.unwrap_parens(t.first_child(callee))
	for {
		node := t.a.node(ptr)
		typ := t.fixed_array_borrow_type(ptr) or { return false }
		if typ !is types.Pointer { return false }
		if !byte_view_u8(typ.base_type) { return false }
		if node.kind == .cast_expr && node.children_count == 1 {
			data := t.first_child_node(node)
			if data.kind != .selector || data.value != 'data' || data.children_count != 1 {
				return false
			}
			return t.byte_view_field(t.first_child(data), param)
		}
		if node.kind == .prefix && node.op == .amp && node.children_count == 1 {
			index := t.first_child_node(node)
			return index.kind == .index && index.value != 'range' && index.children_count == 2
				&& t.byte_view_count(t.child(index, 1), param)
				&& t.byte_view_field(t.first_child(index), param)
				&& !t.expr_is_overloaded_index_result(t.first_child(node))
		}
		if node.kind != .infix || node.op !in [.plus, .minus] || node.children_count != 2
			|| !t.byte_view_count(t.child(node, 1), param) {
			return false
		}
		ptr = t.unwrap_parens(t.first_child(node))
	}
	return false
}

fn (t &Transformer) byte_view_field(id NodeId, param string) bool {
	field := t.a.node(id)
	if field.kind != .selector || field.children_count != 1 { return false }
	owner := t.first_child_node(field)
	if owner.kind != .ident || owner.value != param { return false }
	array_type := t.fixed_array_borrow_type(id) or { return false }
	return array_type is types.Array && byte_view_u8(array_type.elem_type)
}

// In `return p.field.method()` the caller still tracks the returned view.
// Require a concrete method with no other inputs and a proven receiver summary
// so an unknown call or a method storing its receiver stays conservative.
fn (mut t Transformer) forwarded_byte_view_receiver(id NodeId, param string) ?BorrowParamRef {
	call := t.a.node(id)
	if call.kind != .call || call.children_count != 1 { return none }
	callee := t.first_child_node(call)
	if !is_selector(callee) { return none }
	base := t.first_child(callee)
	field := t.a.node(base)
	if !is_selector(field) { return none }
	owner := t.first_child_node(field)
	if owner.kind != .ident || owner.value != param { return none }
	receiver := t.fixed_array_borrow_type(base) or { return none }
	if receiver !is types.Struct { return none }
	name := t.tc.resolved_call_name(id) or { return none }
	decl := t.call_param_types_decl_index[name] or { return none }
	fn_node := t.a.node(NodeId(decl.idx))
	result := t.parse_decl_param_type(fn_node.typ, decl.module, decl.file)
	if result !is types.OptionType { return none }
	payload := result.base_type
	if payload !is types.Array || !byte_view_u8(payload.elem_type) { return none }
	params := t.call_param_types_from_decl(name) or { return none }
	if params.len != 1 || t.call_param_offset(name, *call, params) != 1 { return none }
	return BorrowParamRef{ decl: decl.idx, index: 0 }
}

fn byte_view_u8(typ &types.Type) bool {
	return typ is types.Primitive && typ.props.has(.integer) && typ.props.has(.unsigned) && typ.size == 8
}

fn (t &Transformer) byte_view_count(id NodeId, param string) bool {
	node := t.a.node(id)
	if node.kind == .int_literal { return true }
	if node.kind != .selector || node.children_count != 1 { return false }
	owner := t.first_child_node(node)
	if owner.kind != .ident || owner.value != param { return false }
	typ := t.fixed_array_borrow_type(id) or { return false }
	return typ is types.Primitive && typ.props.has(.integer)
}

// Returning a value exports provenance through the result, not through an
// independent side effect. Reject captures, overloaded operations and calls
// except for proven builtin byte views and narrow Result callees.
fn (mut t Transformer) scalar_result_return_is_pure(id NodeId, param string, mut dependencies []BorrowParamRef) bool {
	if !t.fixed_array_expr_mentions_param(id, param) { return true }
	node := t.a.node(id)
	if node.kind == .call {
		if t.scalar_result_byte_view(id, node, param) { return true }
		return t.scalar_result_call_consumes_param(id, param, mut dependencies)
	}
	// A loop binds aliases of the parameter's contents to names that later
	// statements can store without mentioning the parameter again.
	if node.kind in [.fn_literal, .lambda_expr, .spawn_expr, .assign, .decl_assign, .selector_assign,
		.index_assign, .lock_expr, .sql_expr, .asm_stmt, .string_interp, .dump_expr, .in_expr,
		.for_stmt, .for_in_stmt, .comptime_for] {
		return false
	}
	if node.kind == .index && t.expr_is_overloaded_index_result(id) { return false }
	if node.kind == .infix || node.kind == .cast_expr {
		for i in 0 .. node.children_count {
			typ := t.fixed_array_borrow_type(t.child(node, i)) or { return false }
			if typ is types.Alias || typ is types.Enum
				|| (node.kind == .infix && !escape_type_is_scalar_value(typ)) {
				return false
			}
		}
	}
	for i in 0 .. node.children_count {
		if !t.scalar_result_return_is_pure(t.child(node, i), param, mut dependencies) {
			return false
		}
	}
	return true
}

// Only a resolved, direct C call can use the declaration author's promise.
fn (t &Transformer) c_noescape_summary(id NodeId, call &Node) ?[]bool {
	if t.tc.c_noescape_params.len == 0 { return none }
	name := t.tc.resolved_call_name(id) or { return none }
	summary := t.tc.c_noescape_params[name] or { return none }
	if call.children_count != summary.len + 1 { return none }
	return summary
}

// scalar_result_call_consumes_param accepts a direct call whose declared result
// is a narrow scalar Result when every argument mentioning `param` is a pure
// expression handed to a callee parameter. The success value cannot carry an
// address, and the callee's own summary, recorded as a dependency, proves that
// neither its effects nor its error retain the argument.
fn (mut t Transformer) scalar_result_call_consumes_param(id NodeId, param string, mut dependencies []BorrowParamRef) bool {
	call := t.a.node(id)
	if call.children_count == 0 { return false }
	if summary := t.c_noescape_summary(id, call) {
		for i in 1 .. call.children_count {
			arg := t.child(call, i)
			if !t.fixed_array_expr_mentions_param(arg, param) { continue }
			if !summary[i - 1] || !t.scalar_result_return_is_pure(arg, param, mut dependencies) {
				return false
			}
		}
		return true
	}
	// Most calls do not return a narrow Result: reject them before resolving.
	result := t.fixed_array_borrow_type(id) or { return false }
	if !scalar_result_is_narrow(result) { return false }
	callee := t.a.node(t.first_child(call))
	if callee.kind == .ident {
		if callee.value == param { return false }
	} else if !is_selector(callee) {
		return false
	}
	name := t.call_name_for_node(id, *call)
	// The reference also rules out local function values that shadow the name.
	ref := t.fixed_array_call_param_ref(name, *call, 0) or { return false }
	decl := t.call_param_types_decl_index[name] or { return false }
	params := t.call_param_types_from_decl(name) or { return false }
	if t.call_is_variadic_for_node(name, *call) { return false }
	fn_node := t.a.node(NodeId(decl.idx))
	// The callee's summary was made for this declared result (see
	// call_provenance_decl_summary); a generic `!T` can return its arguments.
	if !scalar_result_is_narrow(t.parse_decl_param_type(fn_node.typ, decl.module, decl.file)) {
		return false
	}
	offset := t.call_param_offset(name, *call, params)
	if call.children_count - 1 + offset != params.len { return false }
	mut first := 1
	if callee.kind == .selector {
		base := t.first_child(callee)
		if !t.callee_base_is_not_a_runtime_value(base) {
			// Only a concrete struct method has the declaration's body. A function
			// field or an interface method dispatches to an unknown body.
			base_type := types.unalias_type(types.unwrap_all_pointers(types.unalias_type(t.tc.resolve_type(base))))
			if offset != 1 || base_type !is types.Struct { return false }
			if t.fixed_array_expr_mentions_param(base, param) {
				if t.struct_field_name_may_exist(callee.value)
					&& t.receiver_selector_is_fn_field(t.normalize_type_alias(t.trim_pointer_type(t.lvalue_type(base))), callee.value) {
					return false
				}
				first = 0
			}
		}
	}
	for i in first .. call.children_count {
		arg_id := if i == 0 { t.first_child(callee) } else { t.child(call, i) }
		if !t.fixed_array_expr_mentions_param(arg_id, param) { continue }
		arg := t.a.node(arg_id)
		if arg.is_mut || arg.kind == .field_init || t.call_arg_is_spread(arg_id) { return false }
		if !t.scalar_result_return_is_pure(arg_id, param, mut dependencies) { return false }
		dependencies << BorrowParamRef{
			decl:  ref.decl
			index: if i == 0 { 0 } else { i - 1 + offset }
		}
	}
	return true
}

// A resolved declaration is usable only for direct calls and concrete methods.
// Function fields, interfaces and local function values do not identify a body.
fn (t &Transformer) scalar_result_call_summary(id NodeId) ?[]bool {
	call := t.a.node(id)
	if !is_call(call) { return none }
	if summary := t.c_noescape_summary(id, call) { return summary }
	name := t.call_name_for_node(id, *call)
	decl := t.fixed_array_call_param_ref(name, *call, 0) or { return none }
	params := t.call_param_types_decl_cache[decl.decl] or { return none }
	callee := t.first_child_node(call)
	offset := t.call_param_offset(name, *call, params)
	if callee.kind == .selector {
		if callee.children_count == 0 { return none }
		base := t.first_child(callee)
		if !t.callee_base_is_not_a_runtime_value(base) {
			base_type := types.unalias_type(types.unwrap_all_pointers(types.unalias_type(t.tc.resolve_type(base))))
			if offset != 1 || base_type !is types.Struct { return none }
		}
	} else if callee.kind != .ident {
		return none
	}
	if call.children_count - 1 + offset != params.len { return none }
	return t.call_provenance_borrow_params[decl.decl] or { return none }
}

fn (t &Transformer) scalar_result_literal_arg(id NodeId) bool {
	node := t.a.node(t.unwrap_parens(id))
	return node.kind in [.int_literal, .float_literal, .bool_literal, .char_literal, .string_literal,
		.nil_literal, .none_expr, .enum_val]
}

fn (t &Transformer) scalar_result_call_borrows_arguments(id NodeId) bool {
	call := t.a.node(id)
	summary := t.scalar_result_call_summary(id) or { return false }
	offset := summary.len - (call.children_count - 1)
	if offset == 1 && !summary[0] { return false }
	for i in 1 .. call.children_count {
		if !summary[i - 1 + offset] && !t.scalar_result_literal_arg(t.child(call, i)) {
			return false
		}
	}
	return true
}

fn (t &Transformer) call_provenance_known_borrow(id NodeId, call Node) bool {
	if t.escape_call_is_allocation_helper(id, call) { return true }
	if call.children_count != 6 { return false }
	callee := t.first_child_node(call)
	if callee.kind != .selector || callee.value != 'GC_get_heap_usage_safe'
		|| callee.children_count != 1 {
		return false
	}
	base := t.first_child_node(callee)
	// libgc only fills these five numeric outputs; it never stores their pointers.
	// Keep gc_heap_usage's measurement itself free of heap promotion.
	return base.kind == .ident && base.value == 'C'
		&& t.call_name_for_node(id, call) == 'C.GC_get_heap_usage_safe'
}

// Effects happen even when a later pure scalar call discards the inner call's
// provenance. Preserve unproven argument sources when the call is evaluated.
fn (mut t Transformer) mark_call_provenance_argument_escapes(id NodeId, call Node, amp_sources map[string][]string, ptr_aliases map[string]string, reference_backing_sources map[string][]string) {
	if t.call_provenance_known_borrow(id, call) { return }
	if !t.preserve_call_provenance
		&& !(t.narrow_scalar_result_in_frame && t.call_definitely_retains_any(id, call)) {
		return
	}
	summary := t.scalar_result_call_summary(id) or { []bool{} }
	name := t.call_name_for_node(id, call)
	mut param_types := t.call_param_types_for_node(name, call)
	mut is_variadic := t.call_is_variadic_for_node(name, call)
	if concrete := t.concrete_generic_call_param_types(id, call) {
		param_types = concrete.clone()
		is_variadic = is_variadic || t.concrete_generic_call_is_variadic(id, call)
	}
	offset := if t.call_is_selector_form(call) && t.concrete_generic_call_is_method(id) {
		1
	} else {
		t.call_param_offset_for_node(name, call, param_types)
	}
	variadic := if is_variadic && param_types.len > 0 && param_types[param_types.len - 1] is types.Array {
		param_types.len - 1
	} else {
		-1
	}
	callee_id := t.first_child(call)
	callee := t.a.node(callee_id)
	if summary.len == 0 {
		// Invoking a function value can export its captures independently of its
		// explicit arguments. Read the current aliases before later reassignments.
		for source in t.escape_aggregate_address_sources(callee_id, amp_sources, ptr_aliases) {
			t.escaping_amp_sources[source] = true
		}
	}
	if is_selector(callee) {
		receiver := t.first_child(callee)
		if !t.callee_base_is_not_a_runtime_value(receiver)
			&& (summary.len == 0 || offset != 1 || !summary[0]) {
			for source in t.escape_aggregate_address_sources(receiver, amp_sources, ptr_aliases) {
				t.escaping_amp_sources[source] = true
			}
			// A storage-only proof protects named locals whose aggregate provenance
			// is recorded above. Reference iteration bindings and dereferences need
			// conservative address provenance to preserve their embedded aliases.
			// Interface dispatch passes the object, never the header's address, and an
			// ordinary pointer receiver passes its value, never its own address. Reference
			// iteration instead needs its delayed backing sources propagated.
			if (types.unalias_type(t.tc.resolve_type(receiver)) !in [types.Interface, types.Pointer]
				|| t.call_provenance_reference_iteration_operand(receiver, reference_backing_sources))
				&& t.method_receiver_is_reference(id, receiver, callee.value)
				&& !(t.call_provenance_storage_borrow_operand(receiver, reference_backing_sources)
					&& t.escape_call_storage_borrow(id, call).borrows(0)) {
				for source in t.escape_address_sources(receiver, amp_sources, ptr_aliases) {
					t.escaping_amp_sources[source] = true
				}
			}
		}
	}
	for i in 1 .. call.children_count {
		index := t.call_argument_param_index(call, i, offset, param_types.len, is_variadic)
		if index >= 0 && index < summary.len && summary[index] { continue }
		argument := t.child(call, i)
		// An explicit `&local` handed to a storage-borrowing parameter is the
		// implicit reference below spelled out: the callee keeps no reference to
		// the local, but pointers held inside it may still be retained.
		// The frame must take the local's address nowhere else: an alias taken
		// elsewhere (`q := &local`) may be stored where the scan cannot see it.
		mut payload := argument
		explicit := t.a.node(t.fixed_array_unwrap_arg(argument))
		if explicit.kind == .prefix && explicit.op == .amp && explicit.children_count == 1 {
			if root := t.escape_storage_borrow_root(t.first_child(explicit)) {
				if !t.call_provenance_reference_iteration_operand(root, reference_backing_sources)
					&& t.escape_call_storage_borrow(id, call).borrows(i)
					&& t.address_taken_only_as_call_argument(root) {
					payload = root
				}
			}
		}
		for source in t.escape_aggregate_address_sources(payload, amp_sources, ptr_aliases) {
			t.escaping_amp_sources[source] = true
		}
		actual := t.a.node(argument)
		param_type := call_argument_param_type(param_types, index, variadic) or { types.Type(types.Unknown{}) }
		implicit_reference := call_provenance_pointer_depth(param_type) >
			call_provenance_pointer_depth(t.tc.resolve_type(argument))
		if !actual.is_mut && !implicit_reference { continue }
		if t.call_provenance_storage_borrow_operand(argument, reference_backing_sources)
			&& t.escape_call_storage_borrow(id, call).borrows(i) {
			continue
		}
		if field_root := t.call_provenance_storage_borrow_field_root(argument, reference_backing_sources) {
			if t.escape_call_storage_borrow(id, call).borrows(i) {
				// `mut v.field` addresses storage inside the value local `v`, and the
				// callee keeps no copy of that address. Only what `v` already refers to
				// can still escape through the callee's effects.
				for source in escape_alias_sources(field_root, amp_sources, ptr_aliases) {
					t.escaping_amp_sources[source] = true
				}
				continue
			}
		}
		for source in t.escape_address_sources(argument, amp_sources, ptr_aliases) {
			t.escaping_amp_sources[source] = true
		}
	}
}

// call_provenance_storage_borrow_field_root returns `v` for an operand `v.a.b` that
// projects struct fields held by value out of the value local `v`, so its address lies
// inside `v`'s own storage. Pointer bases, indexes and loop bindings are rejected.
fn (t &Transformer) call_provenance_storage_borrow_field_root(id NodeId, reference_backing_sources map[string][]string) ?string {
	if isnil(t.tc) { return none }
	mut current := t.fixed_array_unwrap_arg(id)
	if t.a.node(current).kind != .selector { return none }
	for {
		node := t.a.node(current)
		if node.kind == .ident {
			name := node.value_text()
			if name.len == 0 || name in reference_backing_sources
				|| escape_type_is_pointer(t.tc.resolve_type(current)) {
				return none
			}
			return name
		}
		if !is_selector(node)
			|| t.method_value_has_pointer_receiver(current) {
			return none
		}
		current = t.fixed_array_unwrap_arg(t.first_child(node))
		// A field reached through a pointer lies in the pointee, not in `v`.
		if escape_type_is_pointer(t.tc.resolve_type(current)) { return none }
	}
	return none
}

// FrameAddressUses lists, for the frame being scanned for escapes, the locals
// whose address is taken other than as a direct call argument. It is built on
// first use: only an explicit `&local` argument to a borrowing call needs it.
struct FrameAddressUses {
	body_ids []NodeId
mut:
	ready bool
	other map[string]bool
}

// address_taken_only_as_call_argument reports whether every `&` of the local
// named by `id`, or of storage inside it, is a direct call argument.
fn (mut t Transformer) address_taken_only_as_call_argument(id NodeId) bool {
	if !t.frame_address_uses.ready {
		mut other := map[string]bool{}
		for body_id in t.frame_address_uses.body_ids {
			t.collect_non_argument_addresses(body_id, false, mut other)
		}
		t.frame_address_uses.other = other
		t.frame_address_uses.ready = true
	}
	return t.a.node(t.fixed_array_unwrap_arg(id)).value_text() !in t.frame_address_uses.other
}

// collect_non_argument_addresses records the root local of every `&local`,
// `&local.field` or `&local[i]` that is not a direct call argument.
fn (t &Transformer) collect_non_argument_addresses(id NodeId, call_argument bool, mut other map[string]bool) {
	if !t.valid_node_id(id) { return }
	node := t.a.node(id)
	if node.kind in [.paren, .expr_stmt, .block] && node.children_count == 1 {
		t.collect_non_argument_addresses(t.first_child(node), call_argument, mut other)
		return
	}
	if node.kind == .prefix && node.op == .amp && node.children_count == 1 && !call_argument {
		mut root := t.fixed_array_unwrap_arg(t.first_child(node))
		for t.a.node(root).kind in [.selector, .index] && t.a.node(root).children_count > 0 {
			root = t.fixed_array_unwrap_arg(t.child(t.a.node(root), 0))
		}
		if t.a.node(root).kind == .ident {
			other[t.a.node(root).value_text()] = true
		}
	}
	for i in 0 .. node.children_count {
		t.collect_non_argument_addresses(t.child(node, i), node.kind == .call && i > 0, mut
			other)
	}
}

// call_provenance_storage_borrow_operand excludes indirect values and loop bindings
// whose payload aliases are only represented by delayed backing-source propagation.
fn (t &Transformer) call_provenance_storage_borrow_operand(id NodeId, reference_backing_sources map[string][]string) bool {
	if !t.escape_storage_borrow_ident(id) { return false }
	return !t.call_provenance_reference_iteration_operand(id, reference_backing_sources)
}

fn (t &Transformer) call_provenance_reference_iteration_operand(id NodeId, reference_backing_sources map[string][]string) bool {
	operand := t.a.node(t.fixed_array_unwrap_arg(id))
	return operand.kind == .ident && operand.value_text() in reference_backing_sources
}

fn call_provenance_pointer_depth(typ types.Type) int {
	mut current := types.unalias_type(typ)
	mut depth := 0
	for current is types.Pointer {
		depth++
		current = types.unalias_type(current.base_type)
	}
	return depth
}
