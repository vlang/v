module transform

import v.flat
import v.types

fn (mut t Transformer) autofree_call_cleanup_types(id flat.NodeId, call flat.Node) []u32 {
	if isnil(t.tc) || !t.tc.autofree_mode || t.cur_fn_manualfree || t.in_spawn_expr
		|| call.children_count == 0
		|| (t.tc.resolved_call_name(id) == none && int(id) !in t.generic_call_spec_cache) {
		return []u32{}
	}
	name := t.call_name_for_node(id, call)
	mut params := t.call_param_types_for_node(name, call)
	mut variadic := t.call_is_variadic_for_node(name, call)
	if concrete := t.concrete_generic_call_param_types(id, call) {
		params = concrete.clone()
		variadic = variadic || t.concrete_generic_call_is_variadic(id, call)
	}
	offset := if t.call_is_selector_form(call) && t.concrete_generic_call_is_method(id) {
		1
	} else {
		t.call_param_offset_for_node(name, call, params)
	}
	return t.autofree_call_arg_types(id, call, name, params, offset, if variadic { 0 } else { -1 })
}

// An unnamed fresh argument still needs an owner when a callee only reads it or
// stores an independent clone. Resolve generic parameters before proving that
// none of the temporary's storage is retained or returned by the callee.
fn (mut t Transformer) autofree_call_arg_types(id flat.NodeId, call flat.Node, name string, params []types.Type, offset int, variadic int) []u32 {
	if isnil(t.tc) || !t.tc.autofree_mode || t.in_spawn_expr || variadic >= 0
		|| int(call.children_count) - 1 + offset != params.len {
		return []u32{}
	}
	mut receiver := flat.empty_node
	if offset == 1 {
		if selector_id := t.call_selector_callee_id(call) {
			selector := t.a.node(selector_id)
			if selector.children_count > 0 {
				receiver = t.a.child(selector, 0)
			}
		}
	}
	mut result := []u32{len: int(call.children_count)}
	// Slot zero describes the receiver nested inside the callee selector.
	for i in 0 .. call.children_count {
		if i == 0 && int(receiver) < 0 { continue }
		param_index := if i == 0 { 0 } else { i - 1 + offset }
		arg := if i == 0 { receiver } else { t.a.child(&call, i) }
		arg_type := t.tc.resolve_type(arg)
		if params[param_index] is types.Pointer || arg_type is types.Unknown
			|| arg_type.source_type_id() != params[param_index].source_type_id()
			|| !t.tc.ownership_type_requires_destruction(arg_type)
			|| !t.autofree_call_arg_is_fresh(arg) {
			continue
		}
		mut borrows_source := false
		for source in t.tc.ownership_call_result_source_args(arg) {
			// A constructor can copy numeric inputs into its fresh storage without
			// borrowing them, as in Num{digits: [x]}. Keep non-scalar sources alive.
			if i != 0 || !escape_type_is_scalar_value(t.tc.resolve_type(source)) {
				borrows_source = true
				break
			}
		}
		if borrows_source { continue }
		// The builtin split copies every part into an allocating substring. Other
		// string methods can return views, so do not infer this from the type alone.
		if i == 0 && arg_type is types.String && name == 'string.split' {
			file := t.tc.fn_type_files[name] or { '' }
			source := (t.a.cached_header_sources[file] or { file }).replace('\\', '/')
			if source.starts_with('vlib/builtin/') || source.contains('/vlib/builtin/') {
				result[i] = arg_type.source_type_id()
				continue
			}
		}
		// Builder copies these string arguments into its own array; neither method
		// keeps the source buffer. Do not infer this contract for user methods.
		if arg_type is types.String && param_index > 0
			&& name in ['strings.Builder.write_string', 'strings.Builder.write_string2'] {
			file := t.tc.fn_type_files[name] or { '' }
			source := (t.a.cached_header_sources[file] or { file }).replace('\\', '/')
			if source.starts_with('vlib/strings/') || source.contains('/vlib/strings/') {
				result[i] = arg_type.source_type_id()
				continue
			}
		}
		// Returning an addressable scalar can implicitly take its address. Such
		// results must keep the receiver alive even without an explicit `&` node.
		if i == 0 && !t.autofree_receiver_result_is_value(t.tc.resolve_type(id)) {
			continue
		}
		mut declaration := flat.empty_node
		if spec := t.generic_call_spec_cache[int(id)] {
			decls := t.cached_generic_fn_decls()
			if decl := decls[spec.decl_key] {
				declaration = decl.id
			}
		} else if decl := t.fixed_array_call_param_ref(name, call, param_index) {
			declaration = flat.NodeId(decl.decl)
		}
		if int(declaration) < 0 || int(declaration) >= t.a.nodes.len {
			continue
		}
		fn_node := t.a.node(declaration)
		mut parameter := ''
		mut current := 0
		for j in 0 .. fn_node.children_count {
			child := t.a.child_node(fn_node, j)
			if child.kind != .param { continue }
			if current == param_index {
				if !child.is_mut && child.op != .amp { parameter = child.value }
				break
			}
			current++
		}
		if parameter == '' { continue }
		mut has_body := false
		mut borrows := true
		for j in 0 .. fn_node.children_count {
			body := t.a.child(fn_node, j)
			if t.a.node(body).kind == .param { continue }
			has_body = true
			if !t.autofree_param_does_not_escape(body, parameter, params[param_index], i == 0) {
				borrows = false
				break
			}
		}
		if has_body && borrows {
			result[i] = arg_type.source_type_id()
		}
	}
	return result
}

fn (t &Transformer) autofree_receiver_result_is_value(typ types.Type) bool {
	mut seen := map[u32]bool{}
	return t.autofree_receiver_value_type(typ, mut seen)
}

// Aggregate value slots can implicitly borrow an addressable scalar when an
// Option or Result payload expects a reference. Prove every nested slot instead
// of treating the aggregate's outer value type as an ownership guarantee.
fn (t &Transformer) autofree_receiver_value_type(typ types.Type, mut seen map[u32]bool) bool {
	match typ {
		types.Primitive, types.Char, types.Rune, types.ISize, types.USize, types.Enum,
		types.Void, types.String {
			return true
		}
		types.Alias, types.OptionType, types.ResultType {
			return t.autofree_receiver_value_type(typ.base_type, mut seen)
		}
		types.Array, types.ArrayFixed {
			return t.autofree_receiver_value_type(typ.elem_type, mut seen)
		}
		types.Map {
			return t.autofree_receiver_value_type(typ.key_type, mut seen)
				&& t.autofree_receiver_value_type(typ.value_type, mut seen)
		}
		types.Struct {
			type_id := typ.source_type_id()
			if type_id in seen { return false }
			seen[type_id] = true
			for field in t.tc.struct_fields_for_type(type_id) {
				if !t.autofree_receiver_value_type(field.typ, mut seen) { return false }
			}
			seen.delete(type_id)
			return true
		}
		types.MultiReturn {
			for item in typ.types {
				if !t.autofree_receiver_value_type(item, mut seen) { return false }
			}
			return true
		}
		else { return false }
	}
}

// Aliases and enums may dispatch user-defined operators. Only builtin scalar
// operands prove that an operation consumes a value without borrowing its slot.
fn autofree_receiver_builtin_scalar(typ types.Type) bool {
	return typ is types.Primitive || typ is types.Char || typ is types.Rune
		|| typ is types.ISize || typ is types.USize
}

// A dynamic function value can shadow a declaration with a fresh-return
// summary. Only a resolved call or concrete specialization can use that summary.
fn (t &Transformer) autofree_call_arg_is_fresh(id flat.NodeId) bool {
	mut source := id
	for int(source) >= 0 && int(source) < t.a.nodes.len {
		node := t.a.node(source)
		if node.kind in [.paren, .expr_stmt, .cast_expr] && node.children_count > 0 {
			source = t.a.child(node, 0)
			continue
		}
		if node.kind == .call && t.tc.resolved_call_name(source) == none
			&& int(source) !in t.generic_call_spec_cache {
			return false
		}
		break
	}
	return t.tc.ownership_expr_creates_owned_value(id)
}

fn (t &Transformer) autofree_param_projection_type(id flat.NodeId, parameter string, param_type types.Type) ?types.Type {
	node := t.a.node(t.unwrap_parens(id))
	if node.kind == .ident && node.value == parameter { return param_type }
	if node.kind != .selector || node.children_count != 1 { return none }
	base := types.unalias_type(t.autofree_param_projection_type(t.a.child(node, 0), parameter, param_type) or { return none })
	if base is types.Struct {
		field_type := t.tc.struct_field_type_name(base.source_type_id(), node.value) or { return none }
		return *t.tc.parse_type(field_type)
	}
	if node.value == 'len' && (base is types.String || base is types.Array || base is types.Map) {
		return types.Type(types.int_)
	}
	return none
}

fn (t &Transformer) autofree_param_does_not_escape(id flat.NodeId, parameter string, param_type types.Type, is_receiver bool) bool {
	if !t.fixed_array_expr_mentions_param(id, parameter) { return true }
	node := t.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr, .spawn_expr, .asm_stmt, .sql_expr]
		|| (node.kind == .prefix && node.op == .amp) {
		return false
	}
	if node.kind == .call && node.children_count > 0 {
		callee := t.a.child_node(node, 0)
		mut receiver := flat.empty_node
		if node.children_count == 1 && callee.kind == .selector && callee.value == 'clone'
			&& callee.children_count == 1 {
			receiver = t.a.child(callee, 0)
		} else if node.children_count == 2 && callee.kind == .ident
			&& callee.value in ['string.clone', 'string__clone'] {
			// Serial transformation may already have lowered an ordinary callee.
			receiver = t.a.child(node, 1)
		}
		if int(receiver) >= 0 {
			if resolved := t.tc.resolved_call_name(id) {
				if resolved != 'string.clone' { return false }
			}
			if typ := t.autofree_param_projection_type(receiver, parameter, param_type) {
				if typ is types.String {
					file := t.tc.fn_type_files['string.clone'] or { '' }
					source := (t.a.cached_header_sources[file] or { file }).replace('\\', '/')
					return source.starts_with('vlib/builtin/') || source.contains('/vlib/builtin/')
				}
			}
		}
		// A scalar-looking argument can be implicitly passed by reference.
		// Only the recognized copying call above proves that storage cannot escape.
		if is_receiver { return false }
	}
	if is_receiver {
		match node.kind {
			.assign, .selector_assign, .index_assign {
				// An assignment may implicitly create a reference in its destination.
				return false
			}
			.decl_assign {
				// Serial lowering stages numeric array elements in typed scalar locals.
				// Permit those copies without following aliases through other locals.
				if node.children_count != 2 { return false }
				lhs := t.a.child(node, 0)
				if t.a.node(lhs).kind != .ident
					|| !autofree_receiver_builtin_scalar(t.tc.resolve_type(lhs)) {
					return false
				}
			}
			.struct_init, .assoc, .array_literal, .array_init, .map_init, .cast_expr,
			.as_expr {
				if !t.autofree_receiver_result_is_value(t.tc.resolve_type(id)) { return false }
			}
			.infix {
				if node.children_count != 2
					|| node.op !in [.plus, .minus, .mul, .div, .mod, .amp, .pipe, .xor, .left_shift,
						.right_shift, .right_shift_unsigned, .eq, .ne, .lt, .le, .gt, .ge,
						.logical_and, .logical_or] {
					return false
				}
				for i in 0 .. node.children_count {
					if !autofree_receiver_builtin_scalar(t.tc.resolve_type(t.a.child(node, i))) {
						return false
					}
				}
			}
			.prefix {
				if node.children_count != 1 || node.op !in [.plus, .minus, .bit_not, .not]
					|| !autofree_receiver_builtin_scalar(t.tc.resolve_type(t.a.child(node, 0))) {
					return false
				}
			}
			.block, .return_stmt, .expr_stmt, .field_init, .paren, .if_expr, .match_stmt,
			.match_branch, .assert_stmt, .ident, .selector, .index {
			}
			else { return false }
		}
	}
	// A builtin container length cannot carry a reference to its storage, even
	// though an arbitrary machine-sized integer can encode an address.
	if node.kind == .selector && node.value == 'len' && node.children_count == 1 {
		if base := t.autofree_param_projection_type(t.a.child(node, 0), parameter, param_type) {
			clean := types.unalias_type(base)
			if clean is types.String || clean is types.Array || clean is types.Map { return true }
		}
	}
	// Reading a scalar array element copies its value, not the array's storage.
	// Check index expressions too: computing an index can itself retain the receiver.
	if is_receiver && node.kind == .index && node.children_count == 2
		&& !index_node_is_range(t.a, node)
		&& !t.expr_is_overloaded_index_result(id) {
		if base := t.autofree_param_projection_type(t.a.child(node, 0), parameter, param_type) {
			clean := types.unalias_type(base)
			if clean is types.Array {
				if autofree_receiver_builtin_scalar(clean.elem_type) {
					return t.autofree_param_does_not_escape(t.a.child(node, 1), parameter, param_type, is_receiver)
				}
			} else if clean is types.ArrayFixed {
				if autofree_receiver_builtin_scalar(clean.elem_type) {
					return t.autofree_param_does_not_escape(t.a.child(node, 1), parameter, param_type, is_receiver)
				}
			}
		}
	}
	if node.kind in [.ident, .selector, .index] {
		typ := t.autofree_param_projection_type(id, parameter, param_type) or { return false }
		return escape_type_is_scalar_value(typ) && !escape_scalar_result_can_encode_address(typ)
	}
	for i in 0 .. node.children_count {
		if !t.autofree_param_does_not_escape(t.a.child(node, i), parameter, param_type, is_receiver) {
			return false
		}
	}
	return true
}

fn (mut t Transformer) materialize_autofree_call_arg(value flat.NodeId, typ u32, mut drops []flat.NodeId) flat.NodeId {
	name := t.new_temp('autofree_arg')
	t.set_var_type(name, typ)
	t.pending_stmts << t.make_decl_assign_typed(name, value, typ)
	arg := t.make_ident(name)
	t.set_node_typ(int(arg), typ)
	$if ownership ? {
		for receiver in t.tc.ownership_drop_methods_for_type(t.tc.parse_type(typ)) {
			t.mark_fn_used_name('${flat.source_type_name(receiver)}.free')
		}
	}
	drops << t.make_expr_stmt(t.make_call_typed('drop_owned', [arg], flat.source_type_void))
	return arg
}

fn (mut t Transformer) finish_autofree_call_args(call flat.NodeId, typ u32, drops []flat.NodeId) flat.NodeId {
	if drops.len == 0 { return call }
	if typ == flat.source_type_void {
		t.pending_stmts << t.make_expr_stmt(call)
		t.pending_stmts << drops
		return t.make_int_literal(0)
	}
	name := t.new_temp('autofree_call_result')
	t.set_var_type(name, typ)
	t.pending_stmts << t.make_decl_assign_typed(name, call, typ)
	t.pending_stmts << drops
	result := t.make_ident(name)
	t.set_node_typ(int(result), typ)
	return result
}
