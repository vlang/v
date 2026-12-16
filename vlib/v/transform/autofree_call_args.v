module transform

import v.flat { NodeId, Node }
import v.types

struct AutofreeParamProof {
	type_id         u32
	does_not_escape bool
}

// Record the source-level borrowing proof before lowering introduces ordering
// snapshots. Workers read these immutable results instead of rechecking temporaries.
fn (mut t Transformer) prepare_autofree_parameter_proofs() {
	if isnil(t.tc) || !t.tc.autofree_mode { return }
	t.ensure_call_param_types_decl_index()
	for name, decl in t.call_param_types_decl_index {
		if decl.idx in t.autofree_parameter_proofs { continue }
		params := t.call_param_types_from_decl(name) or { continue }
		mut proofs := []AutofreeParamProof{len: params.len}
		for i, param_type in params {
			type_id := param_type.source_type_id()
			if param_type is types.Unknown || types.unalias_type(param_type) is types.Pointer
				|| t.generic_arg_is_unresolved(type_id) {
				continue
			}
			proofs[i] = AutofreeParamProof{
				type_id:         type_id
				does_not_escape: t.autofree_decl_parameter_does_not_escape(NodeId(decl.idx), i, param_type, 0)
			}
		}
		t.autofree_parameter_proofs[decl.idx] = proofs
	}
}

fn (mut t Transformer) autofree_call_cleanup_types(id NodeId, call Node) []u32 {
	if isnil(t.tc) || !t.tc.autofree_mode || t.cur_fn_manualfree || t.in_spawn_expr
		|| call.children_count == 0 {
		return []u32{}
	}
	if call.children_count == 1 {
		if receiver := t.autofree_unwrapped_interface_receiver(call) {
			return [receiver]
		}
	}
	if t.tc.resolved_call_name(id) == none && int(id) !in t.generic_call_spec_cache {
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

// A propagated interface result used only as a receiver can be released after
// dispatch if no concrete method can retain the receiver or return its storage.
fn (mut t Transformer) autofree_unwrapped_interface_receiver(call flat.Node) ?u32 {
	callee := t.a.child_node(&call, 0)
	if callee.kind != .selector || callee.children_count != 1 { return none }
	receiver := t.a.child(callee, 0)
	base := t.a.node(receiver)
	if base.kind != .or_expr || base.value != '!' || base.children_count == 0 { return none }
	source := t.a.child(base, 0)
	if t.a.node(source).kind != .call { return none }
	iface := t.resolve_interface_type_name(t.node_type(receiver))
	if iface == 0 || callee.value !in t.tc.interface_abstract_method_names(iface)
		|| !t.autofree_call_has_independent_storage(source) {
		return none
	}
	impls := t.interface_impl_index_for_transform(iface).names.ids
	if impls.len == 0 { return none }
	for impl in impls {
		method := t.tc.concrete_method_signature_key(impl, callee.value) or { return none }
		decl := t.call_param_types_decl_index[method] or { return none }
		proofs := t.autofree_parameter_proofs[decl.idx] or { return none }
		if proofs.len != 1 || proofs[0].type_id != impl || !proofs[0].does_not_escape {
			return none
		}
	}
	return iface
}

// An unnamed fresh argument still needs an owner when a callee only reads it or
// stores an independent clone. Resolve generic parameters before proving that
// none of the temporary's storage is retained or returned by the callee.
fn (mut t Transformer) autofree_call_arg_types(id NodeId, call Node, name string, params []types.Type, offset int, variadic int) []u32 {
	if isnil(t.tc) || !t.tc.autofree_mode || t.in_spawn_expr || variadic >= 0
		|| call.children_count - 1 + offset != params.len {
		return []u32{}
	}
	mut result := []u32{len: call.children_count}
	if offset == 1 && params.len > 0 {
		result[0] = t.autofree_call_receiver_type(id, call, name, params[0])
	}
	for i in 1 .. call.children_count {
		param_index := i - 1 + offset
		arg := t.child(call, i)
		arg_type := t.tc.resolve_type(arg)
		if params[param_index] is types.Pointer || arg_type is types.Unknown
			|| arg_type.source_type_id() != params[param_index].source_type_id()
			|| !t.tc.ownership_type_requires_destruction(arg_type)
			|| (!t.autofree_call_arg_is_fresh(arg)
				&& !t.autofree_call_array_literal_borrows_elements(arg, arg_type)
				&& t.autofree_temporary_projection_root(arg) == none)
			|| t.tc.ownership_call_result_source_args(arg).len > 0 {
			continue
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
		if arg_type is types.String && param_index == 0
			&& name in ['print', 'println', 'eprint', 'eprintln'] {
			file := t.tc.fn_type_files[name] or { '' }
			source := (t.a.cached_header_sources[file] or { file }).replace('\\', '/')
			if source.starts_with('vlib/builtin/') || source.contains('/vlib/builtin/') {
				result[i] = arg_type.source_type_id()
				continue
			}
		}
		if t.autofree_call_parameter_does_not_escape(id, call, name, param_index, params[param_index], 0) {
			result[i] = arg_type.source_type_id()
		}
	}
	return result
}

fn (t &Transformer) autofree_builtin_split(name string) bool {
	if name != 'string.split' { return false }
	file := t.tc.fn_type_files[name] or { return false }
	source := (t.a.cached_header_sources[file] or { file }).replace('\\', '/')
	return source.starts_with('vlib/builtin/') || source.contains('/vlib/builtin/')
}

// Slot zero represents a method receiver, which is nested in the callee selector
// rather than listed among the call's explicit arguments.
fn (mut t Transformer) autofree_call_receiver_type(id NodeId, call Node, name string, param_type types.Type) u32 {
	if types.unalias_type(param_type) is types.Pointer { return 0 }
	selector_id := t.call_selector_callee_id(call) or { return 0 }
	selector := t.a.node(selector_id)
	if selector.children_count != 1 { return 0 }
	receiver := t.first_child(selector)
	if t.call_selector_base_is_namespace(receiver, selector.value, name) { return 0 }
	receiver_type := t.tc.resolve_type(receiver)
	receiver_node := t.a.node(t.unwrap_parens(receiver))
	if receiver_type is types.Unknown || types.unalias_type(receiver_type) is types.Pointer
		|| receiver_type.source_type_id() != param_type.source_type_id()
		|| !t.tc.ownership_type_requires_destruction(receiver_type)
		|| t.receiver_selector_is_fn_field(t.normalize_type_alias(t.trim_pointer_type(receiver_type.source_type_id())), selector.value)
		|| (!t.autofree_temporary_call_is_fresh(receiver)
			&& !t.autofree_receiver_is_fresh(receiver)
			&& !(receiver_node.kind in [.struct_init, .assoc]
				&& t.autofree_value_has_independent_storage(receiver, receiver_type.source_type_id(), []NodeId{}, 0))
			&& t.autofree_temporary_projection_root(receiver) == none)
		|| (!(receiver_type is types.String
			&& (t.autofree_independent_builtin_call(name, flat.source_type_string) || t.autofree_builtin_split(name)))
			&& !t.autofree_call_parameter_does_not_escape(id, call, name, 0, param_type, 0)
			&& !t.autofree_scalar_receiver_read(id, call, name, param_type)) {
		return 0
	}
	return receiver_type.source_type_id()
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

fn (mut t Transformer) autofree_call_parameter_does_not_escape(id NodeId, call Node, name string, param_index int, param_type types.Type, depth int) bool {
	if depth > 16 || types.unalias_type(param_type) is types.Pointer { return false }
	// These builtins copy every string argument, including the receiver, into a new
	// buffer. Their bodies build that buffer through raw pointers, which the scan
	// below cannot follow.
	if param_type is types.String && t.autofree_independent_builtin_call(name, flat.source_type_string) {
		return true
	}
	mut declaration := flat.empty_node
	if spec := t.generic_call_spec_cache[int(id)] {
		decls := t.cached_generic_fn_decls()
		if decl := decls[spec.decl_key] { declaration = decl.id }
	} else if decl := t.fixed_array_call_param_ref(name, call, param_index) {
		declaration = NodeId(decl.decl)
	}
	if !t.valid_node_id(declaration) { return false }
	if proofs := t.autofree_parameter_proofs[int(declaration)] {
		if param_index >= 0 && param_index < proofs.len {
			proof := proofs[param_index]
			if proof.type_id != 0 && proof.type_id == param_type.source_type_id() {
				return proof.does_not_escape
			}
		}
	}
	return t.autofree_decl_parameter_does_not_escape(declaration, param_index, param_type, depth)
}

fn (mut t Transformer) autofree_decl_parameter_does_not_escape(declaration NodeId, param_index int, param_type types.Type, depth int) bool {
	if depth > 16 || !t.valid_node_id(declaration)
		|| types.unalias_type(param_type) is types.Pointer
		|| (int(declaration) < t.transformed_fns.len && t.transformed_fns[int(declaration)]) {
		return false
	}
	fn_node := t.a.node(declaration)
	if fn_node.skip_ownership_drops()
		|| t.tc.declaration_has_attribute(declaration, 'manualfree') {
		return false
	}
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
	if parameter == '' { return false }
	mut has_body := false
	for j in 0 .. fn_node.children_count {
		body := t.child(fn_node, j)
		if t.a.node(body).kind == .param { continue }
		has_body = true
		if !t.autofree_param_does_not_escape(body, parameter, param_type, depth) { return false }
	}
	return has_body
}

// A propagated result owns its successful payload only when the underlying
// resolved call returns fresh storage. A fallback must exit or create its own owner.
fn (mut t Transformer) autofree_temporary_call_is_fresh(id NodeId) bool {
	mut source := id
	for t.valid_node_id(source) {
		node := t.a.node(source)
		if is_expr_wrapper(node) {
			source = t.first_child(node)
			continue
		}
		if node.kind == .or_expr && node.children_count > 1 {
			fallback := t.child(node, 1)
			if node.value !in ['!', '?'] && !t.stmt_definitely_exits(fallback)
				&& !t.autofree_temporary_fallback_is_fresh(fallback) {
				return false
			}
			source = t.first_child(node)
			continue
		}
		if node.kind != .call { return false }
		name := t.tc.resolved_call_name(source) or {
			if spec := t.generic_call_spec_cache[int(source)] {
				spec.decl_key
			} else {
				return false
			}
		}
		return (t.tc.ownership_fn_returns_fresh_owned(name)
			|| t.tc.ownership_expr_creates_owned_value(source)
			|| t.tc.ownership_fn_returns_fresh_string(name))
			&& t.tc.ownership_call_result_source_args(source).len == 0
			&& t.autofree_call_has_independent_storage(source)
	}
	return false
}

fn (mut t Transformer) autofree_temporary_fallback_is_fresh(id NodeId) bool {
	if !t.valid_node_id(id) { return false }
	node := t.a.node(id)
	if node.kind in [.block, .paren, .expr_stmt] && node.children_count > 0 {
		return t.autofree_temporary_fallback_is_fresh(t.last_child(node))
	}
	return node.kind == .string_literal || t.autofree_temporary_call_is_fresh(id)
}

// A dynamic function value can shadow a declaration with a fresh-return
// summary. Only a resolved call or concrete specialization can use that summary.
fn (mut t Transformer) autofree_call_arg_is_fresh(id NodeId) bool {
	mut source := id
	for t.valid_node_id(source) {
		node := t.a.node(source)
		if node.kind in [.paren, .expr_stmt, .cast_expr] && node.children_count > 0 {
			source = t.first_child(node)
			continue
		}
		if node.kind in [.array_literal, .array_init, .map_init, .struct_init, .assoc] {
			return t.autofree_call_literal_value_is_fresh(id, t.tc.resolve_type(id), 0)
		}
		if node.kind == .call && t.tc.resolved_call_name(source) == none
			&& int(source) !in t.generic_call_spec_cache {
			// Array removals are compiler intrinsics, so they have no named callee
			// summary. Their typed receiver and the ownership check below establish
			// that the removed element is an independent owner.
			if node.children_count != 1 { return false }
			callee := t.first_child_node(node)
			if callee.kind != .selector || callee.children_count != 1
				|| callee.value !in ['pop', 'pop_left'] {
				return false
			}
			if types.unwrap_pointer(t.tc.resolve_type(t.first_child(callee))) !is types.Array {
				return false
			}
		}
		break
	}
	return t.autofree_expr_is_fresh_string(source) || t.tc.ownership_expr_creates_owned_value(id)
}

// A builtin concatenation, an interpolation of several parts, and a resolved call
// whose every return is such a string or a literal allocate the string they produce.
// A literal's free is a no-op, so the caller can release the result after the call.
fn (mut t Transformer) autofree_expr_is_fresh_string(id NodeId) bool {
	if !t.valid_node_id(id) { return false }
	node := t.a.node(id)
	match node.kind {
		.string_interp {
			return t.tc.ownership_string_interp_allocates(id)
		}
		.infix {
			// An overloaded `+` of a string alias has the alias as its result type.
			return node.op == .plus && node.children_count == 2
				&& t.tc.resolve_type(id) is types.String
		}
		.call {
			if t.tc.resolve_type(id) !is types.String { return false }
			name := t.tc.resolved_call_name(id) or { return false }
			return t.tc.ownership_fn_returns_fresh_string(name)
		}
		else {
			return false
		}
	}
}

// A fresh outer literal may still contain borrowed storage. Drop it only when
// every value that recursive cleanup reaches has its own storage or is inert.
fn (mut t Transformer) autofree_call_literal_value_is_fresh(id NodeId, expected types.Type, depth int) bool {
	if depth > 64 || !t.valid_node_id(id) { return false }
	typ := types.unalias_type(expected)
	if typ is types.Unknown || t.generic_arg_is_unresolved(typ.source_type_id()) { return false }
	node := t.node_value(id)
	if node.kind in [.paren, .expr_stmt] {
		return node.children_count == 1
			&& t.autofree_call_literal_value_is_fresh(t.first_child(node), expected, depth + 1)
	}
	if node.kind == .cast_expr {
		if node.children_count != 1 { return false }
		child := t.first_child(node)
		child_type := types.unalias_type(t.tc.resolve_type(child))
		return child_type !is types.Unknown
			&& child_type.source_type_id() == typ.source_type_id()
			&& t.autofree_call_literal_value_is_fresh(child, child_type, depth + 1)
	}
	if node.kind == .prefix && node.value == '...' { return false }
	if !t.tc.ownership_type_requires_destruction(typ) { return true }
	if node.kind in [.ident, .selector, .index]
		&& t.borrowed_projection_clone_required(id, typ.source_type_id())
		&& t.autofree_clone_has_independent_storage(expected) {
		return true
	}
	if node.kind == .string_literal { return typ is types.String }
	match node.kind {
		.array_literal, .array_init {
			mut elem_type := types.Type(types.Unknown{})
			match typ {
				types.Array { elem_type = *typ.elem_type }
				types.ArrayFixed { elem_type = *typ.elem_type }
				else { return false }
			}
			mut has_init := false
			for i in 0 .. node.children_count {
				child_id := t.child(node, i)
				child := t.node_value(child_id)
				if child.kind == .field_init {
					if node.kind != .array_init || child.children_count != 1 { return false }
					if child.value in ['len', 'cap'] { continue }
					// A data field can borrow an existing allocation.
					if child.value != 'init' { return false }
					has_init = true
					if !t.autofree_call_literal_value_is_fresh(t.first_child(child), elem_type, depth + 1) {
						return false
					}
				} else {
					has_init = true
					if !t.autofree_call_literal_value_is_fresh(child_id, elem_type, depth + 1) {
						return false
					}
				}
			}
			return node.kind == .array_literal || has_init
				|| t.autofree_call_literal_default_is_fresh(elem_type, depth + 1)
		}
		.map_init {
			if typ is types.Map {
				if node.children_count % 2 != 0 { return false }
				for i := 0; i < node.children_count; i += 2 {
					if !t.autofree_call_literal_value_is_fresh(t.child(node, i), *typ.key_type, depth + 1)
						|| !t.autofree_call_literal_value_is_fresh(t.child(node, i + 1), *typ.value_type, depth + 1) {
						return false
					}
				}
				return true
			}
			return false
		}
		.struct_init {
			if typ is types.Struct {
				return t.autofree_call_literal_struct_is_fresh(node, typ, depth + 1)
			}
			return false
		}
		.assoc {
			if typ !is types.Struct || t.type_is_union(typ.source_type_id())
				|| node.children_count == 0 {
				return false
			}
			base := t.first_child(node)
			if t.a.node(t.unwrap_parens(base)).kind == .call
				&& !t.autofree_temporary_call_is_fresh(base) {
				return false
			}
			if types.unalias_type(t.tc.resolve_type(base)).source_type_id() != typ.source_type_id()
				|| !t.autofree_call_literal_value_is_fresh(base, typ, depth + 1) {
				return false
			}
			for i in 1 .. node.children_count {
				field := t.a.child_node(node, i)
				if field.kind != .field_init || field.children_count != 1 { return false }
				field_type := t.lookup_struct_field_type(typ.source_type_id(), field.value) or { return false }
				// Replacing owned storage needs its own cleanup before overwriting it.
				if t.tc.ownership_type_requires_destruction(t.tc.parse_type(field_type))
					|| !t.autofree_value_has_independent_storage(t.first_child(field), field_type, []NodeId{}, depth + 1) {
					return false
				}
			}
			return true
		}
		else {
			return t.autofree_call_arg_is_fresh(id)
				&& t.tc.ownership_call_result_source_args(id).len == 0
		}
	}
}

fn (mut t Transformer) autofree_call_literal_struct_is_fresh(node Node, typ types.Struct, depth int) bool {
	if depth > 64 { return false }
	struct_id := typ.source_type_id()
	info := t.lookup_struct_info(struct_id) or { return false }
	mut provided := map[string]bool{}
	for i in 0 .. node.children_count {
		child := t.a.child_node(node, i)
		if child.kind != .field_init || child.children_count != 1 { return false }
		name := if child.value != '' {
			child.value
		} else if i < info.fields.len {
			info.fields[i].name
		} else {
			return false
		}
		field := info.field(name) or { return false }
		field_type_id := t.lookup_struct_field_type(struct_id, name) or { field.typ }
		if field_type_id in [u32(0), flat.source_type_unknown]
			|| !t.autofree_call_literal_value_is_fresh(t.first_child(child), *t.tc.parse_type(field_type_id), depth + 1) {
			return false
		}
		provided[name] = true
	}
	for field in info.fields {
		if provided[field.name] { continue }
		field_type_id := t.lookup_struct_field_type(struct_id, field.name) or { field.typ }
		if field_type_id in [u32(0), flat.source_type_unknown] { return false }
		field_type := t.tc.parse_type(field_type_id)
		if field.default_expr >= 0 {
			if !t.autofree_call_literal_value_is_fresh(field.default_expr, *field_type, depth + 1) {
				return false
			}
		} else if !t.autofree_call_literal_default_is_fresh(*field_type, depth + 1) {
			return false
		}
	}
	return true
}

fn (mut t Transformer) autofree_call_literal_default_is_fresh(expected types.Type, depth int) bool {
	if depth > 64 { return false }
	typ := types.unalias_type(expected)
	if typ is types.Unknown || t.generic_arg_is_unresolved(typ.source_type_id()) { return false }
	if !t.tc.ownership_type_requires_destruction(typ) { return true }
	match typ {
		types.Struct {
			return t.autofree_call_literal_struct_is_fresh(Node{}, typ, depth + 1)
		}
		types.ArrayFixed {
			return t.autofree_call_literal_default_is_fresh(*typ.elem_type, depth + 1)
		}
		types.String, types.Array, types.Map, types.OptionType {
			// Empty storage and an absent option do not borrow live allocations.
			return true
		}
		else { return false }
	}
}

fn (t &Transformer) autofree_param_projection_type(id NodeId, parameter string, param_type types.Type) ?types.Type {
	node := t.a.node(t.unwrap_parens(id))
	if node.kind == .ident && node.value == parameter { return param_type }
	if node.kind != .selector || node.children_count != 1 { return none }
	base := types.unalias_type(t.autofree_param_projection_type(t.first_child(node), parameter, param_type) or { return none })
	if base is types.Struct {
		field_type := t.tc.struct_field_type_name(base.source_type_id(), node.value) or { return none }
		return *t.tc.parse_type(field_type)
	}
	if node.value == 'len' && (base is types.String || base is types.Array || base is types.Map) {
		return types.Type(types.int_)
	}
	return none
}

fn (mut t Transformer) autofree_param_does_not_escape(id NodeId, parameter string, param_type types.Type, depth int) bool {
	if !t.fixed_array_expr_mentions_param(id, parameter) { return true }
	node := t.a.node(id)
	if node.kind in [.ident, .selector, .index] {
		if typ := t.autofree_param_projection_type(id, parameter, param_type) {
			if t.borrowed_projection_clone_required(id, typ.source_type_id())
				&& t.autofree_clone_has_independent_storage(typ) {
				return true
			}
		}
	}
	if node.kind in [.fn_literal, .lambda_expr, .spawn_expr, .asm_stmt, .sql_expr]
		|| (node.kind == .prefix && node.op == .amp) {
		return false
	}
	// A builtin concatenation or an interpolation of several parts copies its string
	// operands into a new buffer, so a string operand is only read.
	if (node.kind == .infix && node.op == .plus && node.children_count == 2
		&& t.tc.resolve_type(id) is types.String)
		|| (node.kind == .string_interp && t.tc.ownership_string_interp_allocates(id)) {
		for i in 0 .. node.children_count {
			mut part := t.child(node, i)
			part_node := t.a.node(part)
			if part_node.kind == .directive && part_node.value_text() == 'string_interp_format'
				&& part_node.children_count == 1 {
				part = t.first_child(part_node)
			}
			if typ := t.autofree_param_projection_type(part, parameter, param_type) {
				if typ is types.String { continue }
			}
			if !t.autofree_param_does_not_escape(part, parameter, param_type, depth) {
				return false
			}
		}
		return true
	}
	if is_call(node) {
		callee := t.first_child_node(node)
		// Serial lowering expands a checked deep array copy into a header clone
		// followed by element copies. The original read retains that decision.
		if node.children_count == 2 && callee.kind == .ident
			&& callee.value in ['array.clone', 'array__clone'] {
			address := t.a.child_node(node, 1)
			if address.kind == .prefix && address.op == .amp && address.children_count == 1 {
				source := t.first_child(address)
				if typ := t.autofree_param_projection_type(source, parameter, param_type) {
					if typ is types.Array && t.borrowed_projection_clone_required(source, typ.source_type_id())
						&& t.autofree_clone_has_independent_storage(typ) {
						return true
					}
				}
			}
		}
		mut receiver := flat.empty_node
		if node.children_count == 1 && callee.kind == .selector && callee.value == 'clone'
			&& callee.children_count == 1 {
			receiver = t.first_child(callee)
		} else if node.children_count == 2 && callee.kind == .ident
			&& callee.value in ['string.clone', 'string__clone'] {
			receiver = t.child(node, 1)
		}
		if receiver >= 0 {
			// A generic template can leave selector dispatch unresolved until its
			// parameter has a concrete type. An exact String projection still names
			// the builtin method below; an identifier can name a shadowing function.
			if resolved := t.tc.resolved_call_name(id) {
				if resolved != 'string.clone' { return false }
			} else if callee.kind != .selector {
				return false
			}
			if typ := t.autofree_param_projection_type(receiver, parameter, param_type) {
				if typ is types.String {
					file := t.tc.fn_type_files['string.clone'] or { '' }
					source := (t.a.cached_header_sources[file] or { file }).replace('\\', '/')
					return source.starts_with('vlib/builtin/') || source.contains('/vlib/builtin/')
				}
			}
		}
		// Forwarding a borrowed parameter is safe only when the resolved callee
		// also reads or copies it. Bound recursion so recursive calls stay conservative.
		if depth < 16 && t.tc.resolved_call_name(id) != none {
			name := t.call_name_for_node(id, *node)
			params := t.call_param_types_for_node(name, *node)
			offset := t.call_param_offset_for_node(name, *node, params)
			if !t.call_is_variadic_for_node(name, *node)
				&& node.children_count - 1 + offset == params.len {
				mut safe := true
				first := if offset == 1 && t.call_is_selector_form(*node) { 0 } else { 1 }
				if first == 1 && t.fixed_array_expr_mentions_param(t.first_child(node), parameter) {
					safe = false
				}
				for i in first .. node.children_count {
					arg := if i == 0 { t.first_child(callee) } else { t.child(node, i) }
					if !t.fixed_array_expr_mentions_param(arg, parameter) { continue }
					arg_type := t.autofree_param_projection_type(arg, parameter, param_type) or {
						// A constructor may already have copied this source parameter.
						if t.autofree_param_does_not_escape(arg, parameter, param_type, depth + 1) {
							continue
						}
						safe = false
						break
					}
					index := i - 1 + offset
					if arg_type.source_type_id() != params[index].source_type_id()
						|| !t.autofree_call_parameter_does_not_escape(id, *node, name, index, params[index], depth + 1) {
						safe = false
						break
					}
				}
				if safe { return true }
			}
		}
	}
	// A builtin container length cannot carry a reference to its storage, even
	// though an arbitrary machine-sized integer can encode an address.
	if node.kind == .selector && node.value == 'len' && node.children_count == 1 {
		if base := t.autofree_param_projection_type(t.first_child(node), parameter, param_type) {
			clean := types.unalias_type(base)
			if clean is types.String || clean is types.Array || clean is types.Map { return true }
		}
	}
	if node.kind in [.ident, .selector, .index] {
		typ := t.autofree_param_projection_type(id, parameter, param_type) or { return false }
		return escape_type_is_scalar_value(typ) && !escape_scalar_result_can_encode_address(typ)
	}
	for i in 0 .. node.children_count {
		if !t.autofree_param_does_not_escape(t.child(node, i), parameter, param_type, depth) {
			return false
		}
	}
	return true
}

// A literal of named borrowed elements owns only its new array header. Its
// elements still belong to their lexical owners and must not be dropped twice.
fn (t &Transformer) autofree_call_array_literal_borrows_elements(id NodeId, typ types.Type) bool {
	if typ !is types.Array || !t.tc.ownership_type_requires_destruction(typ.elem_type) {
		return false
	}
	element_type := types.unalias_type(*typ.elem_type)
	if element_type !is types.Struct && element_type !is types.String && element_type !is types.Map {
		return false
	}
	node := t.a.node(t.unwrap_parens(id))
	if node.kind != .array_literal || node.children_count == 0 { return false }
	for i in 0 .. node.children_count {
		element := t.child(node, i)
		if t.a.node(t.unwrap_parens(element)).kind != .ident
			|| types.unalias_type(t.tc.resolve_type(element)).source_type_id() != element_type.source_type_id()
			|| t.borrowed_projection_clone_required(element, typ.elem_type.source_type_id()) {
			return false
		}
	}
	return true
}

fn (mut t Transformer) materialize_autofree_call_arg(value NodeId, typ u32, mut drops []NodeId) NodeId {
	return t.materialize_autofree_call_arg_with_cleanup(value, typ, false, mut drops)
}

fn (mut t Transformer) materialize_autofree_call_arg_with_cleanup(value NodeId, typ u32, shallow_array bool, mut drops []NodeId) NodeId {
	name := t.new_temp('autofree_arg')
	t.set_var_type(name, typ)
	t.pending_stmts << t.make_decl_assign_typed(name, value, typ)
	arg := t.make_ident_typed(name, typ)
	if shallow_array {
		t.mark_fn_used('array.free')
		drops << t.make_call_stmt('array__free', [t.make_prefix(.amp, arg)])
		return arg
	}
	$if ownership ? {
		for receiver in t.tc.ownership_drop_methods_for_type(t.tc.parse_type(typ)) {
			t.mark_fn_used_name('${flat.source_type_name(receiver)}.free')
		}
	}
	drops << t.make_call_stmt('drop_owned', [arg])
	return arg
}

fn (mut t Transformer) finish_autofree_call_args(call NodeId, typ u32, drops []NodeId) NodeId {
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
	return t.make_ident_typed(name, typ)
}

fn (mut t Transformer) autofree_receiver_is_fresh(receiver flat.NodeId) bool {
	if !t.autofree_call_arg_is_fresh(receiver) { return false }
	node := t.a.node(receiver)
	if node.kind == .index && index_node_is_range(t.a, node) && t.tc.resolve_type(receiver) is types.String {
		return true
	}
	if node.kind != .call || !t.autofree_call_has_independent_storage(receiver) { return false }
	for source in t.tc.ownership_call_result_source_args(receiver) {
		if !escape_type_is_scalar_value(t.tc.resolve_type(source)) { return false }
	}
	return true
}

fn (mut t Transformer) autofree_scalar_receiver_read(id flat.NodeId, call flat.Node, name string, param_type types.Type) bool {
	if !t.autofree_receiver_result_is_value(t.tc.resolve_type(id)) { return false }
	decl := t.fixed_array_call_param_ref(name, call, 0) or { return false }
	declaration := flat.NodeId(decl.decl)
	if int(declaration) < 0 || int(declaration) >= t.a.nodes.len { return false }
	fn_node := t.a.node(declaration)
	if fn_node.skip_ownership_drops() || t.tc.declaration_has_attribute(declaration, 'manualfree') {
		return false
	}
	mut parameter := ''
	mut has_body := false
	for j in 0 .. fn_node.children_count {
		body := t.a.child(fn_node, j)
		child := t.a.node(body)
		if child.kind == .param {
			if parameter == '' {
				if child.is_mut || child.op == .amp { return false }
				parameter = child.value
			}
			continue
		}
		if parameter == '' || !t.autofree_scalar_read(body, parameter, param_type) { return false }
		has_body = true
	}
	return has_body
}

fn (t &Transformer) autofree_scalar_read(id flat.NodeId, parameter string, param_type types.Type) bool {
	if !t.fixed_array_expr_mentions_param(id, parameter) { return true }
	node := t.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr, .spawn_expr, .asm_stmt, .sql_expr]
		|| (node.kind == .prefix && node.op == .amp) {
		return false
	}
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
					.right_shift, .right_shift_unsigned, .eq, .ne, .lt, .le, .gt, .ge, .logical_and,
					.logical_or] {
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
	if node.kind == .index && node.children_count == 2
		&& !index_node_is_range(t.a, node)
		&& !t.expr_is_overloaded_index_result(id) {
		if base := t.autofree_param_projection_type(t.a.child(node, 0), parameter, param_type) {
			clean := types.unalias_type(base)
			if clean is types.Array {
				if autofree_receiver_builtin_scalar(clean.elem_type) {
					return t.autofree_scalar_read(t.a.child(node, 1), parameter, param_type)
				}
			} else if clean is types.ArrayFixed {
				if autofree_receiver_builtin_scalar(clean.elem_type) {
					return t.autofree_scalar_read(t.a.child(node, 1), parameter, param_type)
				}
			}
		}
	}
	if node.kind in [.ident, .selector, .index] {
		typ := t.autofree_param_projection_type(id, parameter, param_type) or { return false }
		return escape_type_is_scalar_value(typ) && !escape_scalar_result_can_encode_address(typ)
	}
	for i in 0 .. node.children_count {
		if !t.autofree_scalar_read(t.a.child(node, i), parameter, param_type) {
			return false
		}
	}
	return true
}
