module transform

import v.flat
import v.types

// A return summary can describe only some owning fields. Dropping a complete
// temporary additionally requires every returned field to have independent storage.
fn (mut t Transformer) autofree_call_has_independent_storage(id flat.NodeId) bool {
	return t.autofree_independent_call_storage(id, []flat.NodeId{})
}

// Preserve this proof before array initializers and returns become temporaries.
// Workers only read the completed map, so serial and parallel lowering agree.
fn (mut t Transformer) prepare_autofree_independent_return_fns() {
	if isnil(t.tc) || !t.tc.autofree_mode { return }
	t.ensure_call_param_types_decl_index()
	for name, decl in t.call_param_types_decl_index {
		if decl.idx in t.autofree_independent_return_fns { continue }
		result_type := t.tc.fn_ret_types[name] or { continue }
		result_id := result_type.source_type_id()
		if !t.tc.ownership_type_requires_destruction(result_type)
			|| t.generic_arg_is_unresolved(result_id) {
			continue
		}
		t.autofree_independent_return_fns[decl.idx] = t.autofree_function_has_independent_storage(flat.NodeId(decl.idx), result_id, []flat.NodeId{})
	}
}

fn (mut t Transformer) autofree_independent_call_storage(id flat.NodeId, visiting []flat.NodeId) bool {
	if isnil(t.tc) || !t.valid_node_id(id) || visiting.len >= 24 { return false }
	call := t.a.nodes[int(id)]
	if call.kind != .call || call.children_count == 0 { return false }
	name := t.tc.resolved_call_name(id) or {
		if spec := t.generic_call_spec_cache[int(id)] {
			spec.decl_key
		} else {
			return false
		}
	}
	mut result_type := t.concrete_generic_call_return_type(id, call)
	if result_type == 0 { result_type = t.get_call_return_type(id, call) }
	if t.autofree_independent_builtin_call(name, result_type) { return true }
	t.ensure_call_param_types_decl_index()
	mut declaration := flat.empty_node
	if spec := t.generic_call_spec_cache[int(id)] {
		decls := t.cached_generic_fn_decls()
		if decl := decls[spec.decl_key] { declaration = decl.id }
	} else if decl := t.call_param_types_decl_index[name] {
		declaration = flat.NodeId(decl.idx)
	}
	if !t.valid_node_id(declaration) || declaration in visiting { return false }
	if proof := t.autofree_independent_return_fns[int(declaration)] { return proof }
	// An uncached generic specialization may still expose its original body.
	// Never reconstruct ownership from a body that was already lowered.
	if int(declaration) < t.transformed_fns.len && t.transformed_fns[int(declaration)] {
		return false
	}
	return t.autofree_function_has_independent_storage(declaration, result_type, visiting)
}

fn (mut t Transformer) autofree_function_has_independent_storage(declaration flat.NodeId, result_type u32, visiting []flat.NodeId) bool {
	if !t.valid_node_id(declaration) || result_type == 0
		|| visiting.len >= 24 || declaration in visiting {
		return false
	}
	fn_node := t.a.nodes[int(declaration)]
	if fn_node.kind != .fn_decl { return false }
	mut returns := []flat.NodeId{}
	for i in 0 .. fn_node.children_count {
		t.collect_outer_return_exprs(t.a.child(&fn_node, i), mut returns)
	}
	if returns.len == 0 { return false }
	mut path := visiting.clone()
	path << declaration
	for i := 0; i < returns.len; i++ {
		value := returns[i]
		// A returned branch expression may itself contain an early return.
		t.collect_outer_return_exprs(value, mut returns)
		if !t.autofree_value_has_independent_storage(value, result_type, path, 0) { return false }
	}
	return true
}

fn (t &Transformer) autofree_independent_builtin_call(name string, typ u32) bool {
	if typ != flat.source_type_string { return false }
	module_name := if name in ['string.clone', 'string.clone_static', 'string.repeat', 'string.+',
		'string.plus', 'string_plus_many', 'string.to_upper', 'string.to_lower', 'string.to_upper_ascii',
		'string.to_lower_ascii'] {
		'builtin'
	} else if name in ['strings.repeat', 'strings.repeat_string'] {
		'strings'
	} else {
		return false
	}
	file := t.tc.fn_type_files[name] or { return false }
	source := (t.a.cached_header_sources[file] or { file }).replace('\\', '/')
	return source.starts_with('vlib/${module_name}/') || source.contains('/vlib/${module_name}/')
}

// A clone can still share pointers, callbacks or shared fields with its source.
// Inspect every field before using a copied aggregate as an independence proof.
fn (t &Transformer) autofree_clone_has_independent_storage(typ types.Type) bool {
	if isnil(t.tc) { return false }
	mut seen := map[u32]bool{}
	return t.autofree_clone_storage_type_is_independent(typ, 0, mut seen)
}

fn (t &Transformer) autofree_clone_storage_type_is_independent(expected types.Type, depth int, mut seen map[u32]bool) bool {
	if depth >= 64 { return false }
	typ := types.unalias_type(expected)
	match typ {
		types.String, types.Primitive, types.Char, types.Rune, types.ISize, types.USize, types.Enum {
			return true
		}
		types.Array {
			return t.autofree_clone_storage_type_is_independent(*typ.elem_type, depth + 1, mut seen)
		}
		types.ArrayFixed {
			return t.autofree_clone_storage_type_is_independent(*typ.elem_type, depth + 1, mut seen)
		}
		types.Map {
			return t.autofree_clone_storage_type_is_independent(*typ.key_type, depth + 1, mut seen)
				&& t.autofree_clone_storage_type_is_independent(*typ.value_type, depth + 1, mut seen)
		}
		types.Struct {
			type_id := typ.source_type_id()
			if flat.source_type_query(type_id).has(.c_prefix) || t.type_is_union(type_id)
				|| t.generic_arg_is_unresolved(type_id) {
				return false
			}
			if seen[type_id] { return true }
			info := t.lookup_struct_info(type_id) or { return false }
			seen[type_id] = true
			for field in info.fields {
				if t.tc.struct_field_is_shared(type_id, field.name) { return false }
				field_type := t.lookup_struct_field_type(type_id, field.name) or { return false }
				if !t.autofree_clone_storage_type_is_independent(*t.tc.parse_type(field_type), depth + 1, mut seen) {
					return false
				}
			}
			return true
		}
		else { return false }
	}
}

fn (mut t Transformer) autofree_value_has_independent_storage(id flat.NodeId, expected u32, visiting []flat.NodeId, depth int) bool {
	if !t.valid_node_id(id) || depth >= 48 || expected == 0 { return false }
	node := t.a.nodes[int(id)]
	mut typ := types.unalias_type(t.tc.parse_type(expected))
	if typ is types.Unknown || t.generic_arg_is_unresolved(expected) { return false }
	if typ is types.OptionType || typ is types.ResultType {
		if node.kind == .none_expr { return true }
		if node.kind == .call {
			name := t.tc.resolved_call_name(id) or { '' }
			if name in ['error', 'builtin.error', 'error_with_code', 'builtin.error_with_code'] {
				file := t.tc.fn_type_files[name] or { '' }
				source := (t.a.cached_header_sources[file] or { file }).replace('\\', '/')
				if source.starts_with('vlib/builtin/') || source.contains('/vlib/builtin/') {
					return true
				}
			}
		}
		if node.kind == .struct_init && t.is_optional_type_name(node.source_value_id())
			&& !node.pos.is_valid() {
			mut success := false
			mut has_flag := false
			mut payload := flat.empty_node
			for i in 0 .. node.children_count {
				field := t.a.child_node(&node, i)
				if field.kind != .field_init || field.children_count != 1 { return false }
				if field.value == 'ok' {
					has_flag = true
					flag := t.a.child_node(field, 0)
					if flag.kind != .bool_literal { return false }
					success = flag.value == 'true'
				} else if field.value == 'value' {
					payload = t.a.child(field, 0)
				} else if field.value != 'err' {
					return false
				}
			}
			return has_flag && (!success || t.autofree_value_has_independent_storage(payload,
				t.optional_base_type(expected), visiting, depth + 1))
		}
		typ = types.unalias_type(t.tc.parse_type(t.optional_base_type(expected)))
		// An optional interface field is cloned on success. Require the fallback
		// and every implementation to be independent as well.
		if typ is types.Interface && node.kind == .or_expr && node.children_count == 2
			&& t.tc.ownership_expr_is_borrowed_projection(t.a.child(&node, 0)) {
			impls := t.tc.interface_impl_names(typ.source_type_id())
			if impls.len == 0 { return false }
			for impl in impls {
				if !t.autofree_clone_has_independent_storage(*t.tc.parse_type(impl)) {
					return false
				}
			}
			fallback := t.a.child(&node, 1)
			return t.stmt_definitely_exits(fallback)
				|| t.autofree_value_has_independent_storage(fallback, expected, visiting, depth + 1)
		}
	}
	if typ is types.Pointer {
		return node.kind == .nil_literal || (node.kind == .int_literal && node.value == '0')
	}
	if !t.tc.ownership_type_requires_destruction(typ) { return true }
	if t.tc.ownership_expr_is_borrowed_projection(id) {
		// These checked boundaries clone the character/element buffer rather
		// than forwarding the selected field's storage to the caller.
		if typ is types.String { return true }
		if typ is types.Array && !t.tc.ownership_type_requires_destruction(typ.elem_type) {
			return true
		}
	}
	if node.kind in [.ident, .selector, .index]
		&& (typ is types.Array || typ is types.Map || typ is types.Struct)
		&& t.borrowed_projection_clone_required(id, expected)
		&& t.autofree_clone_has_independent_storage(*t.tc.parse_type(expected))
		&& t.tc.ownership_default_clone_missing_method(t.tc.parse_type(expected)) == none {
		// Checked aggregate copies are independent only without retained reference
		// fields. Keep the original expected type when testing the clone.
		return true
	}
	match node.kind {
		.paren, .expr_stmt, .field_init {
			return node.children_count == 1 && t.autofree_value_has_independent_storage(t.a.child(&node, 0), expected, visiting, depth + 1)
		}
		.string_literal {
			return typ is types.String
		}
		.string_interp {
			return typ is types.String && t.tc.ownership_string_interp_allocates(id)
		}
		.infix {
			return expected == flat.source_type_string && node.op == .plus
				&& t.tc.resolve_type(id) is types.String
		}
		.call {
			return t.autofree_independent_call_storage(id, visiting)
		}
		.array_init, .array_literal {
			if typ !is types.Array && typ !is types.ArrayFixed { return false }
			element := if typ is types.Array {
				typ.elem_type.source_type_id()
			} else if typ is types.ArrayFixed {
				typ.elem_type.source_type_id()
			} else {
				u32(0)
			}
			mut has_init := false
			for i in 0 .. node.children_count {
				child_id := t.a.child(&node, i)
				child := t.a.nodes[int(child_id)]
				if node.kind == .array_init && child.kind == .field_init {
					if child.value in ['len', 'cap'] { continue }
					if child.value != 'init' || child.children_count != 1 { return false }
					has_init = true
				}
				if !t.autofree_value_has_independent_storage(child_id, element, visiting, depth + 1) {
					return false
				}
			}
			return node.kind == .array_literal || has_init
				|| t.autofree_default_has_independent_storage(element, visiting, depth + 1)
		}
		.struct_init {
			if typ !is types.Struct || t.type_is_union(typ.source_type_id()) { return false }
			return t.autofree_struct_has_independent_storage(node, typ.source_type_id(), visiting, depth + 1)
		}
		.assoc {
			if typ !is types.Struct || t.type_is_union(typ.source_type_id())
				|| node.children_count == 0 {
				return false
			}
			base := t.a.child(&node, 0)
			if types.unalias_type(t.tc.resolve_type(base)).source_type_id() != typ.source_type_id()
				|| !t.autofree_value_has_independent_storage(base, expected, visiting, depth + 1) {
				return false
			}
			for i in 1 .. node.children_count {
				field := t.a.child_node(&node, i)
				if field.kind != .field_init || field.children_count != 1 { return false }
				field_type := t.lookup_struct_field_type(typ.source_type_id(), field.value) or { return false }
				if t.tc.ownership_type_requires_destruction(t.tc.parse_type(field_type))
					|| !t.autofree_value_has_independent_storage(t.a.child(field, 0), field_type, visiting, depth + 1) {
					return false
				}
			}
			return true
		}
		.block, .match_branch {
			return node.children_count > 0 && t.autofree_value_has_independent_storage(t.a.child(&node, node.children_count - 1), expected, visiting, depth + 1)
		}
		.if_expr, .match_stmt {
			if node.children_count < if node.kind == .if_expr { 3 } else { 2 } { return false }
			for i in 1 .. node.children_count {
				if !t.autofree_value_has_independent_storage(t.a.child(&node, i), expected, visiting, depth + 1) {
					return false
				}
			}
			return true
		}
		else { return false }
	}
}

fn (mut t Transformer) autofree_struct_has_independent_storage(node flat.Node, typ u32, visiting []flat.NodeId, depth int) bool {
	info := t.lookup_struct_info(typ) or { return false }
	mut provided := map[string]bool{}
	for i in 0 .. node.children_count {
		field := t.a.child_node(&node, i)
		if field.kind != .field_init || field.children_count != 1 { return false }
		name := if field.value != '' {
			field.value
		} else if i < info.fields.len {
			info.fields[i].name
		} else {
			return false
		}
		field_type := t.lookup_struct_field_type(typ, name) or { return false }
		if !t.autofree_value_has_independent_storage(t.a.child(field, 0), field_type, visiting, depth + 1) {
			return false
		}
		provided[name] = true
	}
	for field in info.fields {
		if provided[field.name] { continue }
		field_type := t.lookup_struct_field_type(typ, field.name) or { return false }
		if int(field.default_expr) >= 0 {
			if !t.autofree_value_has_independent_storage(field.default_expr, field_type, visiting, depth + 1) {
				return false
			}
		} else if !t.autofree_default_has_independent_storage(field_type, visiting, depth + 1) {
			return false
		}
	}
	return true
}

fn (mut t Transformer) autofree_default_has_independent_storage(typ u32, visiting []flat.NodeId, depth int) bool {
	if depth >= 48 { return false }
	clean := types.unalias_type(t.tc.parse_type(typ))
	if clean is types.Unknown || t.generic_arg_is_unresolved(typ) { return false }
	if !t.tc.ownership_type_requires_destruction(clean) { return true }
	if clean is types.String || clean is types.Array || clean is types.Map
		|| clean is types.OptionType || clean is types.ResultType {
		return true
	}
	if clean is types.ArrayFixed {
		return t.autofree_default_has_independent_storage(clean.elem_type.source_type_id(), visiting, depth + 1)
	}
	if clean is types.Struct && !t.type_is_union(clean.source_type_id()) {
		return t.autofree_struct_has_independent_storage(flat.Node{}, clean.source_type_id(), visiting, depth + 1)
	}
	return false
}
