module transform

import v.flat { NodeId, Node }
import v.types

fn (mut t Transformer) autofree_call_cleanup_types(id flat.NodeId, call flat.Node) []u32 {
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
	if !variadic { t.mark_call_borrowed_fields(id, call, name, params, offset) }
	return t.autofree_call_arg_types(id, call, name, params, offset, if variadic { 0 } else { -1 })
}

// mark_call_borrowed_fields records the arrays that a struct literal argument reads from locals, if
// the callee only borrows the struct. Such a field can hold a slice, the same as an array argument.
// A copy of the slice would have no owner that frees it.
fn (mut t Transformer) mark_call_borrowed_fields(id NodeId, call Node, name string, params []types.Type, offset int) {
	for i in 1 .. call.children_count {
		arg := t.a.node(t.unwrap_parens(t.child(call, i)))
		// The fields of a trailing `@[params]` struct are still separate arguments here.
		param_index := if arg.kind == .field_init { params.len - 1 } else { i - 1 + offset }
		if arg.kind !in [.field_init, .struct_init] || param_index < 0 || param_index >= params.len
			|| types.unalias_type(params[param_index]) !is types.Struct
			|| !t.temporary_parameter_borrows(id, name, param_index, params[param_index]) {
			continue
		}
		if arg.kind == .field_init {
			t.mark_call_borrowed_field(arg)
			continue
		}
		for j in 0 .. arg.children_count {
			field := t.a.child_node(arg, j)
			if field.kind == .field_init { t.mark_call_borrowed_field(field) }
		}
	}
}

fn (mut t Transformer) mark_call_borrowed_field(field &Node) {
	if field.children_count != 1 { return }
	value := t.first_child(field)
	if types.unalias_type(t.tc.resolve_type(value)) !is types.Array { return }
	mut root := t.a.node(t.unwrap_parens(value))
	if root.kind == .index && root.value == 'range' {
		root = t.a.node(t.unwrap_parens(t.first_child(root)))
	}
	if root.kind == .ident { t.call_borrowed_fields[int(value)] = true }
}

// autofree_group_trailing_fields returns the call `f(a: x, b: y)` as `f(T{a: x, b: y})` if the
// caller must free the fields after the call. Otherwise it returns the call as it is.
fn (mut t Transformer) autofree_group_trailing_fields(id flat.NodeId, call flat.Node) flat.Node {
	if isnil(t.tc) || !t.tc.autofree_mode || t.cur_fn_manualfree || t.in_spawn_expr
		|| call.children_count < 2 || t.a.child_node(&call, call.children_count - 1).kind != .field_init {
		return call
	}
	mut first := int(call.children_count) - 1
	for first > 1 && t.a.child_node(&call, first - 1).kind == .field_init {
		first--
	}
	if t.tc.resolved_call_name(id) == none && int(id) !in t.generic_call_spec_cache { return call }
	name := t.call_name_for_node(id, call)
	params := t.concrete_generic_call_param_types(id, call) or {
		t.call_param_types_for_node(name, call)
	}
	if params.len == 0 { return call }
	param := params.last()
	if types.unalias_type(param) !is types.Struct { return call }
	mut fields := []NodeId{cap: int(call.children_count) - first}
	for i in first .. call.children_count {
		fields << t.child(call, i)
	}
	param_id := param.source_type_id()
	literal := t.add_with_children(fields, Node{
		kind:         .struct_init
		pos:          call.pos
		source_value: param_id
		typ:          param_id
	})
	mut children := []NodeId{cap: first + 1}
	for i in 0 .. first {
		children << t.child(call, i)
	}
	children << literal
	start := t.a.children.len
	t.a.children << children
	grouped := Node{
		...call
		children_start: start
		children_count: children.len
	}
	drops := t.autofree_call_cleanup_types(id, grouped)
	return if first < drops.len && drops[first] != 0 { grouped } else { call }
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
		|| !t.tc.ownership_independent_call_result(source) {
		return none
	}
	impls := t.interface_impl_index_for_transform(iface).names.ids
	if impls.len == 0 { return none }
	for impl in impls {
		method := t.tc.concrete_method_signature_key(impl, callee.value) or { return none }
		if !t.tc.ownership_parameter_borrows_temporary(method, 0, t.tc.parse_type(impl), flat.empty_node) {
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
		param_type := params[param_index]
		field := t.a.node(arg)
		if field.kind == .field_init {
			// A single trailing named argument is folded into a struct literal later.
			// Release its temporary only if the callee cannot retain the struct.
			if t.cur_fn_value_semantics || field.children_count != 1
				|| i != call.children_count - 1 || field.value.len == 0
				|| !t.temporary_parameter_borrows(id, name, param_index, param_type) {
				continue
			}
			struct_id := t.params_struct_type_name(t.semantic_type_name(param_type)) or { continue }
			field_id := t.tc.struct_field_type_name(struct_id, field.value) or { continue }
			value := t.a.child(field, 0)
			if t.tc.resolve_type(value).source_type_id() == field_id
				&& t.tc.ownership_type_requires_destruction(t.tc.parse_type(field_id))
				&& t.tc.ownership_fresh_argument(value, t.autofree_generic_return_spec(value, false))
				&& t.tc.ownership_call_result_source_args(value).len == 0 {
				result[i] = field_id
			}
			continue
		}
		arg_type := t.tc.resolve_type(arg)
		// A value argument for a `&T` parameter is passed by its address.
		value_type := if param_type is types.Pointer { *param_type.base_type } else { param_type }
		if arg_type is types.Unknown || arg_type is types.Pointer
			|| (arg_type.source_type_id() != value_type.source_type_id()
				&& !t.autofree_arg_converts_to_sum(arg_type, param_type))
			|| !t.tc.ownership_type_requires_destruction(arg_type)
			|| (!t.tc.ownership_fresh_argument(arg, t.autofree_generic_return_spec(arg, false))
				&& !t.is_fixed_array_slice(arg)
				&& !t.tc.ownership_call_literal_borrows_elements(arg, arg_type)
				&& t.autofree_temporary_projection_root(arg) == none
				&& t.tc.ownership_struct_literal_fresh_fields(arg).len == 0
				&& t.tc.ownership_struct_literal_shallow_fields(arg).len == 0
				&& t.tc.ownership_array_literal_fresh_elements(arg).len == 0)
			|| t.tc.ownership_call_result_source_args(arg).len > 0 {
			continue
		}
		// A temporary array of borrowed elements owns only its buffer.
		if t.temporary_parameter_borrows(id, name, param_index, params[param_index])
			|| (t.tc.ownership_call_array_literal_borrows_elements(arg, arg_type)
				&& t.tc.ownership_parameter_borrows_array_buffer(name, param_index, params[param_index]))
			|| t.tc.ownership_call_borrows_literal_fields(arg, name, param_index, params[param_index]) {
			result[i] = arg_type.source_type_id()
		}
	}
	return result
}

// autofree_arg_converts_to_sum reports a string or struct argument that the call converts to
// a sum type. The sum value then shares the storage of the argument, so the temporary of the
// argument can still own it.
fn (t &Transformer) autofree_arg_converts_to_sum(arg types.Type, param types.Type) bool {
	clean := types.unalias_type(arg)
	return types.unalias_type(param) is types.SumType && (clean is types.String || clean is types.Struct)
}

fn (t &Transformer) autofree_builtin_split(name string) bool {
	if name != 'string.split' { return false }
	file := t.tc.fn_type_files[name] or { return false }
	source := (t.a.cached_header_sources[file] or { file }).replace('\\', '/')
	return source.starts_with('vlib/builtin/') || source.contains('/vlib/builtin/')
}

// autofree_builtin_join is true for the builtin `[]string.join`, which copies the
// strings of its receiver into a new string, so it only reads the receiver.
fn (t &Transformer) autofree_builtin_join(name string) bool {
	if name != '[]string.join' { return false }
	file := t.tc.fn_type_files[name] or { return false }
	source := (t.a.cached_header_sources[file] or { file }).replace('\\', '/')
	return source.starts_with('vlib/builtin/') || source.contains('/vlib/builtin/')
}

// Slot zero represents a method receiver, which is nested in the callee selector
// rather than listed among the call's explicit arguments.
fn (mut t Transformer) autofree_call_receiver_type(id NodeId, call Node, name string, param_type types.Type) u32 {
	// Like an argument, a value receiver of a `&T` method is passed by its address.
	// temporary_parameter_borrows checks that the method does not keep the reference.
	clean_param := types.unalias_type(param_type)
	value_type := if clean_param is types.Pointer { *clean_param.base_type } else { param_type }
	if types.unalias_type(value_type) is types.Pointer { return 0 }
	selector_id := t.call_selector_callee_id(call) or { return 0 }
	selector := t.a.node(selector_id)
	if selector.children_count != 1 { return 0 }
	receiver := t.first_child(selector)
	if t.call_selector_base_is_namespace(receiver, selector.value, name) { return 0 }
	receiver_type := t.tc.resolve_type(receiver)
	receiver_node := t.a.node(t.unwrap_parens(receiver))
	if receiver_type is types.Unknown || types.unalias_type(receiver_type) is types.Pointer
		|| receiver_type.source_type_id() != value_type.source_type_id()
		|| !t.tc.ownership_type_requires_destruction(receiver_type)
		|| t.receiver_selector_is_fn_field(t.normalize_type_alias(t.trim_pointer_type(receiver_type.source_type_id())), selector.value)
		|| (
			!t.tc.ownership_temporary_call_is_fresh(receiver, t.autofree_generic_return_spec(receiver, false))
				&& !t.autofree_receiver_is_fresh(receiver)
				&& !t.tc.ownership_call_literal_borrows_elements(receiver, receiver_type)
				&& !(receiver_node.kind in [.struct_init, .assoc]
					&& t.tc.ownership_independent_literal(receiver, receiver_type.source_type_id()))
				&& t.autofree_temporary_projection_root(receiver) == none && 
			// A by-value struct literal can borrow some fields while owning the others.
			(clean_param is types.Pointer || t.tc.ownership_method_returns_receiver(name)
				|| t.tc.ownership_call_result_source_args(receiver).len > 0
				|| (t.tc.ownership_struct_literal_fresh_fields(receiver).len == 0
					&& t.tc.ownership_struct_literal_shallow_fields(receiver).len == 0))
		)
		|| (!(receiver_type is types.String && t.autofree_builtin_split(name))
			&& !(types.unalias_type(receiver_type) is types.Array && t.autofree_builtin_join(name))
			&& !t.temporary_parameter_borrows(id, name, 0, param_type)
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

// Resolve generic syntax here. The ownership checker decides whether the
// concrete parameter can borrow a temporary.
fn (mut t Transformer) temporary_parameter_borrows(id flat.NodeId, name string, index int, typ types.Type) bool {
	mut template := flat.empty_node
	if spec := t.generic_call_spec_cache[int(id)] {
		decls := t.cached_generic_fn_decls()
		if decl := decls[spec.decl_key] {
			if int(decl.id) >= 0 && (int(decl.id) >= t.transformed_fns.len || !t.transformed_fns[int(decl.id)]) {
				template = decl.id
			}
		}
	}
	if typ is types.Pointer {
		return t.tc.ownership_reference_parameter_borrows_temporary(name, index, typ, template)
	}
	return t.tc.ownership_parameter_borrows_temporary(name, index, typ, template)
}

// is_fixed_array_slice reports `fixed[a..b]` of a fixed array. It has its own buffer, but the
// elements still belong to the fixed array.
fn (mut t Transformer) is_fixed_array_slice(id NodeId) bool {
	node := t.node_value(t.unwrap_parens(id))
	if node.kind != .index || node.value != 'range' || node.children_count == 0 { return false }
	base := t.a.child(&node, 0)
	if types.unalias_type(t.tc.resolve_type(base)) is types.ArrayFixed { return true }
	// A constant array literal can have the storage of a fixed array too.
	return t.const_array_literal_storage_type_name_for_expr(base) != none
}

fn (mut t Transformer) materialize_autofree_call_arg(value NodeId, typ u32, mut drops []NodeId) NodeId {
	return t.materialize_autofree_call_arg_with_cleanup(value, typ, false, mut drops)
}

fn (mut t Transformer) materialize_autofree_call_arg_with_cleanup(value NodeId, typ u32, shallow bool, mut drops []NodeId) NodeId {
	name := t.new_temp('autofree_arg')
	t.set_var_type(name, typ)
	t.pending_stmts << t.make_decl_assign_typed(name, value, typ)
	arg := t.make_ident_typed(name, typ)
	if shallow {
		container := if types.unalias_type(t.tc.parse_type(typ)) is types.Map {
			'map'
		} else {
			'array'
		}
		t.mark_fn_used('${container}.free')
		drops << t.make_call_stmt('${container}__free', [t.make_prefix(.amp, arg)])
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

// materialize_autofree_partial_struct_arg keeps a struct literal argument in a
// temporary. Some fields of the literal borrow their values, so after the call
// only the fields that own new storage are freed.
fn (mut t Transformer) materialize_autofree_partial_struct_arg(arg_id NodeId, typ u32, mut drops []NodeId) ?NodeId {
	if t.tc.ownership_fresh_argument(arg_id, t.autofree_generic_return_spec(arg_id, false)) {
		return none
	}
	fields := t.tc.ownership_struct_literal_fresh_fields(arg_id)
	shallow_fields := t.tc.ownership_struct_literal_shallow_fields(arg_id)
	if fields.len == 0 && shallow_fields.len == 0 {
		return none
	}
	value := t.transform_expr(arg_id)
	name := t.new_temp('autofree_arg')
	t.set_var_type(name, typ)
	t.pending_stmts << t.make_decl_assign_typed(name, value, typ)
	for field in fields {
		field_type := t.tc.struct_field_type_name(typ, field) or { continue }
		$if ownership ? {
			for receiver in t.tc.ownership_drop_methods_for_type(t.tc.parse_type(field_type)) {
				t.mark_fn_used_name('${flat.source_type_name(receiver)}.free')
			}
		}
		drops << t.make_call_stmt('drop_owned', [
			t.make_selector(t.make_ident_typed(name, typ), field, field_type),
		])
	}
	// The elements of these arrays are borrowed, so only the storage of each
	// array is freed.
	if shallow_fields.len > 0 {
		t.mark_fn_used('array.free')
	}
	for field in shallow_fields {
		field_type := t.tc.struct_field_type_name(typ, field) or { continue }
		drops << t.make_call_stmt('array__free', [
			t.make_prefix(.amp, t.make_selector(t.make_ident_typed(name, typ), field, field_type)),
		])
	}
	return t.make_ident_typed(name, typ)
}

// materialize_autofree_mixed_array_arg keeps an array literal argument in a temporary. Some of its
// elements are borrowed, so after the call only the new elements and the storage of the array are
// freed.
fn (mut t Transformer) materialize_autofree_mixed_array_arg(arg_id NodeId, typ u32, mut drops []NodeId) ?NodeId {
	elements := t.tc.ownership_array_literal_fresh_elements(arg_id)
	array_type := t.tc.resolve_type(arg_id)
	if elements.len == 0 || array_type !is types.Array { return none }
	element_type := array_type.elem_type.source_type_id()
	value := t.transform_expr(arg_id)
	name := t.new_temp('autofree_arg')
	t.set_var_type(name, typ)
	t.pending_stmts << t.make_decl_assign_typed(name, value, typ)
	$if ownership ? {
		for receiver in t.tc.ownership_drop_methods_for_type(t.tc.parse_type(element_type)) {
			t.mark_fn_used_name('${flat.source_type_name(receiver)}.free')
		}
	}
	for i in elements {
		drops << t.make_call_stmt('drop_owned', [
			t.make_index(t.make_ident_typed(name, typ), t.make_int_literal(i), element_type),
		])
	}
	t.mark_fn_used('array.free')
	drops << t.make_call_stmt('array__free', [t.make_prefix(.amp, t.make_ident_typed(name, typ))])
	return t.make_ident_typed(name, typ)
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
	if !t.tc.ownership_fresh_argument(receiver, t.autofree_generic_return_spec(receiver, false)) {
		return false
	}
	if t.tc.ownership_fresh_operator_result(receiver) { return true }
	node := t.a.node(receiver)
	// A concatenation or an interpolation, such as `'x${n}'.to_upper()`, is a new string.
	if t.a.node(t.unwrap_parens(receiver)).kind in [.string_interp, .infix]
		&& t.tc.resolve_type(receiver) is types.String {
		return true
	}
	if node.kind == .index && index_node_is_range(t.a, node) && t.tc.resolve_type(receiver) is types.String {
		return true
	}
	if node.kind != .call || !t.tc.ownership_independent_call_result(receiver) { return false }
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
