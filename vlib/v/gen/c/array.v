module c

import v.flat
import v.gen.c.naming
import v.types { unalias_type }
import strings

// array_like_type supports array like type handling for c.
fn array_like_type(t types.Type) ?types.Array {
	if t is types.Array {
		return t
	}
	if t is types.Alias {
		base := *t.base_type
		if base is types.Array {
			return base
		}
	}
	return none
}

// array_fixed_type supports array fixed type handling for c.
fn array_fixed_type(t types.Type) ?types.ArrayFixed {
	clean := unalias_type(t)
	if clean is types.ArrayFixed {
		return clean
	}
	return none
}

fn fixed_array_pointer_type(t types.Type) ?types.ArrayFixed {
	clean := if t is types.Alias { *t.base_type } else { t }
	if clean is types.Pointer {
		return array_fixed_type(clean.base_type)
	}
	return none
}

fn (mut g FlatGen) fixed_array_decay_byte_compatible(actual types.Type, expected types.Type) bool {
	a := unalias_type(actual)
	e := unalias_type(expected)
	if a is types.ArrayFixed && e is types.ArrayFixed {
		return g.fixed_array_len_value(a) == g.fixed_array_len_value(e)
			&& g.fixed_array_decay_byte_compatible(a.elem_type, e.elem_type)
	}
	if a is types.Pointer && e is types.Pointer {
		return g.fixed_array_decay_byte_compatible(a.base_type, e.base_type)
	}
	return a.source_type_id() in [flat.source_type_char, flat.source_type_i8, flat.source_type_u8] && e.source_type_id() in [
		flat.source_type_char,
		flat.source_type_i8,
		flat.source_type_u8,
	]
}

fn (mut g FlatGen) fixed_array_decay_shape_equal(actual types.Type, expected types.Type, allow_byte_cast bool) bool {
	a := unalias_type(actual)
	e := unalias_type(expected)
	if a is types.ArrayFixed {
		return e is types.ArrayFixed && g.fixed_array_len_value(a) == g.fixed_array_len_value(e)
			&& g.fixed_array_decay_shape_equal(a.elem_type, e.elem_type, allow_byte_cast)
	}
	if e is types.ArrayFixed {
		return false
	}
	if a is types.Pointer {
		return e is types.Pointer && g.fixed_array_decay_shape_equal(a.base_type, e.base_type,
			allow_byte_cast)
	}
	if e is types.Pointer {
		return false
	}
	return cgen_types_equal_after_alias_erasure(a, e)
		|| (allow_byte_cast && a.source_type_id() in [flat.source_type_char, flat.source_type_i8,
			flat.source_type_u8]
			&& e.source_type_id() in [flat.source_type_char, flat.source_type_i8, flat.source_type_u8])
}

fn fixed_array_index_info(t types.Type) (bool, bool, types.ArrayFixed) {
	if fixed := array_fixed_type(t) {
		return true, false, fixed
	}
	if t is types.Pointer {
		base := t.base_type
		// Pointer indexing follows the checker, which unwraps one pointee alias.
		// Further aliases index the pointer itself before indexing the array value.
		inner := if base is types.Alias { base.base_type } else { base }
		if inner is types.ArrayFixed {
			return true, true, inner
		}
	}
	return false, false, types.ArrayFixed{}
}

// Array accessors take a scalar index. Unpack compact integer storage
// before passing the index to C, rejecting a wide index that cannot fit.
fn (mut g FlatGen) gen_array_index_operand(id flat.NodeId) {
	if g.a.nodes[int(id)].kind != .int_literal {
		typ := g.usable_expr_type(id)
		if types.is_custom_integer(typ) {
			g.write('((i64)(${g.width_count(id, typ)}))')
			return
		}
	}
	g.gen_expr(id)
}

fn (mut g FlatGen) gen_fixed_array_index(index_id flat.NodeId, len string) {
	index_node := g.a.nodes[int(index_id)]
	skip_check := !g.checked_unsafe && (g.direct_array_access || g.unsafe_depth > 0)
	if skip_check || index_node.kind == .int_literal {
		g.gen_array_index_operand(index_id)
		return
	}
	index_type := unalias_type(g.usable_expr_type(index_id))
	index_type_name_id := index_type.source_type_id()
	helper := match index_type_name_id {
		flat.source_type_i64 { 'v_fixed_index_i64' }
		flat.source_type_u64 { 'v_fixed_index_u64' }
		else { 'v_fixed_index' }
	}
	g.write('${helper}(')
	g.gen_array_index_operand(index_id)
	g.write(', ${len})')
}

fn (mut g FlatGen) string_index_helper(index_id flat.NodeId) string {
	index_type := cgen_unalias_type(g.usable_expr_type(index_id))
	return match index_type.source_type_id() {
		cgen_i128_source_type { 'string__at_i128' }
		cgen_u128_source_type { 'string__at_u128' }
		flat.source_type_i64, flat.source_type_isize { 'string__at_i64' }
		flat.source_type_u8, flat.source_type_u16, flat.source_type_u32, flat.source_type_u64,
		cgen_uint_source_type {
			'string__at_u64'
		}
		else { 'string__at' }
	}
}

// gen_string_index_address retains bounds checks before taking the address of a byte.
fn (mut g FlatGen) gen_string_index_address(id flat.NodeId) bool {
	node := g.a.node(id)
	if node.kind == .paren && node.children_count > 0 {
		return g.gen_string_index_address(g.a.child(node, 0))
	}
	if node.kind != .index || node.value == 'range' || node.children_count != 2 {
		return false
	}
	base_id := g.a.child(node, 0)
	if unalias_type(g.usable_expr_type(base_id)) !is types.String {
		return false
	}
	index_id := g.a.child(node, 1)
	index_semantic_type := unalias_type(g.usable_expr_type(index_id))
	wide_index := int128_signedness(index_semantic_type)
	checked := (g.checked_unsafe || (!g.direct_array_access && g.unsafe_depth == 0))
		&& !(node.is_in_range_index() && !g.force_bounds_checking)
	if !checked && wide_index == none {
		g.write('&')
		g.gen_expr(id)
		return true
	}
	index_type := g.value_c_type(index_semantic_type)
	base_tmp := g.tmp_name()
	index_tmp := g.tmp_name()
	// Evaluate both operands once, preserving the index width for the checked helper.
	g.write('({ string ${base_tmp} = ')
	g.gen_expr(base_id)
	g.write('; ${index_type} ${index_tmp} = ')
	g.gen_expr(index_id)
	g.write('; ')
	if signed := wide_index {
		if checked && 'no_bounds_checking' !in g.compile_defines {
			g.write('if (')
			if signed {
				g.write('__v_i128_lt(${index_tmp}, __v_i128_from_i64(0)) || ')
			}
			g.write('${int128_helper(signed, 'ge')}(${index_tmp}, ${int128_helper(signed, 'from_i64')}(${base_tmp}.len))) v_panic(_S("string index out of range")); ')
		}
		// The portable representation is a struct, so even unchecked indexing needs
		// an explicit conversion. Checked indexes are known to fit the string length.
		conversion := int128_helper(signed, if signed { 'to_i64' } else { 'to_u64' })
		g.write('&${base_tmp}.str[${conversion}(${index_tmp})]; })')
	} else {
		helper := g.string_index_helper(index_id)
		g.write('(void)${helper}(${base_tmp}, ${index_tmp}); &${base_tmp}.str[${index_tmp}]; })')
	}
	return true
}

fn (g &FlatGen) fixed_array_type_from_alias_text(type_name_id u32) ?types.ArrayFixed {
	mut cur := if flat.source_type_shape(type_name_id).has(.padded) {
		flat.source_type_syntax(type_name_id).trimmed()
	} else {
		type_name_id
	}
	for _ in 0 .. 16 {
		if cur == 0 {
			return none
		}
		if fixed := array_fixed_type(g.tc.parse_type(cur)) {
			return fixed
		}
		mut next := g.tc.type_aliases.type_id(cur) or { u32(0) }
		if next == 0 {
			qname := g.tc.qualify_type_name(cur)
			next = g.tc.type_aliases.type_id(qname) or { u32(0) }
		}
		if next == 0 || next == cur {
			return none
		}
		cur = next
	}
	return none
}

fn runtime_array_struct_type(t &types.Type) bool {
	if t is types.Struct {
		return t.source_type_id() == cgen_array_source_type || t.source_type_id() == cgen_capital_array_source_type
	}
	if t is types.Alias {
		return runtime_array_struct_type(t.base_type)
	}
	return false
}

fn runtime_array_struct_index_info(t types.Type) (bool, bool) {
	if runtime_array_struct_type(t) {
		return true, false
	}
	if t is types.Pointer {
		if runtime_array_struct_type(t.base_type) {
			return true, true
		}
	}
	return false, false
}

fn (mut g FlatGen) array_allocation_expr(elem_type &types.Type, length string, capacity string) string {
	ct := g.value_sizeof_target(elem_type)
	layout := g.tc.allocation_layout(elem_type)
	if layout.has(.aligned) {
		return '__new_array_aligned(${length}, ${capacity}, sizeof(${ct}), V_ALIGNOF(${ct}))'
	}
	if !layout.has(.scanned) {
		return '__new_array_noscan(${length}, ${capacity}, sizeof(${ct}))'
	}
	return 'array_new(sizeof(${ct}), ${length}, ${capacity})'
}

// gen_array_literal_value emits array literal value output for c.
fn (mut g FlatGen) gen_array_literal_value(node flat.Node, elem_type types.Type) {
	canonical_elem_type := g.canonical_import_alias_type_for_node(elem_type, &node)
	c_elem := g.value_c_type(canonical_elem_type)
	sizeof_elem := g.value_sizeof_target(canonical_elem_type)
	count := node.children_count
	if count == 0 {
		g.write(g.array_allocation_expr(canonical_elem_type, '0', '0'))
		return
	}
	aligned := g.tc.requires_aligned_allocation(canonical_elem_type)
	new_fn := if aligned {
		'new_array_from_c_array_aligned'
	} else if count == 1 && !g.tc.allocation_layout(canonical_elem_type).has(.scanned) {
		'new_array_from_c_array_noscan'
	} else {
		'new_array_from_c_array'
	}
	// Size the compound literal explicitly. TinyCC mis-accounts an unsized
	// `(T[]){a, b}` whose elements are struct values rather than brace
	// initializers, and aborts with an internal `initializer overflow`.
	g.write('${new_fn}(${count}, ${count}, sizeof(${sizeof_elem}), ')
	if g.ccompiler == 'cplusplus' {
		g.write('__internal_symbol_cpp_array(')
	}
	g.write('(${c_elem}[${count}]){')
	for i in 0 .. count {
		if i > 0 {
			g.write(', ')
		}
		// Emit each element against the concrete element type, not the enclosing
		// `expected_expr_type` (which is the whole array). A bare generic struct element
		// (`Box{..}` in a `[]Box[int]` literal) otherwise sees the array type, fails the
		// `generic_struct_init_instance_type` array skip, and is emitted as the bare `Box`
		// while the array storage is `Box_int` — incompatible C.
		child_id := g.a.child(&node, i)
		if fixed := array_fixed_type(canonical_elem_type) {
			initializer := g.fixed_array_initializer_string(child_id, fixed)
			if initializer.len > 0 {
				g.write(initializer)
				continue
			}
		}
		g.gen_expr_with_expected_type(child_id, canonical_elem_type)
	}
	g.write('}')
	if g.ccompiler == 'cplusplus' {
		g.write(')')
	}
	if aligned {
		g.write(', V_ALIGNOF(${sizeof_elem})')
	}
	g.write(')')
}

// gen_array_init_value emits a dynamic `[]T{len:, cap:, init:}` as a C value.
// Most source array initializers are lowered by the transform, but imported struct
// field defaults are deliberately left for cgen and can still reach this path.
fn (mut g FlatGen) gen_array_init_value(node flat.Node, elem_type types.Type) {
	len_id := g.array_init_field_value(node, 'len') or { flat.empty_node }
	cap_id := g.array_init_field_value(node, 'cap') or { flat.empty_node }
	init_id := g.array_init_field_value(node, 'init') or { flat.empty_node }
	c_elem := g.value_sizeof_target(elem_type)
	if int(init_id) < 0 {
		length := if int(len_id) >= 0 { g.expr_to_string(len_id) } else { '0' }
		capacity := if int(cap_id) >= 0 { g.expr_to_string(cap_id) } else { '0' }
		g.write(g.array_allocation_expr(elem_type, length, capacity))
		return
	}
	len_name := g.tmp_name()
	cap_name := g.tmp_name()
	array_name := g.tmp_name()
	index_name := g.tmp_name()
	int_type := g.value_c_type(types.Type(types.int_))
	g.write('({ ${int_type} ${len_name} = ')
	if int(len_id) >= 0 {
		g.gen_expr_with_expected_type(len_id, types.Type(types.int_))
	} else {
		g.write('0')
	}
	g.write('; ${int_type} ${cap_name} = ')
	if int(cap_id) >= 0 {
		g.gen_expr_with_expected_type(cap_id, types.Type(types.int_))
	} else {
		g.write('0')
	}
	allocation := g.array_allocation_expr(elem_type, len_name, cap_name)
	g.write('; Array ${array_name} = ${allocation}; ')
	g.write('for (${int_type} ${index_name} = 0; ${index_name} < ${array_name}.len; ${index_name}++) { ')
	if g.node_contains_ident(init_id, 'index') {
		g.write('${int_type} ${g.local_decl_cname('index')} = ${index_name}; ')
	}
	if g.node_contains_ident(init_id, 'it') {
		g.write('${int_type} ${g.local_decl_cname('it')} = ${index_name}; ')
	}
	if fixed := array_fixed_type(elem_type) {
		g.write('memcpy(array_get(${array_name}, ${index_name}), ')
		g.gen_fixed_array_copy_source(init_id, fixed)
		g.write(', sizeof(${c_elem})); ')
	} else {
		g.write('*((${c_elem}*)array_get(${array_name}, ${index_name})) = ')
		g.gen_expr_with_expected_type(init_id, elem_type)
		g.write('; ')
	}
	g.write('} ${array_name}; })')
}

fn (mut g FlatGen) gen_array_equality_literal_arg(names []string, arg_idx int, arg_id flat.NodeId, node flat.Node) bool {
	if arg_idx !in [0, 1] || node.kind != .array_literal
		|| !names.any(it in ['__v_array_eq_raw', '__v_array_eq_string', '__v_array_eq_array']) {
		return false
	}
	// The string equality helper only reads data and len during this call.
	// Borrow the compound literal instead of allocating an unowned array buffer.
	if g.tc.autofree_mode && '__v_array_eq_string' in names && g.ccompiler != 'cplusplus'
		&& node.children_count > 0 {
		count := node.children_count
		g.write('((Array){.len = ${count}, .data = (string[${count}]){')
		for i in 0 .. count {
			if i > 0 {
				g.write(', ')
			}
			g.gen_expr_with_expected_type(g.a.child(&node, i), types.Type(types.String{}))
		}
		g.write('}})')
		return true
	}
	if arr := array_like_type(g.usable_expr_type(arg_id)) {
		g.gen_array_literal_value(node, arr.elem_type)
		return true
	}
	if arr := array_like_type(g.parse_node_type(&node)) {
		g.gen_array_literal_value(node, arr.elem_type)
		return true
	}
	return false
}

fn (mut g FlatGen) gen_array_literal_ptr_arg(node flat.Node, elem_type types.Type) {
	c_elem := g.value_c_type(elem_type)
	g.write('(${c_elem}[]){')
	for i in 0 .. node.children_count {
		if i > 0 {
			g.write(', ')
		}
		g.gen_expr_with_expected_type(g.a.child(&node, i), elem_type)
	}
	if node.children_count == 0 {
		g.write('0')
	}
	g.write('}')
}

fn (mut g FlatGen) gen_fixed_array_literal_value(node flat.Node, fixed types.ArrayFixed) {
	c_elem, dims := g.fixed_array_decl_parts(fixed)
	g.write('(${c_elem}${dims}){')
	for i in 0 .. node.children_count {
		if i > 0 {
			g.write(', ')
		}
		child_id := g.a.child(&node, i)
		if elem_fixed := array_fixed_type(fixed.elem_type) {
			initializer := g.fixed_array_initializer_string(child_id, elem_fixed)
			if initializer.len > 0 {
				g.write(initializer)
				continue
			}
		}
		g.gen_expr_with_expected_type(child_id, fixed.elem_type)
	}
	g.write('}')
}

fn (mut g FlatGen) gen_pointer_arg_from_array_literal(node flat.Node, expected types.Type) bool {
	if node.kind != .array_literal {
		return false
	}
	if expected is types.Pointer {
		g.gen_array_literal_ptr_arg(node, expected.base_type)
		return true
	}
	return false
}

// gen_fixed_array_copy_data_arg keeps temporary array storage alive through an
// immediate copy while retaining the normal nested-array lowering.
fn (mut g FlatGen) gen_fixed_array_copy_data_arg(id flat.NodeId, arr types.ArrayFixed) {
	g.write(g.cpp_copy_source_prefix())
	g.gen_fixed_array_data_arg(id, arr)
	g.write(g.cpp_copy_source_suffix())
}

// gen_fixed_array_data_arg emits fixed array data arg output for c.
fn (mut g FlatGen) gen_fixed_array_data_arg(id flat.NodeId, arr types.ArrayFixed) {
	node := g.a.nodes[int(id)]
	if node.kind == .cast_expr && node.source_value_id() in [flat.source_type_voidptr,
		flat.source_type_id('builtin.voidptr')]
		&& node.children_count > 0 {
		g.gen_fixed_array_data_arg(g.a.child(&node, 0), arr)
		return
	}
	if node.kind == .prefix && node.op == .amp && node.children_count > 0 {
		child_id := g.a.child(&node, 0)
		child := g.a.nodes[int(child_id)]
		if child.kind == .ident {
			if param_type := g.current_param_type(child.value) {
				if array_fixed_type(param_type) != none {
					g.gen_expr(child_id)
					return
				}
			}
		}
	}
	if node.kind in [.block, .expr_stmt] && node.children_count == 1 {
		g.gen_fixed_array_data_arg(g.a.child(&node, 0), arr)
		return
	}
	if node.kind == .array_literal {
		if elem_fixed := array_fixed_type(arr.elem_type) {
			if g.fixed_array_literal_needs_runtime_copy(node, elem_fixed) {
				g.gen_nested_fixed_array_literal_copy(node, arr, elem_fixed)
				return
			}
		}
		c_elem := g.value_c_type(arr.elem_type)
		g.write('(${c_elem}[]){')
		for i in 0 .. node.children_count {
			if i > 0 {
				g.write(', ')
			}
			child_id := g.a.child(&node, i)
			if elem_fixed := array_fixed_type(arr.elem_type) {
				initializer := g.fixed_array_initializer_string(child_id, elem_fixed)
				if initializer.len > 0 {
					g.write(initializer)
					continue
				}
			}
			if types.is_custom_integer(arr.elem_type) {
				g.gen_expr_with_expected_type(child_id, arr.elem_type)
			} else {
				g.gen_expr(child_id)
			}
		}
		g.write('}')
		return
	}
	if node.kind in [.array_init, .struct_init] && node.children_count == 0 {
		c_elem, dims := g.fixed_array_decl_parts(arr)
		g.write('(${c_elem}${dims})')
		g.write(g.empty_fixed_array_initializer_string(arr))
		return
	}
	if node.kind == .paren && node.children_count > 0 {
		g.gen_fixed_array_data_arg(g.a.child(&node, 0), arr)
		return
	}
	if node.kind == .dump_expr && node.children_count > 0 {
		g.gen_fixed_array_data_arg(g.a.child(&node, 0), arr)
		return
	}
	if node.kind in [.cast_expr, .as_expr] && node.children_count > 0 {
		child_id := g.a.child(&node, 0)
		child := g.a.nodes[int(child_id)]
		if child.kind == .array_literal {
			g.gen_fixed_array_data_arg(child_id, arr)
			return
		}
		if child.kind == .postfix && child.children_count > 0 {
			post_child_id := g.a.child(&child, 0)
			if g.a.nodes[int(post_child_id)].kind == .array_literal {
				g.gen_fixed_array_data_arg(post_child_id, arr)
				return
			}
		}
	}
	if node.kind == .postfix && node.children_count > 0 {
		child_id := g.a.child(&node, 0)
		child := g.a.nodes[int(child_id)]
		if child.kind == .array_literal {
			g.gen_fixed_array_data_arg(child_id, arr)
			return
		}
	}
	annotated_is_fixed := node.typ != 0 && array_fixed_type(g.parse_node_type(&node)) != none
	if !annotated_is_fixed
		&& fixed_array_option_payload_type(types.unwrap_pointer(g.usable_expr_type(id))) != none {
		g.gen_expr(id)
		g.write('.value')
		return
	}
	// A fixed-array value (e.g. `[4]u8` color) is sometimes represented as a dynamic
	// `Array`; a C fixed-array parameter decays to `elem*`, so pass the data pointer.
	if types.unwrap_pointer(g.usable_expr_type(id)) is types.Array {
		elem_ct := g.fixed_array_elem_c_type(arr.elem_type)
		g.write('(${elem_ct}*)(')
		g.gen_expr(id)
		g.write(').data')
		return
	}
	actual := unalias_type(g.usable_expr_type(id))
	if actual is types.Pointer && fn_type_from(actual.base_type) != none {
		// C array parameters decay to pointers. Preserve a callback slot's
		// address by supplying its pointer context instead of the array type.
		g.gen_expr_with_expected_type(id, actual)
		return
	}
	g.gen_expr(id)
}

fn (g &FlatGen) fixed_array_literal_needs_runtime_copy(node flat.Node, elem_fixed types.ArrayFixed) bool {
	for i in 0 .. node.children_count {
		if g.fixed_array_initializer_string(g.a.child(&node, i), elem_fixed).len == 0 {
			return true
		}
	}
	return false
}

// gen_cabi_fixed_array_data_arg materializes fixed arrays whose V element storage
// differs from the declared C ABI. In particular, V `int` is i64 while `int` in a
// `fn C.` fixed-array parameter is the platform C int.
fn (mut g FlatGen) gen_cabi_fixed_array_data_arg(id flat.NodeId, arr types.ArrayFixed, callee_name string) bool {
	c_elem := g.c_extern_interop_type_name(arr.elem_type) or { return false }
	// V export wrappers keep the V fixed-array typedef. Only a scalar int
	// converts at that boundary, so let the normal array path pass V storage.
	if c_elem == 'int' && callee_name.trim_string_left('C.') in g.main_export_owners {
		return false
	}
	if c_elem == g.value_c_type(arr.elem_type) {
		return false
	}
	initializer := g.fixed_array_initializer_string(id, arr)
	if trimmed_space(initializer).len == 0 {
		return false
	}
	g.write('(${c_elem}[])${initializer}')
	return true
}

fn (mut g FlatGen) gen_new_array_fixed_data_arg(call flat.Node, arg_start int, arg_idx int, arg_id flat.NodeId, name string, fallback string) bool {
	if arg_idx != 3
		|| (name !in ['new_array_from_c_array', 'array__new_array_from_c_array']
			&& fallback !in ['new_array_from_c_array', 'array__new_array_from_c_array'])
		|| arg_start + 2 >= call.children_count {
		return false
	}
	sizeof_id := g.a.child(&call, arg_start + 2)
	sizeof_node := g.a.nodes[int(sizeof_id)]
	if sizeof_node.kind != .sizeof_expr || sizeof_node.source_value_id() == 0 {
		return false
	}
	elem_type := g.tc.parse_type(sizeof_node.source_value_id())
	g.gen_fixed_array_data_arg(arg_id, types.ArrayFixed{
		elem_type: elem_type
	})
	return true
}

// gen_nested_fixed_array_literal_copy materializes nested fixed-array elements that cannot be
// represented as C initializers, such as calls returning fixed-array wrapper structs.
// The statement expression yields a struct wrapping the array: a struct rvalue's array
// member lives until the end of the full expression, while a block-scoped array would
// decay to a pointer to storage that ends with the block, before the caller copies it.
fn (mut g FlatGen) gen_nested_fixed_array_literal_copy(node flat.Node, arr types.ArrayFixed, elem_fixed types.ArrayFixed) {
	c_elem, dims := g.fixed_array_decl_parts(arr)
	tmp := g.tmp_name()
	g.write('({ struct { ${c_elem} arr${dims}; } ${tmp} = {0}; ')
	for i in 0 .. node.children_count {
		g.write('memmove(${tmp}.arr[${i}], ')
		child_id := g.a.child(&node, i)
		literal := g.fixed_array_compound_literal_expr(child_id, elem_fixed)
		if trimmed_space(literal).len > 0 {
			g.write(literal)
		} else {
			g.gen_fixed_array_data_arg(child_id, elem_fixed)
		}
		g.write(', sizeof(${tmp}.arr[${i}])); ')
	}
	g.write('${tmp}; }).arr')
}

fn fixed_array_option_payload_type(typ types.Type) ?types.ArrayFixed {
	if typ is types.OptionType {
		return array_fixed_type(typ.base_type)
	}
	if typ is types.ResultType {
		return array_fixed_type(typ.base_type)
	}
	return none
}

fn (mut g FlatGen) gen_fixed_array_init_expr(init_id flat.NodeId, elem_type types.Type, index int, uses_index bool) {
	if !uses_index {
		g.gen_expr_with_expected_type(init_id, elem_type)
		return
	}
	g.write('({ int index = ${index}; ')
	g.gen_expr_with_expected_type(init_id, elem_type)
	g.write('; })')
}

fn (g &FlatGen) node_contains_ident(id flat.NodeId, name string) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	if node.kind == .ident && node.value == name {
		return true
	}
	for i in 0 .. node.children_count {
		if g.node_contains_ident(g.a.child(&node, i), name) {
			return true
		}
	}
	return false
}

fn (g &FlatGen) array_init_field_value(node flat.Node, field_name string) ?flat.NodeId {
	for i in 0 .. node.children_count {
		field := g.a.child_node(&node, i)
		if field.kind == .field_init && field.value == field_name && field.children_count > 0 {
			return g.a.child(field, 0)
		}
	}
	return none
}

fn (mut g FlatGen) gen_fixed_array_pointer_lvalue_arg(id flat.NodeId, expected types.Type) bool {
	expected_ptr := unalias_type(expected)
	if expected_ptr !is types.Pointer {
		return false
	}
	expected_fixed := array_fixed_type(unalias_type(expected_ptr.base_type))
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	// A literal is never a fixed array and an address is a pointer: both are
	// rejected below without resolving the expression.
	if node.kind in [.int_literal, .float_literal, .bool_literal, .char_literal, .string_literal,
		.string_interp] || (node.kind == .prefix && node.op == .amp) {
		return false
	}
	// A parameter's declared type wins; resolve the expression type only otherwise.
	mut actual := types.Type(types.void_)
	mut has_param_type := false
	if node.kind == .ident {
		if param_type := g.current_param_type(node.value) {
			actual = param_type
			has_param_type = true
		}
	}
	if !has_param_type {
		actual = g.body_resolve_type(id)
	}
	if actual is types.Pointer {
		return false
	}
	if actual_fixed := array_fixed_type(unalias_type(actual)) {
		if unalias_type(expected_ptr.base_type) is types.Void {
			g.gen_fixed_array_data_arg(id, actual_fixed)
			return true
		}
		if fixed := expected_fixed {
			if inner_fixed := array_fixed_type(unalias_type(actual_fixed.elem_type)) {
				if g.fixed_array_decay_shape_equal(types.Type(inner_fixed), types.Type(fixed),
					false) {
					if g.expr_is_addressable(id) {
						g.gen_expr(id)
					} else {
						g.gen_fixed_array_data_arg(id, actual_fixed)
					}
					return true
				}
				if g.fixed_array_decay_shape_equal(types.Type(inner_fixed), types.Type(fixed),
					true) {
					g.write('(${g.cast_c_type(expected_ptr)})')
					if g.expr_is_addressable(id) {
						g.gen_expr(id)
					} else {
						g.gen_fixed_array_data_arg(id, actual_fixed)
					}
					return true
				}
			}
			if !g.expr_is_addressable(id) {
				return false
			}
			g.write('&')
			g.gen_expr(id)
			return true
		}
		if g.fixed_array_decay_shape_equal(actual_fixed.elem_type, expected_ptr.base_type, false) {
			g.gen_fixed_array_data_arg(id, actual_fixed)
			return true
		}
		if g.fixed_array_decay_byte_compatible(actual_fixed.elem_type, expected_ptr.base_type)
			&& !cgen_types_equal_after_alias_erasure(actual_fixed.elem_type, expected_ptr.base_type) {
			g.write('(${g.cast_c_type(expected_ptr)})')
			g.gen_fixed_array_data_arg(id, actual_fixed)
			return true
		}
	}
	return false
}

// gen_array_push_many_stmt emits array push many stmt output for c.
fn (mut g FlatGen) gen_array_push_many_stmt(lhs_id flat.NodeId, rhs_id flat.NodeId) {
	lhs_is_ptr := g.tc.resolve_type(lhs_id) is types.Pointer
	amp := if lhs_is_ptr { '' } else { '&' }
	rhs_type := types.unwrap_pointer(g.tc.resolve_type(rhs_id))
	if rhs_fixed := array_fixed_type(rhs_type) {
		g.write('array_push_many_ptr(${amp}')
		gen_expr_lvalue(mut g, lhs_id)
		g.write(', ')
		g.gen_fixed_array_data_arg(rhs_id, rhs_fixed)
		len_expr := g.fixed_array_len_value(rhs_fixed)
		g.writeln(', ${len_expr});')
		return
	}
	tmp := g.tmp_name()
	g.write('{ Array ${tmp} = ')
	g.gen_expr(rhs_id)
	g.writeln(';')
	g.write('array__push_many(${amp}')
	gen_expr_lvalue(mut g, lhs_id)
	g.writeln(', ${tmp}.data, ${tmp}.len); }')
}

// gen_slice_expr emits slice expr output for c.
fn (mut g FlatGen) gen_slice_expr(node flat.Node, base_id flat.NodeId, base_type types.Type) {
	start_node := g.a.child_node(&node, 1)
	has_start := start_node.kind != .empty
	has_end := node.children_count > 2
	base_str := g.expr_to_string(base_id)
	base_unptr := types.unwrap_pointer(base_type)
	base_is_string := base_unptr is types.String
	base_value_str := if base_type is types.Pointer && base_is_string {
		'*(${base_str})'
	} else {
		base_str
	}
	is_array, is_ptr, _ := array_index_info(base_type)
	is_fixed_array, fixed_is_ptr, fixed := fixed_array_index_info(base_type)
	start_str := if has_start { g.expr_to_string(g.a.child(&node, 1)) } else { '0' }
	end_str := if has_end {
		g.expr_to_string(g.a.child(&node, 2))
	} else if is_fixed_array {
		g.fixed_array_len_value(fixed)
	} else if is_array && is_ptr {
		'(${base_str})->len'
	} else {
		'(${base_value_str}).len'
	}
	gated := node.op == .gated_index
	if base_is_string {
		if g.race {
			g.write(if gated { 'string__substr_ni(' } else { 'string__substr(' })
			if !g.gen_race_string_read(base_id) {
				g.write(base_value_str)
			}
			g.write(', ${start_str}, ${end_str})')
			return
		}
		if gated {
			g.write('string__substr_ni(${base_value_str}, ${start_str}, ${end_str})')
		} else {
			g.write('string__substr(${base_value_str}, ${start_str}, ${end_str})')
		}
	} else if is_fixed_array {
		c_elem := g.fixed_array_elem_c_type(fixed.elem_type)
		mut data_str := if fixed_is_ptr { '(*${base_str})' } else { base_str }
		base_node := g.a.nodes[int(base_id)]
		local_fixed_array := base_node.kind == .ident
			&& (g.ident_is_local_binding(base_node.value)
				|| g.const_ref_name_from_node(base_node).len == 0)
		literal := if local_fixed_array {
			''
		} else {
			g.fixed_array_compound_literal_expr(base_id, fixed)
		}
		is_literal := trimmed_space(literal).len > 0
		if is_literal {
			data_str = literal
		}
		aligned := g.tc.requires_aligned_allocation(fixed.elem_type)
		alignment_arg := if aligned { ', V_ALIGNOF(${c_elem})' } else { ', 0' }
		len_val := g.fixed_array_len_value(fixed)
		// The gated form clamps its bounds, matching dynamic-array slice_ni semantics.
		helper := if gated {
			'new_array_from_c_array_range_ni'
		} else {
			'new_array_from_c_array_range'
		}
		// Copy only the selected elements, into a buffer that the result owns (#35421).
		// C does not order the arguments of a call, so evaluate the operands first.
		data_tmp := g.tmp_name()
		start_tmp := g.tmp_name()
		end_tmp := g.tmp_name()
		if is_literal || fixed_is_ptr || g.expr_is_addressable(base_id) {
			g.write('({ void* ${data_tmp} = (void*)&(${data_str})[0];')
		} else {
			// The array may belong to a C temporary, such as the struct that a call returns.
			// It ends with its full expression, so copy the array out of it first.
			c_base, dims := g.fixed_array_decl_parts(fixed)
			g.write('({ ${c_base} ${data_tmp}${dims}; memmove(${data_tmp}, ${g.cpp_copy_source_prefix()}${data_str}${g.cpp_copy_source_suffix()}, sizeof(${data_tmp}));')
		}
		g.write(' int ${start_tmp} = (${start_str}); int ${end_tmp} = (${end_str}); ${helper}(${len_val}, sizeof(${c_elem}), ${data_tmp}, ${start_tmp}, ${end_tmp}${alignment_arg}); })')
	} else if is_array {
		arr_str := if is_ptr { '*${base_str}' } else { base_str }
		if g.race {
			g.write(if gated { 'array__slice_ni(' } else { 'array_slice(' })
			if is_ptr || !g.gen_race_array_read(base_id) {
				g.write(arr_str)
			}
			g.write(', ${start_str}, ${end_str})')
			return
		}
		if gated {
			g.write('array__slice_ni(${arr_str}, ${start_str}, ${end_str})')
		} else {
			g.write('array_slice(${arr_str}, ${start_str}, ${end_str})')
		}
	} else {
		if gated {
			g.write('string__substr_ni(${base_str}, ${start_str}, ${end_str})')
		} else {
			g.write('string__substr(${base_str}, ${start_str}, ${end_str})')
		}
	}
}

// array_accessors_call_builtin reports whether `first()`/`last()` are emitted as calls of
// the builtin methods, whose guard reports an empty array under the name of the method.
// A `-no-bounds-checking` build keeps the index that `array.get` does not check there.
fn (g &FlatGen) array_accessors_call_builtin() bool {
	return 'no_bounds_checking' !in g.compile_defines
}

// array_accessor_index_method returns the method, `first` or `last`, that an index marked
// by the transformer stands for (an lvalue use, such as `arr.last().field = x`) when the
// index is emitted as a call of that method, and '' for any other index.
fn (g &FlatGen) array_accessor_index_method(node &flat.Node) string {
	if node.payload == 0 || !g.array_accessors_call_builtin() {
		return ''
	}
	params := node.generic_params()
	if params.len == 2 && params[0] == array_accessor_index_marker {
		return params[1]
	}
	return ''
}

// gen_array_method_call emits array method call output for c.
fn (mut g FlatGen) gen_array_method_call(node flat.Node, fn_node &flat.Node, arr types.Array) {
	base_id := g.a.child(fn_node, 0)
	mut elem_type := *arr.elem_type
	base_expr_type := g.usable_expr_type(base_id)
	receiver_type0 := if g.a.nodes[int(base_id)].kind == .call {
		declared := g.declared_call_return_type(base_id)
		if declared !is types.Unknown && declared !is types.Void {
			declared
		} else {
			*base_expr_type
		}
	} else {
		*base_expr_type
	}
	receiver_type := types.unwrap_pointer(receiver_type0)
	if receiver_arr := array_like_type(receiver_type) {
		elem_type = receiver_arr.elem_type
	}
	c_elem := g.value_c_type(elem_type)
	base_node := g.a.nodes[int(base_id)]
	// A receiver already yields a pointer (e.g. `arc.Arc[[]T].get()` returns
	// `&[]T`) for any expression kind, not just idents. Detect it uniformly so
	// `clone` does not take the address of a pointer rvalue (`array__clone(&p)`)
	// and element accessors dereference correctly.
	is_ptr := g.usable_expr_type(base_id) is types.Pointer
	dot := if is_ptr { '->' } else { '.' }
	match fn_node.value {
		'clone' {
			g.write('array__clone(')
			if !is_ptr {
				g.write('&')
			}
			g.gen_expr(base_id)
			g.write(')')
		}
		'last' {
			if !g.array_accessors_call_builtin() && g.expr_is_stable_for_reuse(base_id) {
				g.write('*(${c_elem}*)array_get(')
				if is_ptr {
					g.write('*')
				}
				g.gen_expr(base_id)
				g.write(', ')
				g.gen_expr(base_id)
				g.write('${dot}len - 1)')
			} else {
				// `array.last` reports an empty array under its own name. The index
				// above also names the receiver twice, which would evaluate
				// `make().last()` twice.
				g.write('*(${c_elem}*)array__last(')
				if is_ptr {
					g.write('*')
				}
				g.gen_expr(base_id)
				g.write(')')
			}
		}
		'first' {
			if g.array_accessors_call_builtin() {
				g.write('*(${c_elem}*)array__first(')
				if is_ptr {
					g.write('*')
				}
				g.gen_expr(base_id)
				g.write(')')
			} else {
				g.write('*(${c_elem}*)array_get(')
				if is_ptr {
					g.write('*')
				}
				g.gen_expr(base_id)
				g.write(', 0)')
			}
		}
		'delete_last' {
			g.write('array__delete_last(')
			if !is_ptr {
				g.write('&')
			}
			g.gen_expr(base_id)
			g.write(')')
		}
		'pop' {
			amp := if is_ptr { '' } else { '&' }
			g.write('*(${c_elem}*)array__pop(${amp}')
			g.gen_expr(base_id)
			g.write(')')
		}
		'pop_left' {
			amp := if is_ptr { '' } else { '&' }
			g.write('*(${c_elem}*)array__pop_left(${amp}')
			g.gen_expr(base_id)
			g.write(')')
		}
		'clear' {
			amp := if is_ptr { '' } else { '&' }
			g.write('array__clear(${amp}')
			g.gen_expr(base_id)
			g.write(')')
		}
		'push_many' {
			amp := if is_ptr { '' } else { '&' }
			g.write('array_push_many_ptr(${amp}')
			g.gen_expr(base_id)
			g.write(', ')
			g.gen_expr(g.a.child(&node, 1))
			g.write(', ')
			g.gen_expr(g.a.child(&node, 2))
			g.write(')')
		}
		'repeat' {
			g.write('array__repeat_to_depth(')
			g.gen_expr(base_id)
			g.write(', ')
			g.gen_expr(g.a.child(&node, 1))
			g.write(', 0)')
		}
		'repeat_to_depth' {
			g.write('array__repeat_to_depth(')
			g.gen_expr(base_id)
			g.write(', ')
			g.gen_expr(g.a.child(&node, 1))
			g.write(', ')
			g.gen_expr(g.a.child(&node, 2))
			g.write(')')
		}
		'trim' {
			amp := if is_ptr { '' } else { '&' }
			g.write('array__trim(${amp}')
			g.gen_expr(base_id)
			g.write(', ')
			g.gen_expr(g.a.child(&node, 1))
			g.write(')')
		}
		'ensure_cap' {
			amp := if is_ptr { '' } else { '&' }
			g.write('array_ensure_cap(${amp}')
			g.gen_expr(base_id)
			g.write(', ')
			g.gen_expr(g.a.child(&node, 1))
			g.write(')')
		}
		'delete' {
			amp := if is_ptr { '' } else { '&' }
			g.write('array_delete(${amp}')
			g.gen_expr(base_id)
			g.write(', ')
			g.gen_expr(g.a.child(&node, 1))
			g.write(')')
		}
		'prepend' {
			amp := if is_ptr { '' } else { '&' }
			g.write('array__prepend(${amp}')
			g.gen_expr(base_id)
			g.write(', &(${c_elem}[]){')
			g.gen_expr(g.a.child(&node, 1))
			g.write('})')
		}
		'free' {
			g.write('array__free(')
			if !is_ptr {
				g.write('&')
			}
			g.gen_expr(base_id)
			g.write(')')
		}
		'pointers' {
			g.gen_array_pointers_expr(base_id, is_ptr)
		}
		'str' {
			amp := if is_ptr { '' } else { '&' }
			g.write('strings__Builder__str(${amp}')
			g.gen_expr(base_id)
			g.write(')')
		}
		'join' {
			g.write('Array_string__join(')
			g.gen_expr_with_expected_type(base_id, types.Type(arr))
			g.write(', ')
			g.gen_expr(g.a.child(&node, 1))
			g.write(')')
		}
		'bytestr' {
			g.write('u8__vstring_with_len((u8*)')
			g.gen_expr(base_id)
			g.write('${dot}data, ')
			g.gen_expr(base_id)
			g.write('${dot}len)')
		}
		'to_fixed_size' {
			if base_node.kind == .array_literal {
				g.gen_array_literal_ptr_arg(base_node, elem_type)
			} else {
				if is_ptr {
					g.write('(${c_elem}*)')
				}
				g.gen_expr(base_id)
				g.write('${dot}data')
			}
		}
		'contains' {
			contains_fn := '__v_array_contains_${array_lookup_suffix(arr.elem_type)}'
			g.write('${contains_fn}(')
			g.gen_expr(base_id)
			g.write(', ')
			g.gen_expr(g.a.child(&node, 1))
			g.write(')')
		}
		'index' {
			index_fn := '__v_array_index_${array_lookup_suffix(arr.elem_type)}'
			g.write('${index_fn}(')
			g.gen_expr(base_id)
			g.write(', ')
			g.gen_expr(g.a.child(&node, 1))
			g.write(')')
		}
		'last_index' {
			if suffix := array_last_index_suffix(arr.elem_type) {
				index_fn := '__v_array_last_index_${suffix}'
				g.write('${index_fn}(')
				g.gen_expr(base_id)
				g.write(', ')
				g.gen_expr(g.a.child(&node, 1))
				g.write(')')
			} else {
				g.write('__v_array_last_index_raw(')
				g.gen_expr(base_id)
				g.write(', &(${c_elem}[]){')
				g.gen_expr_with_expected_type(g.a.child(&node, 1), arr.elem_type)
				g.write('})')
			}
		}
		'hex' {
			g.write('Array_u8__hex(')
			if base_node.kind == .array_literal {
				g.gen_expr_with_expected_type(base_id, types.Type(types.Array{
					elem_type: types.new_type_reference(types.Type(types.u8_))
				}))
			} else {
				g.gen_expr(base_id)
			}
			g.write(')')
		}
		'wait' {
			// Only a thread array supports `.wait()` (joining every spawned thread and,
			// for non-void payloads, collecting their return values into a fresh `[]T`).
			// The element carries the thread payload in its name (`thread`/`thread T`).
			// Any other element type is not a thread, so route it through the normal
			// method fallback instead of joining arbitrary array data as pthread_t handles.
			mut is_thread := false
			elem := unalias_type(arr.elem_type)
			if elem is types.Struct {
				tn := flat.source_type_syntax(elem.source_type_id()).trimmed()
				is_thread = tn == flat.source_type_id('thread') || flat.source_type_shape(tn).has(.thread_type)
			}
			if is_thread {
				g.gen_thread_array_wait(base_id, is_ptr, elem)
			} else {
				g.gen_array_method_call_fallback(node, fn_node.value, base_id, is_ptr, arr)
			}
		}
		else {
			g.gen_array_method_call_fallback(node, fn_node.value, base_id, is_ptr, arr)
		}
	}
}

fn (mut g FlatGen) to_fixed_size_call_fixed_type(id flat.NodeId) ?types.ArrayFixed {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind != .call || node.children_count == 0 {
		return none
	}
	fn_node := g.a.node(g.a.child(&node, 0))
	if fn_node.kind != .selector || fn_node.value != 'to_fixed_size' || fn_node.children_count == 0 {
		return none
	}
	if node.typ != 0 {
		if fixed := array_fixed_type(*g.parse_annotation_type_reference(node.typ)) {
			return fixed
		}
	}
	base_id := g.a.child(fn_node, 0)
	base := g.a.nodes[int(base_id)]
	base_type := types.unwrap_pointer(g.usable_expr_type(base_id))
	arr := array_like_type(base_type) or { return none }
	len := if base.kind == .array_literal {
		int(base.children_count)
	} else {
		0
	}
	if len <= 0 {
		return none
	}
	return types.ArrayFixed{
		elem_type: arr.elem_type
		len:       len
		len_expr:  '${len}'
	}
}

// gen_array_method_call_fallback emits a call for an array method that has no dedicated
// codegen arm: it resolves a `[]T.method` function when one is registered, and otherwise
// emits the selector itself as a direct call. Shared by the catch-all `else` arm and by
// `.wait()` on non-thread arrays (which is unsupported and falls through here rather than
// joining elements as thread handles).
fn (mut g FlatGen) gen_array_method_call_fallback(node flat.Node, mname string, base_id flat.NodeId, is_ptr bool, arr types.Array) {
	best_mname := g.array_method_fallback_for_receiver(mname, base_id, arr)
	if best_mname.len > 0 {
		g.write(g.cname(best_mname))
		g.write('(')
		ptypes := g.tc.fn_param_types[best_mname]
		wants_ptr := ptypes.len > 0 && ptypes[0] is types.Pointer
		if wants_ptr && !is_ptr {
			g.write('&')
		} else if !wants_ptr && is_ptr {
			g.write('*')
		}
		g.gen_expr(base_id)
		for i in 1 .. node.children_count {
			g.write(', ')
			g.gen_expr(g.a.child(&node, i))
		}
		g.write(')')
	} else {
		g.gen_expr(g.a.child(&node, 0))
		g.write('(')
		g.gen_expr(base_id)
		g.write(')')
	}
}

// gen_array_pointers_expr emits `array.pointers()` without compiling the erased
// raw `array` builtin body, which has no concrete element type in v3 Cgen.
fn (mut g FlatGen) gen_array_pointers_expr(base_id flat.NodeId, is_ptr bool) {
	base_type := types.unwrap_pointer(g.usable_expr_type(base_id))
	if fixed := array_fixed_type(base_type) {
		g.gen_fixed_array_pointers_expr(base_id, is_ptr, fixed)
		return
	}
	tmp := g.tmp_count
	g.tmp_count++
	src_name := '__arr_ptrs_src_${tmp}'
	res_name := '__arr_ptrs_res_${tmp}'
	idx_name := '__arr_ptrs_i_${tmp}'
	g.write('({ Array ${src_name} = ')
	if is_ptr {
		g.write('*')
	}
	g.gen_expr(base_id)
	g.write('; Array ${res_name} = array_new(sizeof(voidptr), ${src_name}.len, ${src_name}.len); for (int ${idx_name} = 0; ${idx_name} < ${src_name}.len; ${idx_name}++) { ((voidptr*)${res_name}.data)[${idx_name}] = (voidptr)((u8*)${src_name}.data + ((u64)${idx_name} * (u64)${src_name}.element_size)); } ${res_name}; })')
}

fn (mut g FlatGen) gen_fixed_array_pointers_expr(base_id flat.NodeId, is_ptr bool, fixed types.ArrayFixed) {
	tmp := g.tmp_count
	g.tmp_count++
	src_name := '__arr_ptrs_fixed_src_${tmp}'
	res_name := '__arr_ptrs_res_${tmp}'
	idx_name := '__arr_ptrs_i_${tmp}'
	len_text := g.fixed_array_len_value(fixed)
	if !is_ptr && !g.expr_is_addressable(base_id) {
		panic('fixed array .pointers receiver should be addressable after checking')
	}
	g.write('({ ')
	g.write('typeof(')
	if is_ptr {
		g.gen_expr(base_id)
	} else {
		g.write('&(')
		g.gen_expr(base_id)
		g.write(')')
	}
	g.write(') ${src_name} = ')
	if is_ptr {
		g.gen_expr(base_id)
	} else {
		g.write('&(')
		g.gen_expr(base_id)
		g.write(')')
	}
	g.write('; Array ${res_name} = array_new(sizeof(voidptr), ${len_text}, ${len_text}); for (int ${idx_name} = 0; ${idx_name} < ${len_text}; ${idx_name}++) { ((voidptr*)${res_name}.data)[${idx_name}] = (voidptr)&((*${src_name})[${idx_name}]); } ${res_name}; })')
}

// A wait transfers the result to its caller. A statement must release both
// single owned results and the fresh result array from an array wait.
fn (g &FlatGen) discarded_thread_wait(node flat.Node) bool {
	$if ownership ? {
		if !g.tc.ownership_mode || node.children_count != 1 {
			return false
		}
		selector := g.a.child_node(&node, 0)
		if selector.kind != .selector || selector.value != 'wait' || selector.children_count != 1 {
			return false
		}
		receiver := unalias_type(types.unwrap_pointer(g.tc.resolve_type(g.a.child(selector, 0))))
		if receiver is types.Struct {
			return flat.source_type_shape(receiver.source_type_id()).has(.thread_type)
		}
		if receiver is types.Array {
			elem := unalias_type(receiver.elem_type)
			return elem is types.Struct && flat.source_type_shape(elem.source_type_id()).has(.thread_type)
		}
	}
	return false
}

fn (mut g FlatGen) gen_scoped_thread_array_wait_stmt(stmt_id flat.NodeId) bool {
	mut id := stmt_id
	mut call := g.a.node(id)
	for call.kind in [.expr_stmt, .paren] && call.children_count == 1 {
		id = g.a.child(call, 0)
		call = g.a.node(id)
	}
	if call.kind != .call || call.children_count != 1 {
		return false
	}
	selector := g.a.child_node(call, 0)
	if selector.kind != .selector || selector.value != 'wait' || selector.children_count != 1 {
		return false
	}
	receiver_id := g.a.child(selector, 0)
	if !g.a.node(receiver_id).is_scoped_thread_array() {
		return g.discarded_thread_wait(*call) && g.gen_autofree_discarded_owned_call(id, *call)
	}
	if !g.gen_autofree_discarded_owned_call(id, *call) {
		g.gen_expr(id)
		g.writeln(';')
	}
	g.write('array__free(&(')
	g.gen_expr(receiver_id)
	g.writeln('));')
	return true
}

// gen_thread_array_wait emits a call to the (lazily generated) wait function for a
// `[]thread T` receiver. The element type carries the thread's return type in its
// name (`thread T`); a bare `thread` denotes a void payload.
fn (mut g FlatGen) gen_thread_array_wait(base_id flat.NodeId, is_ptr bool, elem_type types.Type) {
	g.needs_thread_runtime = true
	mut ret_name_id := u32(0)
	if elem_type is types.Struct {
		trimmed := flat.source_type_syntax(elem_type.source_type_id()).trimmed()
		if trimmed != flat.source_type_id('thread') && flat.source_type_shape(trimmed).has(.thread_type) {
			ret_name_id = flat.source_type_syntax(flat.source_type_syntax(trimmed).raw_base()).trimmed()
		}
	}
	fn_name := g.ensure_thread_arr_wait_fn(ret_name_id)
	g.write('${fn_name}(')
	if is_ptr {
		g.write('*')
	}
	g.gen_expr(base_id)
	g.write(')')
}

// ensure_thread_arr_wait_fn registers (once per payload type) a function that joins
// every thread handle in the array and, for a non-void payload, copies each thread's
// heap-returned value into a result `[]T` (freeing the per-thread allocation).
fn (mut g FlatGen) ensure_thread_arr_wait_fn(ret_name_id u32) string {
	is_void := ret_name_id == 0
	if !is_void {
		ret_type := unalias_type(g.tc.parse_type(ret_name_id))
		if ret_type is types.OptionType || ret_type is types.ResultType {
			return g.ensure_thread_optional_arr_wait_fn(ret_type)
		}
	}
	// Match the ABI return type the spawn wrapper stores (gen_spawn_expr): an
	// option/result payload is `__Vo_T`, a fixed-array payload its `_v_ret_*`
	// wrapper — not the bare `c_type`, or the malloc'd and read-back layouts diverge.
	ret_ct := if is_void {
		'void'
	} else {
		g.fn_return_type_name(g.tc.parse_type(ret_name_id))
	}
	key := 'threadwait|${ret_ct}'
	if name := g.spawn_wrapper_names[key] {
		return name
	}
	// Sanitize the payload C type (`Foo*`, `void*`, ...) into an identifier fragment
	// — `c_name` does not strip `*`, so a raw pointer return type would otherwise put
	// an asterisk in the helper symbol.
	name := g.cname('__v_thread_arr_wait_${naming.type_name_part(ret_ct)}')
	g.spawn_wrapper_names[key] = name
	if is_void {
		g.add_spawn_wrapper_def('static void ${name}(Array a) { for (int __i = 0; __i < a.len; __i++) { __v_thread __t = ((__v_thread*)a.data)[__i]; if (!__t.handle) continue; void* __r = __v_thread_join(__t); if (__r) __v_thread_free(__r); } }')
	} else {
		g.add_spawn_wrapper_def('static Array ${name}(Array a) { Array __res = array_new(sizeof(${ret_ct}), a.len, a.len); for (int __i = 0; __i < a.len; __i++) { __v_thread __t = ((__v_thread*)a.data)[__i]; if (!__t.handle) continue; void* __r = __v_thread_join(__t); if (__r) { ((${ret_ct}*)__res.data)[__i] = *(${ret_ct}*)__r; __v_thread_free(__r); } } return __res; }')
	}
	return name
}

fn (mut g FlatGen) ensure_thread_optional_arr_wait_fn(ret_type types.Type) string {
	ret_ct := g.fn_return_type_name(ret_type)
	key := 'threadwait_optional|${ret_ct}'
	if name := g.spawn_wrapper_names[key] {
		return name
	}
	name := g.cname('__v_thread_arr_wait_${naming.type_name_part(ret_ct)}_array')
	g.spawn_wrapper_names[key] = name
	base_type := match ret_type {
		types.OptionType, types.ResultType { *ret_type.base_type }
		else { return name }
	}
	payload := if base_type is types.Void {
		types.Type(base_type)
	} else {
		types.Type(types.Array{ elem_type: types.new_type_reference(types.Type(base_type)) })
	}
	array_result_type := if ret_type is types.OptionType {
		types.Type(types.OptionType{ base_type: types.new_type_reference(types.Type(payload)) })
	} else {
		types.Type(types.ResultType{ base_type: types.new_type_reference(types.Type(payload)) })
	}
	result_ct := g.optional_type_name(array_result_type)
	mut def := strings.new_builder(1024)
	def.writeln('static ${result_ct} ${name}(Array a) {')
	def.writeln('${result_ct} result = {.ok = true};')
	value_ct := g.optional_payload_c_type(base_type)
	if base_type !is types.Void {
		def.writeln('Array values = array_new(sizeof(${value_ct}), a.len, a.len);')
	}
	def.writeln('for (int i = 0; i < a.len; i++) {')
	def.writeln('__v_thread thread = ((__v_thread*)a.data)[i];')
	def.writeln('if (!thread.handle) continue;')
	def.writeln('void* returned = __v_thread_join(thread);')
	def.writeln('${ret_ct} item = {0};')
	def.writeln('if (returned) {')
	def.writeln('item = *((${ret_ct}*)returned);')
	def.writeln('__v_thread_free(returned);')
	def.writeln('}')
	def.writeln('if (!item.ok) {')
	if ret_type is types.ResultType {
		def.writeln('if (result.ok) result.err = item.err;')
	}
	def.writeln('result.ok = false;')
	def.writeln('}')
	if base_type !is types.Void {
		def.writeln('if (!result.ok) continue;')
	}
	if _ := array_fixed_type(base_type) {
		def.writeln('memmove(&(((${value_ct}*)values.data)[i]), item.value, sizeof(${value_ct}));')
	} else if base_type !is types.Void {
		def.writeln('((${value_ct}*)values.data)[i] = item.value;')
	}
	def.writeln('}')
	if base_type !is types.Void {
		def.writeln('if (!result.ok) {')
		def.writeln('array__free(&values);')
		def.writeln('return result;')
		def.writeln('}')
		def.writeln('result.value = values;')
	}
	def.writeln('return result;')
	def.writeln('}')
	g.add_spawn_wrapper_def(def.str())
	return name
}

// array_lookup_suffix supports array lookup suffix handling for c.
fn array_lookup_suffix(elem_type &types.Type) string {
	if elem_type is types.String {
		return 'string'
	}
	if elem_type is types.Primitive {
		if elem_type.props.has(.unsigned) && elem_type.size == 8 {
			return 'u8'
		}
	}
	return 'int'
}

fn array_last_index_suffix(elem_type &types.Type) ?string {
	elem_name_id := elem_type.source_type_id()
	return match elem_name_id {
		flat.source_type_string { 'string' }
		flat.source_type_u8 { 'u8' }
		flat.source_type_int { 'int' }
		else { none }
	}
}

// ArrayMethodNameIndex lists the names of the function signatures by the text after
// their last `.`, in the order of the signature table, which it does not change.
@[heap]
struct ArrayMethodNameIndex {
	signature_count int
	names           map[string][]string
}

fn new_array_method_name_index(fn_param_types map[string][]types.Type) &ArrayMethodNameIndex {
	mut names := map[string][]string{}
	for mname, _ in fn_param_types {
		dot := mname.last_index_u8(`.`)
		if dot >= 0 {
			names[mname[dot + 1..]] << mname
		}
	}
	return &ArrayMethodNameIndex{
		signature_count: fn_param_types.len
		names:           names
	}
}

// array_method_candidates returns, in signature table order, the signature names that
// end with `.method`. Each fallback lookup otherwise scans the whole table.
fn (g &FlatGen) array_method_candidates(method string) []string {
	index := g.array_method_names
	if !isnil(index) && index.signature_count == g.tc.fn_param_types.len
		&& !method.contains('.') {
		return index.names[method] or { []string{} }
	}
	suffix := '.${method}'
	mut candidates := []string{}
	for mname, _ in g.tc.fn_param_types {
		if mname.ends_with(suffix) {
			candidates << mname
		}
	}
	return candidates
}

// array_method_fallback supports array method fallback handling for FlatGen.
fn (mut g FlatGen) array_method_fallback(method string) string {
	if method in g.array_method_cache {
		return g.array_method_cache[method]
	}
	mut best_mname := ''
	for mname in g.array_method_candidates(method) {
		if best_mname.len == 0 || mname.len > best_mname.len {
			best_mname = mname
		}
	}
	g.array_method_cache[method] = best_mname
	return best_mname
}

fn array_method_receiver_key(receiver_name_id u32, elem_type_id u32) u64 {
	return u64(receiver_name_id) << 32 | u64(elem_type_id)
}

fn (mut g FlatGen) array_method_fallback_for_receiver(method string, base_id flat.NodeId, arr types.Array) string {
	receiver_type := types.unwrap_pointer(g.usable_expr_type(base_id))
	receiver_name_id := receiver_type.source_type_id()
	key := array_method_receiver_key(receiver_name_id, arr.elem_type.source_type_id())
	if cached := g.array_method_receiver_cache[key][method] {
		return cached
	}
	// Preserve custom methods on aliases such as `strings.Builder = []u8`.
	// Falling back through the erased array type can select an unrelated method
	// that happens to have the same short name.
	if receiver_type is types.Alias {
		alias_method := g.resolve_method_name(receiver_name_id, method)
		if alias_method.len > 0 {
			g.array_method_receiver_cache[key][method] = alias_method
			return alias_method
		}
	}
	mut best_mname := ''
	for mname in g.array_method_candidates(method) {
		ptypes := g.tc.fn_param_types[mname] or { continue }
		if ptypes.len == 0 {
			continue
		}
		recv := types.unwrap_pointer(ptypes[0])
		recv_array := if recv is types.Array {
			recv
		} else if recv is types.Alias && recv.base_type is types.Array {
			recv.base_type
		} else {
			types.Array{}
		}
		if recv_array.elem_type !is types.Void
			&& g.array_elem_type_matches(recv_array.elem_type, arr.elem_type) {
			if best_mname.len == 0 || mname.len > best_mname.len {
				best_mname = mname
			}
		}
	}
	if best_mname.len == 0 {
		best_mname = g.array_method_fallback(method)
	}
	g.array_method_receiver_cache[key][method] = best_mname
	return best_mname
}

fn (g &FlatGen) array_elem_type_matches(expected &types.Type, actual &types.Type) bool {
	if expected.source_type_id() == actual.source_type_id() {
		return true
	}
	return g.tc.c_type(expected) == g.tc.c_type(actual)
}

// gen_map_ref_arg emits map ref arg output for c.
fn (mut g FlatGen) gen_map_ref_arg(base_id flat.NodeId, base_type types.Type) {
	if base_type is types.Pointer {
		g.gen_map_value_expr(base_id)
	} else if !g.expr_is_addressable(base_id) || g.map_index_value_is_rvalue(base_id) {
		ct := g.tc.c_type(base_type)
		g.write('&((${ct}[]){')
		g.gen_map_value_expr(base_id)
		g.write('})[0]')
	} else {
		g.write('&')
		g.gen_map_value_expr(base_id)
	}
}

fn (g &FlatGen) map_index_value_is_rvalue(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	if node.kind == .paren && node.children_count > 0 {
		return g.map_index_value_is_rvalue(g.a.child(&node, 0))
	}
	if node.kind != .index || node.value == 'range' || node.children_count == 0 {
		return false
	}
	container_type := concrete_receiver_type(g.usable_expr_type(g.a.child(&node, 0)))
	return container_type is types.Map
}

fn (mut g FlatGen) gen_index_overload_call(node flat.Node, base_id flat.NodeId, base_type types.Type, info types.CallInfo) {
	fixed_return := array_fixed_type(info.return_type) != none
	if fixed_return {
		g.write('(')
	}
	g.write(g.cname(info.name))
	g.write('(')
	g.gen_index_overload_receiver_arg(base_id, base_type, info)
	if info.params.len > 1 {
		g.write(', ')
		g.gen_index_overload_index_arg(node, info.params[1])
	}
	g.write(')')
	if fixed_return {
		g.write(').ret_arr')
	}
}

fn (mut g FlatGen) gen_index_overload_set(node flat.Node, lhs flat.Node, base_id flat.NodeId, base_type types.Type, info types.CallInfo) {
	if info.params.len < 3 {
		g.gen_assign(node)
		return
	}
	rhs_id := g.a.child(&node, 1)
	if op := compound_assign_to_infix_op(node.op) {
		if getter := g.tc.index_overload_call_info(base_type, false) {
			g.gen_index_overload_compound_set(lhs, base_id, base_type, info, getter, node.op, op,
				rhs_id)
			return
		}
	}
	g.write(g.cname(info.name))
	g.write('(')
	g.gen_index_overload_receiver_arg(base_id, base_type, info)
	g.write(', ')
	g.gen_index_overload_index_arg(lhs, info.params[1])
	g.write(', ')
	if op := compound_assign_to_infix_op(node.op) {
		g.write('(')
		if getter := g.tc.index_overload_call_info(base_type, false) {
			g.gen_index_overload_call(lhs, base_id, base_type, getter)
		} else {
			g.gen_expr(g.a.child(&node, 0))
		}
		g.write(' ${g.op_str(op)} ')
		g.gen_expr_with_expected_type(rhs_id, info.params[2])
		g.write(')')
	} else {
		g.gen_expr_with_expected_type(rhs_id, info.params[2])
	}
	g.writeln(');')
}

fn (mut g FlatGen) gen_index_overload_compound_set(lhs flat.Node, base_id flat.NodeId, base_type types.Type, setter types.CallInfo, getter types.CallInfo, assign_op flat.Op, infix_op flat.Op, rhs_id flat.NodeId) {
	recv_tmp := g.tmp_name()
	index_tmp := g.tmp_name()
	recv_type := if base_type is types.Pointer { *base_type.base_type } else { base_type }
	recv_ct := g.value_c_type(recv_type)
	index_ct := g.value_c_type(setter.params[1])
	g.write('{ ${recv_ct}* ${recv_tmp} = ')
	if base_type is types.Pointer {
		g.gen_expr(base_id)
	} else {
		g.write('&')
		g.gen_expr(base_id)
	}
	g.write('; ${index_ct} ${index_tmp} = ')
	g.gen_index_overload_index_arg(lhs, setter.params[1])
	g.write('; ${g.cname(setter.name)}(')
	g.gen_index_overload_cached_receiver_arg(recv_tmp, setter)
	g.write(', ${index_tmp}, ')
	g.gen_index_overload_compound_value_expr(recv_tmp, index_tmp, setter, getter, assign_op,
		infix_op, rhs_id)
	g.writeln('); }')
}

fn (mut g FlatGen) gen_index_overload_compound_value_expr(recv_tmp string, index_tmp string, setter types.CallInfo, getter types.CallInfo, assign_op flat.Op, infix_op flat.Op, rhs_id flat.NodeId) {
	if infix_op == .power {
		if setter.params.len > 2 {
			if method_name := g.assign_struct_operator_method(getter.return_type, assign_op) {
				g.write('${g.cname(method_name)}(')
				g.gen_index_overload_cached_getter_call(recv_tmp, index_tmp, getter)
				g.write(', ')
				g.gen_expr(rhs_id)
				g.write(')')
				return
			}
		}
		lhs_text := g.index_overload_cached_getter_call_string(recv_tmp, index_tmp, getter)
		g.gen_power_expr_from_lhs_text(lhs_text, rhs_id, getter.return_type)
		return
	}
	if infix_op == .plus && (index_overload_compound_type_is_string(getter.return_type)
		|| (setter.params.len > 2 && index_overload_compound_type_is_string(setter.params[2]))) {
		g.write('string__plus(')
		g.gen_index_overload_cached_getter_call(recv_tmp, index_tmp, getter)
		g.write(', ')
		g.gen_expr_as_string(rhs_id)
		g.write(')')
		return
	}
	if setter.params.len > 2 {
		if method_name := g.assign_struct_operator_method(getter.return_type, assign_op) {
			g.write('${g.cname(method_name)}(')
			g.gen_index_overload_cached_getter_call(recv_tmp, index_tmp, getter)
			g.write(', ')
			g.gen_expr(rhs_id)
			g.write(')')
			return
		}
	}
	g.write('(')
	g.gen_index_overload_cached_getter_call(recv_tmp, index_tmp, getter)
	g.write(' ${g.op_str(infix_op)} ')
	if setter.params.len > 2 {
		g.gen_expr_with_expected_type(rhs_id, setter.params[2])
	} else {
		g.gen_expr(rhs_id)
	}
	g.write(')')
}

fn (mut g FlatGen) gen_index_overload_cached_getter_call(recv_tmp string, index_tmp string, getter types.CallInfo) {
	g.write(g.cname(getter.name))
	g.write('(')
	g.gen_index_overload_cached_receiver_arg(recv_tmp, getter)
	g.write(', ${index_tmp})')
}

fn (mut g FlatGen) index_overload_cached_getter_call_string(recv_tmp string, index_tmp string, getter types.CallInfo) string {
	orig := g.sb
	orig_line_start := g.line_start
	g.sb = strings.new_builder(64)
	g.line_start = false
	g.gen_index_overload_cached_getter_call(recv_tmp, index_tmp, getter)
	result := g.sb.str()
	g.sb = orig
	g.line_start = orig_line_start
	return result
}

fn index_overload_compound_type_is_string(typ &types.Type) bool {
	clean := if typ is types.Alias { typ.base_type } else { typ }
	return clean is types.String
}

fn (mut g FlatGen) gen_index_overload_receiver_arg(base_id flat.NodeId, base_type types.Type, info types.CallInfo) {
	if info.params.len > 0 && info.params[0] is types.Pointer && base_type !is types.Pointer {
		g.write('&')
		g.gen_expr(base_id)
		return
	}
	if info.params.len > 0 {
		g.gen_expr_with_expected_type(base_id, info.params[0])
		return
	}
	g.gen_expr(base_id)
}

fn (mut g FlatGen) gen_index_overload_cached_receiver_arg(recv_tmp string, info types.CallInfo) {
	if info.params.len > 0 && info.params[0] is types.Pointer {
		g.write(recv_tmp)
		return
	}
	g.write('*${recv_tmp}')
}

fn (mut g FlatGen) gen_index_overload_index_arg(node flat.Node, expected types.Type) {
	if cgen_is_builtin_slice_index_type(expected) {
		if node.value == 'range' {
			g.gen_slice_index_value_from_index_range(node)
		} else if node.children_count > 1 {
			g.gen_slice_index_value(g.a.child(&node, 1))
		} else {
			g.gen_default_value_for_type(expected)
		}
		return
	}
	if elem := cgen_builtin_slice_index_array_elem(expected) {
		g.gen_slice_index_array_value(node, elem)
		return
	}
	if node.children_count > 1 {
		g.gen_expr_with_expected_type(g.a.child(&node, 1), expected)
	} else {
		g.gen_default_value_for_type(expected)
	}
}

fn (mut g FlatGen) gen_slice_index_array_value(node flat.Node, elem_type types.Type) {
	ct := g.value_c_type(elem_type)
	count := if node.value == 'range' {
		1
	} else if node.children_count > 0 {
		int(node.children_count) - 1
	} else {
		0
	}
	g.write('new_array_from_c_array(${count}, ${count}, sizeof(${ct}), ${g.cpp_copy_source_prefix()}(${ct}[]){')
	if node.value == 'range' {
		g.gen_slice_index_value_from_index_range(node)
	} else {
		for i in 1 .. node.children_count {
			if i > 1 {
				g.write(', ')
			}
			g.gen_slice_index_value(g.a.child(&node, i))
		}
	}
	g.write('}${g.cpp_copy_source_suffix()})')
}

fn (mut g FlatGen) gen_slice_index_value_from_index_range(node flat.Node) {
	slice_type := g.tc.parse_type(flat.source_type_id('SliceIndex'))
	ct := g.value_c_type(slice_type)
	g.write('(${ct}){.is_range = true')
	if node.children_count > 1 {
		low_id := g.a.child(&node, 1)
		low := g.a.nodes[int(low_id)]
		if low.kind != .empty {
			g.write(', .low = ')
			g.gen_expr(low_id)
			g.write(', .has_low = true')
		}
	}
	if node.children_count > 2 {
		high_id := g.a.child(&node, 2)
		high := g.a.nodes[int(high_id)]
		if high.kind != .empty {
			g.write(', .high = ')
			g.gen_expr(high_id)
			g.write(', .has_high = true')
		}
	}
	g.write('}')
}

fn (mut g FlatGen) gen_slice_index_value(id flat.NodeId) {
	slice_type := g.tc.parse_type(flat.source_type_id('SliceIndex'))
	ct := g.value_c_type(slice_type)
	if int(id) < 0 {
		g.write('(${ct}){0}')
		return
	}
	node := g.a.nodes[int(id)]
	if node.kind != .range {
		g.write('(${ct}){.value = ')
		g.gen_expr(id)
		g.write('}')
		return
	}
	g.write('(${ct}){.is_range = true')
	if node.children_count > 0 {
		low_id := g.a.child(&node, 0)
		low := g.a.nodes[int(low_id)]
		if low.kind != .empty {
			g.write(', .low = ')
			g.gen_expr(low_id)
			g.write(', .has_low = true')
		}
	}
	if node.children_count > 1 {
		high_id := g.a.child(&node, 1)
		high := g.a.nodes[int(high_id)]
		if high.kind != .empty {
			g.write(', .high = ')
			g.gen_expr(high_id)
			g.write(', .has_high = true')
		}
	}
	g.write('}')
}

fn cgen_is_builtin_slice_index_type(typ &types.Type) bool {
	clean0 := unalias_type(typ)
	clean := types.unwrap_pointer(clean0)
	return clean.source_type_id() in [cgen_slice_index_source_type,
		cgen_builtin_slice_index_source_type]
}

fn cgen_builtin_slice_index_array_elem(typ types.Type) ?types.Type {
	clean := unalias_type(typ)
	if clean is types.Array && cgen_is_builtin_slice_index_type(clean.elem_type) {
		return *clean.elem_type
	}
	return none
}

fn (mut g FlatGen) gen_index_operator_get_call(node &flat.Node) bool {
	if node.value == 'range' || node.children_count != 2 {
		return false
	}
	base_id := g.a.child(node, 0)
	index_id := g.a.child(node, 1)
	base_type := g.usable_expr_type(base_id)
	info := g.tc.index_operator_call_info(base_type, '[]') or { return false }
	if info.params.len < 2 {
		return false
	}
	g.write(g.index_operator_call_c_name(info, base_type, '[]'))
	g.write('(')
	g.gen_index_operator_receiver_arg(base_id, base_type, info.params[0])
	g.write(', ')
	g.gen_expr_with_expected_type(index_id, info.params[1])
	g.write(')')
	return true
}

fn (mut g FlatGen) gen_index_operator_assign(node flat.Node, lhs flat.Node, base_type types.Type) bool {
	if lhs.value == 'range' || lhs.children_count != 2 {
		return false
	}
	setter := g.tc.index_operator_call_info(base_type, '[]=') or { return false }
	if setter.params.len < 3 {
		return false
	}
	if node.op == .assign {
		g.gen_index_operator_set_call(lhs, setter, base_type, g.a.child(&node, 1))
		g.writeln(';')
		return true
	}
	getter := g.tc.index_operator_call_info(base_type, '[]') or { return false }
	if getter.params.len < 2 {
		return false
	}
	g.gen_index_operator_compound_assign(node, lhs, setter, getter, base_type)
	return true
}

fn (mut g FlatGen) gen_index_operator_set_call(lhs flat.Node, setter types.CallInfo, base_type types.Type, value_id flat.NodeId) {
	base_id := g.a.child(&lhs, 0)
	index_id := g.a.child(&lhs, 1)
	g.write(g.index_operator_call_c_name(setter, base_type, '[]='))
	g.write('(')
	g.gen_index_operator_receiver_arg(base_id, base_type, setter.params[0])
	g.write(', ')
	g.gen_expr_with_expected_type(index_id, setter.params[1])
	g.write(', ')
	g.gen_expr_with_expected_type(value_id, setter.params[2])
	g.write(')')
}

fn (mut g FlatGen) gen_index_operator_compound_assign(node flat.Node, lhs flat.Node, setter types.CallInfo, getter types.CallInfo, base_type types.Type) {
	base_id := g.a.child(&lhs, 0)
	index_id := g.a.child(&lhs, 1)
	rhs_id := g.a.child(&node, 1)
	tmp := g.tmp_count
	g.tmp_count += 2
	recv_tmp := '_idx_recv_${tmp}'
	index_tmp := '_idx_key_${tmp}'
	recv_storage := g.index_operator_receiver_storage_type(base_type, setter.params[0])
	index_storage := getter.params[1]
	g.write('{ ${g.tc.c_type(recv_storage)} ${recv_tmp} = ')
	g.gen_index_operator_receiver_storage_init(base_id, base_type, recv_storage)
	g.write('; ${g.value_c_type(index_storage)} ${index_tmp} = ')
	g.gen_expr_with_expected_type(index_id, index_storage)
	g.write('; ')
	g.write(g.index_operator_call_c_name(setter, base_type, '[]='))
	g.write('(')
	g.gen_index_operator_receiver_tmp_arg(recv_tmp, recv_storage, setter.params[0])
	g.write(', ')
	g.gen_index_operator_tmp_arg(index_tmp, index_storage, setter.params[1])
	g.write(', ')
	if op := compound_assign_to_infix_op(node.op) {
		if op == .power {
			if method_name := g.index_operator_compound_operator_method(getter.return_type,
				setter.params[2], node.op)
			{
				g.write('${g.cname(method_name)}(')
				g.gen_index_operator_get_call_from_temps(getter, recv_tmp, recv_storage, index_tmp,
					index_storage)
				g.write(', ')
				g.gen_expr_with_expected_type(rhs_id, setter.params[2])
				g.write(')')
			} else {
				lhs_text := g.index_operator_get_call_from_temps_string(getter, recv_tmp,
					recv_storage, index_tmp, index_storage)
				g.gen_power_expr_from_lhs_text(lhs_text, rhs_id, getter.return_type)
			}
		} else if op == .plus && (g.index_operator_type_is_string_like(getter.return_type)
			|| g.index_operator_type_is_string_like(setter.params[2])) {
			g.write('string__plus(')
			g.gen_index_operator_get_call_from_temps(getter, recv_tmp, recv_storage, index_tmp,
				index_storage)
			g.write(', ')
			g.gen_expr_as_string(rhs_id)
			g.write(')')
		} else if method_name := g.index_operator_compound_operator_method(getter.return_type,
			setter.params[2], node.op)
		{
			g.write('${g.cname(method_name)}(')
			g.gen_index_operator_get_call_from_temps(getter, recv_tmp, recv_storage, index_tmp,
				index_storage)
			g.write(', ')
			g.gen_expr_with_expected_type(rhs_id, setter.params[2])
			g.write(')')
		} else {
			g.write('(')
			g.gen_index_operator_get_call_from_temps(getter, recv_tmp, recv_storage, index_tmp,
				index_storage)
			g.write(' ${g.op_str(op)} (')
			g.gen_expr_with_expected_type(rhs_id, setter.params[2])
			g.write('))')
		}
	} else {
		g.gen_expr_with_expected_type(rhs_id, setter.params[2])
	}
	g.writeln('); }')
}

fn (g &FlatGen) index_operator_type_is_string_like(typ &types.Type) bool {
	if typ is types.String {
		return true
	}
	if typ is types.Alias {
		return g.index_operator_type_is_string_like(typ.base_type)
	}
	return false
}

fn (g &FlatGen) index_operator_compound_operator_method(getter_type &types.Type, setter_type &types.Type, op flat.Op) ?string {
	if method_name := g.assign_struct_operator_method(getter_type, op) {
		return method_name
	}
	return g.assign_struct_operator_method(setter_type, op)
}

fn (mut g FlatGen) gen_index_operator_get_call_from_temps(getter types.CallInfo, recv_tmp string, recv_storage types.Type, index_tmp string, index_storage types.Type) {
	g.write(g.index_operator_call_c_name(getter, recv_storage, '[]'))
	g.write('(')
	g.gen_index_operator_receiver_tmp_arg(recv_tmp, recv_storage, getter.params[0])
	g.write(', ')
	g.gen_index_operator_tmp_arg(index_tmp, index_storage, getter.params[1])
	g.write(')')
}

fn (mut g FlatGen) index_operator_get_call_from_temps_string(getter types.CallInfo, recv_tmp string, recv_storage types.Type, index_tmp string, index_storage types.Type) string {
	orig := g.sb
	orig_line_start := g.line_start
	g.sb = strings.new_builder(64)
	g.line_start = false
	g.gen_index_operator_get_call_from_temps(getter, recv_tmp, recv_storage, index_tmp,
		index_storage)
	result := g.sb.str()
	g.sb = orig
	g.line_start = orig_line_start
	return result
}

fn (mut g FlatGen) gen_index_operator_tmp_arg(index_tmp string, actual types.Type, expected types.Type) {
	if !g.type_names_match(actual, expected) {
		g.write('(${g.value_c_type(expected)})')
	}
	g.write(index_tmp)
}

// index_operator_call_c_name returns the C name of the `[]` or `[]=` method that an
// index expression on base_type calls. A generic specialization can be registered under
// its C name, so the resolved name can already be lowered; c_name would move a name
// that is already in the operator namespace out of it again.
fn (g &FlatGen) index_operator_call_c_name(info types.CallInfo, base_type &types.Type, method string) string {
	name := g.index_operator_call_name(info, base_type, method)
	if name.starts_with(naming.operator_method_c_prefix) {
		return name
	}
	return g.cname(name)
}

fn (g &FlatGen) index_operator_call_name(info types.CallInfo, base_type &types.Type, method string) string {
	if !info.name.contains('[') {
		return info.name
	}
	receiver_type := types.unwrap_pointer(base_type)
	receiver_name := receiver_type.source_type_id()
	if receiver_name == 0 {
		return info.name
	}
	if resolved := g.resolve_concrete_generic_method_name(receiver_name, method) {
		return resolved
	}
	resolved := g.resolve_method_name(receiver_name, method)
	if resolved.len > 0 {
		return resolved
	}
	return info.name
}

fn (g &FlatGen) index_operator_receiver_storage_type(base_type types.Type, expected types.Type) types.Type {
	if base_type is types.Pointer {
		return base_type
	}
	if expected is types.Pointer {
		return expected
	}
	return base_type
}

fn (mut g FlatGen) gen_index_operator_receiver_storage_init(base_id flat.NodeId, base_type types.Type, storage_type types.Type) {
	if storage_type is types.Pointer && base_type !is types.Pointer {
		g.write('&')
		g.gen_expr(base_id)
		return
	}
	g.gen_expr_with_expected_type(base_id, storage_type)
}

fn (mut g FlatGen) gen_index_operator_receiver_arg(base_id flat.NodeId, actual types.Type, expected types.Type) {
	if expected is types.Pointer {
		if actual !is types.Pointer && !g.receiver_ident_storage_is_pointer(base_id) {
			g.write('&')
		}
		g.gen_expr(base_id)
		return
	}
	if actual is types.Pointer || g.receiver_ident_storage_is_pointer(base_id) {
		g.write('*')
	}
	g.gen_expr(base_id)
}

fn (mut g FlatGen) gen_index_operator_receiver_tmp_arg(tmp string, actual types.Type, expected types.Type) {
	if expected is types.Pointer {
		if actual !is types.Pointer {
			g.write('&')
		}
		g.write(tmp)
		return
	}
	if actual is types.Pointer {
		g.write('*')
	}
	g.write(tmp)
}

// can_gen_direct_array_store reports whether an element store may go through the
// array data pointer directly, the same way an element load does: under the
// attribute, and inside an unsafe block, which is the condition the direct load
// in cleanc.v uses. That also drops the bounds check, exactly as the load has.
// Element types that need their own lowering (strings, fixed arrays used as
// elements) are excluded here, and the caller excludes shared array wrappers.
fn (g &FlatGen) can_gen_direct_array_store(arr_type types.Array) bool {
	if g.checked_unsafe {
		return false
	}
	if !(g.direct_array_access || g.unsafe_depth > 0) {
		return false
	}
	if arr_type.elem_type is types.String {
		return false
	}
	if _ := array_fixed_type(arr_type.elem_type) {
		return false
	}
	return true
}

fn array_elem_can_use_scalar_store(elem_type types.Type) bool {
	clean := cgen_unalias_type(elem_type)
	return clean is types.Primitive || clean is types.Char || clean is types.Rune
		|| clean is types.ISize || clean is types.USize || clean is types.Enum
}

// scalar_array_store_helper shares the typed store path across call sites.
// The call site's temporary number keeps nested expansions disjoint.
fn (mut g FlatGen) scalar_array_store_helper() {
	store_base := '__internal_symbol_scalar_store_base_##N'
	store_index := '__internal_symbol_scalar_store_index_##N'
	store_value := '__internal_symbol_scalar_store_value_##N'
	g.write('#define __internal_symbol_scalar_store(T, N, A, I, V) do { Array* ${store_base} = (A); i64 ${store_index} = (I); T ${store_value} = (V); ')
	// The RHS may change both the buffer and the length. Resolve the bounds and
	// the destination only after it has finished, exactly as array__set does.
	if 'no_bounds_checking' !in g.compile_defines {
		g.write('if (${store_index} >= 0 && ${store_index} < ${store_base}->len) { ')
	}
	g.write('((T*)${store_base}->data)[${store_index}] = ${store_value}; ')
	if 'no_bounds_checking' !in g.compile_defines {
		g.write('} else { array__set(${store_base}, ${store_index}, &${store_value}); } ')
	}
	g.writeln('} while (0)')
	g.scalar_array_compound_store_helper()
}

// scalar_array_compound_store_helper is the compound counterpart of the typed
// store. The RHS can change the element or resize the array, so the old value is
// read before it runs, and the bounds and the destination are resolved again for
// the store. A bad index panics in array_get() before the RHS has any effect.
fn (mut g FlatGen) scalar_array_compound_store_helper() {
	store_base := '__internal_symbol_scalar_compound_store_base_##N'
	store_index := '__internal_symbol_scalar_compound_store_index_##N'
	store_value := '__internal_symbol_scalar_compound_store_value_##N'
	checked := 'no_bounds_checking' !in g.compile_defines
	in_bounds := '${store_index} >= 0 && ${store_index} < ${store_base}->len'
	g.write('#define __internal_symbol_scalar_compound_store(T, N, A, I, OP, V) do { Array* ${store_base} = (A); i64 ${store_index} = (I); ')
	element := '((T*)${store_base}->data)[${store_index}]'
	if checked {
		g.write('T ${store_value} = ${in_bounds} ? ${element} : *(T*)array_get(*${store_base}, ${store_index}); ')
	} else {
		g.write('T ${store_value} = ${element}; ')
	}
	// One expression, like a plain infix, so that the C compiler rounds both alike.
	g.write('${store_value} = ${store_value} OP (V); ')
	if checked {
		g.write('if (${in_bounds}) { ')
	}
	g.write('${element} = ${store_value}; ')
	if checked {
		g.write('} else { array__set(${store_base}, ${store_index}, &${store_value}); } ')
	}
	g.writeln('} while (0)')
}

// gen_scalar_array_elem_store keeps the checked store's evaluation order while
// avoiding a byte-copy helper on the successful scalar assignment path.
fn (mut g FlatGen) gen_scalar_array_elem_store(node flat.Node, arr_type types.Array, base_id flat.NodeId, idx_id flat.NodeId, c_elem string, is_ptr bool) bool {
	if !array_elem_can_use_scalar_store(arr_type.elem_type)
		|| g.checked_unsafe || g.array_assign_base_is_shared_value_selector(base_id) {
		return false
	}
	mut compound_op := ''
	if node.op == .assign {
		// The plain store below.
	} else if node.op in [.plus_assign, .minus_assign, .mul_assign] {
		// Only the operators C spells directly on a scalar lvalue take this path.
		// Everything with its own lowering (custom widths, 128-bit elements,
		// translated C arithmetic, struct operator methods) keeps array__set().
		if types.is_custom_integer(arr_type.elem_type)
			|| g.expr_is_in_translated_file(base_id)
			|| g.assign_struct_operator_method(arr_type.elem_type, node.op) != none {
			return false
		}
		if _ := int128_signedness(arr_type.elem_type) {
			return false
		}
		compound_op = match node.op {
			.plus_assign { '+' }
			.minus_assign { '-' }
			else { '*' }
		}
	} else {
		return false
	}
	tmp := g.tmp_count
	g.tmp_count++
	macro_name := if compound_op == '' { 'store' } else { 'compound_store' }
	// Parenthesize each expression so commas in generated compound literals or
	// statement expressions cannot split macro arguments.
	g.write('__internal_symbol_scalar_${macro_name}(${c_elem}, ${tmp}, (')
	if !is_ptr {
		g.write('&')
	}
	g.gen_expr(base_id)
	g.write('), (')
	g.gen_array_index_operand(idx_id)
	if compound_op != '' {
		g.write('), ${compound_op}, (')
	} else {
		g.write('), (')
	}
	g.gen_expr_with_expected_type(g.a.child(&node, 1), arr_type.elem_type)
	g.writeln('));')
	return true
}

// Share the fast path across append sites. Block-local temporaries evaluate
// the destination and value once, in order, before inspecting the buffer.
// Since len and cap are signed native ints, len < cap also rules out overflow.
const scalar_array_push_macro = '#define _v_ap(T, dst, val) do { ' +
	'Array* __internal_symbol_a = dst; T __internal_symbol_v = val; ' +
	'if (__internal_symbol_a->len >= 0 && __internal_symbol_a->len < __internal_symbol_a->cap && !(__internal_symbol_a->flags & ArrayFlags__is_slice)) { ' +
	'((T*)__internal_symbol_a->data)[__internal_symbol_a->len] = __internal_symbol_v; __internal_symbol_a->len++; ' +
	'} else { array_push(__internal_symbol_a, &__internal_symbol_v); } } while (0)'

// gen_scalar_array_push_call_stmt handles the scalar append calls produced by
// transform, leaving growth, slice detachment and invalid lengths to the runtime.
fn (mut g FlatGen) gen_scalar_array_push_call_stmt(id flat.NodeId, node flat.Node) bool {
	if node.kind != .call || node.children_count != 3
		|| node.value.starts_with('shared_array_push:') {
		return false
	}
	target := g.call_target_name(g.a.child(&node, 0))
	if target !in ['array_push', 'array__push'] {
		return false
	}
	callee_id := g.a.child(&node, 0)
	callee := g.a.nodes[int(callee_id)]
	resolved := g.call_key(id, target)
	// A call through a global of this name is the program's own. The transformer
	// records the helper as the target of an append it lowered, which tells the two
	// apart where the module has such a global.
	if _ := g.global_type_for_ident(target) {
		recorded := g.resolved_call_name(id) or { '' }
		if recorded != target {
			return false
		}
	}
	// Outside `main` the key of the runtime helper is its module-qualified spelling,
	// which names no function. Only a key that does name one belongs to the program.
	if callee.kind != .ident || g.selector_base_is_local_value(target)
		|| g.non_generic_fn_decl_exists_in_module(target, g.tc.cur_module)
		|| (resolved !in [target, 'builtin.${target}']
			&& (resolved in g.tc.fn_param_types || resolved in g.tc.fn_ret_types)) {
		return false
	}
	array_id := g.a.child(&node, 1)
	// A shared array is passed as its payload value; the call path takes its address.
	if g.array_assign_base_is_shared_value_selector(array_id) {
		return false
	}
	arr := array_like_type(types.unwrap_pointer(g.usable_expr_type(array_id))) or {
		return false
	}
	if !array_elem_can_use_scalar_store(arr.elem_type) {
		return false
	}
	value_id := g.a.child(&node, 2)
	value := g.a.nodes[int(value_id)]
	// The transformer has already evaluated the RHS into typed scalar storage.
	// Only use that explicit address, rather than interpreting arbitrary voidptrs.
	if value.kind != .prefix || value.op != .amp || value.children_count != 1 {
		return false
	}
	scalar_id := g.a.child(&value, 0)
	if !array_elem_can_use_scalar_store(g.usable_expr_type(scalar_id)) {
		return false
	}
	// Parenthesize both arguments so commas in compound literals stay inside
	// the argument when the C preprocessor expands the macro.
	g.write('_v_ap(${g.value_c_type(arr.elem_type)}, (')
	g.gen_expr(array_id)
	g.write('), (')
	g.gen_expr_with_expected_type(scalar_id, arr.elem_type)
	g.writeln('));')
	return true
}

// Both array store paths cache the receiver. Use the operator signature for
// both operands so reference parameters also work with a temporary RHS.
fn (mut g FlatGen) gen_array_compound_operator(method_name string, lhs string, elem_type &types.Type, rhs_id flat.NodeId) {
	params := g.param_types_for(method_name, method_name)
	g.write('${g.cname(method_name)}(')
	if params.len > 0 && unalias_type(params[0]) is types.Pointer
		&& unalias_type(elem_type) !is types.Pointer {
		g.write('&(${lhs})')
	} else {
		g.write(lhs)
	}
	g.write(', ')
	if params.len > 1 && unalias_type(params[1]) is types.Pointer {
		g.gen_arg_for_expected_type(rhs_id, params[1])
	} else {
		g.gen_expr_with_expected_type(rhs_id, elem_type)
	}
	g.write(')')
}

// gen_direct_array_elem_store writes an element store that goes straight through
// the array data pointer, the same way an element load does, and reports whether
// it could. Every operator takes the value lowering the bounds-checked store
// uses, with the element lvalue in place of the bounds-checked read, because no
// operator can be spelled directly on that lvalue: `**` and the shifts have no
// compound operator for it, a 128-bit element has none at all, and a struct
// element may need its operator method. An operator without a direct spelling
// returns false, and the caller emits the bounds-checked store.
fn (mut g FlatGen) gen_direct_array_elem_store(node flat.Node, arr_type types.Array, lhs_id flat.NodeId, base_id flat.NodeId, idx_id flat.NodeId, c_elem string, is_ptr bool) bool {
	elem_type := arr_type.elem_type
	rhs_id := g.a.child(&node, 1)
	// The operator is resolved before anything is written, so an operator this
	// path does not handle leaves the statement to the bounds-checked store.
	assign_op := if node.op == .assign {
		flat.Op.assign
	} else {
		compound_assign_to_infix_op(node.op) or { return false }
	}
	// The base and the index are hoisted the way the bounds-checked store hoists
	// them, because the lowerings below read the element through the lvalue
	// before writing it, which would run a side effect in the base or the index
	// a second time. The public alias, for the same reason the bounds-checked
	// store uses it: a source local named `array` hides the lowercase C typedef.
	tmp := g.tmp_count
	g.tmp_count++
	array_tmp := '__internal_symbol_ab_${tmp}'
	index_tmp := '__internal_symbol_ai_${tmp}'
	g.write('{ Array* ${array_tmp} = ')
	if is_ptr {
		g.gen_expr(base_id)
	} else {
		g.write('&')
		g.gen_expr(base_id)
	}
	g.write('; i64 ${index_tmp} = ')
	g.gen_array_index_operand(idx_id)
	g.write('; ')
	// The lvalue of one element, in the same spelling the direct element load in
	// cleanc.v uses: (*((${c_elem}*)((<base>).data) + (<idx>)))
	lhs_text := '(*((${c_elem}*)((${array_tmp})->data) + (${index_tmp})))'
	// The RHS may grow the array. Finish computing the value before resolving
	// the final element address, so no pointer into the old allocation survives.
	value_text := '__internal_symbol_av_${tmp}'
	g.write('${c_elem} ${value_text} = ')
	if assign_op == .assign {
		g.gen_expr_with_expected_type(rhs_id, elem_type)
		g.writeln('; ${lhs_text} = ${value_text}; }')
		return true
	}
	g.write('${lhs_text}; ')
	if types.is_custom_integer(elem_type) {
		result := g.width_compound_value(assign_op, elem_type, value_text, rhs_id)
		g.writeln('${lhs_text} = ${result}; }')
		return true
	}
	if signed := int128_signedness(elem_type) {
		if int128_assign_base_op(node.op) != none {
			g.write('${value_text} = ')
			g.gen_int128_compound_value(node.op, value_text, rhs_id,
				g.usable_expr_type(rhs_id), signed, c_elem)
			g.writeln('; ${lhs_text} = ${value_text}; }')
			return true
		}
	}
	if method_name := g.assign_struct_operator_method(elem_type, node.op) {
		g.write('${value_text} = ')
		g.gen_array_compound_operator(method_name, value_text, elem_type, rhs_id)
		g.writeln('; ${lhs_text} = ${value_text}; }')
		return true
	}
	if node.op in [.div_assign, .mod_assign] {
		if operand_type, min_value := g.compound_division_operands(lhs_id, rhs_id, elem_type,
			g.usable_expr_type(rhs_id)) {
			g.write('${value_text} = ({ ')
			g.gen_checked_integer_division_value(value_text, g.tmp_name(), rhs_id, operand_type,
				c_elem, node.op, min_value, true)
			g.writeln('; }); ${lhs_text} = ${value_text}; }')
			return true
		}
	}
	if assign_op == .power {
		g.write('${value_text} = ')
		g.gen_power_expr_from_lhs_text(value_text, rhs_id, elem_type)
		g.writeln('; ${lhs_text} = ${value_text}; }')
		return true
	}
	if assign_op in [.left_shift, .right_shift, .right_shift_unsigned] {
		shift_op := match node.op {
			.left_shift_assign { flat.Op.left_shift }
			.right_shift_assign { flat.Op.right_shift }
			else { flat.Op.right_shift_unsigned }
		}
		g.write('${value_text} = ')
		g.gen_compound_shift_value(value_text, lhs_id, rhs_id, elem_type, shift_op)
		g.writeln('; ${lhs_text} = ${value_text}; }')
		return true
	}
	if operator := g.translated_numeric_compound_operator(base_id, elem_type,
		g.usable_expr_type(rhs_id), node.op) {
		g.write('${value_text} = ')
		g.gen_translated_numeric_compound_value(value_text, base_id, rhs_id, elem_type,
			g.usable_expr_type(rhs_id), operator)
		g.writeln('; ${lhs_text} = ${value_text}; }')
		return true
	}
	g.write('${value_text} ${g.op_str(assign_op)}= (')
	g.gen_expr_with_expected_type(rhs_id, elem_type)
	g.write(')')
	g.writeln('; ${lhs_text} = ${value_text}; }')
	return true
}

// gen_index_assign emits index assign output for c.
fn (mut g FlatGen) gen_index_assign(node flat.Node) {
	lhs_id := g.a.child(&node, 0)
	lhs := g.a.nodes[int(lhs_id)]
	if lhs.kind == .index {
		base_id := g.a.child(&lhs, 0)
		base_type := g.usable_expr_type(base_id)
		if g.gen_packed_index_update(lhs, node.op, g.a.child(&node, 1)) {
			g.writeln(';')
			return
		}
		if g.gen_index_operator_assign(node, lhs, base_type) {
			return
		}
		clean_base := types.unwrap_pointer(base_type)
		if clean_base is types.Map {
			c_key := g.map_key_temp_c_type(clean_base.key_type)
			c_val := g.value_c_type(clean_base.value_type)
			is_ptr := base_type is types.Pointer
			if g.map_loop_copyback_guards.len > 0 {
				map_tmp := '__map_set_target_${g.tmp_count}'
				g.tmp_count++
				key_tmp := '__map_set_key_${g.tmp_count}'
				g.tmp_count++
				g.write('map* ${map_tmp} = ')
				if !is_ptr {
					g.write('&')
				}
				g.gen_map_value_expr(base_id)
				g.writeln(';')
				key_id := g.a.child(&lhs, 1)
				mut key_ref := '&${key_tmp}'
				if key_fixed := array_fixed_type(clean_base.key_type) {
					c_elem, dims := g.fixed_array_decl_parts(key_fixed)
					g.writeln('${c_elem} ${key_tmp}${dims};')
					g.write('memmove(${key_tmp}, ')
					g.gen_expr_with_expected_type(key_id, clean_base.key_type)
					g.writeln(', sizeof(${key_tmp}));')
					key_ref = key_tmp
				} else {
					g.write('${c_key} ${key_tmp} = ')
					g.gen_expr_with_expected_type(key_id, clean_base.key_type)
					g.writeln(';')
				}
				g.gen_map_loop_copyback_dirty_checks(map_tmp, key_ref)
				g.write('map__set(${map_tmp}, ${key_ref}, &(${c_val}[]){')
				g.gen_expr_with_expected_type(g.a.child(&node, 1), clean_base.value_type)
				g.writeln('});')
				return
			}
			if is_ptr {
				g.write('map__set(')
			} else {
				g.write('map__set(&')
			}
			g.gen_map_value_expr(base_id)
			g.write(', &(${c_key}[]){')
			g.gen_expr_with_expected_type(g.a.child(&lhs, 1), clean_base.key_type)
			g.write('}, &(${c_val}[]){')
			g.gen_expr_with_expected_type(g.a.child(&node, 1), clean_base.value_type)
			g.writeln('});')
			return
		}
		if info := g.tc.index_overload_call_info(base_type, true) {
			g.gen_index_overload_set(node, lhs, base_id, base_type, info)
			return
		}
		mut arr_type := types.Array{}
		mut is_array_base := false
		if arr := array_like_type(base_type) {
			arr_type = arr
			is_array_base = true
		} else if base_type is types.Pointer {
			ptr_type := base_type
			if arr := array_like_type(ptr_type.base_type) {
				arr_type = arr
				is_array_base = true
			}
		}
		if is_array_base {
			c_elem := g.value_c_type(arr_type.elem_type)
			// Direct element store, mirroring the direct element load in cleanc.v:
			// when the function is marked @[direct_array_access] (or we are inside an
			// unsafe block), a store must go straight through the data pointer like a
			// load does. Without this, a hot loop that writes array elements compiles to
			// an array__set() call per element while the reads next to it are inlined.
			if g.can_gen_direct_array_store(arr_type)
				&& !g.array_assign_base_is_shared_value_selector(base_id) {
				if g.gen_direct_array_elem_store(node, arr_type, lhs_id, base_id,
					g.a.child(&lhs, 1), c_elem, base_type is types.Pointer)
				{
					return
				}
			}
			if g.gen_scalar_array_elem_store(node, arr_type, base_id, g.a.child(&lhs, 1),
				c_elem, base_type is types.Pointer) {
				return
			}
			tmp := g.tmp_count
			g.tmp_count++
			// Use the public alias here: a source local named `array` hides the
			// lowercase C typedef and turns `array* tmp` into an expression.
			g.write('{ Array* _a${tmp} = ')
			if g.array_assign_base_is_shared_value_selector(base_id) {
				g.write('&')
				g.gen_expr(base_id)
			} else if base_type is types.Pointer {
				g.gen_expr(base_id)
			} else {
				g.write('&')
				g.gen_expr(base_id)
			}
			g.write('; i64 _i${tmp} = ')
			g.gen_array_index_operand(g.a.child(&lhs, 1))
			if node.op == .assign {
				if fixed := array_fixed_type(arr_type.elem_type) {
					g.write('; array__set(_a${tmp}, _i${tmp}, ')
					g.gen_fixed_array_data_arg(g.a.child(&node, 1), fixed)
					g.writeln('); }')
					return
				}
			}
			if types.is_custom_integer(arr_type.elem_type) {
				if op := compound_assign_to_infix_op(node.op) {
					value := g.tmp_name()
					g.write('; ${c_elem} ${value} = *(${c_elem}*)array_get(*_a${tmp}, _i${tmp}); ')
					result := g.width_compound_value(op, arr_type.elem_type, value, g.a.child(&node, 1))
					g.writeln('${value} = ${result}; array__set(_a${tmp}, _i${tmp}, &${value}); }')
					return
				}
			}
			if int128_assign_base_op(node.op) != none {
				if signed := int128_signedness(arr_type.elem_type) {
					// A 128-bit element has no C compound operator in the struct
					// representation, so it is combined the way a plain infix
					// combines it: through the helper, with the right-hand side
					// widened from its own type, a shift count taken at 128 bits and
					// a divisor checked for zero. The element is read through the
					// array temporaries hoisted above, so reading it twice runs no
					// side effect twice.
					rhs_id := g.a.child(&node, 1)
					lhs_text := '*(${c_elem}*)array_get(*_a${tmp}, _i${tmp})'
					g.write('; array__set(_a${tmp}, _i${tmp}, &(${c_elem}[]){')
					g.gen_int128_compound_value(node.op, lhs_text, rhs_id, g.usable_expr_type(rhs_id),
						signed, c_elem)
					g.writeln('}); }')
					return
				}
			}
			if method_name := g.assign_struct_operator_method(arr_type.elem_type, node.op) {
				// The RHS can change the element or grow the array. Snapshot the
				// receiver before evaluating it, just like a direct element store.
				value_text := '__internal_symbol_av_${tmp}'
				g.write('; ${c_elem} ${value_text} = *(${c_elem}*)array_get(*_a${tmp}, _i${tmp}); ')
				g.write('${value_text} = ')
				g.gen_array_compound_operator(method_name, value_text, arr_type.elem_type,
					g.a.child(&node, 1))
				g.writeln('; array__set(_a${tmp}, _i${tmp}, &${value_text}); }')
				return
			}
			g.write('; array__set(_a${tmp}, _i${tmp}, &(${c_elem}[]){')
			if node.op == .power_assign {
				lhs_text := '*(${c_elem}*)array_get(*_a${tmp}, _i${tmp})'
				g.gen_power_expr_from_lhs_text(lhs_text, g.a.child(&node, 1), arr_type.elem_type)
			} else if node.op in [.left_shift_assign, .right_shift_assign,
				.right_shift_unsigned_assign] {
				shift_op := match node.op {
					.left_shift_assign { flat.Op.left_shift }
					.right_shift_assign { flat.Op.right_shift }
					else { flat.Op.right_shift_unsigned }
				}

				lhs_text := '*(${c_elem}*)array_get(*_a${tmp}, _i${tmp})'
				g.gen_compound_shift_value(lhs_text, lhs_id, g.a.child(&node, 1), arr_type.elem_type,
					shift_op)
			} else if op := compound_assign_to_infix_op(node.op) {
				rhs_id := g.a.child(&node, 1)
				rhs_type := g.usable_expr_type(rhs_id)
				if node.op in [.div_assign, .mod_assign] {
					if operand_type, min_value := g.compound_division_operands(lhs_id, rhs_id,
						arr_type.elem_type, rhs_type) {
						// Snapshot the element before evaluating a divisor that may grow the array.
						value := g.tmp_name()
						g.write('({ ${c_elem} ${value} = *(${c_elem}*)array_get(*_a${tmp}, _i${tmp}); ')
						g.gen_checked_integer_division_value(value, g.tmp_name(), rhs_id,
							operand_type, c_elem, node.op, min_value, true)
						g.writeln('; })}); }')
						return
					}
				}
				if arr_type.elem_type is types.String && op == .plus {
					g.write('string__plus(')
					g.write('*(string*)array_get(*_a${tmp}, _i${tmp})')
					g.write(', ')
					g.gen_expr_as_string(g.a.child(&node, 1))
					g.write(')')
				} else if operator := g.translated_numeric_compound_operator(base_id,
					arr_type.elem_type, rhs_type, node.op) {
					lhs_text := '*(${c_elem}*)array_get(*_a${tmp}, _i${tmp})'
					g.gen_translated_numeric_compound_value(lhs_text, base_id, rhs_id,
						arr_type.elem_type, rhs_type, operator)
				} else {
					g.write('(')
					g.write('*(${c_elem}*)array_get(*_a${tmp}, _i${tmp})')
					g.write(' ${g.op_str(op)} ')
					g.write('(')
					g.gen_expr_with_expected_type(g.a.child(&node, 1), arr_type.elem_type)
					g.write('))')
				}
			} else {
				g.gen_expr_with_expected_type(g.a.child(&node, 1), arr_type.elem_type)
			}
			g.writeln('}); }')
			return
		}
		if base_type is types.Pointer {
			ptr_type := base_type
			mut expected_type := *ptr_type.base_type
			mut fixed_len := ''
			_, fixed_is_ptr, fixed := fixed_array_index_info(base_type)
			if fixed_is_ptr {
				expected_type = fixed.elem_type
			}
			rhs_id := g.a.child(&node, 1)
			if g.gen_translated_numeric_compound_assign(g.a.child(&node, 0), rhs_id,
				expected_type, g.usable_expr_type(rhs_id), node.op) {
				return
			}
			if node.op in [.div_assign, .mod_assign]
				&& g.gen_checked_integer_division_assign(lhs_id, rhs_id, expected_type,
					g.usable_expr_type(rhs_id), node.op) {
				return
			}
			if g.expr_is_in_translated_file(lhs_id)
				&& node.op in [.left_shift_assign, .right_shift_assign, .right_shift_unsigned_assign] {
				shift_op := compound_assign_to_infix_op(node.op) or { flat.Op.left_shift }
				addr_tmp := g.tmp_name()
				g.write('{ ${g.value_c_type(expected_type)}* ${addr_tmp} = &(')
				g.gen_expr(lhs_id)
				g.write('); *${addr_tmp} = ')
				g.gen_compound_shift_value('*${addr_tmp}', lhs_id, rhs_id, expected_type, shift_op)
				g.writeln('; }')
				return
			}
			if fixed_is_ptr {
				g.write('(*')
				g.gen_expr(base_id)
				g.write(')')
				expected_type = fixed.elem_type
				fixed_len = g.fixed_array_len_value(fixed)
			} else if ptr_type.base_type is types.Void {
				g.write('((u8*)')
				g.gen_expr(base_id)
				g.write(')')
			} else {
				g.write('(')
				g.gen_expr(base_id)
				g.write(')')
			}
			g.write('[')
			if fixed_len.len > 0 {
				g.gen_fixed_array_index(g.a.child(&lhs, 1), fixed_len)
			} else {
				g.gen_array_index_operand(g.a.child(&lhs, 1))
			}
			g.write('] ${g.op_str(node.op)} ')
			g.gen_expr_with_expected_type(g.a.child(&node, 1), expected_type)
			g.writeln(';')
			return
		}
	}
	g.gen_assign(node)
}

fn (g &FlatGen) array_assign_base_is_shared_value_selector(base_id flat.NodeId) bool {
	if int(base_id) < 0 || int(base_id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(base_id)]
	if node.kind == .ident {
		return g.local_ident_is_shared_wrapper(node.value)
	}
	if node.kind != .selector || node.value != 'val' || node.children_count == 0 {
		return false
	}
	wrapper_id := g.a.child(&node, 0)
	if int(wrapper_id) < 0 || int(wrapper_id) >= g.a.nodes.len {
		return false
	}
	wrapper := g.a.nodes[int(wrapper_id)]
	return wrapper.kind == .ident && g.local_ident_is_shared_wrapper(wrapper.value)
}

fn compound_assign_to_infix_op(op flat.Op) ?flat.Op {
	match op {
		.plus_assign { return flat.Op.plus }
		.minus_assign { return flat.Op.minus }
		.mul_assign { return flat.Op.mul }
		.power_assign { return flat.Op.power }
		.div_assign { return flat.Op.div }
		.mod_assign { return flat.Op.mod }
		.amp_assign { return flat.Op.amp }
		.pipe_assign { return flat.Op.pipe }
		.xor_assign { return flat.Op.xor }
		.left_shift_assign { return flat.Op.left_shift }
		.right_shift_assign { return flat.Op.right_shift }
		.right_shift_unsigned_assign { return flat.Op.right_shift_unsigned }
		else { return none }
	}
}
