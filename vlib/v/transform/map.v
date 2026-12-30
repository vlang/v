module transform

import v.flat { NodeId, Node, Op, source_type_id, source_type_name, source_type_syntax, source_type_shape }
import v.types { unalias_type }

// Keep generated map names short. The monomorphizer recognizes __Mk_
// and the C backend recognizes __Mv_ when passing values by address.
const map_key_temp_prefix = 'Mk'
const map_val_temp_prefix = 'Mv'
const map_ptr_temp_prefix = 'Mp'

// MapIndexInfo stores map index info metadata used by transform.
struct MapIndexInfo {
	base_id          NodeId
	key_id           NodeId
	base_type        u32
	key_type         u32
	key_storage_type u32
	value_type       u32
}

struct MapSelectorAncestor {
	info MapIndexInfo
mut:
	key_name        string
	lookup_key_name string
}

struct MapFixedArrayIndexInfo {
	map_info  MapIndexInfo
	index_ids []NodeId
	elem_type u32
}

fn (t &Transformer) collection_const_expr_for_ident(id NodeId) ?NodeId {
	if !t.valid_node_id(id) || isnil(t.tc) { return none }
	node := t.node_value(id)
	if node.kind != .ident || node.value.len == 0 { return none }
	if _ := t.local_binding_before(node.value, id) { return none }
	return t.const_expr_for_ident_node(node)
}

// returned_const_map recognizes direct reads of a constant map, including a
// qualified import, without mistaking a local field or binding for a constant.
fn (t &Transformer) returned_const_map(id NodeId) bool {
	source_id := t.unwrap_parens(id)
	node := t.node_value(source_id)
	if node.kind == .ident {
		// Lifted closure captures are registered as locals before lowering returns.
		return t.var_type(node.value) == 0 && t.collection_const_expr_for_ident(source_id) != none
	}
	if node.kind != .selector || node.children_count != 1 { return false }
	base := t.first_child_node(node)
	if base.kind != .ident || t.var_type(base.value) != 0 { return false }
	if base.value != 'main' && t.file_import_module(t.cur_file, base.value) == none { return false }
	return t.const_expr_for_name('${base.value}.${node.value}') != none
}

// map_type_parts supports map type parts handling for Transformer.
fn (t &Transformer) map_type_parts(map_type_id u32) (u32, u32) {
	clean := t.clean_map_type(map_type_id)
	if !is_map_type(clean) { return u32(0), u32(0) }
	return t.map_key_type(clean), t.map_value_type(clean)
}

fn (t &Transformer) map_key_storage_type(key_type_id u32) u32 {
	if backing_id := t.map_key_backing_type(key_type_id) { return backing_id }
	return key_type_id
}

fn (t &Transformer) map_key_backing_type(key_type_id u32) ?u32 {
	clean_id := t.trimmed_alias_type(key_type_id)
	raw_id := t.trimmed_type_id(key_type_id)
	for candidate_id in [clean_id, raw_id] {
		if candidate_id == 0 { continue }
		if backing_id := t.enum_backing_types.type_id(candidate_id) { return backing_id }
		if !is_dotted_type(candidate_id) && t.cur_module.len > 0 && t.cur_module != 'main'
			&& t.cur_module != 'builtin' {
			qname := type_in_module(t.cur_module, candidate_id)
			if backing_id := t.enum_backing_types.type_id(qname) { return backing_id }
		}
	}
	// A bare alias spelling from a foreign-module expansion (auto-stringified
	// fields keep their declaring module's spelling): resolve it through the
	// checker alias table like wrap_string_conversion does, and store keys as
	// the scalar base so the declared C type never names the unresolvable
	// alias. The transform's own struct mirror holds first-wins bare aliases
	// for unrelated modules, so only a checker-declared struct blocks this.
	if !isnil(t.tc) && !is_dotted_type(clean_id)
		&& clean_id !in t.tc.structs {
		mut alias_target := t.tc.type_aliases.type_id(clean_id) or { u32(0) }
		if alias_target == 0 {
			mut matches := 0
			// Only module-qualified aliases, i.e. those ending in `.${clean}`.
			for alias in t.type_aliases_with_short_name(clean_id) {
				if is_dotted_type(alias.name) {
					alias_target = alias.target
					matches++
					if matches > 1 {
						alias_target = u32(0)
						break
					}
				}
			}
		}
		if alias_target != u32(0) {
			base := t.trimmed_alias_type(alias_target)
			if base in [flat.source_type_int, flat.source_type_i8, flat.source_type_i16,
				flat.source_type_i32, flat.source_type_i64, flat.source_type_isize,
				flat.source_type_uint, flat.source_type_u8, flat.source_type_u16, flat.source_type_u32,
				flat.source_type_u64, flat.source_type_rune, flat.source_type_char,
				flat.source_type_string] {
				return base
			}
		}
	}
	return none
}

// make_new_map_call builds make new map call data for transform.
fn (mut t Transformer) make_new_map_call(map_type_id u32) NodeId {
	key_type_source_id_7, value_type := t.map_type_parts(map_type_id)

	key_storage_type := t.map_key_storage_type(key_type_source_id_7)

	hash_fn, eq_fn, clone_fn, free_fn := t.map_callback_names_for_type(key_storage_type)
	mut args := []NodeId{}
	args << t.make_sizeof_type(key_storage_type)
	args << t.make_sizeof_type(value_type)
	args << t.make_ident(hash_fn)
	args << t.make_ident(eq_fn)
	args << t.make_ident(clone_fn)
	args << t.make_ident(free_fn)
	if !isnil(t.tc) {
		key := t.tc.parse_type(key_storage_type)
		value := t.tc.parse_type(value_type)
		if t.tc.requires_aligned_allocation(key) || t.tc.requires_aligned_allocation(value) {
			args << t.make_type_alignment(key_storage_type)
			args << t.make_type_alignment(value_type)
			t.mark_fn_used('new_map_aligned')
			return t.make_call_typed('new_map_aligned', args, map_type_id)
		}
	}
	return t.make_call_typed('new_map', args, map_type_id)
}

fn (t &Transformer) new_map_call_type(node Node) u32 {
	if node.kind != .call || node.children_count < 3 { return 0 }
	callee := t.first_child_node(node)
	if callee.kind != .ident || callee.value !in ['new_map', 'new_map_aligned'] { return 0 }
	key_size := t.a.child_node(node, 1)
	value_size := t.a.child_node(node, 2)
	if key_size.kind != .sizeof_expr || value_size.kind != .sizeof_expr || key_size.source_value_id() == 0
		|| value_size.source_value_id() == 0 {
		return 0
	}
	return map_of(key_size.source_value_id(), value_size.source_value_id())
}

// map_callback_names supports map callback names handling for transform.
fn map_callback_names(key_type_id u32) (string, string, string, string) {
	if key_type_id == flat.source_type_string {
		return 'map_hash_string', 'map_eq_string', 'map_clone_string', 'map_free_string'
	}
	mut size_suffix := '4'
	if key_type_id in [flat.source_type_u8, flat.source_type_i8, flat.source_type_bool,
		flat.source_type_char] {
		size_suffix = '1'
	} else if key_type_id in [flat.source_type_u16, flat.source_type_i16] {
		size_suffix = '2'
	} else if key_type_id in [flat.source_type_int, flat.source_type_isize, flat.source_type_uint,
		flat.source_type_voidptr, flat.source_type_charptr, flat.source_type_byteptr]
		|| is_pointer_type(key_type_id) {
		// Match the target's key storage, not the host or a fixed 32-bit int.
		// Portable C (`-os cross`) defines the `_w` callbacks as the ones for the
		// pointer width of the C compiler's target.
		size_suffix = if types.platform_int_c_spelling() == types.portable_int_c_type {
			'w'
		} else if types.platform_int_bits() == 32 {
			'4'
		} else {
			'8'
		}
	} else if key_type_id in [flat.source_type_i64, flat.source_type_u64, flat.source_type_f64]
		|| flat.source_type_query(key_type_id).has(.map_arc_key) {
		size_suffix = '8'
	} else if key_type_id in [source_type_id('i128'), source_type_id('u128')] {
		// 128-bit keys need all sixteen bytes hashed, compared and copied; the
		// 8-byte callbacks keep the low half of every key and let distinct keys
		// overwrite each other.
		size_suffix = '16'
	}

	return 'map_hash_int_${size_suffix}', 'map_eq_int_${size_suffix}', 'map_clone_int_${size_suffix}', 'map_free_nop'
}

fn (t &Transformer) map_callback_names_for_type(key_type_id u32) (string, string, string, string) {
	mut normalized_key := key_type_id
	alias_limit := if isnil(t.tc) { 1 } else { t.tc.type_aliases.ids.len + 1 }
	for _ in 0 .. alias_limit {
		next := t.normalize_type_alias(normalized_key)
		if next == normalized_key { break }
		normalized_key = next
	}
	if !isnil(t.tc) {
		clean := t.tc.parse_type(normalized_key)
		if clean is types.Primitive && types.is_custom_integer(clean) {
			base := 'vbi_key_${clean.size}'
			return '${base}_hash', '${base}_eq', '${base}_clone', 'map_free_nop'
		}
		if clean is types.ArrayFixed {
			base := '${t.tc.c_type(clean)}_map_key'
			return '${base}_hash', '${base}_eq', '${base}_clone', '${base}_free'
		}
	}
	return map_callback_names(normalized_key)
}

// map_index_info supports map index info handling for Transformer.
fn (mut t Transformer) map_index_info(index_id NodeId) ?MapIndexInfo {
	if index_id < 0 { return none }
	lhs := t.node_value(index_id)
	if lhs.kind != .index || lhs.children_count < 2 || lhs.value == 'range' { return none }
	base_id, key_id := t.operands(lhs)
	mut base_type := t.node_type(base_id)
	base_node := t.node_value(base_id)
	if base_node.kind == .ident {
		local_type := t.var_type(base_node.value)
		local_map_type := t.clean_map_type(local_type)
		if is_map_type(local_map_type)
			&& !flat.source_type_query(local_map_type).has(.unknown_fragment)
			&& !t.generic_arg_is_unresolved(local_map_type) {
			base_type = (if is_pointer_type(t.trimmed_type_id(local_type)) {
				pointer_to(local_map_type)
			} else {
				local_map_type
			})
		}
	}
	checker_base_type := t.raw_checker_node_type(base_id)
	checker_map_type := t.clean_map_type(checker_base_type)
	local_map_type_id := t.clean_map_type(base_type)
	local_map_is_concrete := is_map_type(local_map_type_id)
		&& !flat.source_type_query(local_map_type_id).has(.unknown_fragment)
		&& !t.generic_arg_is_unresolved(local_map_type_id)
	if !local_map_is_concrete && is_map_type(checker_map_type)
		&& !flat.source_type_query(checker_map_type).has(.unknown_fragment) {
		base_type = (if is_pointer_type(t.trimmed_type_id(checker_base_type)) {
			pointer_to(checker_map_type)
		} else {
			checker_map_type
		})
	}
	map_type_id := t.clean_map_type(base_type)
	map_type_shape_2 := source_type_shape(map_type_id)
	if !map_type_shape_2.has(.map_type) { return none }
	key_type_source_id_8, raw_value_type := t.map_type_parts(map_type_id)
	if key_type_source_id_8 == 0 || raw_value_type == 0 { return none }
	// Qualify a bare local sum type (`Value` -> `eval.Value`). A bare name can clash
	// with an imported type of the same name and resolve to the wrong sum type when the
	// value is later wrapped into the map element type.
	mut value_type := raw_value_type
	raw_value_shape := source_type_shape(raw_value_type)
	if !raw_value_shape.has(.dotted) && !raw_value_shape.has(.bracketed) && !raw_value_shape.has(.pointer)
		&& qualifies_names(t.cur_module) {
		qualified_id := type_in_module(t.cur_module, raw_value_type)
		if t.sum_types.contains(qualified_id) || (!isnil(t.tc) && t.tc.sum_types.contains(qualified_id)) {
			value_type = qualified_id
		}
	}
	return MapIndexInfo{
		base_id:          base_id
		key_id:           key_id
		base_type:        base_type
		key_type:         key_type_source_id_8
		key_storage_type: t.map_key_storage_type(key_type_source_id_8)
		value_type:       value_type
	}
}

// make_map_get_expr builds make map get expr data for transform.
fn (mut t Transformer) make_map_get_expr(map_expr NodeId, base_type_id u32, key_name string, zero_name string, value_type_id u32) NodeId {
	fixed_value_type := t.fixed_array_map_value_type_text(value_type_id)
	effective_value_type := (if fixed_value_type != 0 {
		fixed_value_type
	} else {
		value_type_id
	})
	clean_value_type := (if t.is_fixed_array_type(effective_value_type) {
		if t.fixed_array_type_contains_map(effective_value_type) {
			effective_value_type
		} else {
			fixed_array_canonical_type(effective_value_type)
		}
	} else {
		effective_value_type
	})
	map_addr := t.runtime_addr(map_expr, base_type_id)
	// Lowered mutable receivers already use pointer storage. Keep that type on a
	// fresh expression so later generic annotation does not resolve the source value.
	// Shared values keep their identity so cgen takes the payload's address.
	mut typed_map_addr := map_addr
	if is_pointer_type(base_type_id) && !t.expr_is_shared_value(map_addr) {
		// Generic bodies can retain the source value type on the operand. The
		// pointer cast must read the same runtime address as its typed child.
		// A lowered value temporary instead needs its own map storage addressed.
		addr_node := t.a.node(map_addr)
		mut addr_type := base_type_id
		if addr_node.kind == .ident && !t.mut_param_values[addr_node.value]
			&& !t.pointer_value_rvalues[addr_node.value] {
			stored_type := t.normalized_var_type(addr_node.value)
			stored_shape := source_type_shape(stored_type)
			if stored_shape.has(.map_type) && !stored_shape.has(.pointer)
				&& !t.generic_arg_is_unresolved(stored_type) {
				addr_type = stored_type
			}
		}
		typed_addr := t.a.add_node(Node{ ...addr_node, typ: addr_type })
		typed_map_addr = t.cast_to(base_type_id, typed_addr)
	}
	call := t.make_call_typed('map__get', [
		typed_map_addr,
		t.make_prefix(.amp, t.make_ident(key_name)),
		t.make_prefix(.amp, t.make_ident(zero_name)),
	], flat.source_type_voidptr)
	cast := t.make_cast(pointer_to(clean_value_type), call, pointer_to(clean_value_type))
	result := t.make_deref(cast, clean_value_type)
	return result
}

// MapLookupDefault names the temporaries of a lookup that can give the default of a missing key.
struct MapLookupDefault {
	ptr_name  string // address of the entry, or nil or the address of zero_name for a missing key
	zero_name string
}

// A replacement can outlive the assignment's scope, so give its destination
// independent storage on a hit. A missing entry already supplies a fresh value.
fn (mut t Transformer) owned_map_lookup_replacement(rhs NodeId, typ u32, index int) NodeId {
	guard := '__map_fallback_${index}'
	t.pending_stmts << t.make_decl_assign_typed(guard, t.make_bool_literal(false), flat.source_type_bool)
	previous := t.map_fallback_index
	t.map_fallback_index = index
	value := t.transform_expr_for_type(rhs, typ)
	t.map_fallback_index = previous
	return t.clone_map_lookup_hit(value, typ, t.make_prefix(.not, t.make_ident(guard)), true)
}

// clone_map_lookup_hit copies the looked up `value` if `hit` is true. Otherwise the value is the
// new default of a missing key, which has no other owner, so the reader takes it over.
fn (mut t Transformer) clone_map_lookup_hit(value NodeId, typ u32, hit NodeId, allow_method bool) NodeId {
	name := t.new_temp('map_replacement')
	t.pending_stmts << t.make_decl_assign_typed(name, value, typ)
	start := t.pending_stmts.len
	clone := t.make_compiler_default_borrowed_clone_value(t.make_ident(name), typ, allow_method)
	mut body := t.pending_stmts[start..].clone()
	t.pending_stmts.trim(start)
	body << t.make_named_assign(name, clone)
	t.pending_stmts << t.make_if_with_skip_ownership_drops(hit, t.make_block(body), t.make_empty())
	return t.make_ident(name)
}

// map_lookup_hit returns the condition under which `value`, a result of make_map_lookup, is an
// entry of the map and not the default of a missing key. It returns none for other values, and
// for a default that does not allocate. Only -autofree copies such a read implicitly.
fn (mut t Transformer) map_lookup_hit(value NodeId) ?NodeId {
	if isnil(t.tc) || !t.tc.autofree_enabled() { return none }
	mut id := t.unwrap_parens(value)
	if t.a.node(id).kind == .prefix && t.a.node(id).op == .mul {
		id = t.unwrap_parens(t.first_child(t.a.node(id)))
		if t.a.node(id).kind != .cast_expr { return none }
		id = t.unwrap_parens(t.first_child(t.a.node(id)))
	}
	if t.a.node(id).kind != .ident { return none }
	lookup := t.map_lookup_defaults[t.a.node(id).value] or { return none }
	missing := if lookup.zero_name == '' {
		t.a.add(.nil_literal)
	} else {
		t.cast_to(flat.source_type_voidptr, t.make_prefix(.amp, t.make_ident(lookup.zero_name)))
	}
	return t.make_infix(.ne, t.make_ident(lookup.ptr_name), missing)
}

// make_map_lookup_if builds an `if` of a lowered map lookup. The checker recorded no drops for
// its blocks, because they are not in the source. Without the mark they would take the drops of
// the block that contains the lookup. Plain -ownership keeps that placement, because this fix
// must not change its output.
fn (mut t Transformer) make_map_lookup_if(cond NodeId, then_stmts []NodeId, else_stmts []NodeId) NodeId {
	marks_blocks := !isnil(t.tc) && t.tc.autofree_enabled()
	then_block := if marks_blocks {
		t.make_block_skip_scope_drops(then_stmts)
	} else {
		t.make_block(then_stmts)
	}
	else_block := if else_stmts.len == 0 {
		t.make_empty()
	} else if marks_blocks {
		t.make_block_skip_scope_drops(else_stmts)
	} else {
		t.make_block(else_stmts)
	}
	return t.make_if_with_ownership_drop_mode(cond, then_block, else_block, marks_blocks)
}

// make_map_lookup_value builds a map lookup and appends its setup. Map and struct
// defaults can allocate, so construct them only for a missing key.
fn (mut t Transformer) make_map_lookup_value(map_expr NodeId, base_type_id u32, key_name string, value_type_id u32, mut prelude []NodeId) NodeId {
	return t.make_map_lookup(map_expr, base_type_id, key_name, value_type_id, false, 0, mut
		prelude)
}

// make_map_lookup builds a map lookup like make_map_lookup_value. With `insert_missing`,
// a missing struct value is inserted, so writes through the result (`m[k].field++`)
// update the stored entry.
fn (mut t Transformer) make_map_lookup(map_expr NodeId, base_type_id u32, key_name string, value_type_id u32, insert_missing bool, fallback_index int, mut prelude []NodeId) NodeId {
	if is_map_type(t.clean_map_type(value_type_id)) {
		ptr_name := t.new_temp('map_value_ptr')
		prelude << t.make_decl_assign_typed(ptr_name, t.make_map_get_check_expr(map_expr, base_type_id, key_name), flat.source_type_voidptr)
		pointer_type := pointer_to(t.normalize_type_alias(value_type_id))
		found := t.make_prefix(.mul, t.cast_to(pointer_type, t.make_ident(ptr_name)))
		cond := t.make_infix(.ne, t.make_ident(ptr_name), t.a.add(.nil_literal))
		mut fallback_body := []NodeId{}
		if fallback_index > 0 {
			fallback_body << t.make_named_assign('__map_fallback_${fallback_index}', t.make_bool_literal(true))
		}
		fallback_body << t.make_expr_stmt(t.zero_value_for_type(value_type_id))
		value := t.make_map_lookup_if(cond, [t.make_expr_stmt(found)], fallback_body)
		t.annotate(value, value_type_id)
		// Nested indexing needs an addressable map base. Materializing the lazy
		// conditional also keeps the checked pointer from escaping its setup.
		result_name := t.new_temp('map_value')
		prelude << t.make_decl_assign_typed(result_name, value, value_type_id)
		t.map_lookup_defaults[result_name] = MapLookupDefault{ ptr_name: ptr_name }
		return t.make_ident(result_name)
	}
	zero_name := t.new_temp('map_zero')
	zero_value := t.zero_value_for_type(value_type_id)
	// Interface zero values do not allocate, and a pointer cast to an interface
	// would be lowered as boxing, so they keep the `map__get` fallback below.
	if t.a.nodes[zero_value].kind in [.struct_init, .block]
		&& !t.is_interface_type(value_type_id) {
		// Struct defaults can allocate map fields, including through nested structs.
		// Keep the fallback in the enclosing scope for address-taking, but initialize
		// it only on a miss. A hit must retain the address of the actual map entry.
		zero_decl := t.make_stack_value_decl_assign_typed(zero_name, zero_value, value_type_id)
		t.a.nodes[zero_decl].value = zeroed_stack_value_decl_marker
		prelude << zero_decl
		ptr_name := t.new_temp('map_value_ptr')
		prelude << t.make_decl_assign_typed(ptr_name, t.make_map_get_check_expr(map_expr,
			base_type_id, key_name), flat.source_type_voidptr)
		missing := t.make_infix(.eq, t.make_ident(ptr_name), t.a.add(.nil_literal))
		fallback := if insert_missing {
			t.make_call_typed('map__get_and_set', [
				t.runtime_addr(map_expr, base_type_id),
				t.make_prefix(.amp, t.make_ident(key_name)),
				t.make_prefix(.amp, t.make_ident(zero_name)),
			], flat.source_type_voidptr)
		} else {
			t.make_prefix(.amp, t.make_ident(zero_name))
		}
		mut init_body := [t.make_named_assign(zero_name, zero_value),
			t.make_named_assign(ptr_name, fallback)]
		if fallback_index > 0 {
			init_body << t.make_named_assign('__map_fallback_${fallback_index}', t.make_bool_literal(true))
		}
		initialize := t.make_block(init_body)
		prelude << t.make_if_with_skip_ownership_drops(missing, initialize, t.make_empty())
		if insert_missing {
			t.map_lookup_defaults.delete(ptr_name)
		} else {
			t.map_lookup_defaults[ptr_name] = MapLookupDefault{ ptr_name: ptr_name, zero_name: zero_name }
		}
		pointer_type := pointer_to(value_type_id)
		result := t.make_deref(t.cast_to(pointer_type, t.make_ident(ptr_name)), value_type_id)
		return result
	}
	prelude << t.make_decl_assign_typed(zero_name, zero_value, value_type_id)
	return t.make_map_get_expr(map_expr, base_type_id, key_name, zero_name, value_type_id)
}

fn (t &Transformer) fixed_array_type_contains_map(typ_id u32) bool {
	clean := t.trimmed_alias_type(typ_id)
	if is_map_type(clean) { return true }
	return t.is_fixed_array_type(clean) && t.fixed_array_type_contains_map(fixed_array_elem_type(clean))
}

// make_map_get_check_expr builds make map get check expr data for transform.
fn (mut t Transformer) make_map_get_check_expr(map_expr NodeId, base_type_id u32, key_name string) NodeId {
	return t.make_call_typed('map__get_check', [
		t.runtime_addr(map_expr, base_type_id),
		t.make_prefix(.amp, t.make_ident(key_name)),
	], flat.source_type_voidptr)
}

fn (mut t Transformer) make_map_get_key_check_expr(map_expr NodeId, base_type_id u32, key_name string) NodeId {
	return t.make_call_typed('map__get_key_check', [
		t.runtime_addr(map_expr, base_type_id),
		t.make_prefix(.amp, t.make_ident(key_name)),
	], flat.source_type_voidptr)
}

// make_map_exists_expr builds make map exists expr data for transform.
fn (mut t Transformer) make_map_exists_expr(map_expr NodeId, base_type_id u32, key_name string) NodeId {
	return t.make_call_typed('map__exists', [
		t.runtime_addr(map_expr, base_type_id),
		t.make_prefix(.amp, t.make_ident(key_name)),
	], flat.source_type_bool)
}

// make_map_set_stmt builds make map set stmt data for transform.
fn (mut t Transformer) make_map_set_stmt(map_expr NodeId, base_type_id u32, key_name string, value_name string) NodeId {
	call := t.make_call_typed('map__set', [
		t.runtime_addr(map_expr, base_type_id),
		t.make_prefix(.amp, t.make_ident(key_name)),
		t.make_prefix(.amp, t.make_ident(value_name)),
	], flat.source_type_void)
	return t.make_expr_stmt(call)
}

// stable_map_lvalue_for_reuse returns a reusable lvalue for a map that is about to be
// mutated. A map-valued `m[k]` (the base of `m[k][k2] << v` or `m[k][k2][k3] = v`)
// becomes a reference to the inner map stored in `m`.
fn (mut t Transformer) stable_map_lvalue_for_reuse(id NodeId) NodeId {
	if slot := t.map_index_inner_map_slot(id) { return slot }
	if t.expr_can_take_address(id) { return t.transform_lvalue(id) }
	return t.stable_expr_for_reuse(id)
}

// unwrap_parens returns `id` without the parentheses around it.
fn (t &Transformer) unwrap_parens(id NodeId) NodeId {
	mut cur := id
	for cur >= 0 {
		node := t.node_value(cur)
		if !is_paren(node) { break }
		cur = t.first_child(node)
	}
	return cur
}

// map_index_yields_map reports whether `id` is a map index whose value is a map.
fn (mut t Transformer) map_index_yields_map(id NodeId) bool {
	info := t.map_index_info(t.unwrap_parens(id)) or { return false }
	return is_map_type(t.clean_map_type(info.value_type))
}

// map_index_inner_map_slot lowers a map-valued `m[k]` that is mutated through to
// a lookup of the stored inner map. The first lookup inserts a missing key before
// later operands run. Subsequent uses reacquire the slot, since those operands can
// grow, replace, or clear the outer map. The default map is built only if needed.
fn (mut t Transformer) map_index_inner_map_slot(id NodeId) ?NodeId {
	// `(m[k])[k2] << v` mutates the same inner map as `m[k][k2] << v`.
	info := t.map_index_info(t.unwrap_parens(id)) or { return none }
	if !is_map_type(t.clean_map_type(info.value_type)) { return none }
	map_expr := t.stable_map_lvalue_for_reuse(info.base_id)
	mut key_value := t.transform_expr_for_type(info.key_id, info.key_type)
	mut key_is_owned := t.map_key_expr_creates_owned_value(info.key_id, info.key_type)
	if !key_is_owned && !isnil(t.tc)
		&& t.trimmed_alias_type(info.key_type) != flat.source_type_string {
		key_type := t.tc.parse_type(info.key_type)
		if t.tc.ownership_type_requires_destruction(key_type)
			&& t.tc.ownership_default_clone_missing_method(key_type) == none {
			key_value = t.make_compiler_default_clone_value(key_value, info.key_type, true)
			key_is_owned = true
		}
	}
	// Queued after the pending setup of `m` and `k`, which keeps source order.
	mut stmts := []NodeId{}
	key_name := t.new_temp(map_key_temp_prefix)
	stmts << t.make_decl_assign_typed(key_name, key_value, info.key_storage_type)
	mut lookup_key_name := key_name
	if !isnil(t.tc) && t.tc.ownership_type_requires_destruction(t.tc.parse_type(info.key_type))
		&& t.tc.ownership_default_clone_missing_method(t.tc.parse_type(info.key_type)) == none {
		// The insertion may take ownership of the original key, and a later
		// operand may delete it. Keep an independent key for later lookups.
		lookup_key_name = t.new_temp('map_lookup_key')
		pending_start := t.pending_stmts.len
		lookup_key := t.make_compiler_default_clone_value(t.make_ident(key_name), info.key_type,
			true)
		stmts << t.take_pending_since(pending_start)
		stmts << t.make_decl_assign_typed(lookup_key_name, lookup_key, info.key_storage_type)
		deferred_drop := t.make_call_stmt('drop_owned', [
			t.make_ident(lookup_key_name),
		])
		defer_body := t.make_block_skip_scope_drops([deferred_drop])
		stmts << t.add_unary(defer_body, Node{ kind: .defer_stmt })
	}
	cleanup_key, existing_key_name := t.prepare_owned_map_set_key_cleanup(key_is_owned, info.key_type, map_expr, info.base_type, key_name, mut stmts)
	slot_name := t.new_temp('map_slot')
	stmts << t.make_decl_assign_typed(slot_name, t.make_map_get_check_expr(map_expr, info.base_type, key_name), flat.source_type_voidptr)
	zero_name := t.new_temp('map_zero')
	get_and_set := t.make_call_typed('map__get_and_set', [
		t.runtime_addr(map_expr, info.base_type),
		t.make_prefix(.amp, t.make_ident(key_name)),
		t.make_prefix(.amp, t.make_ident(zero_name)),
	], flat.source_type_voidptr)
	insert := [
		t.make_decl_assign_typed(zero_name, t.zero_value_for_type(info.value_type), info.value_type),
		t.make_named_assign(slot_name, get_and_set),
	]
	missing := t.make_infix(.eq, t.make_ident(slot_name), t.a.add(.nil_literal))
	stmts << t.make_map_lookup_if(missing, insert, [])
	t.append_owned_map_set_key_cleanup(key_name, cleanup_key, existing_key_name, mut stmts)
	value_type_id := t.normalize_type_alias(info.value_type)
	t.pending_stmts << stmts
	// Do not retain either a pointer into the outer map or a copy of an inner map
	// that a later operand can replace and destroy.
	found := t.make_map_get_check_expr(map_expr, info.base_type, lookup_key_name)
	mut reinsert_key_name := lookup_key_name
	mut missing_stmts := []NodeId{}
	mut cleanup_reinsert_key := false
	mut reinsert_key_existed_name := ''
	if lookup_key_name != key_name && t.trimmed_alias_type(info.key_type) != flat.source_type_string {
		// Keep the lookup key independent if a later operand removed the original
		// entry. The insertion callback may clone the reinsertion key again.
		reinsert_key_name = t.new_temp('map_insert_key')
		pending_start := t.pending_stmts.len
		reinsert_key := t.make_compiler_default_clone_value(t.make_ident(lookup_key_name),
			info.key_type, true)
		missing_stmts << t.take_pending_since(pending_start)
		missing_stmts << t.make_decl_assign_typed(reinsert_key_name, reinsert_key,
			info.key_storage_type)
		cleanup_reinsert_key, reinsert_key_existed_name = t.prepare_owned_map_set_key_cleanup(true,
			info.key_type, map_expr, info.base_type, reinsert_key_name, mut missing_stmts)
	}
	new_zero_name := t.new_temp('map_zero')
	reinsert := t.make_call_typed('map__get_and_set', [
		t.runtime_addr(map_expr, info.base_type),
		t.make_prefix(.amp, t.make_ident(reinsert_key_name)),
		t.make_prefix(.amp, t.make_ident(new_zero_name)),
	], flat.source_type_voidptr)
	missing_stmts << t.make_decl_assign_typed(new_zero_name, t.zero_value_for_type(info.value_type),
		info.value_type)
	missing_stmts << t.make_expr_stmt(reinsert)
	t.append_owned_map_set_key_cleanup(reinsert_key_name, cleanup_reinsert_key, reinsert_key_existed_name,
		mut missing_stmts)
	current_slot := t.make_map_lookup_if(t.make_map_exists_expr(map_expr, info.base_type, lookup_key_name),
		[t.make_expr_stmt(found)], missing_stmts)
	t.annotate(current_slot, flat.source_type_voidptr)
	inner := t.make_deref(t.make_cast(pointer_to(value_type_id), current_slot, pointer_to(value_type_id)), value_type_id)
	return inner
}

// const_expr_for_ident supports const expr for ident handling for Transformer.
fn (t &Transformer) const_expr_for_ident(id NodeId) ?NodeId {
	if id < 0 || isnil(t.tc) { return none }
	node := t.node_value(id)
	if node.kind != .ident || node.value.len == 0 || t.var_type(node.value) != 0 { return none }
	return t.const_expr_for_ident_node(node)
}

// const_expr_for_ident_node returns the initializer of the constant that an identifier names
// in the module that it was written in, whatever locals are in scope.
fn (t &Transformer) const_expr_for_ident_node(node &Node) ?NodeId {
	mut file := t.cur_file
	mut module_name := t.cur_module
	if source_file := t.tc.source_file_at(node.pos) {
		file = source_file
		module_name = t.tc.module_of_file(file)
	}
	if qualifies_names(module_name) {
		if expr_id := t.tc.const_exprs['${module_name}.${node.value}'] { return expr_id }
	}
	return t.const_expr_for_name_in_context(node.value, module_name, file)
}

// const_map_source_for_ident picks the container a `const` map identifier should
// lower to. Constants are emitted once into a module-scope C global, so an
// ordinary reference to the identifier reuses that map; substituting the
// initializer instead would rebuild the whole literal (a `new_map` plus one
// `map__set`, hash and key clone per entry) at every lookup. Inside a constant's
// own initializer the global is not assigned yet, so the initializer expression
// is still the only valid source there.
fn (t &Transformer) const_map_source_for_ident(id NodeId) NodeId {
	if t.in_const_init {
		return t.const_expr_for_ident(id) or { id }
	}
	return id
}

// lower_map_membership_expr builds lower map membership expr data for transform.
fn (mut t Transformer) lower_map_membership_expr(map_id NodeId, key_id NodeId, map_type_id u32) ?NodeId {
	clean_type := t.clean_map_type(map_type_id)
	clean_type_shape_2 := source_type_shape(clean_type)
	mut key_type := u32(0)
	if clean_type_shape_2.has(.map_type) {
		key_type = t.map_key_type(clean_type)
	}
	if key_type == 0 {
		key_type = t.node_type(key_id)
	}
	if key_type == 0 {
		key := t.node_value(key_id)
		if key.kind == .selector {
			key_type = t.selector_field_type(key)
		}
	}
	if key_type == 0 { return none }
	map_source_id := t.const_map_source_for_ident(map_id)
	// Spill the typed key before materializing the container so a side-effecting key
	// evaluates before a value-branch map's hoisted propagation prelude, preserving
	// source order, e.g. `tr.key() in (match node { First { tr.map_first(node)! } ... })`.
	key_name := t.new_temp(map_key_temp_prefix)
	t.pending_stmts << t.make_decl_assign_typed(key_name, t.transform_expr_for_type(key_id, key_type), t.map_key_storage_type(key_type))
	// Route a value `match`/`if` map container through value lowering so a propagating
	// arm tail is materialized as a value (no-op for the common non-branch containers).
	map_expr := if t.is_value_match_or_if_operand(map_source_id) {
		t.transform_value_operand(map_source_id)
	} else {
		t.stable_expr_for_reuse(map_source_id)
	}
	exists := t.make_map_exists_expr(map_expr, map_type_id, key_name)
	cleanup_key := !isnil(t.tc) && t.map_key_expr_creates_owned_value(key_id, key_type)
		&& t.tc.ownership_type_requires_destruction(t.tc.parse_type(key_type))
	if cleanup_key {
		result_name := t.new_temp('map_exists')
		t.pending_stmts << t.make_decl_assign_typed(result_name, exists, flat.source_type_bool)
		t.pending_stmts << t.make_call_stmt('drop_owned', [
			t.make_ident(key_name),
		])
		return t.make_ident(result_name)
	}
	return exists
}

// try_lower_map_index_expr supports try lower map index expr handling for Transformer.
fn (mut t Transformer) try_lower_map_index_expr(id NodeId, node Node) ?NodeId {
	if node.kind != .index || node.children_count < 2 || node.value == 'range' { return none }
	base_id, key_id := t.operands(node)
	base_type := t.node_type(base_id)
	base_type_shape_3 := source_type_shape(base_type)
	map_type_id := t.clean_map_type(base_type)
	map_type_shape_3 := source_type_shape(map_type_id)
	if !map_type_shape_3.has(.map_type) { return none }
	key_type_source_id_9, value_type := t.map_type_parts(map_type_id)

	if key_type_source_id_9 == 0 || value_type == 0 { return none }
	map_id := t.const_map_source_for_ident(base_id)
	source_is_owned_temporary := !isnil(t.tc)
		&& t.tc.ownership_type_requires_destruction(t.tc.parse_type(map_type_id))
		&& !base_type_shape_3.has(.pointer) && t.expr_is_owned_temporary(map_id)
	// Route a value `match`/`if` map-index base through value lowering (e.g.
	// `(match n { First { make_map_first(n)! } ... })['key']`); otherwise the propagating
	// arm tail is lowered in a value-less statement context and emits an empty expression.
	// `transform_value_operand` materializes it into a value temp (stable for the repeated
	// use below); non-branch bases keep `stable_expr_for_reuse`. The base is evaluated before
	// the key: if the key hoists a value branch whose prelude can reassign a syntactically
	// stable base (`items[match node { First { replace(mut items)! } ... }]`), snapshot the
	// base's source-order value so the lookup uses the map evaluated before that prelude.
	map_expr := if t.is_value_match_or_if_operand(map_id) {
		t.transform_value_operand(map_id)
	} else if int(id) == t.map_entry_lvalue_node && t.map_index_yields_map(map_id) {
		// `m[k1][k2].field++` writes through the inner map, so a missing `k1` inserts it.
		t.stable_map_lvalue_for_reuse(map_id)
	} else if t.operand_hoists_value_branch(key_id)
		&& t.operand_needs_ordering_snapshot(map_id) {
		t.snapshot_expr_for_reuse(map_id)
	} else {
		t.stable_expr_for_reuse(map_id)
	}
	key_name := t.new_temp(map_key_temp_prefix)
	t.pending_stmts << t.make_decl_assign_typed(key_name, t.transform_expr_for_type(key_id, key_type_source_id_9), t.map_key_storage_type(key_type_source_id_9))
	cleanup_key := !isnil(t.tc) && t.map_key_expr_creates_owned_value(key_id, key_type_source_id_9)
		&& t.tc.ownership_type_requires_destruction(t.tc.parse_type(key_type_source_id_9))
	address_taken := int(id) == t.map_address_node
	if !isnil(t.tc) && (source_is_owned_temporary || t.tc.ownership_index_read_moves_value(id))
		&& t.tc.ownership_type_requires_destruction(t.tc.parse_type(value_type)) {
		result := t.lower_owned_map_index_move(map_id, map_expr, base_type, key_name, value_type,
			address_taken)
		if cleanup_key {
			t.pending_stmts << t.make_call_stmt('drop_owned', [
				t.make_ident(key_name),
			])
		}
		return result
	}
	if address_taken && !source_is_owned_temporary {
		entry := t.make_map_entry_address(map_expr, base_type, key_name, value_type, cleanup_key)
		if cleanup_key {
			t.pending_stmts << t.make_call_stmt('drop_owned', [
				t.make_ident(key_name),
			])
		}
		return entry
	}
	// The operand of `m[k].field++` writes to the entry, so a missing key inserts it.
	value := t.make_map_lookup(map_expr, base_type, key_name, value_type,
		int(id) == t.map_entry_lvalue_node, if int(id) == t.map_fallback_index {
			int(id)
		} else {
			0
		}, mut t.pending_stmts)
	if cleanup_key && !source_is_owned_temporary && t.map_lookup_hit(value) != none {
		// The entry and the default do not refer to the key, so they need no copy to outlive it.
		t.pending_stmts << t.make_call_stmt('drop_owned', [t.make_ident(key_name)])
		return value
	}
	if cleanup_key || source_is_owned_temporary {
		result_name := t.new_temp('map_index_value')
		if address_taken {
			// The temporary map is destroyed below, so the address is that of a copy.
			t.fn_entry_decls << t.make_staging_value_decl(result_name, value_type)
			t.pending_stmts << t.make_named_assign(result_name, value)
		} else {
			t.pending_stmts << t.make_decl_assign_typed(result_name, value, value_type)
		}
		if cleanup_key {
			t.pending_stmts << t.make_call_stmt('drop_owned', [
				t.make_ident(key_name),
			])
		}
		if source_is_owned_temporary {
			t.pending_stmts << t.make_call_stmt('drop_owned', [
				map_expr,
			])
		}
		result := t.make_ident_typed(result_name, value_type)
		return result
	}
	return value
}

// make_map_entry_address lowers the `m[k]` of an address such as `&m[k]`. A present key
// yields the stored entry. A missing key yields a default value that is set again by each
// lookup and is not inserted. `unsafe { &m[k] }` is a block of its own in C, so the default
// is declared at the start of the function: the address stays valid until it returns.
fn (mut t Transformer) make_map_entry_address(map_expr NodeId, base_type_id u32, key_name string, value_type_id u32, cleanup_key bool) NodeId {
	default_name := t.new_temp('map_default')
	t.fn_entry_decls << t.make_staging_value_decl(default_name, value_type_id)
	zero_value := t.zero_value_for_type(value_type_id)
	// An owned key is dropped in the pending statements. Resolve the pointer
	// before that drop, as for a regular lookup with an owned key.
	if !cleanup_key && !is_map_type(t.clean_map_type(value_type_id))
		&& (t.a.nodes[zero_value].kind !in [.struct_init, .block] || t.is_interface_type(value_type_id)) {
		// For the value types that `make_map_lookup` reads with `map__get`, the lookup stays in
		// the expression, so it runs after the operands to its left, as a plain `m[k]` does.
		// Only the reset of the default comes first; nothing else can reach that value.
		t.pending_stmts << t.make_named_assign(default_name, zero_value)
		return t.make_map_get_expr(map_expr, base_type_id, key_name, default_name, value_type_id)
	}
	ptr_name := t.new_temp('map_value_ptr')
	t.pending_stmts << t.make_decl_assign_typed(ptr_name, t.make_map_get_check_expr(map_expr,
		base_type_id, key_name), flat.source_type_voidptr)
	missing := t.make_infix(.eq, t.make_ident(ptr_name), t.a.add(.nil_literal))
	use_default := t.make_block([
		t.make_named_assign(default_name, zero_value),
		t.make_named_assign(ptr_name, t.make_prefix(.amp, t.make_ident(default_name))),
	])
	t.pending_stmts << t.make_if_with_skip_ownership_drops(missing, use_default, t.make_empty())
	pointer_type := pointer_to(value_type_id)
	return t.make_deref(t.make_cast(pointer_type, t.make_ident(ptr_name), pointer_type), value_type_id)
}

// lower_owned_map_index_move materializes an indexed value that ownership analysis
// consumed, then clears the stored value so the map destructor cannot destroy it again.
// With `address_taken`, the value is kept until the function returns.
fn (mut t Transformer) lower_owned_map_index_move(source_id NodeId, map_expr NodeId, map_type_id u32, key_name string, value_type_id u32, address_taken bool) NodeId {
	map_type_shape_4 := source_type_shape(map_type_id)
	ptr_name := t.new_temp('owned_index_map_ptr')
	result_name := t.new_temp('owned_index_map_value')
	ptr := t.make_map_get_check_expr(map_expr, map_type_id, key_name)
	t.pending_stmts << t.make_decl_assign_typed(ptr_name, ptr, flat.source_type_voidptr)
	// A successful move replaces the result directly. Constructing its default
	// first would lose any allocations made by nested map fields.
	result_decl := t.make_staging_value_decl(result_name, value_type_id)
	if address_taken {
		t.fn_entry_decls << result_decl
	} else {
		t.pending_stmts << result_decl
	}
	clean_value_type := if t.is_fixed_array_type(value_type_id) {
		fixed_array_canonical_type(value_type_id)
	} else {
		value_type_id
	}
	stored_read := t.make_prefix(.mul, t.make_cast(pointer_to(clean_value_type), t.make_ident(ptr_name), pointer_to(clean_value_type)))
	body := [t.make_named_assign(result_name, stored_read),
		t.make_clear_map_ptr_value(ptr_name, value_type_id)]
	cond := t.make_infix(.ne, t.make_ident(ptr_name), t.a.add(.nil_literal))
	body_block := t.make_block(body)
	missing_block := t.make_block([
		t.make_assign(t.make_ident(result_name), t.zero_value_for_type(value_type_id)),
	])
	start := t.a.children.len
	t.a.children << cond
	t.a.children << body_block
	t.a.children << missing_block
	t.pending_stmts << t.a.add_node(Node{
		kind:           .if_expr
		children_start: start
		children_count: 3
		flags:          flat.node_flag_skip_ownership_drops
	})
	if !map_type_shape_4.has(.pointer) && t.expr_is_owned_temporary(source_id) {
		t.pending_stmts << t.make_call_stmt('drop_owned', [map_expr])
	}
	result := t.make_ident_typed(result_name, value_type_id)
	return result
}

// is_map_index_or_expr reports whether is map index or expr applies in transform.
fn (mut t Transformer) is_map_index_or_expr(node Node) bool {
	if node.kind != .or_expr || node.children_count < 2 { return false }
	expr := t.first_child_node(node)
	if expr.kind != .index || expr.children_count < 2 || expr.value == 'range' { return false }
	base_type := t.first_child_type(expr)

	return is_map_type(t.clean_map_type(base_type))
}

// transform_map_index_or_expr transforms transform map index or expr data for transform.
fn (mut t Transformer) transform_map_index_or_expr(id NodeId, node Node) NodeId {
	if node.children_count < 2 { return id }
	expr_id, body_id := t.operands(node)
	info := t.map_index_info(expr_id) or { return id }
	map_expr := t.stable_expr_for_reuse(info.base_id)
	key_name := t.new_temp(map_key_temp_prefix)
	ptr_name := t.new_temp(map_ptr_temp_prefix)
	val_name := t.new_temp(map_val_temp_prefix)
	outer_pending := t.take_pending()
	key_expr := t.transform_expr_for_type(info.key_id, info.key_type)
	mut prelude := []NodeId{}
	t.drain_pending(mut prelude)
	mut result_type := info.value_type
	mut wrap_found_value := false
	source_is_optional := t.map_value_type_is_optional(info.value_type)
	mut source_value_type := info.value_type
	if source_is_optional {
		source_value_type = t.map_optional_value_base_type(info.value_type)
		result_type = source_value_type
	}
	if source_is_optional && t.or_body_is_none(body_id) {
		result_type = info.value_type
		wrap_found_value = true
	}
	if t.map_value_type_is_optional(node.typ) {
		optional_target_id := t.map_optional_target_type(node.typ)
		body_type := t.stmt_value_type(body_id)

		body_keeps_optional := t.or_body_is_none(body_id) || t.map_value_type_is_optional(body_type)
		if (!source_is_optional || body_keeps_optional)
			&& t.normalize_type_alias(t.map_optional_value_base_type(optional_target_id)) == t.normalize_type_alias(source_value_type) {
			result_type = optional_target_id
			wrap_found_value = true
		}
	}
	prelude << t.make_decl_assign_typed(key_name, key_expr, info.key_storage_type)
	prelude << t.make_decl_assign_typed(ptr_name, t.make_map_get_check_expr(map_expr, info.base_type, key_name), flat.source_type_voidptr)
	t.append_owned_map_lookup_key_drop(info, key_name, mut prelude)
	prelude << t.make_staging_value_decl(val_name, result_type)
	move_found_value := !isnil(t.tc) && t.tc.ownership_index_read_moves_value(expr_id)
		&& t.tc.ownership_type_requires_destruction(t.tc.parse_type(info.value_type))

	found_cond := t.make_infix(.ne, t.make_ident(ptr_name), t.a.add(.nil_literal))
	failure := if node.value == '!'
		|| has_shape(t.normalize_type_alias(info.value_type), .result_type) {
		t.make_call_typed('error', [t.make_string_literal('map key does not exist')], source_type_id('IError'))
	} else {
		flat.empty_node
	}
	else_block := t.make_or_else_block(node.value, t.lower_map_or_body_to_stmts(body_id, val_name,
		result_type, node.value, failure))
	ptr_value := t.make_prefix(.mul, t.make_cast(pointer_to(info.value_type), t.make_ident(ptr_name), pointer_to(info.value_type)))
	then_block := if source_is_optional {
		opt_name := t.new_temp('map_opt')
		opt_decl := t.make_decl_assign_typed(opt_name, ptr_value, info.value_type)
		mut ok_stmts := []NodeId{}
		opt_value := t.make_named_selector(opt_name, 'value', source_value_type)
		acquired_value := if !move_found_value {
			t.clone_borrowed_projection(expr_id, opt_value, source_value_type)
		} else {
			opt_value
		}
		t.drain_pending(mut ok_stmts)
		found_value := if wrap_found_value {
			t.make_optional_some(acquired_value, result_type)
		} else {
			acquired_value
		}
		ok_stmts << t.make_named_assign(val_name, found_value)
		if move_found_value {
			ok_stmts << t.make_clear_map_ptr_value(ptr_name, info.value_type)
		}
		ok_cond := t.make_named_selector(opt_name, 'ok', flat.source_type_bool)
		opt_err_expr := t.result_error_expr(t.make_ident(opt_name))
		mut opt_else_stmts := []NodeId{}
		if move_found_value && node.value in ['?', '!'] {
			// Propagation transfers the failed wrapper's error through `opt_name`, so the map
			// slot must relinquish it before the return/panic branch consumes that copy.
			opt_else_stmts << t.make_clear_map_ptr_value(ptr_name, info.value_type)
		}
		opt_else_stmts << t.lower_map_or_body_to_stmts(body_id, val_name, result_type, node.value, opt_err_expr)
		opt_else_block := t.make_block_shared_scope_drops(t.make_or_else_block(node.value, opt_else_stmts))
		// Only the `or` body has a checker scope; the found branches don't take drop slots.
		t.make_block_skip_scope_drops([opt_decl, t.make_if(ok_cond, t.make_block_skip_scope_drops(ok_stmts),
			opt_else_block)])
	} else {
		mut found_stmts := []NodeId{}
		acquired_value := if !move_found_value {
			t.clone_borrowed_projection(expr_id, ptr_value, info.value_type)
		} else {
			ptr_value
		}
		t.drain_pending(mut found_stmts)
		found_value := if wrap_found_value {
			t.make_optional_some(acquired_value, result_type)
		} else {
			acquired_value
		}
		found_stmts << t.make_named_assign(val_name, found_value)
		if move_found_value {
			found_stmts << t.make_clear_map_ptr_value(ptr_name, info.value_type)
		}
		// Only the `or` body has a checker scope; the found branch doesn't take a drop slot.
		t.make_block_skip_scope_drops(found_stmts)
	}
	t.pending_stmts = outer_pending
	t.pending_stmts << prelude
	t.pending_stmts << t.make_if(found_cond, then_block, else_block)
	return t.make_ident(val_name)
}

fn (mut t Transformer) make_clear_map_ptr_value(ptr_name string, value_type_id u32) NodeId {
	clean_value_type := if t.is_fixed_array_type(value_type_id) {
		fixed_array_canonical_type(value_type_id)
	} else {
		value_type_id
	}
	stored := t.make_prefix(.mul, t.make_cast(pointer_to(clean_value_type), t.make_ident(ptr_name), pointer_to(clean_value_type)))
	return t.make_assign(stored, t.zero_value_for_type(value_type_id))
}

// is_map_entry_address reports `&m[k]`, `&m[k].field` and similar addresses.
fn (t &Transformer) is_map_entry_address(id NodeId) bool {
	mut node := t.a.node(t.unwrap_parens(id))
	if node.kind != .prefix || node.op != .amp || node.children_count != 1 { return false }
	for {
		value_id := t.unwrap_parens(t.first_child(node))
		node = t.a.node(value_id)
		if node.kind !in [.index, .selector] || node.children_count == 0 { return false }
		if node.kind == .index && is_map_type(t.trimmed_alias_type(t.node_type(t.first_child(node)))) {
			return true
		}
	}
	return false
}

// unsafe_block_value returns the expression of an `unsafe` block that has only one
// expression, such as `unsafe { nil }`.
fn (mut t Transformer) unsafe_block_value(node Node) ?NodeId {
	if node.kind != .block || node.value != 'unsafe' || node.children_count != 1 {
		return none
	}
	stmt := t.child_value(node, 0)
	if stmt.kind != .expr_stmt || stmt.children_count == 0 {
		return none
	}
	value_id := t.first_child(stmt)
	if t.node_type(value_id) == flat.source_type_void {
		return none
	}
	return value_id
}

// transform_map_or_value lowers the value of the `or` block of a map index. The value gets
// the copy that ownership analysis recorded for it, as the branch of an `if` expression does.
// The fallback of `&m[k] or { ptr }` is a pointer, which is never copied.
fn (mut t Transformer) transform_map_or_value(id NodeId, target_type_id u32) NodeId {
	if target_type_id == 0 || is_pointer_type(target_type_id) {
		return t.transform_expr(id)
	}
	return t.transform_if_branch_value(id, target_type_id)
}

// lower_map_or_body_to_stmts converts lower map or body to stmts data for transform.
fn (mut t Transformer) lower_map_or_body_to_stmts(body_id NodeId, target_name string, target_type_id u32, mode string, err_expr NodeId) []NodeId {
	if mode == '!' || mode == '?' {
		if t.is_optional_type_name(t.cur_fn_ret_type) {
			return t.propagation_return_stmts(t.make_none_return_stmt_with_err_expr(err_expr))
		}
		return t.make_propagation_panic_stmts(mode, err_expr, body_id)
	}
	if body_id < 0 {
		return []NodeId{}
	}
	body := t.node_value(body_id)
	if body.kind != .block {
		if body.kind == .call && t.is_error_call(body) && t.is_optional_type_name(t.cur_fn_ret_type) {
			return [t.make_return(body_id, t.cur_fn_ret_type)]
		}
		if body.kind == .none_expr && t.map_value_type_is_optional(target_type_id) {
			return [
				t.make_assign(t.make_ident(target_name), t.make_optional_none(target_type_id)),
			]
		}
		if body.kind == .none_expr && !t.is_optional_type_name(target_type_id)
			&& t.is_optional_type_name(t.cur_fn_ret_type) {
			return [t.make_none_return_stmt()]
		}
		value := t.transform_map_or_value(body_id, target_type_id)
		mut result := []NodeId{}
		t.drain_pending(mut result)
		result << t.make_assign(t.make_ident(target_name), value)
		return result
	}
	mut result := []NodeId{}
	if body.children_count == 0 { return result }
	err_scope := t.enter_implicit_err_scope(err_expr >= 0)
	t.append_implicit_err_decl(mut result, err_expr)
	for i in 0 .. body.children_count {
		child_id := t.child(body, i)
		child := t.node_value(child_id)
		is_last := i == body.children_count - 1
		if is_last && child.kind == .if_expr && t.node_type(child_id) != flat.source_type_void {
			// A trailing `if` is the `or` block's value, and it reaches here unwrapped by
			// an expr_stmt. Lowering it as a plain statement would emit each branch's value
			// as a bare expression and drop it, leaving the target at its zero value.
			for stmt_id in t.build_if_value_chain(child_id, target_name, target_type_id) {
				result << stmt_id
			}
			continue
		}
		// The value of `unsafe { nil }` is its expression. A statement block for it
		// would not assign the target, and it would take the drops of a source scope.
		if is_last && target_name != '' {
			if value_id := t.unsafe_block_value(child) {
				value := t.transform_map_or_value(value_id, target_type_id)
				t.drain_pending(mut result)
				result << t.make_named_assign(target_name, value)
				continue
			}
		}
		if is_last && child.kind == .expr_stmt && child.children_count > 0 {
			mut inner_id := t.first_child(child)
			mut inner := t.node_value(inner_id)
			if unsafe_value_id := t.unsafe_block_value(inner) {
				inner_id = unsafe_value_id
				inner = t.node_value(inner_id)
			}
			if inner.kind == .none_expr && t.map_value_type_is_optional(target_type_id) {
				result << t.make_assign(t.make_ident(target_name), t.make_optional_none(target_type_id))
				continue
			}
			if inner.kind == .none_expr && !t.is_optional_type_name(target_type_id)
				&& t.is_optional_type_name(t.cur_fn_ret_type) {
				result << t.make_none_return_stmt()
				continue
			}
			if inner.kind == .call && t.is_error_call(inner)
				&& t.is_optional_type_name(t.cur_fn_ret_type) {
				result << t.make_return(inner_id, t.cur_fn_ret_type)
				continue
			}
			if t.node_type(inner_id) == flat.source_type_void {
				expanded := t.transform_stmt(child_id)
				t.drain_pending(mut result)
				result << expanded
			} else {
				value := t.transform_map_or_value(inner_id, target_type_id)
				t.drain_pending(mut result)
				result << t.make_named_assign(target_name, value)
			}
		} else {
			expanded := t.transform_stmt(child_id)
			t.drain_pending(mut result)
			result << expanded
		}
	}
	t.leave_implicit_err_scope(err_scope)
	return result
}

fn (t &Transformer) map_value_type_is_optional(typ_id u32) bool {
	clean := t.trimmed_alias_type(typ_id)
	return t.is_optional_type_name(clean) || clean == transform_identity_option_payload
}

fn (t &Transformer) map_optional_target_type(typ_id u32) u32 {
	clean := t.trimmed_alias_type(typ_id)
	if t.is_optional_type_name(clean) { return t.qualify_optional_type(clean) }
	return typ_id
}

fn (t &Transformer) map_optional_value_base_type(typ_id u32) u32 {
	clean := t.trimmed_alias_type(typ_id)
	if t.is_optional_type_name(clean) {
		return t.qualified_optional_base(clean)
	}
	return typ_id
}

// Evaluate the key once. A borrowed, destructible key must be cloned before insertion.
// The caller handles cleanup when the map already contains the key.
fn (mut t Transformer) declare_map_key(info MapIndexInfo, key_name string, mut result []NodeId) ?bool {
	mut key_value := t.transform_expr_for_type(info.key_id, info.key_type)
	mut key_is_owned := t.map_key_expr_creates_owned_value(info.key_id, info.key_type)
	if !key_is_owned && !isnil(t.tc)
		&& t.trimmed_alias_type(info.key_type) != flat.source_type_string {
		key_type := t.tc.parse_type(info.key_type)
		if t.tc.ownership_type_requires_destruction(key_type) {
			if _ := t.tc.ownership_default_clone_missing_method(key_type) {
				return none
			}
			key_value = t.make_compiler_default_clone_value(key_value, info.key_type, true)
			key_is_owned = true
		}
	}
	t.drain_pending(mut result)
	result << t.make_decl_assign_typed(key_name, key_value, info.key_storage_type)
	return key_is_owned
}

// try_lower_map_index_assign supports try lower map index assign handling for Transformer.
fn (mut t Transformer) try_lower_map_index_assign(id NodeId, node Node) ?[]NodeId {
	if node.kind !in [.assign, .index_assign] || node.children_count < 2 { return none }
	info := t.map_index_info(t.first_child(node)) or { return none }
	map_expr := t.stable_map_lvalue_for_reuse(info.base_id)
	key_name := t.new_temp(map_key_temp_prefix)
	mut result := []NodeId{}
	t.drain_pending(mut result)
	key_is_owned := t.declare_map_key(info, key_name, mut result) or { return []NodeId{} }
	rhs_id := t.child(node, 1)
	if node.op == .assign {
		value_name := t.new_temp(map_val_temp_prefix)
		mut value := if is_pointer_type(info.value_type) && t.is_sum_type_name(raw_base(info.value_type)) {
			t.transform_expr_for_type(rhs_id, info.value_type)
		} else if t.sum_types.contains(info.value_type)
			|| t.resolve_sum_name(info.value_type) in t.sum_types.ids {
			t.wrap_sum_value(rhs_id, info.value_type)
		} else {
			t.transform_expr_for_type(rhs_id, info.value_type)
		}
		mut assignment_is_valid := true
		value, assignment_is_valid = t.clone_map_assignment_rhs_if_needed(value, rhs_id, t.first_child(node), info.value_type)
		t.drain_pending(mut result)
		if !assignment_is_valid {
			return []NodeId{}
		}
		result << t.make_decl_assign_typed(value_name, value, info.value_type)
		cleanup_key, existing_key_name := t.prepare_owned_map_set_key_cleanup(key_is_owned, info.key_type, map_expr, info.base_type, key_name, mut result)
		// A map-derived or possibly aliasing replacement was cloned above. The old slot can now
		// be destroyed normally; only a true move/reinitialization suppresses this drop.
		if isnil(t.tc) || !t.tc.ownership_assignment_reinitializes_moved_value(id) {
			t.append_map_value_drop_before_set(map_expr, info.base_type, key_name, info.value_type, mut result)
		}
		result << t.make_map_set_stmt(map_expr, info.base_type, key_name, value_name)
		if int(id) in t.local_closure_field_cleanups {
			result << t.make_local_closure_cleanup_defer(value_name)
		}
		t.append_owned_map_set_key_cleanup(key_name, cleanup_key, existing_key_name, mut result)
		return result
	}
	if node.op == .left_shift_assign && is_array_type(info.value_type) {
		cleanup_key, existing_key_name := t.prepare_owned_map_set_key_cleanup(key_is_owned, info.key_type, map_expr, info.base_type, key_name, mut result)
		if !t.lower_map_index_append_with_info(info, map_expr, key_name, rhs_id, NodeId(-1),
			existing_key_name, mut result) {
			return []NodeId{}
		}
		t.append_owned_map_set_key_cleanup(key_name, cleanup_key, existing_key_name, mut result)
		return result
	}
	op := map_compound_to_infix_op(node.op) or { return none }
	cleanup_key, existing_key_name := t.prepare_owned_map_set_key_cleanup(key_is_owned, info.key_type, map_expr, info.base_type, key_name, mut result)
	t.lower_map_index_compound_with_info(info, map_expr, key_name, op, rhs_id, existing_key_name, mut result)
	t.append_owned_map_set_key_cleanup(key_name, cleanup_key, existing_key_name, mut result)
	return result
}

// prepare_owned_map_set_key_cleanup records whether map__set receives an independently
// owned key. Keys copied into a new slot keep their incoming owner, while string keys and
// fixed arrays of strings are cloned by the runtime and leave an owner to destroy.
fn (mut t Transformer) prepare_owned_map_set_key_cleanup(key_is_owned bool, key_type_name_id u32, map_expr NodeId, map_type_id u32, key_name string, mut result []NodeId) (bool, string) {
	if isnil(t.tc) || !key_is_owned { return false, '' }
	if !t.tc.ownership_type_requires_destruction(t.tc.parse_type(key_type_name_id)) {
		return false, ''
	}
	mut clean_key_type := t.trimmed_alias_type(key_type_name_id)
	for t.is_fixed_array_type(clean_key_type) {
		clean_key_type = t.trimmed_type_id(t.normalize_type_alias(fixed_array_elem_type(t.resolved_fixed_array_canonical_type(clean_key_type))))
	}
	if clean_key_type == flat.source_type_string { return true, '' }
	existing_name := t.new_temp('map_key_existed')
	result << t.make_decl_assign_typed(existing_name, t.make_map_exists_expr(map_expr, map_type_id, key_name), flat.source_type_bool)
	return true, existing_name
}

fn (mut t Transformer) append_owned_map_set_key_cleanup(key_name string, cleanup bool, existing_name string, mut result []NodeId) {
	if !cleanup { return }
	drop_stmt := t.make_call_stmt('drop_owned', [
		t.make_ident(key_name),
	])
	if existing_name == '' {
		result << drop_stmt
		return
	}
	result << t.make_if_with_skip_ownership_drops(t.make_ident(existing_name), t.make_block_skip_scope_drops([drop_stmt]), t.make_empty())
}

// append_owned_map_lookup_key_drop destroys the key temporary of a lookup, when the key
// expression made a new value. The lookup only reads the key, and the pointer that it
// returns points into the map.
fn (mut t Transformer) append_owned_map_lookup_key_drop(info MapIndexInfo, key_name string, mut result []NodeId) {
	if isnil(t.tc) || !t.map_key_expr_creates_owned_value(info.key_id, info.key_type)
		|| !t.tc.ownership_type_requires_destruction(t.tc.parse_type(info.key_type)) {
		return
	}
	result << t.make_call_stmt('drop_owned', [t.make_ident(key_name)])
}

// map_key_expr_creates_owned_value includes ownership-bearing expressions recognized by
// the checker plus string forms lowered directly by the transformer. Concatenation and
// interpolation allocate independent string storage that map__set only borrows/clones.
fn (t &Transformer) map_key_expr_creates_owned_value(id NodeId, key_type_name_id u32) bool {
	if isnil(t.tc) { return false }
	if t.tc.ownership_expr_creates_owned_value(id) { return true }
	if t.trimmed_alias_type(key_type_name_id) != flat.source_type_string {
		return false
	}
	mut expr_id := id
	for expr_id >= 0 {
		expr := t.node_value(expr_id)
		if expr.kind in [.paren, .expr_stmt, .cast_expr] && expr.children_count > 0 {
			expr_id = t.first_child(expr)
			continue
		}
		if expr.kind == .string_interp {
			// `'${s}'` lowers to `s` itself, so the key temporary must not free it.
			return !t.string_interp_lowers_to_borrowed_string(expr)
		}
		return expr.kind == .infix && expr.op == .plus
	}
	return false
}

// string_interp_lowers_to_borrowed_string reports whether, under -autofree, the
// interpolation `node` has a single unformatted string part read from existing
// storage, which the transform lowers to that string instead of a new one.
fn (t &Transformer) string_interp_lowers_to_borrowed_string(node flat.Node) bool {
	if node.children_count != 1 || isnil(t.tc) || !t.tc.autofree_enabled() {
		return false
	}
	part := t.a.nodes[int(t.a.child(&node, 0))]
	if part.kind == .directive {
		return false
	}
	return part.kind in [.ident, .selector, .index, .prefix, .paren]
		&& t.normalize_type_alias(t.node_type(t.a.child(&node, 0))) == flat.source_type_string
}

// clone_map_assignment_rhs_if_needed makes a borrowed or map-derived replacement independent
// before the stored owner is destroyed. The checker rejects a required clone that cannot be
// made, and the false result prevents unsafe lowering of that invalid assignment.
fn (mut t Transformer) clone_map_assignment_rhs_if_needed(value NodeId, rhs_id NodeId, lhs_id NodeId, value_type_name_id u32) (NodeId, bool) {
	cloned := t.clone_borrowed_storage_projection(rhs_id, value, value_type_name_id)
	if cloned != value { return cloned, true }
	if isnil(t.tc) || (!t.tc.ownership_expr_moves_storage(rhs_id, lhs_id)
		&& !t.tc.ownership_expr_clones_borrowed_storage(rhs_id)) {
		return value, true
	}
	value_type := t.tc.parse_type(value_type_name_id)
	if !t.tc.ownership_type_requires_destruction(value_type) { return value, true }
	if _ := t.tc.ownership_default_clone_missing_method(value_type) { return value, false }
	return t.make_compiler_default_borrowed_clone_value(value, value_type_name_id, true), true
}

// append_map_value_drop_before_set destroys an existing owned map value before
// map__set overwrites its storage. The replacement has already been saved by the
// caller, so cloning from the old value remains valid.
fn (mut t Transformer) append_map_value_drop_before_set(map_expr NodeId, map_type_id u32, key_name string, value_type_name_id u32, mut result []NodeId) {
	if isnil(t.tc) || t.cur_fn_value_semantics { return }
	if !t.tc.ownership_type_requires_destruction(t.tc.parse_type(value_type_name_id)) { return }
	ptr_name := t.new_temp('map_old_value')
	ptr := t.make_map_get_check_expr(map_expr, map_type_id, key_name)
	result << t.make_decl_assign_typed(ptr_name, ptr, flat.source_type_voidptr)
	ptr_ident := t.make_ident(ptr_name)
	old_value_ptr := t.make_cast(pointer_to(value_type_name_id), ptr_ident, pointer_to(value_type_name_id))
	old_value := t.make_deref(old_value_ptr, value_type_name_id)
	drop_call := t.make_call_typed('drop_owned', [old_value], flat.source_type_void)
	found := t.make_infix(.ne, ptr_ident, t.a.add(.nil_literal))
	result << t.make_if_with_skip_ownership_drops(found, t.make_block_skip_scope_drops([t.make_expr_stmt(drop_call)]), t.make_empty())
}

// try_lower_nested_map_index_assign lowers `m[k1][k2] = value` by updating the
// inner map value and storing it back into the outer map.
fn (mut t Transformer) try_lower_nested_map_index_assign(node Node) ?[]NodeId {
	if node.kind !in [.assign, .index_assign] || node.children_count < 2
		|| (node.op != .assign && map_compound_to_infix_op(node.op) == none) {
		return none
	}
	lhs_id := t.first_child(node)
	lhs := t.node_value(lhs_id)
	if lhs.kind != .index || lhs.children_count < 2 { return none }
	outer_index_id := t.first_child(lhs)
	outer_index := t.node_value(outer_index_id)
	if outer_index.kind != .index { return none }
	outer_info := t.map_index_info(outer_index_id) or { return none }
	inner_map_type := t.clean_map_type(outer_info.value_type)
	inner_map_type_shape_2 := source_type_shape(inner_map_type)
	if !inner_map_type_shape_2.has(.map_type) { return none }
	inner_key_type_source_id_2, inner_value_type := t.map_type_parts(inner_map_type)

	if inner_key_type_source_id_2 == 0 || inner_value_type == 0 { return none }
	map_expr := t.stable_map_lvalue_for_reuse(outer_info.base_id)
	outer_key_name := t.new_temp(map_key_temp_prefix)
	mut result := []NodeId{}
	t.drain_pending(mut result)
	outer_key_is_owned := t.declare_map_key(outer_info, outer_key_name, mut result) or { return []NodeId{} }
	cleanup_outer_key, outer_key_existed_name := t.prepare_owned_map_set_key_cleanup(outer_key_is_owned, outer_info.key_type, map_expr, outer_info.base_type, outer_key_name, mut result)
	inner_name := t.load_map_index_current(outer_info, map_expr, outer_key_name, mut result)
	inner_key_name := t.new_temp(map_key_temp_prefix)
	inner_key_storage_type := t.map_key_storage_type(inner_key_type_source_id_2)

	inner_key_id := t.child(lhs, 1)
	mut inner_key_value := t.transform_expr_for_type(inner_key_id, inner_key_type_source_id_2)
	mut inner_key_is_owned := t.map_key_expr_creates_owned_value(inner_key_id, inner_key_type_source_id_2)
	if !inner_key_is_owned && !isnil(t.tc)
		&& t.trimmed_alias_type(inner_key_type_source_id_2) != flat.source_type_string {
		inner_key_parsed_type := t.tc.parse_type(inner_key_type_source_id_2)
		if t.tc.ownership_type_requires_destruction(inner_key_parsed_type)
			&& t.tc.ownership_default_clone_missing_method(inner_key_parsed_type) == none {
			inner_key_value =
				t.make_compiler_default_clone_value(inner_key_value, inner_key_type_source_id_2, true)
			inner_key_is_owned = true
		}
	}
	t.drain_pending(mut result)
	result << t.make_decl_assign_typed(inner_key_name, inner_key_value, inner_key_storage_type)
	inner_map_expr := t.make_ident(inner_name)
	cleanup_inner_key, inner_key_existed_name := t.prepare_owned_map_set_key_cleanup(inner_key_is_owned, inner_key_type_source_id_2, inner_map_expr, inner_map_type, inner_key_name, mut result)
	rhs_id := t.child(node, 1)
	if node.op == .assign {
		inner_value_name := t.new_temp(map_val_temp_prefix)
		mut inner_value := if is_pointer_type(inner_value_type)
			&& t.is_sum_type_name(raw_base(inner_value_type)) {
			t.transform_expr_for_type(rhs_id, inner_value_type)
		} else if t.sum_types.contains(inner_value_type)
			|| t.resolve_sum_name(inner_value_type) in t.sum_types.ids {
			t.wrap_sum_value(rhs_id, inner_value_type)
		} else {
			t.transform_expr_for_type(rhs_id, inner_value_type)
		}
		mut assignment_is_valid := true
		inner_value, assignment_is_valid = t.clone_map_assignment_rhs_if_needed(inner_value, rhs_id, lhs_id, inner_value_type)
		t.drain_pending(mut result)
		if !assignment_is_valid {
			return []NodeId{}
		}
		result << t.make_decl_assign_typed(inner_value_name, inner_value, inner_value_type)
		t.append_map_value_drop_before_set(inner_map_expr, inner_map_type, inner_key_name, inner_value_type, mut result)
		result << t.make_map_set_stmt(inner_map_expr, inner_map_type, inner_key_name, inner_value_name)
	} else {
		inner_info := MapIndexInfo{
			base_id:          outer_index_id
			key_id:           inner_key_id
			base_type:        inner_map_type
			key_type:         inner_key_type_source_id_2
			key_storage_type: inner_key_storage_type
			value_type:       inner_value_type
		}
		op := map_compound_to_infix_op(node.op) or { return none }
		t.lower_map_index_compound_with_info(inner_info, inner_map_expr, inner_key_name, op, rhs_id, inner_key_existed_name, mut result)
	}
	t.append_owned_map_set_key_cleanup(inner_key_name, cleanup_inner_key, inner_key_existed_name, mut result)
	result << t.make_map_set_stmt(map_expr, outer_info.base_type, outer_key_name, inner_name)
	t.append_owned_map_set_key_cleanup(outer_key_name, cleanup_outer_key, outer_key_existed_name, mut result)
	return result
}

fn (mut t Transformer) try_lower_nested_map_index_postfix_stmt(id NodeId) ?[]NodeId {
	if id < 0 { return none }
	node := t.node_value(id)
	if node.kind != .postfix || node.children_count == 0 || node.op !in [.inc, .dec] { return none }
	lhs_id := t.first_child(node)
	lhs := t.node_value(lhs_id)
	if lhs.kind != .index || lhs.children_count < 2 { return none }
	if t.first_child_node(lhs).kind != .index { return none }
	start := t.a.children.len
	t.a.children << lhs_id
	one := t.make_int_literal(1)
	t.copy_translated_map_update_pos(id, [one])
	t.a.children << one
	return t.try_lower_nested_map_index_assign(Node{
		kind:           .index_assign
		op:             if node.op == .dec { Op.minus_assign } else { Op.plus_assign }
		children_start: start
		children_count: 2
		pos:            node.pos
	})
}

fn (mut t Transformer) try_lower_nested_map_delete_call(node Node, base_id NodeId, inner_map_type_id u32) ?NodeId {
	if node.children_count < 2 { return none }
	outer_info := t.map_index_info(base_id) or { return none }
	if t.clean_map_type(outer_info.value_type) != inner_map_type_id { return none }
	inner_key_type_source_id_3, inner_value_type := t.map_type_parts(inner_map_type_id)

	if inner_key_type_source_id_3 == 0 || inner_value_type == 0 { return none }
	map_expr := t.stable_expr_for_reuse(outer_info.base_id)
	mut result := []NodeId{}
	t.drain_pending(mut result)
	outer_key_name := t.new_temp(map_key_temp_prefix)
	outer_key_is_owned := t.declare_map_key(outer_info, outer_key_name, mut result) or { return t.make_empty() }
	cleanup_outer_key, outer_key_existed_name := t.prepare_owned_map_set_key_cleanup(outer_key_is_owned, outer_info.key_type, map_expr, outer_info.base_type, outer_key_name, mut result)
	inner_name := t.load_map_index_current(outer_info, map_expr, outer_key_name, mut result)
	inner_map_expr := t.make_ident(inner_name)
	inner_key_id := t.child(node, 1)
	inner_key_name := t.new_temp(map_key_temp_prefix)
	mut inner_key_value := t.transform_expr_for_type(inner_key_id, inner_key_type_source_id_3)
	mut inner_key_is_owned := t.map_key_expr_creates_owned_value(inner_key_id, inner_key_type_source_id_3)
	if !inner_key_is_owned && !isnil(t.tc)
		&& t.trimmed_alias_type(inner_key_type_source_id_3) != flat.source_type_string {
		inner_key_parsed_type := t.tc.parse_type(inner_key_type_source_id_3)
		if t.tc.ownership_type_requires_destruction(inner_key_parsed_type) {
			if _ := t.tc.ownership_default_clone_missing_method(inner_key_parsed_type) {
				return t.make_empty()
			}
			inner_key_value =
				t.make_compiler_default_clone_value(inner_key_value, inner_key_type_source_id_3, true)
			inner_key_is_owned = true
		}
	}
	t.drain_pending(mut result)
	result << t.make_decl_assign_typed(inner_key_name, inner_key_value, t.map_key_storage_type(inner_key_type_source_id_3))
	t.pending_stmts << result
	t.mark_fn_used('map__delete')
	handled_delete := t.append_owned_map_entry_delete_with_drops(inner_map_expr, inner_map_type_id, inner_key_name, inner_key_type_source_id_3, inner_value_type)
	if !handled_delete {
		t.pending_stmts << t.make_call_stmt('map__delete', [
			t.runtime_addr(inner_map_expr, inner_map_type_id),
			t.make_prefix(.amp, t.make_ident(inner_key_name)),
		])
	}
	if inner_key_is_owned && !isnil(t.tc)
		&& t.tc.ownership_type_requires_destruction(t.tc.parse_type(inner_key_type_source_id_3)) {
		t.pending_stmts << t.make_call_stmt('drop_owned', [
			t.make_ident(inner_key_name),
		])
	}
	t.pending_stmts << t.make_map_set_stmt(map_expr, outer_info.base_type, outer_key_name, inner_name)
	mut cleanup := []NodeId{}
	t.append_owned_map_set_key_cleanup(outer_key_name, cleanup_outer_key, outer_key_existed_name, mut cleanup)
	t.pending_stmts << cleanup
	return t.make_empty()
}

fn (mut t Transformer) try_lower_map_index_fixed_array_assign(node Node) ?[]NodeId {
	if node.kind !in [.assign, .index_assign] || node.children_count < 2 || node.op != .assign {
		return none
	}
	path := t.map_fixed_array_index_path(t.first_child(node)) or { return none }
	map_expr := t.stable_map_lvalue_for_reuse(path.map_info.base_id)
	key_name := t.new_temp(map_key_temp_prefix)
	mut result := []NodeId{}
	t.drain_pending(mut result)
	mut key := t.transform_expr_for_type(path.map_info.key_id, path.map_info.key_type)
	mut key_is_owned := t.map_key_expr_creates_owned_value(path.map_info.key_id,
		path.map_info.key_type)
	if !key_is_owned && !isnil(t.tc)
		&& t.trimmed_alias_type(path.map_info.key_type) != flat.source_type_string {
		key_type := t.tc.parse_type(path.map_info.key_type)
		if t.tc.ownership_type_requires_destruction(key_type) {
			if _ := t.tc.ownership_default_clone_missing_method(key_type) {
				return []NodeId{}
			}
			key = t.make_compiler_default_clone_value(key, path.map_info.key_type, true)
			key_is_owned = true
		}
	}
	t.drain_pending(mut result)
	result << t.make_decl_assign_typed(key_name, key, path.map_info.key_storage_type)
	nested := t.map_index_yields_map(path.map_info.base_id)
	mut indices := []NodeId{}
	mut staged_rhs := flat.empty_node
	if nested {
		// The fixed-array indexes and RHS may replace the stored inner map.
		// Evaluate them once before reading the array value to update.
		for index_id in path.index_ids {
			index := t.transform_expr(index_id)
			t.drain_pending(mut result)
			index_name := t.new_temp('map_array_index')
			result << t.make_decl_assign_typed(index_name, index, flat.source_type_int)
			indices << t.make_ident(index_name)
		}
		rhs_id := t.child(node, 1)
		rhs := t.transform_expr_for_type(rhs_id, path.elem_type)
		value := t.clone_borrowed_assignment_value(rhs_id, rhs, path.elem_type)
		t.drain_pending(mut result)
		rhs_name := t.new_temp('map_array_rhs')
		result << t.make_decl_assign_typed(rhs_name, value, path.elem_type)
		staged_rhs = t.make_ident(rhs_name)
	}
	current_name := t.load_map_index_current(path.map_info, map_expr, key_name, mut result)
	mut target := t.make_ident(current_name)
	mut cur_type := path.map_info.value_type
	for i, index_id in path.index_ids {
		elem_type := fixed_array_elem_type(t.resolved_fixed_array_canonical_type(cur_type))
		if elem_type == 0 { return none }
		index := if nested { indices[i] } else { t.transform_expr(index_id) }
		target = t.make_index(target, index, elem_type)
		cur_type = elem_type
	}
	if nested {
		result << t.make_assign(target, staged_rhs)
	} else {
		rhs_id := t.child(node, 1)
		rhs := t.transform_expr_for_type(rhs_id, path.elem_type)
		result << t.make_assign(target, t.clone_borrowed_assignment_value(rhs_id, rhs,
			path.elem_type))
	}
	cleanup_key, existing_key_name := t.prepare_owned_map_set_key_cleanup(key_is_owned,
		path.map_info.key_type, map_expr, path.map_info.base_type, key_name, mut result)
	result << t.make_map_set_stmt(map_expr, path.map_info.base_type, key_name, current_name)
	t.append_owned_map_set_key_cleanup(key_name, cleanup_key, existing_key_name, mut result)
	return result
}

fn (mut t Transformer) map_fixed_array_index_path(lhs_id NodeId) ?MapFixedArrayIndexInfo {
	mut ids_rev := []NodeId{}
	mut cur_id := lhs_id
	mut info := MapIndexInfo{}
	mut found := false
	for {
		cur := t.checked_node(cur_id) or { return none }
		if cur.kind != .index || cur.children_count < 2 || cur.value == 'range' { return none }
		parent_id := t.first_child(cur)
		ids_rev << t.child(cur, 1)
		if map_info := t.map_index_info(parent_id) {
			info = map_info
			found = true
			break
		}
		cur_id = parent_id
	}
	if !found || ids_rev.len == 0 { return none }
	mut index_ids := []NodeId{cap: ids_rev.len}
	for i := ids_rev.len; i > 0; i-- {
		index_ids << ids_rev[i - 1]
	}
	mut cur_type := info.value_type
	for _ in index_ids {
		clean_id := t.resolved_fixed_array_canonical_type(cur_type)
		if !t.is_fixed_array_type(clean_id) { return none }
		cur_type = fixed_array_elem_type(clean_id)
		if cur_type == 0 { return none }
	}
	return MapFixedArrayIndexInfo{
		map_info:  info
		index_ids: index_ids
		elem_type: cur_type
	}
}

// try_lower_map_index_selector_assign lowers `m[k].field = value` by updating a
// temporary map value and writing it back to the map.
fn (mut t Transformer) try_lower_map_index_selector_assign(node Node) ?[]NodeId {
	if node.kind !in [.assign, .selector_assign, .index_assign] || node.children_count < 2
		|| node.op != .assign {
		return none
	}
	lhs_id := t.first_child(node)
	lhs := t.node_value(lhs_id)
	if !is_selector(lhs) || lhs.value.len == 0 { return none }
	base_id := t.first_child(lhs)
	info := t.map_index_info(base_id) or { return none }
	field_type := t.lvalue_type(lhs_id)

	if field_type == 0 { return none }
	// Save all keys in source order, then reacquire every map after the RHS changes
	// are complete. Missing ancestor keys are inserted only then, like `m[k].field = v`
	// inserts a missing `k`, so a failing key or RHS leaves the map unchanged.
	mut ancestors := []MapSelectorAncestor{}
	mut root_base_id := info.base_id
	for t.map_index_yields_map(root_base_id) {
		ancestor_info := t.map_index_info(t.unwrap_parens(root_base_id)) or { return none }
		ancestors.prepend(MapSelectorAncestor{
			info: ancestor_info
		})
		root_base_id = ancestor_info.base_id
	}
	mut map_expr := t.stable_map_lvalue_for_reuse(root_base_id)
	mut result := []NodeId{}
	t.drain_pending(mut result)
	for mut ancestor in ancestors {
		ancestor.key_name = t.new_temp('map_outer_key')
		outer_key := t.transform_expr_for_type(ancestor.info.key_id, ancestor.info.key_type)
		outer_key_is_owned := t.map_key_expr_creates_owned_value(ancestor.info.key_id,
			ancestor.info.key_type)
		t.drain_pending(mut result)
		result << t.make_decl_assign_typed(ancestor.key_name, outer_key,
			ancestor.info.key_storage_type)
		if outer_key_is_owned && !isnil(t.tc)
			&& t.tc.ownership_type_requires_destruction(t.tc.parse_type(ancestor.info.key_type)) {
			result << t.make_map_key_drop_defer(ancestor.key_name, '')
		}
		ancestor.lookup_key_name = ancestor.key_name
		if !isnil(t.tc)
			&& t.tc.ownership_type_requires_destruction(t.tc.parse_type(ancestor.info.key_type)) {
			if _ := t.tc.ownership_default_clone_missing_method(t.tc.parse_type(ancestor.info.key_type)) {
				return []NodeId{}
			}
			ancestor.lookup_key_name = t.new_temp('map_outer_lookup_key')
			lookup_key := t.make_compiler_default_clone_value(t.make_ident(ancestor.key_name),
				ancestor.info.key_type, true)
			t.drain_pending(mut result)
			result << t.make_decl_assign_typed(ancestor.lookup_key_name, lookup_key,
				ancestor.info.key_storage_type)
			result << t.make_map_key_drop_defer(ancestor.lookup_key_name, '')
		}
	}
	key_name := t.new_temp(map_key_temp_prefix)
	mut key_value := t.transform_expr_for_type(info.key_id, info.key_type)
	mut key_is_owned := t.map_key_expr_creates_owned_value(info.key_id, info.key_type)
	if !key_is_owned && !isnil(t.tc)
		&& t.trimmed_alias_type(info.key_type) != flat.source_type_string {
		key_type := t.tc.parse_type(info.key_type)
		if t.tc.ownership_type_requires_destruction(key_type)
			&& t.tc.ownership_default_clone_missing_method(key_type) == none {
			key_value = t.make_compiler_default_clone_value(key_value, info.key_type, true)
			key_is_owned = true
		}
	}
	t.drain_pending(mut result)
	result << t.make_decl_assign_typed(key_name, key_value, info.key_storage_type)
	mut key_drop_pending_name := ''
	if key_is_owned && !isnil(t.tc)
		&& t.tc.ownership_type_requires_destruction(t.tc.parse_type(info.key_type)) {
		key_drop_pending_name = t.new_temp('map_key_drop_pending')
		result << t.make_decl_assign_typed(key_drop_pending_name, t.make_bool_literal(true), flat.source_type_bool)
		result << t.make_map_key_drop_defer(key_name, key_drop_pending_name)
	}
	rhs_id := t.child(node, 1)
	mut rhs := t.transform_expr_for_type(rhs_id, field_type)
	mut assignment_is_valid := true
	rhs, assignment_is_valid = t.clone_map_assignment_rhs_if_needed(rhs, rhs_id, lhs_id, field_type)
	t.drain_pending(mut result)
	if !assignment_is_valid {
		return []NodeId{}
	}
	rhs_name := t.new_temp('map_field_value')
	result << t.make_decl_assign_typed(rhs_name, rhs, field_type)
	for ancestor in ancestors {
		map_expr = t.insert_map_selector_ancestor(ancestor, map_expr, mut result)
	}
	cleanup_key, existing_key_name := t.prepare_owned_map_set_key_cleanup(key_is_owned, info.key_type, map_expr, info.base_type, key_name, mut result)
	mut current_existed := flat.empty_node
	if !isnil(t.tc) && t.tc.ownership_type_requires_destruction(t.tc.parse_type(field_type)) {
		if existing_key_name.len > 0 {
			current_existed = t.make_ident(existing_key_name)
		} else {
			current_existed_name := t.new_temp('map_value_existed')
			result << t.make_decl_assign_typed(current_existed_name, t.make_map_exists_expr(map_expr, info.base_type, key_name), flat.source_type_bool)
			current_existed = t.make_ident(current_existed_name)
		}
	}
	current_name := t.load_map_index_current(info, map_expr, key_name, mut result)
	field := t.make_selector(t.make_ident(current_name), lhs.value, field_type)
	t.append_owned_lvalue_drop_before_assign_if(field, field_type, current_existed, mut result)
	result << t.make_assign_after_owned_drop(field, t.make_ident(rhs_name))
	result << t.make_map_set_stmt(map_expr, info.base_type, key_name, current_name)
	t.append_owned_map_set_key_cleanup(key_name, cleanup_key, existing_key_name, mut result)
	if key_drop_pending_name.len > 0 {
		result << t.make_assign(t.make_ident(key_drop_pending_name), t.make_bool_literal(false))
	}
	return result
}

// insert_map_selector_ancestor returns the inner map stored at an ancestor key of
// `m[k1][k2].field = v`, inserting an empty inner map when the key is missing. The result
// addresses the stored map, so the final write updates the entry instead of a copy.
fn (mut t Transformer) insert_map_selector_ancestor(ancestor MapSelectorAncestor, map_expr NodeId, mut result []NodeId) NodeId {
	info := ancestor.info
	slot_name := t.new_temp('map_slot')
	result << t.make_decl_assign_typed(slot_name, t.make_map_get_check_expr(map_expr,
		info.base_type, ancestor.lookup_key_name), flat.source_type_voidptr)
	mut insert_stmts := []NodeId{}
	mut insert_key_name := ancestor.lookup_key_name
	mut cleanup_insert_key := false
	mut insert_key_existed_name := ''
	if ancestor.lookup_key_name != ancestor.key_name
		&& t.trimmed_alias_type(info.key_type) != flat.source_type_string {
		// The lookup key is dropped by its defer. Give the map an independent key.
		insert_key_name = t.new_temp('map_insert_key')
		pending_start := t.pending_stmts.len
		insert_key := t.make_compiler_default_clone_value(t.make_ident(ancestor.lookup_key_name),
			info.key_type, true)
		insert_stmts << t.take_pending_since(pending_start)
		insert_stmts << t.make_decl_assign_typed(insert_key_name, insert_key,
			info.key_storage_type)
		cleanup_insert_key, insert_key_existed_name = t.prepare_owned_map_set_key_cleanup(true,
			info.key_type, map_expr, info.base_type, insert_key_name, mut insert_stmts)
	}
	zero_name := t.new_temp('map_zero')
	insert_stmts << t.make_decl_assign_typed(zero_name, t.zero_value_for_type(info.value_type),
		info.value_type)
	get_and_set := t.make_call_typed('map__get_and_set', [
		t.runtime_addr(map_expr, info.base_type),
		t.make_prefix(.amp, t.make_ident(insert_key_name)),
		t.make_prefix(.amp, t.make_ident(zero_name)),
	], flat.source_type_voidptr)
	insert_stmts << t.make_named_assign(slot_name, get_and_set)
	t.append_owned_map_set_key_cleanup(insert_key_name, cleanup_insert_key, insert_key_existed_name, mut
		insert_stmts)
	missing := t.make_infix(.eq, t.make_ident(slot_name), t.a.add(.nil_literal))
	result << t.make_map_lookup_if(missing, insert_stmts, [])
	value_type_id := t.normalize_type_alias(info.value_type)
	return t.make_deref(t.make_cast(pointer_to(value_type_id), t.make_ident(slot_name),
		pointer_to(value_type_id)), value_type_id)
}

fn (mut t Transformer) make_map_key_drop_defer(key_name string, guard_name string) NodeId {
	drop_stmt := t.make_call_stmt('drop_owned', [t.make_ident(key_name)])
	guarded_stmt := if guard_name.len > 0 {
		t.make_if_with_skip_ownership_drops(t.make_ident(guard_name), t.make_block_skip_scope_drops([drop_stmt]), t.make_empty())
	} else {
		drop_stmt
	}
	defer_body := t.make_block_skip_scope_drops([guarded_stmt])
	return t.add_unary(defer_body, Node{ kind: .defer_stmt })
}

// append_owned_lvalue_drop_before_assign destroys an owned value after its
// replacement has been saved and before its storage is overwritten.
fn (mut t Transformer) append_owned_lvalue_drop_before_assign(lvalue NodeId, type_name_id u32, mut result []NodeId) {
	t.append_owned_lvalue_drop_before_assign_if(lvalue, type_name_id, flat.empty_node, mut result)
}

// append_owned_lvalue_drop_before_assign_if destroys an owned value only when its
// storage existed before the assignment. Map-index field updates use this to avoid
// dropping the zero fallback loaded for an absent key.
fn (mut t Transformer) append_owned_lvalue_drop_before_assign_if(lvalue NodeId, type_name_id u32, guard NodeId, mut result []NodeId) {
	if isnil(t.tc) || t.cur_fn_value_semantics
		|| !t.tc.ownership_type_requires_destruction(t.tc.parse_type(type_name_id)) {
		return
	}
	drop_stmt := t.make_expr_stmt(t.make_call_typed('drop_owned', [lvalue], flat.source_type_void))
	if guard >= 0 {
		result << t.make_if_with_skip_ownership_drops(guard, t.make_block_skip_scope_drops([drop_stmt]), t.make_empty())
		return
	}
	result << drop_stmt
}

// map_compound_to_infix_op converts map compound to infix op data for transform.
fn map_compound_to_infix_op(op Op) ?Op {
	match op {
		.plus_assign {
			return Op.plus
		}
		.minus_assign {
			return Op.minus
		}
		.mul_assign {
			return Op.mul
		}
		.power_assign {
			return Op.power
		}
		.div_assign {
			return Op.div
		}
		.mod_assign {
			return Op.mod
		}
		.amp_assign {
			return Op.amp
		}
		.pipe_assign {
			return Op.pipe
		}
		.xor_assign {
			return Op.xor
		}
		.left_shift_assign {
			return Op.left_shift
		}
		.right_shift_assign {
			return Op.right_shift
		}
		.right_shift_unsigned_assign {
			return Op.right_shift_unsigned
		}
		else {
			return none
		}
	}
}

// load_map_index_current reads load map index current input for transform.
fn (mut t Transformer) load_map_index_current(info MapIndexInfo, map_expr NodeId, key_name string, mut result []NodeId) string {
	current_name := t.new_temp(map_val_temp_prefix)
	get_expr := t.make_map_lookup_value(map_expr, info.base_type, key_name, info.value_type, mut result)
	result << t.make_decl_assign_typed(current_name, get_expr, info.value_type)
	return current_name
}

// lower_map_index_compound_with_info builds lower map index compound with info data for transform.
fn (mut t Transformer) lower_map_index_compound_with_info(info MapIndexInfo, map_expr NodeId, key_name string, op Op, rhs_id NodeId, existing_key_name string, mut result []NodeId) {
	mut rhs := flat.empty_node
	mut staged_owned_string_name := ''
	if t.map_index_yields_map(info.base_id) {
		// A side-effecting RHS can replace the stored inner map. Evaluate it
		// before reading the value to be updated.
		rhs_type := t.node_type(rhs_id)

		if info.value_type == flat.source_type_string && op == .plus && !isnil(t.tc)
			&& t.tc.ownership_type_requires_destruction(t.tc.parse_type(rhs_type)) {
			rhs_node := t.a.nodes[int(t.unwrap_parens(rhs_id))]
			if t.map_key_expr_creates_owned_value(rhs_id, rhs_type)
				|| (rhs_node.kind == .call && t.expr_is_owned_temporary(rhs_id)) {
				staged_owned_string_name = t.new_temp('map_rhs')
			}
		}
		value := t.transform_expr(rhs_id)
		t.drain_pending(mut result)
		rhs_name := if staged_owned_string_name.len > 0 {
			staged_owned_string_name
		} else {
			t.new_temp('map_rhs')
		}
		result << t.make_decl_assign_typed(rhs_name, value, rhs_type)
		rhs = t.make_ident(rhs_name)
		if existing_key_name.len > 0 {
			result << t.make_assign(t.make_ident(existing_key_name), t.make_map_exists_expr(map_expr,
				info.base_type, key_name))
		}
	}
	current_name := t.load_map_index_current(info, map_expr, key_name, mut result)
	if rhs < 0 {
		rhs = t.transform_expr(rhs_id)
	}
	lhs := t.make_ident(current_name)
	mut new_value := flat.empty_node
	if method_name := t.map_value_operator_method(info, op) {
		new_value = t.make_call_typed(method_name, [lhs, rhs], info.value_type)
	} else if info.value_type == flat.source_type_string && op == .plus {
		new_value = t.make_call_typed('string__plus', [lhs, rhs], flat.source_type_string)
	} else {
		new_value = t.make_infix(op, lhs, rhs)
	}
	t.copy_translated_map_update_pos(rhs_id, [lhs, new_value])
	result << t.make_named_assign(current_name, new_value)
	if staged_owned_string_name.len > 0 {
		result << t.make_call_stmt('drop_owned', [
			t.make_ident(staged_owned_string_name),
		])
	}
	t.append_map_value_drop_before_set(map_expr, info.base_type, key_name, info.value_type, mut result)
	result << t.make_map_set_stmt(map_expr, info.base_type, key_name, current_name)
}

// map_value_operator_method returns the operator method that `m[k] op= v`
// calls when the map's value type, or the type it aliases, overloads `op`.
// The method is resolved the way try_lower_struct_compound_assign resolves it
// for a plain variable, so an operator declared on an alias wins over its
// parent's.
fn (mut t Transformer) map_value_operator_method(info MapIndexInfo, op Op) ?string {
	op_name := struct_operator_symbol(op) or { return none }
	for candidate in t.map_value_alias_candidates(info) {
		if candidate == 0 || is_pointer_type(candidate) { continue }
		operator_type := t.compound_assign_operator_type_candidate(candidate, op_name) or {
			continue
		}
		method_name := t.struct_operator_fn_name(operator_type, op_name) or { continue }
		t.mark_struct_operator_used_name(method_name)
		return method_name
	}
	return none
}

// map_value_alias_candidates lists the spellings of a map's value type, most
// specific first. info.value_type has its aliases normalized away
// (`map[string]Money` gives `int`), so the map's raw variable type and the type
// the checker gave the map expression come first, when they name the same type.
fn (t &Transformer) map_value_alias_candidates(info MapIndexInfo) []u32 {
	mut candidates := []u32{cap: 3}
	normalized_value_type := t.normalize_type_alias(info.value_type)
	if raw_map_type := t.raw_var_type_for_expr(info.base_id) {
		mut clean := t.trimmed_type_id(raw_map_type)
		for _ in 0 .. 8 {
			if has_shape(clean, .shared_type) {
				clean = t.unshared_type_id(clean)
			} else if is_pointer_type(clean) {
				clean = t.trimmed_type_id(t.trim_pointer_type(clean))
			} else {
				break
			}
		}
		raw_value_type := t.map_value_type(clean)
		if raw_value_type != 0 && raw_value_type != info.value_type
			&& t.normalize_type_alias(raw_value_type) == normalized_value_type {
			candidates << raw_value_type
		}
	}
	if !isnil(t.tc) {
		if base_type := t.tc.expr_type(info.base_id) {
			mut clean := base_type
			for _ in 0 .. 32 {
				if clean is types.Alias {
					clean = *clean.base_type
				} else if clean is types.Pointer {
					clean = *clean.base_type
				} else {
					break
				}
			}
			if clean is types.Map {
				checker_value_type := t.tc.type_name(clean.value_type)
				if checker_value_type != 0 && checker_value_type != info.value_type
					&& checker_value_type !in candidates
					&& t.normalize_type_alias(checker_value_type) == normalized_value_type {
					candidates << checker_value_type
				}
			}
		}
	}
	candidates << info.value_type
	return candidates
}

fn (mut t Transformer) copy_translated_map_update_pos(source NodeId, targets []NodeId) {
	pos := t.a.node(source).pos
	file := t.a.source_files[pos.id] or { return }
	if isnil(t.tc) || !t.tc.translated_files[file.name] { return }
	for target in targets {
		t.a.nodes[target].pos = pos
	}
}

// lower_map_index_postfix_with_info builds lower map index postfix with info data for transform.
fn (mut t Transformer) lower_map_index_postfix_with_info(info MapIndexInfo, map_expr NodeId, key_name string, op Op, source NodeId, mut result []NodeId) {
	current_name := t.load_map_index_current(info, map_expr, key_name, mut result)
	infix_op := if op == .dec { Op.minus } else { Op.plus }
	lhs := t.make_ident(current_name)
	one := t.make_int_literal(1)
	new_value := t.make_infix(infix_op, lhs, one)
	t.copy_translated_map_update_pos(source, [lhs, one, new_value])
	result << t.make_named_assign(current_name, new_value)
	result << t.make_map_set_stmt(map_expr, info.base_type, key_name, current_name)
}

// lower_map_index_append_with_info builds lower map index append with info data for transform.
fn (mut t Transformer) lower_map_index_append_with_info(info MapIndexInfo, map_expr NodeId, key_name string, rhs_id NodeId, source_append_id NodeId, existing_key_name string, mut result []NodeId) bool {
	return t.lower_map_index_append_with_info_and_prelude(info, map_expr, key_name, rhs_id,
		source_append_id, []NodeId{}, existing_key_name, mut result)
}

fn (mut t Transformer) lower_map_index_append_with_info_and_prelude(info MapIndexInfo, map_expr NodeId, key_name string, rhs_id NodeId, source_append_id NodeId, pre_append_stmts []NodeId, existing_key_name string, mut result []NodeId) bool {
	mut append_rhs := rhs_id
	mut staged_rhs_name := ''
	mut staged_rhs_type := u32(0)
	mut staged_rhs_is_owned := false
	if t.map_index_yields_map(info.base_id) {
		// The RHS can replace or delete the outer entry. Save its value before
		// reading the inner map, then use the current stored map for the append.
		result << pre_append_stmts
		staged_rhs_type = t.node_type(rhs_id)
		rhs_node := t.a.nodes[int(t.unwrap_parens(rhs_id))]
		staged_rhs_is_owned = rhs_node.kind == .array_literal
			|| (!isnil(t.tc)
				&& t.tc.ownership_type_requires_destruction(t.tc.parse_type(staged_rhs_type))
				&& (t.tc.ownership_expr_creates_owned_value(rhs_id)
					|| (rhs_node.kind == .call && t.expr_is_owned_temporary(rhs_id))))
		mut rhs := t.transform_expr(rhs_id)
		rhs_array_type := t.normalize_type_alias(staged_rhs_type)
		rhs_elem_type := (if is_array_type(rhs_array_type) {
			raw_base(rhs_array_type)
		} else if t.is_fixed_array_type(rhs_array_type) {
			fixed_array_elem_type(rhs_array_type)
		} else {
			u32(0)
		})
		if rhs_elem_type != 0 {
			cloned_rhs, borrowed_clone := t.clone_borrowed_array_append_many_value(rhs_id,
				rhs, staged_rhs_type, rhs_elem_type)
			rhs = cloned_rhs
			staged_rhs_is_owned = staged_rhs_is_owned || borrowed_clone
		}
		t.drain_pending(mut result)
		staged_rhs_name = t.new_temp('map_append_rhs')
		result << t.make_decl_assign_typed(staged_rhs_name, rhs, staged_rhs_type)
		append_rhs = t.make_ident(staged_rhs_name)
		if existing_key_name.len > 0 {
			result << t.make_assign(t.make_ident(existing_key_name), t.make_map_exists_expr(map_expr,
				info.base_type, key_name))
		}
	}
	current_name := t.load_map_index_current(info, map_expr, key_name, mut result)
	mut working_name := current_name
	if !isnil(t.tc) && t.tc.ownership_type_requires_destruction(t.tc.parse_type(info.value_type)) {
		if _ := t.tc.ownership_default_clone_missing_method(t.tc.parse_type(info.value_type)) {
			return false
		}
		pending_start := t.pending_stmts.len
		cloned :=
			t.make_compiler_default_clone_value(t.make_ident(current_name), info.value_type, true)
		for stmt in t.pending_stmts[pending_start..].clone() {
			result << stmt
		}
		t.pending_stmts = t.pending_stmts[..pending_start].clone()
		working_name = t.new_temp('map_append_value')
		result << t.make_decl_assign_typed(working_name, cloned, info.value_type)
	}
	if !t.map_index_yields_map(info.base_id) {
		result << pre_append_stmts
	}
	append := t.make_infix(.left_shift, t.make_ident(working_name), append_rhs)
	t.annotate_left_shift(append)
	if int(source_append_id) in t.local_closure_field_cleanups {
		t.local_closure_field_cleanups[int(append)] = true
	}
	mut staged_scalar_was_cloned := false
	if staged_rhs_is_owned && t.a.nodes[append].value != 'push_many' {
		array_type := t.clean_array_append_lhs_type(info.value_type)
		if is_array_type(array_type) {
			// A single-element append that does not clone moves the staged value
			// into the destination, which then owns its storage.
			elem_type := raw_base(array_type)
			staged_scalar_was_cloned = t.array_append_clones_borrowed_value(append_rhs, elem_type)
		}
	}
	if lowered := t.try_lower_array_append_stmt(append) {
		result << lowered
		if staged_rhs_name.len > 0 && t.a.nodes[append].value == 'push_many'
			&& t.expr_contains_local_closure_field_cleanup(rhs_id) {
			// Array lowering sees only the staged identifier. Use the source RHS to
			// register cleanup for closures copied into the destination array.
			staged_rhs := t.make_ident_typed(staged_rhs_name, staged_rhs_type)
			t.append_local_closure_initializer_cleanups_for_value(staged_rhs, rhs_id,
				t.normalize_type_alias(staged_rhs_type), mut result)
		}
		if staged_rhs_is_owned {
			staged_rhs := t.make_ident_typed(staged_rhs_name, staged_rhs_type)
			if t.a.nodes[append].value == 'push_many' {
				if is_array_type(t.normalize_type_alias(staged_rhs_type)) {
					// The append copied the element bytes; only the old array buffer remains.
					result << t.make_expr_stmt(t.make_method_call(staged_rhs, 'free', []NodeId{}))
				}
			} else if staged_scalar_was_cloned {
				// Scalar append clones the staged lvalue before inserting it.
				result << t.make_call_stmt('drop_owned', [staged_rhs])
			}
		}
	} else {
		result << t.make_expr_stmt(append)
	}
	t.append_map_value_drop_before_set(map_expr, info.base_type, key_name, info.value_type, mut result)
	result << t.make_map_set_stmt(map_expr, info.base_type, key_name, working_name)
	return true
}

// try_lower_map_index_postfix_stmt
// supports helper handling in transform.
fn (mut t Transformer) try_lower_map_index_postfix_stmt(id NodeId) ?[]NodeId {
	if id < 0 { return none }
	node := t.node_value(id)
	if node.kind != .postfix || node.children_count == 0 || node.op !in [.inc, .dec] { return none }
	info := t.map_index_info(t.first_child(node)) or { return none }
	map_expr := t.stable_map_lvalue_for_reuse(info.base_id)
	key_name := t.new_temp(map_key_temp_prefix)
	mut result := []NodeId{}
	t.drain_pending(mut result)
	key_is_owned := t.declare_map_key(info, key_name, mut result) or { return []NodeId{} }
	cleanup_key, existing_key_name := t.prepare_owned_map_set_key_cleanup(key_is_owned,
		info.key_type, map_expr, info.base_type, key_name, mut result)
	t.lower_map_index_postfix_with_info(info, map_expr, key_name, node.op, id, mut result)
	t.append_owned_map_set_key_cleanup(key_name, cleanup_key, existing_key_name, mut result)
	return result
}

// try_lower_map_index_append_stmt
// supports helper handling in transform.
fn (mut t Transformer) try_lower_map_index_append_stmt(id NodeId) ?[]NodeId {
	return t.try_lower_map_index_append_stmt_with_prelude(id, []NodeId{})
}

fn (mut t Transformer) try_lower_map_index_append_stmt_with_prelude(id NodeId, pre_append_stmts []NodeId) ?[]NodeId {
	if id < 0 { return none }
	node := t.node_value(id)
	if node.kind != .infix || node.op != .left_shift || node.children_count < 2 { return none }
	info := t.map_index_info(t.first_child(node)) or { return none }
	if !is_array_type(info.value_type) { return none }
	map_expr := t.stable_map_lvalue_for_reuse(info.base_id)
	key_name := t.new_temp(map_key_temp_prefix)
	mut result := []NodeId{}
	t.drain_pending(mut result)
	key_is_owned := t.declare_map_key(info, key_name, mut result) or { return []NodeId{} }
	cleanup_key, existing_key_name := t.prepare_owned_map_set_key_cleanup(key_is_owned, info.key_type, map_expr, info.base_type, key_name, mut result)
	if !t.lower_map_index_append_with_info_and_prelude(info, map_expr, key_name, t.child(&node,
		1), id, pre_append_stmts, existing_key_name, mut result) {
		return []NodeId{}
	}
	t.append_owned_map_set_key_cleanup(key_name, cleanup_key, existing_key_name, mut result)
	return result
}

fn (t &Transformer) fixed_array_map_value_type_text(value_type_id u32) u32 {
	shape := source_type_shape(value_type_id)
	if shape.has(.map_type) {
		syntax := source_type_syntax(value_type_id)
		if syntax.postfix_dims().len > 0 {
			length_id := syntax.postfix_dims()[0]
			if source_type_syntax(length_id).decimal() || (!isnil(t.tc)
				&& t.tc.const_int_value_in_module(source_type_name(length_id), t.cur_module, []string{}) != none) {
				return flat.source_type_composition_two(.fixed_array, length_id, syntax.postfix_base())
			}
		}
		return 0
	}
	if shape.has(.leading_bracket) || (shape.has(.bracketed) && flat.source_type_query(value_type_id).has(.bracket_suffix)) {
		return value_type_id
	}
	return 0
}

// lower_map_init_to_runtime converts lower map init to runtime data for transform.
// resolve_type_text_import_aliases rewrites `alias.Type` segments in a type
// text to their canonical module (`json.Any` -> `json2.Any` under
// `import x.json2 as json`), so texts that survive into cgen stay resolvable
// outside the importing file's context.
fn (t &Transformer) resolve_type_text_import_aliases(typ_id u32) u32 {
	shape := source_type_shape(typ_id)
	if isnil(t.tc) || !shape.has(.dotted) { return typ_id }
	syntax := source_type_syntax(typ_id)
	if shape.has(.array_type) {
		return array_of(t.resolve_type_text_import_aliases(syntax.raw_base()))
	}
	if shape.has(.pointer) {
		return pointer_to(t.resolve_type_text_import_aliases(syntax.raw_base()))
	}
	if shape.has(.optional) {
		kind := if shape.has(.option_type) {
			flat.SourceTypeComposition.option
		} else {
			flat.SourceTypeComposition.result
		}
		return flat.source_type_composition_one(kind, t.resolve_type_text_import_aliases(syntax.raw_base()))
	}
	if shape.has(.map_type) {
		if syntax.bracket_closed() {
			return flat.source_type_composition_two(.map, t.resolve_type_text_import_aliases(syntax.bracket_raw_inner()),
				t.resolve_type_text_import_aliases(syntax.raw_base()))
		}
		return typ_id
	}
	if shape.has(.leading_bracket) && syntax.first_bracket_closed() {
		return flat.source_type_composition_two(.concat, syntax.first_bracket_prefix(),
			t.resolve_type_text_import_aliases(syntax.first_bracket_base()))
	}
	return t.tc.resolve_imported_type_text_in_file(typ_id, t.cur_file)
}

fn (mut t Transformer) lower_map_init_to_runtime(id NodeId, node Node) NodeId {
	mut map_type := (if node.source_value_id() != 0 {
		node.source_value_id()
	} else if node.typ != 0 {
		node.typ
	} else {
		t.node_type(id)
	})
	map_type = t.normalize_type_alias(t.resolve_type_text_import_aliases(map_type))
	if t.generic_arg_is_unresolved(map_type) {
		inferred_type := t.normalize_type_alias(t.resolve_type_text_import_aliases(t.infer_map_init_entry_type(node)))
		inferred_type_shape := source_type_shape(inferred_type)
		if inferred_type_shape.has(.map_type) && !t.generic_arg_is_unresolved(inferred_type) {
			map_type = inferred_type
		}
	}
	if !is_map_type(map_type) { return id }
	t.validate_concrete_map_key(map_type)
	map_type = t.refine_map_init_fixed_array_value_type(node, map_type)
	mut init_call := t.make_new_map_call(map_type)
	if node.children_count == 0 { return init_call }
	key_type_source_id_10, value_type := t.map_type_parts(map_type)

	mut start_i := 0
	mut has_spread := false
	first := t.child_value(node, 0)
	if first.kind == .prefix && first.value == '...' && first.children_count > 0 {
		if !isnil(t.tc) {
			// The checker reports these errors. Do not lower a rejected spread to a
			// map containing shallow ownership-bearing entries.
			if _ := t.tc.ownership_default_clone_missing_method(t.tc.parse_type(key_type_source_id_10)) {
				return t.make_empty()
			}
			if _ := t.tc.ownership_default_clone_missing_method(t.tc.parse_type(value_type)) {
				return t.make_empty()
			}
		}
		source_id := t.first_child(first)
		source_is_owned_temporary := t.expr_is_owned_temporary(source_id)
		source_expr := t.transform_expr(source_id)
		init_call = t.make_compiler_default_map_clone_value(source_expr, map_type, source_is_owned_temporary)
		start_i = 2
		has_spread = true
	}
	tmp_name := t.new_temp('map_lit')
	t.pending_stmts << t.make_decl_assign_typed(tmp_name, init_call, map_type)
	key_storage_type := t.map_key_storage_type(key_type_source_id_10)

	needs_entry_cleanup := has_spread || (!isnil(t.tc)
		&& (t.tc.ownership_type_requires_destruction(t.tc.parse_type(key_type_source_id_10))
			|| t.tc.ownership_type_requires_destruction(t.tc.parse_type(value_type))))
	for i := start_i; i + 1 < node.children_count; i += 2 {
		key_id := t.child(node, i)
		key_name := t.new_temp(map_key_temp_prefix)
		value_name := t.new_temp(map_val_temp_prefix)
		mut key_expr := t.transform_map_entry_expr_for_type(key_id, key_type_source_id_10)
		raw_key_expr := key_expr
		key_expr = t.clone_borrowed_projection(key_id, key_expr, key_type_source_id_10)
		// map__set clones its key, so only a fresh value or a clone made just above
		// is owned by the key temporary and needs destruction. A named key stays
		// owned by its source expression, as in `values[key] = value`.
		key_expr_is_owned := key_expr != raw_key_expr
			|| t.map_key_expr_creates_owned_value(key_id, key_type_source_id_10)
		t.pending_stmts << t.make_decl_assign_typed(key_name, key_expr, key_storage_type)
		value_id := t.child(node, i + 1)
		mut value := t.transform_map_entry_expr_for_type(value_id, value_type)
		value = t.clone_borrowed_storage_projection(value_id, value, value_type)
		t.pending_stmts << t.make_decl_assign_typed(value_name, value, value_type)
		mut cleanup_key := false
		mut existing_key_name := ''
		if needs_entry_cleanup {
			mut drop_stmts := []NodeId{}
			cleanup_key, existing_key_name = t.prepare_owned_map_set_key_cleanup(key_expr_is_owned, key_type_source_id_10, t.make_ident(tmp_name), map_type, key_name, mut drop_stmts)
			t.append_map_value_drop_before_set(t.make_ident(tmp_name), map_type, key_name, value_type, mut drop_stmts)
			t.pending_stmts << drop_stmts
		}
		call := t.make_call_typed('map__set', [
			t.make_prefix(.amp, t.make_ident(tmp_name)),
			t.make_prefix(.amp, t.make_ident(key_name)),
			t.make_prefix(.amp, t.make_ident(value_name)),
		], flat.source_type_void)
		t.pending_stmts << t.make_expr_stmt(call)
		if int(value_id) in t.local_closure_field_cleanups {
			t.pending_stmts << t.make_local_closure_cleanup_defer(value_name)
		}
		if needs_entry_cleanup {
			mut cleanup_stmts := []NodeId{}
			t.append_owned_map_set_key_cleanup(key_name, cleanup_key, existing_key_name, mut cleanup_stmts)
			t.pending_stmts << cleanup_stmts
		}
	}
	return t.make_ident(tmp_name)
}

fn (mut t Transformer) transform_map_entry_expr_for_type(id NodeId, typ_id u32) NodeId {
	prefix := t.pending_stmts
	t.pending_stmts = []NodeId{}
	value := if is_pointer_type(typ_id) && t.is_sum_type_name(raw_base(typ_id)) {
		t.transform_expr_for_type(id, typ_id)
	} else if t.sum_types.contains(typ_id) || t.resolve_sum_name(typ_id) in t.sum_types.ids {
		t.transform_sum_value_for_type(id, typ_id)
	} else {
		t.transform_expr_for_type(id, typ_id)
	}
	entry_pending := t.pending_stmts
	t.pending_stmts = prefix
	t.pending_stmts << entry_pending
	return value
}

fn (t &Transformer) refine_map_init_fixed_array_value_type(node Node, map_type_id u32) u32 {
	key_type_source_id_11, value_type := t.map_type_parts(map_type_id)

	if key_type_source_id_11 == 0 || value_type == 0 { return map_type_id }
	if t.is_fixed_array_type(value_type) {
		return t.refine_fixed_array_map_init_scalar_value_type(node, key_type_source_id_11, value_type, map_type_id)
	}
	mut i := 0
	for i + 1 < node.children_count {
		key := t.child_value(node, i)
		if key.kind == .prefix && key.value == '...' && key.children_count > 0 {
			i += 2
			continue
		}
		value_id := t.child(node, i + 1)
		value_typ := t.fixed_array_literal_type_containing_map(value_id) or {
			t.node_type(value_id)
		}
		if t.is_fixed_array_type(value_typ) && t.fixed_array_type_contains_map(value_typ) {
			return map_of(key_type_source_id_11, value_typ)
		}
		i += 2
	}
	return map_type_id
}

fn (t &Transformer) refine_fixed_array_map_init_scalar_value_type(node Node, key_type_id u32, value_type_id u32, map_type_id u32) u32 {
	elem_type := t.normalize_type_alias(fixed_array_elem_type(value_type_id))
	if elem_type == 0 { return map_type_id }
	mut saw_value := false
	mut i := 0
	for i + 1 < node.children_count {
		key := t.child_value(node, i)
		if key.kind == .prefix && key.value == '...' && key.children_count > 0 {
			i += 2
			continue
		}
		value_id := t.child(node, i + 1)
		if fixed_value_id := t.fixed_array_literal_type_from_syntax(value_id) {
			if t.normalize_type_alias(fixed_value_id) == value_type_id { return map_type_id }
		}
		mut actual := t.node_type(value_id)
		if actual == 0 {
			actual = t.resolve_expr_type(value_id)
		}
		actual = t.normalize_type_alias(actual)
		if actual == 0 || actual != elem_type { return map_type_id }
		saw_value = true
		i += 2
	}
	if saw_value { return map_of(key_type_id, elem_type) }
	return map_type_id
}

fn (t &Transformer) fixed_array_literal_type_containing_map(id NodeId) ?u32 {
	value_type := t.fixed_array_literal_type_from_syntax(id) or { return none }

	if t.is_fixed_array_type(value_type) && t.fixed_array_type_contains_map(value_type) {
		return value_type
	}
	return none
}

fn (t &Transformer) fixed_array_literal_type_from_syntax(id NodeId) ?u32 {
	node := t.checked_node(id) or { return none }
	if node.kind in [.paren, .expr_stmt] {
		if node.children_count == 0 { return none }
		return t.fixed_array_literal_type_from_syntax(t.first_child(node))
	}
	if node.kind != .postfix || node.op != .not || node.children_count == 0 { return none }
	child := t.child_value(node, 0)
	if child.kind != .array_literal { return none }
	elem_type := if child.children_count > 0 {
		t.fixed_array_literal_elem_type_from_syntax(t.first_child(child)) or { return none }
	} else {
		flat.source_type_int
	}
	return flat.source_type_fixed_array(child.children_count, '', elem_type, false)
}

fn (t &Transformer) fixed_array_literal_elem_type_from_syntax(id NodeId) ?u32 {
	if fixed_type := t.fixed_array_literal_type_from_syntax(id) {
		return fixed_type
	}
	node := t.checked_node(id) or { return none }
	if node.kind in [.paren, .expr_stmt] {
		if node.children_count == 0 { return none }
		return t.fixed_array_literal_elem_type_from_syntax(t.first_child(node))
	}
	if node.kind == .map_init {
		mut map_type := (if is_map_type(node.source_value_id()) {
			node.source_value_id()
		} else if is_map_type(node.typ) {
			node.typ
		} else {
			t.node_type(id)
		})
		map_type = t.normalize_type_alias(t.resolve_type_text_import_aliases(map_type))
		if is_map_type(map_type) {
			return t.refine_map_init_fixed_array_value_type(node, map_type)
		}
	}
	node_type_id := t.node_type(id)
	if node_type_id != 0 { return node_type_id }
	return none
}
