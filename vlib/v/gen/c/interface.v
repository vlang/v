module c

import strings
import v.gen.c.naming { sum_field_name }
import v.types { unalias_type }
import v.flat

const cgen_ierror_type_name_id = flat.source_type_id('IError')
const cgen_builtin_ierror_type_name_id = flat.source_type_id('builtin.IError')

// sum_type_index supports sum type index handling for FlatGen.
fn (g &FlatGen) sum_type_index(sum_name_id u32, variant_id u32) int {
	mut resolved_sum := sum_name_id
	if !g.tc.sum_types.contains(resolved_sum) && !flat.source_type_shape(resolved_sum).has(.dotted) {
		// A bare sum name from a foreign-module lowering (auto-stringify
		// expansions keep the declaring module's spelling): the precomputed
		// short-name table maps it to the declared qualified sum.
		short_resolved := g.resolve_sum_name(resolved_sum)
		if g.tc.sum_types.contains(short_resolved) {
			resolved_sum = short_resolved
		}
	}
	if !g.tc.sum_types.contains(resolved_sum) && flat.source_type_shape(resolved_sum).has(.dotted) {
		// Resolve an import-aliased sum name (`tast.Value` for module `sub.tast`)
		// exactly first. Use suffix and bare-name fallbacks only when unique.
		aliased_sum := g.tc.qualify_type_name(resolved_sum)
		if g.tc.sum_types.contains(aliased_sum) {
			resolved_sum = aliased_sum
		} else {
			mut suffix_match := u32(0)
			mut suffix_ambiguous := false
			for registry_key_id, _ in g.tc.sum_types.ids {
				key_id := registry_key_id
				if resolved_sum in flat.source_type_syntax(key_id).qualifier_suffixes() {
					if suffix_match != 0 && suffix_match != key_id {
						suffix_ambiguous = true
						break
					}
					suffix_match = key_id
				}
			}
			if !suffix_ambiguous && suffix_match != 0 {
				resolved_sum = suffix_match
			} else if suffix_match == 0 {
				short_sum := flat.source_type_syntax(resolved_sum).unqualified()
				mut short_match := u32(0)
				mut ambiguous := false
				for registry_key_id, _ in g.tc.sum_types.ids {
					key_id := registry_key_id
					if key_id == short_sum || flat.source_type_syntax(key_id).unqualified() == short_sum {
						if short_match != 0 && short_match != key_id {
							ambiguous = true
							break
						}
						short_match = key_id
					}
				}
				if !ambiguous && short_match != 0 {
					resolved_sum = short_match
				}
			}
		}
	}
	return g.sum_type_index_resolved(resolved_sum, variant_id)
}

fn (g &FlatGen) sum_type_index_resolved(sum_name_id u32, variant_id u32) int {
	variants := g.tc.sum_types.type_ids(sum_name_id) or { return 0 }
	exact := variants.index(variant_id)
	if exact >= 0 {
		return exact + 1
	}
	qualified_id := g.tc.qualify_type_name(variant_id)
	qualified := variants.index(qualified_id)
	if qualified >= 0 {
		return qualified + 1
	}
	mut found := 0
	for i, candidate in variants {
		if flat.source_type_syntax(candidate).unqualified() == variant_id
			|| short_module_type_ids_equal(candidate, variant_id) {
			if found != 0 {
				return 0
			}
			found = i + 1
		}
	}
	return found
}

fn (mut g FlatGen) interface_tmp(prefix string) string {
	name := '_${prefix}_${g.tmp_count}'
	g.tmp_count++
	return name
}

fn (g &FlatGen) interface_str_lit(value string) string {
	text := if g.strip_batch_file_suffixes { strip_batch_file_suffixes(value) } else { value }
	return 'v_c_lit("${c_escape(text)}", ${text.len})'
}

fn (g &FlatGen) interface_str_plus(left string, right string) string {
	return 'string__plus(${left}, ${right})'
}

fn (mut g FlatGen) interface_dispatch_def_string(iface_name_id u32, cn string, method string) string {
	saved_sb := g.sb
	saved_line_start := g.line_start
	g.sb = strings.new_builder(2048)
	g.line_start = true
	g.gen_interface_dispatch_with_fallback(iface_name_id, cn, method, false)
	body := g.sb.str()
	unsafe { g.sb.free() }
	g.sb = saved_sb
	g.line_start = saved_line_start
	return body
}

fn (g &FlatGen) interface_dispatch_receiver_expr(concrete_id u32, concrete_params []types.Type, wants_ptr bool) string {
	concrete_cct := g.interface_concrete_storage_c_type(concrete_id)
	if concrete_params.len == 0 {
		return if wants_ptr {
			'(${concrete_cct}*)i->_object'
		} else {
			'*(${concrete_cct}*)i->_object'
		}
	}
	mut concrete_type := g.interface_concrete_type(concrete_id)
	expected_type := concrete_params[0]
	expected_value_type := types.unwrap_pointer(expected_type)
	mut object_cct := concrete_cct
	mut object := 'i->_object'
	if concrete_type is types.Alias && expected_value_type !is types.Unknown {
		// The box of a pointer alias (`type RecordPtr = &Record`) is a slot holding
		// the alias pointer. A method that the alias inherits from its pointee takes
		// the object behind that pointer, not the slot, so follow the stored
		// pointers down to the storage of the receiver.
		expected_cct := g.interface_storage_c_type(expected_value_type)
		for object_cct != expected_cct {
			stored := types.unalias_type(concrete_type)
			if stored is types.Pointer {
				object = '(*(${object_cct}*)${object})'
				concrete_type = stored.base_type
				object_cct = g.interface_storage_c_type(concrete_type)
			} else {
				break
			}
		}
	}
	if path := g.embedded_receiver_path_for_expected(concrete_type, expected_type) {
		base := '(${object_cct}*)${object}'
		mut access := base
		mut access_is_ptr := true
		for field in path {
			op := if access_is_ptr { '->' } else { '.' }
			access = '(${access})${op}${c_field_name(field.name)}'
			access_is_ptr = field.typ is types.Pointer
		}
		if access_is_ptr == wants_ptr {
			return access
		}
		return if wants_ptr { '&(${access})' } else { '*(${access})' }
	}
	// Generic interface indexes retain the open receiver spelling (Box), while
	// the selected method signature carries its materialized receiver
	// (Box[Local]). The boxed object uses the latter storage type.
	storage_cct := if expected_value_type is types.Unknown {
		object_cct
	} else {
		g.interface_storage_c_type(expected_value_type)
	}
	return if wants_ptr {
		'(${storage_cct}*)${object}'
	} else {
		'*(${storage_cct}*)${object}'
	}
}

fn (g &FlatGen) interface_arg_conversion_expr(name string, source_type &types.Type, target_type &types.Type) ?string {
	if source_type is types.Pointer || target_type is types.Pointer {
		return none
	}
	source_iface := g.interface_receiver_name(source_type)
	target_iface := g.interface_receiver_name(target_type)
	if source_iface == 0 || target_iface == 0 || source_iface == target_iface {
		return none
	}
	mappings := g.interface_receiver_type_id_mappings(source_iface, target_iface)
	if mappings.len == 0 {
		return none
	}
	target_ct := g.tc.c_type(types.unwrap_pointer(target_type))
	mut expr := '(${target_ct}){._typ = '
	for mapping in mappings {
		expr += '(${name}._typ == ${mapping.source_id} ? ${mapping.target_id} : '
	}
	expr += '0'
	for _ in mappings {
		expr += ')'
	}
	expr += ', ._object = ${name}._object'
	for field in g.tc.interface_fields[target_iface] or { []types.StructField{} } {
		if interface_field_type_contains_self_by_value(field.typ, target_iface) {
			continue
		}
		field_ct := g.tc.c_type(field.typ)
		expr += ', .${g.cname(field.name)} = '
		for mapping in mappings {
			field_expr := g.interface_impl_field_access_expr('${name}._object', mapping.impl,
				field.name)
			expr += '(${name}._typ == ${mapping.source_id} ? ${field_expr} : '
		}
		expr += '(${field_ct}){0}'
		for _ in mappings {
			expr += ')'
		}
	}
	expr += '}'
	return expr
}

fn (g &FlatGen) interface_method_signature_key(iface_name_id u32, method string) ?string {
	return g.tc.interface_method_signature_key(iface_name_id, method)
}

fn (g &FlatGen) interface_dispatch_target_is_emitted(concrete_key string) bool {
	if !g.has_used_fn_filter() {
		return true
	}
	if source_file := g.tc.fn_type_files[concrete_key] {
		// Cache-header declarations are intentionally absent from the program's
		// used-function set; their implementations live in linked module objects.
		if source_file.ends_with('.vh') {
			return true
		}
	}
	if g.used_interface_dispatch_key(concrete_key) {
		return true
	}
	if g.interface_dispatch_method_is_required(concrete_key) {
		return true
	}
	receiver_name := concrete_key.all_before_last('.')
	if receiver_name.contains('.') {
		return false
	}
	method := concrete_key.all_after_last('.')
	short_key := '${receiver_name.all_after_last('.')}.${method}'
	return short_key != concrete_key
		&& g.interface_dispatch_target_short_name_is_unambiguous(short_key, method)
		&& g.used_interface_dispatch_key(short_key)
}

// interface_method_is_in_cached_module reports whether the type's own `method` is declared by the
// header of a cached module. Its functions, and the values that they box, are not in this program.
fn (g &FlatGen) interface_method_is_in_cached_module(concrete_id u32, method string) bool {
	key := g.tc.concrete_method_signature_key(concrete_id, method) or { return false }
	source_file := g.tc.fn_type_files[key] or { return false }
	return source_file.ends_with('.vh')
}

fn (g &FlatGen) interface_dispatch_method_is_required(concrete_key string) bool {
	return concrete_key in g.interface_dispatch_required
}

fn (mut g FlatGen) precompute_required_interface_dispatch_methods() {
	g.interface_dispatch_required.clear()
	for iface_name_id, impls in g.iface_impls {
		methods := g.interfaces[iface_name_id] or { g.tc.interface_abstract_method_names(iface_name_id) }
		for method in methods {
			if !g.should_emit_interface_dispatch(iface_name_id, method) {
				continue
			}
			for concrete_id in impls {
				concrete := flat.source_type_name(concrete_id)
				concrete_method := '${concrete}.${method}'
				if g.interface_dispatch_target_decl_is_used(concrete_method) {
					g.interface_dispatch_required[concrete_method] = true
					g.interface_dispatch_required[g.cname(concrete_method)] = true
				}
				expected := g.tc.concrete_method_signature_key(concrete_id, method) or {
					concrete_method
				}
				if g.interface_dispatch_target_decl_is_used(expected) {
					g.interface_dispatch_required[expected] = true
					g.interface_dispatch_required[g.cname(expected)] = true
				}
			}
		}
	}
}

fn (g &FlatGen) interface_dispatch_target_decl_is_used(name string) bool {
	if g.used_interface_dispatch_key(name) {
		return true
	}
	if source_file := g.tc.fn_type_files[name] {
		return source_file.ends_with('.vh')
	}
	return false
}

fn (g &FlatGen) interface_dispatch_target_short_name_is_unambiguous(short_name string, method string) bool {
	mut seen := map[u32]bool{}
	mut matches := 0
	for _, impls in g.iface_impls {
		for concrete_id in impls {
			if seen[concrete_id] {
				continue
			}
			seen[concrete_id] = true
			if '${flat.source_type_name(flat.source_type_syntax(concrete_id).unqualified())}.${method}' == short_name {
				matches++
				if matches > 1 {
					return false
				}
			}
		}
	}
	return matches == 1
}

// resolve_sum_name resolves a canonical or unqualified sum name without
// interpreting its first component as a source-file import alias.
fn (g &FlatGen) resolve_sum_name(sum_name_id u32) u32 {
	if sum_name_id == 0 {
		return sum_name_id
	}
	shape := flat.source_type_shape(sum_name_id)
	if shape.has(.wrapped) || shape.has(.leading_bracket) || shape.has(.map_type) {
		return sum_name_id
	}
	if resolved := g.sum_name_lookup[sum_name_id] {
		return if resolved != 0 { resolved } else { sum_name_id }
	}
	if shape.has(.dotted) {
		if sum_name_id in g.tc.structs || sum_name_id in g.tc.interface_names || sum_name_id in g.tc.enum_names
			|| g.tc.type_aliases.contains(sum_name_id) {
			return sum_name_id
		}
		if resolved := g.sum_name_lookup[flat.source_type_syntax(sum_name_id).unqualified()] {
			return if resolved != 0 { resolved } else { sum_name_id }
		}
	}
	return sum_name_id
}

// resolve_source_sum_name resolves a type name written in `file`, where its
// first component can be an import alias rather than part of a canonical name.
fn (g &FlatGen) resolve_source_sum_name(sum_name_id u32, file string) u32 {
	if flat.source_type_shape(sum_name_id).has(.dotted) {
		canonical := g.canonical_import_alias_type_text_in_file(sum_name_id, file)
		if canonical != sum_name_id {
			if resolved := g.sum_name_lookup[canonical] { return resolved }
			if canonical in g.tc.structs || canonical in g.tc.interface_names || canonical in g.tc.enum_names || g.tc.type_aliases.contains(canonical) {
				return canonical
			}
		}
	}
	return g.resolve_sum_name(sum_name_id)
}

fn (mut g FlatGen) precompute_sum_name_lookup() {
	g.sum_name_lookup = map[u32]u32{}
	g.sum_variant_lookup = map[u32]map[u32]u32{}
	for registry_name_id, variants in g.tc.sum_types.ids {
		name_id := registry_name_id
		short_id := flat.source_type_syntax(name_id).unqualified()
		// A type the program declares with the short name (`interface Any {}` besides
		// `json2.Any`) is what the short name means.
		if short_id != 0 && !g.tc.sum_types.contains(short_id) && short_id != name_id
			&& short_id !in g.tc.structs && !g.tc.interface_names[short_id]
			&& short_id !in g.tc.enum_names && !g.tc.type_aliases.contains(short_id) {
			g.sum_name_lookup[short_id] = if short_id in g.sum_name_lookup {
				u32(0)
			} else {
				name_id
			}
		}
		mut lookup := map[u32]u32{}
		for variant in variants {
			lookup[variant] = variant
		}
		for variant in variants {
			variant_short_id := flat.source_type_syntax(variant).unqualified()
			if variant_short_id == 0 {
				continue
			}
			if variant_short_id !in variants {
				lookup[variant_short_id] = if variant_short_id in lookup { u32(0) } else { variant }
			}
		}
		g.sum_variant_lookup[name_id] = lookup.move()
	}
	// Exact canonical and emitted C spellings always supersede short aliases.
	for registry_name_id, _ in g.tc.sum_types.ids {
		name := flat.source_type_name(registry_name_id)
		name_id := registry_name_id
		g.sum_name_lookup[flat.source_type_id(g.cname(name))] = name_id
		g.sum_name_lookup[name_id] = name_id
	}
}

// resolve_variant resolves resolve variant information for c.
fn (g &FlatGen) resolve_variant(sum_name_id u32, variant_id u32) u32 {
	resolved_sum := g.resolve_sum_name(sum_name_id)
	if lookup := g.sum_variant_lookup[resolved_sum] {
		if resolved := lookup[variant_id] {
			return if resolved != 0 { resolved } else { variant_id }
		}
		if flat.source_type_syntax(variant_id).contains_doubleunderscore() && !flat.source_type_shape(variant_id).has(.dotted) {
			normalized := flat.source_type_syntax(variant_id).doubleunderscore_dotted()
			if resolved := lookup[normalized] {
				return if resolved != 0 { resolved } else { normalized }
			}
			return normalized
		}
	}
	return variant_id
}

// sum_field_name uses the shared C/SSA naming for the exact variant spelling.
fn (g &FlatGen) sum_field_name(variant string) string {
	return sum_field_name(variant)
}

// register_interface_strings updates register interface strings state for c.
fn (mut g FlatGen) register_interface_strings() {
	for iface_name_id, methods in g.interfaces {
		iface_name := flat.source_type_name(iface_name_id)
		cn := g.cname(iface_name)
		for method in methods {
			g.intern_string('interface method ${cn}.${method} not implemented')
		}
	}
}

// collect_interface_impls discovers, for every interface, the concrete struct
// types that implement it (structural typing), and assigns each a stable nonzero
// type id. The id is stored in the boxed interface value's `_typ` field and is
// what the generated method-dispatch switch matches on.
fn (mut g FlatGen) collect_interface_impls() {
	g.ierror_method_emit_names = map[string]bool{}
	g.register_specialized_interface_applications()
	g.collect_interface_boxed_types_for_dispatch()
	mut boxed_concrete_types := map[u32][]u32{}
	for key, _ in g.interface_boxed_types {
		iface_id := u32(key >> 32)
		concrete_id := u32(key)
		if iface_id == 0 || concrete_id == 0 {
			continue
		}
		mut concrete_name_id := concrete_id
		// `[` covers both dynamic (`[]T`) and fixed (`[N]T`) arrays.
		is_container := flat.source_type_shape(concrete_id).has(.leading_bracket) || flat.source_type_shape(concrete_id).has(.map_type)
		syntax := flat.source_type_syntax(concrete_id)
		concrete_is_generic := syntax.cgen_raw_app_valid()
		is_materializable_generic := concrete_is_generic
			&& (syntax.cgen_raw_app_base() in g.tc.structs || g.tc.type_aliases.contains(syntax.cgen_raw_app_base()) || g.tc.qualify_type_name(syntax.cgen_raw_app_base()) in g.tc.structs
				|| g.tc.qualify_type_name(syntax.cgen_raw_app_base()) in g.tc.type_aliases.ids)
		if !is_container && concrete_id != flat.source_type_voidptr && !is_materializable_generic
			&& concrete_id !in g.tc.structs && concrete_id !in g.tc.enum_names
			&& !g.tc.type_aliases.contains(concrete_id) {
			qualified_concrete_id := g.tc.qualify_type_name(concrete_id)
			if qualified_concrete_id !in g.tc.structs && qualified_concrete_id !in g.tc.enum_names
				&& !g.tc.type_aliases.contains(qualified_concrete_id) {
				continue
			}
			concrete_name_id = qualified_concrete_id
		}
		mut concrete_types := boxed_concrete_types[iface_id] or { []u32{} }
		if concrete_name_id !in concrete_types {
			concrete_types << concrete_name_id
			boxed_concrete_types[iface_id] = concrete_types
		}
	}
	mut iface_names := g.interfaces.keys()
	iface_names.sort_with_compare(compare_interface_source_type_ids)
	// The implementer queries of this loop share one checker context.
	memo_opened := g.tc.begin_interface_impl_queries()
	if !isnil(g.c_struct_refs_handoff) {
		// The IError implementer list is most of this scan and does not depend
		// on the referenced C structs, which the loop below filters with:
		// memoize it while the master still collects those.
		for iface_id in iface_names {
			if g.is_ierror_type_name(iface_id) {
				_ = g.ierror_impl_names_for_dispatch()
				break
			}
		}
		mut handoff := g.c_struct_refs_handoff
		_ = <-handoff.ch
		g.referenced_c_struct_ids = handoff.ids
		g.referenced_c_struct_ids_ready = handoff.ready
		g.c_struct_refs_handoff = unsafe { nil }
	}
	for iface_id in iface_names {
		mut impls := []u32{}
		mut base_impls := []u32{}
		if g.is_ierror_type_name(iface_id) {
			impls = g.ierror_impl_names_for_dispatch()
		} else {
			// Structs plus type aliases with their own implementing methods; ids
			// must come from tc.interface_impl_names so the transform's `is`
			// checks agree with the dispatch ids assigned here.
			impls = g.interface_impl_names_for_dispatch(iface_id)
			base_impls = impls.clone()
			mut concrete_types := boxed_concrete_types[iface_id] or { []u32{} }
			concrete_types.sort_with_compare(compare_interface_source_type_ids)
			for concrete in concrete_types {
				if concrete !in impls {
					impls << concrete
				}
			}
		}
		impls = impls.filter(!g.interface_impl_is_open_generic(it))
		type_ids := if g.is_ierror_type_name(iface_id) {
			types.stable_interface_type_ids(impls)
		} else if impls.len > base_impls.len {
			types.stable_interface_type_ids_preserving_prefix(base_impls, impls)
		} else {
			g.interface_type_ids_for_dispatch(iface_id)
		}
		// Keep checker-assigned IDs stable while omitting unused C dispatch layouts.
		impls = impls.filter(!flat.source_type_query(it).has(.c_prefix)
			|| g.referenced_c_struct_ids[it])
		g.iface_impls[iface_id] = impls
		for concrete_id in impls {
			g.iface_type_ids[interface_dispatch_boxed_type_key(iface_id, concrete_id)] = type_ids[concrete_id]
		}
		if g.is_ierror_type_name(iface_id) {
			g.collect_ierror_method_emit_names(impls, g.cache_split
				|| g.should_emit_interface_dispatch(iface_id, 'free'))
		}
	}
	g.tc.end_interface_impl_queries(memo_opened)
}

// ierror_impl_names_for_dispatch is the checker's ierror_impl_names, from the
// implementer lane when it ran (see start_iface_impls_lane).
fn (g &FlatGen) ierror_impl_names_for_dispatch() []u32 {
	if !isnil(g.early_iface_impls) {
		return g.early_iface_impls.ierror.clone()
	}
	return g.tc.ierror_impl_names()
}

// interface_impl_names_for_dispatch is the checker's interface_impl_names, from
// the implementer lane when it ran.
fn (g &FlatGen) interface_impl_names_for_dispatch(iface_id u32) []u32 {
	if !isnil(g.early_iface_impls) {
		if names := g.early_iface_impls.names[iface_id] {
			return names.clone()
		}
	}
	return g.tc.interface_impl_names(iface_id)
}

// interface_type_ids_for_dispatch is the checker's interface_type_ids, from the
// implementer lane when it ran.
fn (g &FlatGen) interface_type_ids_for_dispatch(iface_id u32) map[u32]int {
	if !isnil(g.early_iface_impls) {
		if type_ids := g.early_iface_impls.type_ids[iface_id] {
			return type_ids.clone()
		}
	}
	return g.tc.interface_type_ids(iface_id)
}

fn compare_interface_source_type_ids(a &u32, b &u32) int {
	return compare_strings(flat.source_type_name(*a), flat.source_type_name(*b))
}

fn (g &FlatGen) interface_impl_is_open_generic(name_id u32) bool {
	name := flat.source_type_name(name_id)
	_, _, is_specialized := parse_shared_generic_app_parts(name)
	if is_specialized {
		return false
	}
	for candidate_id in [name_id, g.tc.qualify_type_name(name_id)] {
		if (g.tc.struct_generic_params[candidate_id] or { []u32{} }).len > 0 || (g.tc.interface_generic_params[candidate_id] or {
			[]u32{}
		}).len > 0 {
			return true
		}
	}
	return false
}

fn (mut g FlatGen) register_specialized_interface_applications() {
	if g.tc.interface_generic_params.len == 0 {
		return
	}
	mut applications := map[u32]u32{}
	for _, implemented_interfaces_id in g.tc.struct_implements.ids {
		for iface_id in implemented_interfaces_id {
			g.collect_specialized_interface_application_text(iface_id, mut applications)
		}
	}
	for _, params_id in g.tc.fn_param_type_texts.ids {
		for param_id in params_id {
			g.collect_specialized_interface_application_text(param_id, mut applications)
		}
	}
	for _, ret_id in g.tc.fn_ret_type_texts.ids {
		g.collect_specialized_interface_application_text(ret_id, mut applications)
	}
	for _, params in g.tc.fn_param_types {
		for param in params {
			g.collect_specialized_interface_application(param, mut applications)
		}
	}
	for _, ret in g.tc.fn_ret_types {
		g.collect_specialized_interface_application(ret, mut applications)
	}
	for _, fields in g.tc.structs {
		for field in fields {
			g.collect_specialized_interface_application(field.typ, mut applications)
		}
	}
	for node in g.a.nodes {
		if flat.source_type_shape(node.typ).has(.bracketed) {
			// Generic-interface storage intentionally parses to the shared base box.
			// Preserve the concrete source application from specialized AST signatures
			// before semantic parsing erases it, so its dispatch wrapper is emitted.
			g.collect_specialized_interface_application_text(node.typ, mut applications)
			g.collect_specialized_interface_application(g.tc.parse_type(node.typ), mut applications)
		}
		if node.kind in [.cast_expr, .struct_init] && flat.source_type_shape(node.source_value_id()).has(.bracketed) {
			g.collect_specialized_interface_application(g.tc.parse_type(node.source_value_id()), mut
				applications)
		}
		if node.kind != .call || node.children_count == 0 {
			continue
		}
		callee := g.a.child_node(&node, 0)
		if callee.kind != .selector || callee.children_count == 0 {
			continue
		}
		receiver_type := types.unwrap_pointer(g.tc.resolve_type(g.a.child(callee, 0)))
		if receiver_type !is types.Interface {
			continue
		}
		application_id := g.specialized_interface_name_for_method_call(node, receiver_type.source_type_id(),
			callee.value)
		g.collect_specialized_interface_application(g.tc.parse_type(application_id), mut applications)
	}
	if applications.len > 0 {
		// Declaration-type collection can run on a by-value generator fork. Detach
		// before inserting, otherwise the fork mutates the shared map backing while
		// the parent's map length remains stale and later dispatch emission skips the
		// now-invisible specialized entry.
		g.interfaces = g.interfaces.clone()
	}
	for application_id, base_id in applications {
		if application_id !in g.interfaces {
			g.interfaces[application_id] = g.tc.interface_abstract_method_names(base_id)
		}
	}
}

fn (g &FlatGen) collect_specialized_interface_application_text(type_text_id u32, mut applications map[u32]u32) {
	mut clean_id := flat.source_type_syntax(type_text_id).trimmed()
	if clean_id == 0 { return }
	for {
		shape := flat.source_type_shape(clean_id)
		if !shape.has(.pointer) && !shape.has(.optional) { break }
		clean_id = flat.source_type_syntax(flat.source_type_syntax(clean_id).raw_base()).trimmed()
	}
	shape := flat.source_type_shape(clean_id)
	syntax := flat.source_type_syntax(clean_id)
	if shape.has(.mutable_type) || shape.has(.variadic) || shape.has(.array_type) {
		g.collect_specialized_interface_application_text(syntax.raw_base(), mut applications)
		return
	}
	if !syntax.cgen_raw_app_valid() { return }
	for arg_id in syntax.cgen_raw_app_args() {
		g.collect_specialized_interface_application_text(arg_id, mut applications)
		if codegen_generic_arg_is_unresolved(arg_id) { return }
	}
	base_id := syntax.cgen_raw_app_base()
	resolved_base_id := if base_id in g.interfaces {
		base_id
	} else {
		g.tc.interface_metadata_name(base_id)
	}
	if resolved_base_id !in g.interfaces { return }
	application_id := if resolved_base_id == base_id {
		clean_id
	} else {
		flat.source_type_composition_two(.concat, resolved_base_id, syntax.bracket_from())
	}
	applications[application_id] = resolved_base_id
}

fn (g &FlatGen) collect_specialized_interface_application(typ types.Type, mut applications map[u32]u32) {
	match typ {
		types.Interface {
			typ_id := typ.source_type_id()
			syntax := flat.source_type_syntax(typ_id)
			if syntax.cgen_raw_app_valid() && !g.type_contains_generic_placeholder(typ) {
				base_id := syntax.cgen_raw_app_base()
				resolved_base_id := if base_id in g.interfaces {
					base_id
				} else {
					g.tc.interface_metadata_name(base_id)
				}
				if resolved_base_id in g.interfaces {
					application_id := if resolved_base_id == base_id {
						typ_id
					} else {
						flat.source_type_composition_two(.concat, resolved_base_id, syntax.bracket_from())
					}
					applications[application_id] = resolved_base_id
				}
			}
		}
		types.Pointer {
			g.collect_specialized_interface_application(typ.base_type, mut applications)
		}
		types.OptionType {
			g.collect_specialized_interface_application(typ.base_type, mut applications)
		}
		types.ResultType {
			g.collect_specialized_interface_application(typ.base_type, mut applications)
		}
		types.Array {
			g.collect_specialized_interface_application(typ.elem_type, mut applications)
		}
		types.ArrayFixed {
			g.collect_specialized_interface_application(typ.elem_type, mut applications)
		}
		types.Map {
			g.collect_specialized_interface_application(typ.key_type, mut applications)
			g.collect_specialized_interface_application(typ.value_type, mut applications)
		}
		types.Alias {
			g.collect_specialized_interface_application(typ.base_type, mut applications)
		}
		else {}
	}
}

fn (g &FlatGen) interface_dispatch_return_type(iface_name_id u32, decl_key string, concrete_key string) types.Type {
	decl_type := g.tc.fn_ret_types[decl_key] or { types.Type(types.void_) }
	if flat.source_type_syntax(iface_name_id).cgen_raw_app_valid() {
		_, specialized_ret := g.tc.specialized_interface_method_signature(iface_name_id, decl_key)
		return specialized_ret
	}
	wrapped_base := interface_dispatch_wrapped_base_type(decl_type) or { types.Type(types.void_) }
	needs_concrete := g.type_contains_generic_placeholder(decl_type)
		|| wrapped_base is types.Unknown || wrapped_base is types.Void
	if !needs_concrete || concrete_key.len == 0 {
		return decl_type
	}
	return g.tc.fn_ret_types[concrete_key] or { decl_type }
}

fn (g &FlatGen) interface_dispatch_param_types(iface_name_id u32, decl_key string, concrete_key string) []types.Type {
	decl_params := g.tc.fn_param_types[decl_key] or { []types.Type{} }
	is_specialized := flat.source_type_syntax(iface_name_id).cgen_raw_app_valid()
	if is_specialized {
		specialized_params, _ := g.tc.specialized_interface_method_signature(iface_name_id, decl_key)
		return specialized_params
	}
	concrete_params := if concrete_key.len > 0 {
		g.tc.fn_param_types[concrete_key] or { []types.Type{} }
	} else {
		[]types.Type{}
	}
	mut decl_has_generic := false
	mut generic_params_use_pointer_abi := true
	for i, param in decl_params {
		if g.type_contains_generic_placeholder(param) {
			decl_has_generic = true
			// A generic interface has one runtime box for every specialization.
			// Generic parameters passed through pointers therefore need one stable
			// erased ABI instead of inheriting the first discovered implementer's
			// concrete pointer type. `void *` is lossless for every such parameter;
			// by-value generic parameters still require a concrete ABI below.
			if i > 0 && param !is types.Pointer {
				generic_params_use_pointer_abi = false
			}
		}
	}
	if concrete_params.len > 0 && ((decl_has_generic && !generic_params_use_pointer_abi)
		|| decl_params.len == 0 || decl_params.len != concrete_params.len) {
		return concrete_params
	}
	return decl_params
}

fn (mut g FlatGen) collect_ierror_method_emit_names(impls []u32, include_free bool) {
	for concrete in impls {
		for method in ['msg', 'code', 'free'] {
			if method == 'free' && !include_free {
				continue
			}
			call := g.ierror_method_call(concrete, method) or { continue }
			g.add_ierror_method_emit_name(call.method_name)
		}
	}
}

fn (mut g FlatGen) add_ierror_method_emit_name(name string) {
	if name.len == 0 {
		return
	}
	g.ierror_method_emit_names[name] = true
	lowered := g.cname(name)
	if lowered != name {
		g.ierror_method_emit_names[lowered] = true
	}
}

// iface_type_id returns the dispatch ID for the interface and concrete source spelling IDs,
// or 0 when the concrete type does not implement the interface.
fn (g &FlatGen) iface_type_id(iface_id u32, concrete_id u32) int {
	return g.iface_type_ids[interface_dispatch_boxed_type_key(iface_id, concrete_id)] or { 0 }
}

// iface_type_id_for_pattern resolves a pattern source spelling to its runtime dispatch ID.
fn (g &FlatGen) iface_type_id_for_pattern(iface_id u32, pattern_id u32) int {
	pattern_short_id := flat.source_type_syntax(pattern_id).unqualified()
	pattern_key_id := if flat.source_type_shape(pattern_id).has(.dotted)
		&& types.is_builtin_type_name_id(pattern_short_id) {
		pattern_short_id
	} else {
		pattern_id
	}
	id := g.iface_type_id(iface_id, pattern_key_id)
	if id != 0 {
		return id
	}
	qpattern_id := g.tc.qualify_type_name(pattern_key_id)
	if qpattern_id != pattern_key_id {
		qid := g.iface_type_id(iface_id, qpattern_id)
		if qid != 0 {
			return qid
		}
	}
	if flat.source_type_shape(pattern_key_id).has(.dotted) {
		return 0
	}
	mut found := 0
	for concrete_id in g.iface_impls[iface_id] or { []u32{} } {
		if flat.source_type_syntax(concrete_id).unqualified() != pattern_key_id {
			continue
		}
		cid := g.iface_type_id(iface_id, concrete_id)
		if cid == 0 {
			continue
		}
		if found != 0 {
			return 0
		}
		found = cid
	}
	return found
}

// ierror_interface_name finds the registered IError source spelling ID.
fn (g &FlatGen) ierror_interface_name() ?u32 {
	if cgen_ierror_type_name_id in g.interfaces {
		return cgen_ierror_type_name_id
	}
	if cgen_builtin_ierror_type_name_id in g.interfaces {
		return cgen_builtin_ierror_type_name_id
	}
	for name, _ in g.interfaces {
		if g.is_ierror_type_name(name) {
			return name
		}
	}
	return none
}

fn (g &FlatGen) is_ierror_type_name(name_id u32) bool {
	_ = g
	return name_id == cgen_ierror_type_name_id || name_id == cgen_builtin_ierror_type_name_id
}

fn (mut g FlatGen) gen_ierror_dynamic_method_expr(id flat.NodeId, typ types.Type, method string) {
	tmp := g.tmp_count
	g.tmp_count++
	g.write('({ IError _ierror_${method}${tmp} = ')
	if typ is types.Pointer {
		g.write('*')
	}
	g.gen_expr(id)
	g.write('; IError__${method}(&_ierror_${method}${tmp}); })')
}

fn (g &FlatGen) ierror_direct_method_name(concrete_id u32, method string) ?string {
	concrete := flat.source_type_name(concrete_id)
	direct := '${concrete}.${method}'
	if g.ierror_method_signature_matches(direct, concrete_id, method) {
		return direct
	}
	qconcrete_id := g.tc.qualify_type_name(concrete_id)
	if qconcrete_id != concrete_id {
		qdirect := '${flat.source_type_name(qconcrete_id)}.${method}'
		if g.ierror_method_signature_matches(qdirect, qconcrete_id, method) {
			return qdirect
		}
	}
	// The signature index also knows aliases and the spellings a generic
	// specialization registers (`GFail[Array_int].msg` for `GFail[[]int]`). It
	// can return a promoted method; the receiver check rejects that one.
	if key := g.tc.concrete_method_signature_key(concrete_id, method) {
		if g.ierror_method_signature_matches(key, concrete_id, method) {
			return key
		}
	}
	return none
}

fn (g &FlatGen) ierror_method_signature_matches(name string, concrete_id u32, method string) bool {
	params := g.tc.fn_param_types[name] or { return false }
	if params.len != 1 {
		return false
	}
	ret := g.tc.fn_ret_types[name] or { return false }
	if !g.ierror_method_return_matches(method, ret) {
		return false
	}
	receiver := g.ierror_clean_type(params[0])
	expected := g.ierror_clean_type(g.tc.parse_canonical_type(concrete_id))
	return g.type_names_match(receiver, expected)
}

fn (g &FlatGen) ierror_method_return_matches(method string, ret &types.Type) bool {
	clean := if ret is types.Alias { ret.base_type } else { ret }
	return match method {
		'msg' { clean is types.String }
		'code' { clean.source_type_id() == flat.source_type_int }
		'free' { clean is types.Void }
		else { false }
	}
}

fn (g &FlatGen) ierror_clean_type(typ types.Type) types.Type {
	clean0 := types.unwrap_pointer(typ)
	return *types.unalias_type(&clean0)
}

struct IErrorMethodCall {
	method_name string
	path        []types.StructField
}

fn (g &FlatGen) ierror_method_call(concrete_id u32, method string) ?IErrorMethodCall {
	if direct := g.ierror_direct_method_name(concrete_id, method) {
		return IErrorMethodCall{
			method_name: direct
		}
	}
	mut seen := map[u32]bool{}
	return g.ierror_promoted_method_call(concrete_id, method, mut seen)
}

fn (g &FlatGen) ierror_promoted_method_call(concrete_id u32, method string, mut seen map[u32]bool) ?IErrorMethodCall {
	if concrete_id in seen {
		return none
	}
	seen[concrete_id] = true
	for field in g.struct_embedded_fields(concrete_id) {
		embedded_name := g.embedded_field_type_name(field)
		if embedded_name == 0 {
			continue
		}
		if direct := g.ierror_direct_method_name(embedded_name, method) {
			return IErrorMethodCall{
				method_name: direct
				path:        [field]
			}
		}
		if nested := g.ierror_promoted_method_call(embedded_name, method, mut seen) {
			mut path := [field]
			path << nested.path
			return IErrorMethodCall{
				method_name: nested.method_name
				path:        path
			}
		}
	}
	return none
}

fn (g &FlatGen) ierror_method_receiver_expr(concrete_id u32, path []types.StructField, recv_is_ptr bool) string {
	concrete_ct := g.interface_concrete_storage_c_type(concrete_id)
	object := '(${concrete_ct}*)i->_object'
	if path.len == 0 {
		return if recv_is_ptr { object } else { '*${object}' }
	}
	mut access := object
	mut access_is_ptr := true
	for field in path {
		op := if access_is_ptr { '->' } else { '.' }
		access = '(${access})${op}${c_field_name(field.name)}'
		access_is_ptr = field.typ is types.Pointer
	}
	if access_is_ptr == recv_is_ptr {
		return access
	}
	return if recv_is_ptr { '&(${access})' } else { '*(${access})' }
}

fn (g &FlatGen) type_can_box_as_ierror(concrete_id u32) bool {
	return g.tc.named_type_compatible_with_ierror(concrete_id)
}

fn (g &FlatGen) ierror_concrete_name(t &types.Type) ?u32 {
	clean := g.ierror_payload_concrete_type(t)
	if clean !is types.Struct && clean !is types.Alias && clean !is types.Enum {
		return none
	}
	iface_id := g.ierror_interface_name() or { return none }
	name_id := clean.source_type_id()
	scoped_name_id := g.tc.resolve_ierror_payload_name(name_id)
	if scoped_name_id != name_id && g.iface_type_id(iface_id, scoped_name_id) != 0 {
		return scoped_name_id
	}
	if g.iface_type_id(iface_id, name_id) != 0 {
		return name_id
	}
	qname_id := g.tc.qualify_type_name(name_id)
	if qname_id != name_id && g.iface_type_id(iface_id, qname_id) != 0 {
		return qname_id
	}
	return none
}

fn (g &FlatGen) ierror_payload_concrete_type(t types.Type) types.Type {
	mut clean := t
	mut seen := map[u32]bool{}
	for {
		clean = types.unwrap_pointer(clean)
		if clean is types.Alias {
			if g.type_can_box_as_ierror(clean.source_type_id()) {
				return clean
			}
			if seen[clean.source_type_id()] {
				return clean
			}
			seen[clean.source_type_id()] = true
			clean = clean.base_type
			continue
		}
		return clean
	}
	return clean
}

fn (g &FlatGen) ierror_type_id_for_pattern(pattern_id u32) int {
	iface := g.ierror_interface_name() or { return 0 }
	return g.iface_type_id_for_pattern(iface, pattern_id)
}

fn (g &FlatGen) should_emit_ierror_method(name string, qname string) bool {
	if g.ierror_method_emit_names.len == 0 {
		return false
	}
	if name in g.ierror_method_emit_names || qname in g.ierror_method_emit_names {
		return true
	}
	return g.cname(qname) in g.ierror_method_emit_names
}

fn (mut g FlatGen) gen_ierror_from_expr(id flat.NodeId) bool {
	s := g.ierror_from_expr_string(id) or { return false }
	g.write(s)
	return true
}

fn (mut g FlatGen) ierror_none_literal_string() string {
	type_id := g.ierror_type_id_for_pattern(flat.source_type_id('None__'))
	if g.ccompiler == 'cplusplus' {
		return g.cpp_ierror_initializer('memdup(&(None__){E_STRUCT}, sizeof(None__))', type_id, true)
	}
	return '(IError){._typ = ${type_id}, ._object = memdup(&(None__){E_STRUCT}, sizeof(None__)), ._object_is_boxed = true}'
}

fn (mut g FlatGen) ierror_from_expr_string(id flat.NodeId) ?string {
	node := g.a.nodes[int(id)]
	mut actual := *g.usable_expr_type(id)
	if node.kind == .struct_init && node.source_value_id() != 0 {
		// A concrete error returned from a result function can carry the surrounding
		// result type as its node annotation. The literal name still identifies the
		// concrete IError implementation that must be boxed.
		actual = g.tc.parse_type(node.source_value_id())
	} else if node.kind == .ident {
		if param_type := g.current_param_type(node.value) {
			actual = param_type
		} else if param_type := g.cur_param_types[node.value] {
			actual = param_type
		}
	}
	return g.ierror_from_expr_string_with_type(id, actual)
}

fn (mut g FlatGen) ierror_from_expr_string_with_type(id flat.NodeId, actual types.Type) ?string {
	node := g.a.nodes[int(id)]
	concrete_id := g.ierror_concrete_name(actual) or { return none }
	iface := g.ierror_interface_name() or { return none }
	type_id := g.iface_type_id(iface, concrete_id)
	if type_id == 0 {
		return none
	}
	expr := g.expr_to_string(id)
	concrete_ct := g.interface_concrete_storage_c_type(concrete_id)
	pointer_object_is_owned := actual is types.Pointer
		&& g.ierror_pointer_payload_creates_owned_object(node)
	object := if actual is types.Pointer {
		if g.ierror_pointer_payload_needs_heap_copy(node)
			|| g.ierror_pointer_payload_alias_needs_heap_copy(node) {
			'memdup(${expr}, sizeof(${concrete_ct}))'
		} else {
			expr
		}
	} else {
		'memdup(${g.cpp_copy_source('(${concrete_ct}[]){${expr}}')}, sizeof(${concrete_ct}))'
	}
	boxed := pointer_object_is_owned || object.starts_with('memdup(')
	if g.ccompiler == 'cplusplus' {
		return g.cpp_ierror_initializer(object, type_id, boxed)
	}
	return '(IError){._typ = ${type_id}, ._object = ${object}, ._object_is_boxed = ${boxed}}'
}

// ierror_pointer_payload_creates_owned_object reports pointer expressions whose C
// lowering allocates independent storage. Result/interface destruction must release
// these objects even though ordinary pointer-backed interface values are borrowed.
fn (g &FlatGen) ierror_pointer_payload_creates_owned_object(node flat.Node) bool {
	clean := g.ierror_pointer_payload_unwrapped_node(node)
	if clean.kind != .prefix || clean.op != .amp || clean.children_count == 0 {
		return false
	}
	child := g.ierror_pointer_payload_unwrapped_node(g.a.nodes[int(g.a.child(&clean, 0))])
	return child.kind in [.struct_init, .assoc]
}

fn (g &FlatGen) ierror_pointer_payload_needs_heap_copy(node flat.Node) bool {
	root := g.ierror_pointer_payload_address_root(node, false) or { return false }
	return g.ierror_pointer_payload_root_needs_heap_copy(root)
}

fn (g &FlatGen) ierror_stack_subobject_address_needs_heap_copy(node flat.Node) bool {
	root := g.ierror_pointer_payload_address_root(node, true) or { return false }
	return g.ierror_pointer_payload_root_needs_heap_copy(root)
}

fn (g &FlatGen) ierror_pointer_payload_expr_needs_heap_copy(node flat.Node) bool {
	clean := g.ierror_pointer_payload_unwrapped_node(node)
	if g.ierror_pointer_payload_needs_heap_copy(clean) {
		return true
	}
	if !g.tracks_ierror_pointer_alias() {
		// The remaining rules only read the alias entries.
		return false
	}
	if g.ierror_array_get_pointer_alias_needs_copy(clean) {
		return true
	}
	if clean.kind == .ident {
		return g.ierror_pointer_alias_needs_copy(clean.value)
	}
	return false
}

fn (g &FlatGen) ierror_pointer_payload_alias_needs_heap_copy(node flat.Node) bool {
	clean := g.ierror_pointer_payload_unwrapped_node(node)
	return clean.kind == .ident && g.cur_scope_has_local_name(clean.value)
		&& g.ierror_pointer_alias_needs_copy(clean.value)
}

fn (g &FlatGen) ierror_array_get_pointer_alias_needs_copy(node flat.Node) bool {
	base_name := g.ierror_array_get_base_name(node) or { return false }
	return g.ierror_pointer_alias_needs_copy(base_name)
}

fn (g &FlatGen) ierror_array_get_base_name(node flat.Node) ?string {
	mut clean := g.ierror_pointer_payload_unwrapped_node(node)
	if clean.kind == .prefix && clean.op == .mul && clean.children_count > 0 {
		clean = g.ierror_pointer_payload_unwrapped_node(g.a.nodes[int(g.a.child(&clean, 0))])
	}
	// Lowered array loops use an in-range index instead of an array_get call.
	// Both forms must propagate the container's stack pointer aliases.
	if (clean.kind != .call && !clean.is_in_range_index()) || clean.children_count < 2 {
		return none
	}
	// Check the cheap base shape before resolving the call target name.
	base_pos := if clean.kind == .index { 0 } else { 1 }
	base := g.ierror_pointer_payload_unwrapped_node(g.a.nodes[int(g.a.child(&clean, base_pos))])
	if base.kind != .ident || base.value.len == 0 {
		return none
	}
	if clean.kind == .index {
		return base.value
	}
	target := g.call_target_name(g.a.child(&clean, 0))
	if target !in ['array_get', 'array__get'] {
		return none
	}
	return base.value
}

fn (g &FlatGen) ierror_pointer_alias_name_from_addr(node flat.Node) ?string {
	clean := g.ierror_pointer_payload_unwrapped_node(node)
	if clean.kind == .ident && clean.value.len > 0 {
		return clean.value
	}
	if clean.kind == .prefix && clean.op == .amp && clean.children_count > 0 {
		child := g.ierror_pointer_payload_unwrapped_node(g.a.nodes[int(g.a.child(&clean, 0))])
		if child.kind == .ident && child.value.len > 0 {
			return child.value
		}
	}
	return none
}

fn (g &FlatGen) ierror_pointer_payload_address_root(node flat.Node, require_subobject bool) ?flat.Node {
	clean_node := g.ierror_pointer_payload_unwrapped_node(node)
	if clean_node.kind != .prefix || clean_node.op != .amp || clean_node.children_count == 0 {
		return none
	}
	mut child_id := g.a.child(&clean_node, 0)
	mut saw_subobject := false
	for {
		child := g.ierror_pointer_payload_unwrapped_node(g.a.nodes[int(child_id)])
		if child.kind !in [.selector, .index] || child.children_count == 0 {
			break
		}
		saw_subobject = true
		child_id = g.a.child(&child, 0)
	}
	if require_subobject && !saw_subobject {
		return none
	}
	root := g.ierror_pointer_payload_unwrapped_node(g.a.nodes[int(child_id)])
	if root.kind != .ident {
		return none
	}
	return root
}

fn (g &FlatGen) ierror_pointer_payload_unwrapped_node(node flat.Node) flat.Node {
	mut cur := node
	for cur.kind in [.paren, .expr_stmt, .cast_expr, .as_expr] && cur.children_count > 0 {
		cur = g.a.nodes[int(g.a.child(&cur, 0))]
	}
	return cur
}

fn (g &FlatGen) ierror_pointer_payload_root_needs_heap_copy(root flat.Node) bool {
	if param_type := g.current_param_type(root.value) {
		return param_type !is types.Pointer
	}
	if param_type := g.cur_param_types[root.value] {
		return param_type !is types.Pointer
	}
	if local_type := g.tc.cur_scope.lookup_id(root.name_id()) {
		if local_type is types.Pointer && g.ierror_local_pointer_is_owned(root.value) {
			return true
		}
		return local_type !is types.Pointer
	}
	return false
}

// iface_type_id_for_concrete resolves the dispatch id for a boxed concrete
// type, including alias implementers. The checker normalizes alias-typed
// values to their base type (`p := Puppy{}` annotates `p` as `Dog`), so when
// the direct lookup fails, fall back to the alias's base type, and from a base
// type to the single alias implementer that resolves to it (if unambiguous).
fn (g &FlatGen) iface_type_id_for_concrete(iface_id u32, concrete types.Type) int {
	concrete_name_id := concrete.source_type_id()
	mut id := g.iface_type_id(iface_id, concrete_name_id)
	if id != 0 {
		return id
	}
	// A generic argument that is a main type is locked as `main.T` in some
	// stages, while the dispatch table keeps its canonical bare spelling.
	unlocked_name_id := flat.source_type_syntax(concrete_name_id).main_unlocked()
	if unlocked_name_id != concrete_name_id {
		id = g.iface_type_id(iface_id, unlocked_name_id)
		if id != 0 {
			return id
		}
	}
	if concrete is types.Array {
		id = g.iface_type_id(iface_id, flat.source_type_id('array'))
		if id != 0 {
			return id
		}
	}
	if concrete is types.Map {
		id = g.iface_type_id(iface_id, flat.source_type_id('map'))
		if id != 0 {
			return id
		}
	}
	if flat.source_type_query(concrete_name_id).has(.main_prefix) || flat.source_type_syntax(concrete_name_id).builtin_prefix() {
		id = g.iface_type_id(iface_id, flat.source_type_syntax(concrete_name_id).unqualified())
		if id != 0 {
			return id
		}
	}
	if concrete is types.Alias {
		id = g.iface_type_id(iface_id, concrete.base_type.source_type_id())
		if id != 0 {
			return id
		}
	}
	mut alias_id := 0
	mut matches := 0
	for impl_id in g.iface_impls[iface_id] or { []u32{} } {
		target_id := g.tc.type_aliases.type_id(impl_id) or { continue }
		if target_id == concrete_name_id
			|| g.tc.qualify_type_name(target_id) == g.tc.qualify_type_name(concrete_name_id) {
			alias_id = g.iface_type_id(iface_id, impl_id)
			matches++
		}
	}
	if matches == 1 {
		return alias_id
	}
	return 0
}

fn (mut g FlatGen) gen_interface_value_expr(id flat.NodeId, expected types.Type) bool {
	iface_type := unalias_type(expected)
	if iface_type !is types.Interface {
		return false
	}
	iface := iface_type as types.Interface
	if g.interface_expr_is_bare_nil(id) {
		// Initializing the bitfields alone leaves the upper bytes of the pointer-sized
		// metadata union unspecified. Keep the nil expression's block effects while
		// clearing the entire metadata word.
		ct := g.tc.c_type(iface_type)
		g.write('(${ct}){._object = ')
		g.gen_expr(id)
		g.write(', ._interface_meta = NULL}')
		return true
	}
	if g.is_ierror_type_name(iface.source_type_id()) {
		if s := g.ierror_from_expr_string(id) {
			g.write(s)
			return true
		}
	}
	node := g.a.nodes[int(id)]
	mut actual := g.interface_source_type(id)
	if node.kind == .ident {
		if param_type := g.current_param_type(node.value) {
			// A `mut p &T` parameter uses `&&T` storage, but reading `p` yields
			// the semantic `&T` value that is being boxed into the interface.
			actual = if g.current_param_is_mut_pointer(node.value) && param_type is types.Pointer {
				*param_type.base_type
			} else {
				*param_type
			}
		}
	}
	actual_clean := if actual is types.Pointer { *actual.base_type } else { actual }
	actual_base := unalias_type(actual_clean)
	actual_name_id := actual_base.source_type_id()
	if actual_base is types.Interface || actual_name_id == iface.source_type_id()
		|| (flat.source_type_query(actual_name_id).has(.main_prefix) && flat.source_type_syntax(actual_name_id).main_base() == iface.source_type_id())
		|| (flat.source_type_query(iface.source_type_id()).has(.main_prefix) && flat.source_type_syntax(iface.source_type_id()).main_base() == actual_name_id)
		|| g.interface_unknown_qualified_name_matches(actual_name_id, iface.source_type_id()) {
		return false
	}
	if actual_name_id == 0 {
		return false
	}
	// A specialized generic interface return can retain its placeholder's
	// struct-shaped annotation while already using the concrete interface ABI.
	// Equal language type names mean no concrete-to-interface boxing is needed.
	if actual_name_id == iface.source_type_id() {
		return false
	}
	type_id := g.iface_type_id_for_concrete(iface.source_type_id(), actual_clean)
	ct := g.tc.c_type(types.Type(iface))
	fields := g.interface_cached_fields(iface.source_type_id())
	concrete_ct := g.tc.c_type(actual_base)
	if concrete_ct == ct {
		return false
	}
	if fields.len > 0 {
		tmp := g.tmp_count
		g.tmp_count++
		if actual is types.Pointer {
			g.write('({ ${concrete_ct}* _iface${tmp} = ')
			g.gen_expr(id)
			g.write('; (${ct}){._typ = ${type_id}, ._object = _iface${tmp}, ._object_is_boxed = false')
			for field in fields {
				field_ct := g.tc.c_type(field.typ)
				field_name := g.cname(field.name)
				g.write(', .${field_name} = _iface${tmp} ? _iface${tmp}->${field_name} : (${field_ct}){0}')
			}
			g.write('}; })')
		} else {
			g.write('({ ${concrete_ct} _iface${tmp} = ')
			g.gen_expr(id)
			g.write('; (${ct}){._typ = ${type_id}, ._object = memdup(&_iface${tmp}, sizeof(${concrete_ct})), ._object_is_boxed = true')
			for field in fields {
				g.write(', .${g.cname(field.name)} = _iface${tmp}.${g.cname(field.name)}')
			}
			g.write('}; })')
		}
		return true
	}
	g.write('(${ct}){._typ = ${type_id}, ._object = ')
	if actual is types.Pointer {
		g.gen_expr(id)
		g.write(', ._object_is_boxed = false')
	} else if node.kind in [.ident, .selector, .index] {
		g.write('memdup(&')
		g.gen_expr(id)
		g.write(', sizeof(${concrete_ct})), ._object_is_boxed = true')
	} else {
		g.write('memdup((${concrete_ct}[]){')
		g.gen_expr(id)
		g.write('}, sizeof(${concrete_ct})), ._object_is_boxed = true')
	}
	g.write('}')
	return true
}

fn (g &FlatGen) interface_expr_is_bare_nil(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	match node.kind {
		.nil_literal {
			return true
		}
		.paren, .expr_stmt {
			return node.children_count == 1
				&& g.interface_expr_is_bare_nil(g.a.child(&node, 0))
		}
		.block {
			return node.children_count > 0
				&& g.interface_expr_is_bare_nil(g.a.child(&node, node.children_count - 1))
		}
		else {
			return false
		}
	}
}

fn (mut g FlatGen) gen_interface_pointer_value_expr(id flat.NodeId, expected types.Type) bool {
	ptr_type := if expected is types.Pointer {
		expected
	} else {
		return false
	}
	mut iface_type := unalias_type(ptr_type.base_type)
	if iface_type is types.Alias {
		iface_type = unalias_type(iface_type.base_type)
	}
	if iface_type !is types.Interface {
		return false
	}
	ct := g.tc.c_type(iface_type)
	if g.expr_is_nil_value(id) {
		g.write('(${ct}*)')
		g.gen_expr(id)
		return true
	}
	actual := unalias_type(g.interface_source_type(id))
	if actual is types.Nil || actual is types.Void
		|| (actual is types.Pointer && unalias_type(actual.base_type) is types.Void) {
		g.write('(${ct}*)')
		g.gen_expr(id)
		return true
	}
	if actual is types.Pointer && unalias_type(actual.base_type) is types.Interface {
		return false
	}
	iface_value := g.interface_value_to_string(id, iface_type)
	if iface_value.len == 0 {
		return false
	}
	tmp := g.tmp_count
	g.tmp_count++
	g.write('({ ${ct} _iface_ptr${tmp} = ${iface_value}; (${ct}*)memdup(&_iface_ptr${tmp}, sizeof(${ct})); })')
	return true
}

fn (mut g FlatGen) interface_source_type(id flat.NodeId) types.Type {
	node := g.a.node(id)
	if node.kind == .ident {
		if local_type := g.local_ident_type(node.value) {
			return local_type
		}
		if param_type := g.current_param_type(node.value) {
			return *param_type
		}
	}
	if node.kind == .ident && g.current_param_type(node.value) == none
		&& !g.cur_scope_has_local_name(node.value) {
		current_global_name := qualify_name_in_module(g.tc.cur_module, node.value)
		if typ := g.global_types[current_global_name] {
			return typ
		}
		const_name := g.const_ref_name_from_node(node)
		if const_name.len > 0 {
			if typ := g.tc.const_types[const_name] {
				return typ
			}
		}
	}
	return *g.usable_expr_type(id)
}

fn (g &FlatGen) interface_unknown_qualified_name_matches(actual_name_id u32, iface_name_id u32) bool {
	if !flat.source_type_shape(actual_name_id).has(.dotted)
		|| flat.source_type_syntax(actual_name_id).unqualified() != flat.source_type_syntax(iface_name_id).unqualified() {
		return false
	}
	actual_known := actual_name_id in g.tc.structs || actual_name_id in g.tc.interface_names
		|| g.tc.type_aliases.contains(actual_name_id) || g.tc.sum_types.contains(actual_name_id)
	if actual_known {
		return false
	}
	return iface_name_id in g.tc.interface_names
		|| g.tc.qualify_type_name(iface_name_id) in g.tc.interface_names
}

// is_interface_type_name reports whether is interface type name applies in c.
fn (g &FlatGen) is_interface_type_name(name_id u32) bool {
	syntax := flat.source_type_syntax(name_id)
	clean_id := if syntax.cgen_raw_app_valid() { syntax.cgen_raw_app_base() } else { name_id }
	return clean_id in g.interfaces || g.tc.qualify_type_name(clean_id) in g.interfaces
}

// has_ierror_interface reports whether has ierror interface applies in c.
fn (g &FlatGen) has_ierror_interface() bool {
	for name, _ in g.interfaces {
		if g.is_ierror_type_name(name) {
			return true
		}
	}
	return false
}

// interface_init_typ_id computes the `_typ` dispatch id for a boxed interface
// literal by recovering the concrete type from its `_object` field.
fn (g &FlatGen) interface_init_typ_id(node flat.Node) ?int {
	raw_iface_id := node.source_value_id()
	iface_id := if raw_iface_id in g.interfaces {
		raw_iface_id
	} else {
		g.tc.qualify_type_name(raw_iface_id)
	}
	for i in 0 .. node.children_count {
		field := g.a.child_node(&node, i)
		if field.kind == .field_init && field.value == '_object' && field.children_count > 0 {
			obj_id := g.a.child(field, 0)
			obj_node := g.a.node(obj_id)
			mut obj_type := g.tc.resolve_type(obj_id)
			if obj_node.kind == .ident && g.current_param_is_mut_pointer(obj_node.value)
				&& obj_type is types.Pointer {
				obj_type = obj_type.base_type
			}
			concrete := types.unwrap_pointer(obj_type)
			for candidate in g.interface_semantic_application_candidates(iface_id, concrete.source_type_id()) {
				id := g.iface_type_id_for_concrete(candidate, concrete)
				if id != 0 {
					return id
				}
			}
			return none
		}
	}
	return none
}

// interface_init_object_is_boxed reports whether an interface literal's `_object`
// field owns a heap copy produced by memdup rather than borrowing a concrete pointer.
fn (g &FlatGen) interface_init_object_is_boxed(node flat.Node) bool {
	for i in 0 .. node.children_count {
		field := g.a.child_node(&node, i)
		if field.kind == .field_init && field.value == '_object' && field.children_count > 0 {
			return g.interface_object_expr_is_boxed(g.a.child(field, 0))
		}
	}
	return false
}

fn (g &FlatGen) interface_object_expr_is_boxed(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	if node.kind == .call && node.children_count > 0 {
		callee := g.a.child_node(&node, 0)
		return callee.kind == .ident && callee.value == 'memdup'
	}
	if node.kind in [.cast_expr, .paren, .expr_stmt] && node.children_count > 0 {
		return g.interface_object_expr_is_boxed(g.a.child(&node, 0))
	}
	return false
}

// interface_method_stubs emits a dispatch function for every abstract interface
// method: it switches on the boxed value's `_typ` and forwards to the concrete
// implementation, passing `_object` as the receiver. Interfaces with no known
// implementers (and the special builtin `IError`) fall back to a panic stub.
fn (mut g FlatGen) interface_method_stubs() {
	// `interface_method_forward_decls` has already declared every dispatch stub.
	// Recomputing the declarations here can observe a different current-module
	// context after `_vinit` generation and give a generic interface placeholder a
	// different C signature from its specialized forward declaration.
	for iface_name_id, methods in g.interfaces {
		iface_name := flat.source_type_name(iface_name_id)
		cn := g.cname(iface_name)
		if g.is_ierror_type_name(iface_name_id)
			&& (g.cache_split || g.should_emit_interface_dispatch(iface_name_id, 'free')) {
			if g.cache_split {
				g.writeln('/* V3CACHE_MODULE main */')
			}
			g.gen_ierror_free_dispatch(iface_name_id)
		}
		for method in methods {
			if !g.should_emit_interface_dispatch(iface_name_id, method) {
				continue
			}
			if g.cache_split {
				// Dispatch tables depend on the concrete implementations in the
				// current program, so they belong beside main instead of in the
				// source-stable object that owns the interface declaration.
				g.writeln('/* V3CACHE_MODULE main */')
			}
			g.gen_interface_dispatch(iface_name_id, cn, method)
		}
	}
	g.interface_exports_table()
	if g.interfaces.len > 0 {
		g.writeln('')
	}
}

fn (mut g FlatGen) interface_method_forward_decls() {
	for iface_name_id, methods in g.interfaces {
		iface_name := flat.source_type_name(iface_name_id)
		cn := g.cname(iface_name)
		if g.is_ierror_type_name(iface_name_id)
			&& (g.cache_split || g.should_emit_interface_dispatch(iface_name_id, 'free')) {
			g.writeln('void IError__free(IError* i);')
			g.ierror_dispatch_target_forward_decls(iface_name_id, 'free', 'void')
		}
		for method in methods {
			if !g.should_emit_interface_dispatch(iface_name_id, method) {
				continue
			}
			if cn == 'IError' {
				ret_ct := if method == 'code' { g.int_ct } else { 'string' }
				g.writeln('${ret_ct} ${cn}__${method}(${cn}* i);')
				if g.cache_split {
					g.ierror_dispatch_target_forward_decls(iface_name_id, method, ret_ct)
				}
				continue
			}
			mname := '${iface_name}.${method}'
			decl_key := g.interface_method_signature_key(iface_name_id, method) or { mname }
			impls := g.iface_impls[iface_name_id] or { []u32{} }
			mut sig_key := ''
			for concrete_id in impls {
				concrete := flat.source_type_name(concrete_id)
				candidate := '${concrete}.${method}'
				if candidate in g.tc.fn_param_types {
					sig_key = candidate
					break
				}
			}
			ret_type := g.interface_dispatch_return_type(iface_name_id, decl_key, sig_key)
			sig_params := g.interface_dispatch_param_types(iface_name_id, decl_key, sig_key)
			storage_cn := g.interface_storage_c_name(iface_name_id)
			g.write('${g.interface_dispatch_linkage()}${g.fn_return_type_name(ret_type)} ${g.cname(mname)}(${storage_cn}* i')
			for pi := 1; pi < sig_params.len; pi++ {
				pct := g.interface_dispatch_param_c_type(sig_params[pi])
				g.write(', ${pct} _a${pi - 1}')
			}
			g.writeln(');')
		}
	}
	if g.interfaces.len > 0 {
		g.writeln('')
	}
}

// Manual error cleanup owns the pointed-to allocation, even for pointer-backed
// interfaces. Preserve the shared sentinels and invoke the concrete free method
// before releasing the box. This dispatcher must be generated for each program.
fn (mut g FlatGen) gen_ierror_free_dispatch(iface_name_id u32) {
	// The dispatcher can precede the sentinel definitions. Clang requires their
	// object linkage on the first declaration, at file scope.
	linkage_attr := g.object_file_variable_linkage()
	g.writeln('${linkage_attr}extern IError builtin__none__;')
	g.writeln('${linkage_attr}extern IError builtin__error_sentinel;')
	g.writeln('void IError__free(IError* i) {')
	g.indent++
	g.writeln('if (i == NULL || i->_object == NULL || i->_object == builtin__none__._object || i->_object == builtin__error_sentinel._object) return;')
	g.writeln('switch (i->_typ) {')
	for concrete_id in g.iface_impls[iface_name_id] or { []u32{} } {
		id := g.iface_type_id(iface_name_id, concrete_id)
		call := g.ierror_method_call(concrete_id, 'free') or { continue }
		if id == 0 {
			continue
		}
		params := g.tc.fn_param_types[call.method_name] or { []types.Type{} }
		recv_is_ptr := params.len > 0 && params[0] is types.Pointer
		recv := g.ierror_method_receiver_expr(concrete_id, call.path, recv_is_ptr)
		g.writeln('case ${id}: ${g.interface_method_call_cname(call.method_name)}(${recv}); break;')
	}
	g.writeln('default: break;')
	g.writeln('}')
	g.writeln(g.ownership_free_call('i->_object'))
	g.writeln('i->_object = NULL;')
	g.writeln('i->_object_is_boxed = false;')
	g.writeln('i->_typ = 0;')
	g.indent--
	g.writeln('}')
}

fn (g &FlatGen) interface_dispatch_linkage() string {
	if g.is_shared && g.target.os != 'windows' {
		if g.ccompiler == 'tinyc' || g.ccompiler.to_lower().contains('tcc') {
			return 'static '
		}
		return '__attribute__((visibility("hidden"))) '
	}
	return ''
}

fn (mut g FlatGen) ierror_dispatch_target_forward_decls(iface_name_id u32, method string, ret_ct string) {
	mut forwarded := map[string]bool{}
	for concrete_id in g.iface_impls[iface_name_id] or { []u32{} } {
		call := g.ierror_method_call(concrete_id, method) or { continue }
		target_c_name := g.interface_method_call_cname(call.method_name)
		if forwarded[target_c_name] {
			continue
		}
		params := g.tc.fn_param_types[call.method_name] or { continue }
		if params.len != 1 {
			continue
		}
		forwarded[target_c_name] = true
		g.writeln('${ret_ct} ${target_c_name}(${g.tc.c_type(params[0])} _recv);')
	}
}

fn (g &FlatGen) should_emit_interface_dispatch(iface_name_id u32, method string) bool {
	iface_name := flat.source_type_name(iface_name_id)
	if g.open_interface_dispatch_needs_specialization(iface_name_id, method) {
		return false
	}
	if g.cache_split {
		// Cached callers can refer to methods of a module rebuilt from source.
		// Keep its dispatchers even when those callers' bodies are unavailable.
		if g.cache_const_modules[iface_name.all_before_last('.')] {
			return true
		}
		decl_key := g.interface_method_signature_key(iface_name_id, method) or { '' }
		if source_file := g.tc.fn_type_files[decl_key] {
			// A cached object can call an interface dispatch from a function body that
			// is absent from its public header. Source declarations still have their
			// bodies available to markused and should obey the ordinary reachability
			// filter below.
			if source_file.ends_with('.vh') {
				return true
			}
		}
	}
	if g.interface_name_is_specialized(iface_name_id) {
		return true
	}
	if !g.has_used_fn_filter() {
		return true
	}
	name := '${iface_name}.${method}'
	if g.used_interface_dispatch_key(name) {
		return true
	}
	if decl_key := g.interface_method_signature_key(iface_name_id, method) {
		if decl_key != name && g.used_interface_dispatch_key(decl_key) {
			return true
		}
		decl_short_name := '${decl_key.all_before_last('.').all_after_last('.')}.${method}'
		if decl_short_name != decl_key && g.interface_dispatch_short_name_allowed(iface_name_id)
			&& g.used_interface_dispatch_key(decl_short_name) {
			return true
		}
	}
	for alias_id in g.interface_alias_names(iface_name_id) {
		alias := flat.source_type_name(alias_id)
		alias_name := '${alias}.${method}'
		if g.used_interface_dispatch_key(alias_name) {
			return true
		}
		short_alias_name := '${flat.source_type_name(flat.source_type_syntax(alias_id).unqualified())}.${method}'
		if short_alias_name != alias_name && g.interface_dispatch_short_name_allowed(alias_id)
			&& g.used_interface_dispatch_key(short_alias_name) {
			return true
		}
	}
	short_name := '${flat.source_type_name(flat.source_type_syntax(iface_name_id).unqualified())}.${method}'
	return short_name != name && g.interface_dispatch_short_name_allowed(iface_name_id)
		&& g.used_interface_dispatch_key(short_name)
}

fn (g &FlatGen) open_interface_dispatch_needs_specialization(iface_name_id u32, method string) bool {
	iface_name := flat.source_type_name(iface_name_id)
	_, _, is_specialized := parse_shared_generic_app_parts(iface_name)
	if is_specialized || (g.tc.interface_generic_params[iface_name_id] or { []u32{} }).len == 0 {
		return false
	}
	decl_key := g.interface_method_signature_key(iface_name_id, method) or { return false }
	if g.type_contains_generic_placeholder(g.tc.fn_ret_types[decl_key] or {
		types.Type(types.void_)
	})
	{
		return true
	}
	params := g.tc.fn_param_types[decl_key] or { return false }
	for i in 1 .. params.len {
		if g.type_contains_generic_placeholder(params[i]) {
			return true
		}
	}
	return false
}

fn (mut g FlatGen) interface_dispatch_signature(iface_name_id u32, cn string, method string) string {
	iface_name := flat.source_type_name(iface_name_id)
	if cn == 'IError' {
		ret_ct := if method == 'code' { g.int_ct } else { 'string' }
		return '${ret_ct} ${cn}__${method}(${cn}* i)'
	}
	mname := '${iface_name}.${method}'
	decl_key := g.interface_method_signature_key(iface_name_id, method) or { mname }
	impls := g.iface_impls[iface_name_id] or { []u32{} }
	mut sig_key := ''
	for concrete_id in impls {
		concrete := flat.source_type_name(concrete_id)
		if concrete_id in g.tc.interface_names {
			continue
		}
		ck := '${concrete}.${method}'
		if ck in g.tc.fn_param_types {
			sig_key = ck
			break
		}
	}
	ret_type := g.interface_dispatch_return_type(iface_name_id, decl_key, sig_key)
	ret_ct := g.fn_return_type_name(ret_type)
	sig_params := g.interface_dispatch_param_types(iface_name_id, decl_key, sig_key)
	storage_cn := g.interface_storage_c_name(iface_name_id)
	mut sig := '${ret_ct} ${g.cname(mname)}(${storage_cn}* i'
	for pi := 1; pi < sig_params.len; pi++ {
		pct := g.interface_dispatch_param_c_type(sig_params[pi])
		sig += ', ${pct} _a${pi - 1}'
	}
	sig += ')'
	return sig
}

fn (g &FlatGen) interface_storage_c_name(iface_name_id u32) string {
	iface_name := flat.source_type_name(iface_name_id)
	base, _, is_generic := parse_shared_generic_app_parts(iface_name)
	return g.cname(if is_generic { base } else { iface_name })
}

fn (g &FlatGen) interface_name_is_specialized(iface_name_id u32) bool {
	iface_name := flat.source_type_name(iface_name_id)
	_, _, is_generic := parse_shared_generic_app_parts(iface_name)
	return is_generic
}

fn (g &FlatGen) interface_alias_names(iface_name_id u32) []u32 {
	mut aliases := []u32{}
	for registry_alias_id, target_id in g.tc.type_aliases.ids {
		if target_id == iface_name_id
			|| g.tc.qualify_type_name(target_id) == iface_name_id {
			aliases << registry_alias_id
		}
	}
	return aliases
}

fn (g &FlatGen) used_interface_dispatch_key(name string) bool {
	return g.used_fn_contains(name) || g.used_fn_contains(g.cname(name))
}

fn (g &FlatGen) interface_dispatch_short_name_allowed(iface_name_id u32) bool {
	return !flat.source_type_shape(iface_name_id).has(.dotted)
}

// gen_interface_dispatch emits interface dispatch output for c.
fn (mut g FlatGen) gen_interface_dispatch(iface_name_id u32, cn string, method string) {
	g.gen_interface_dispatch_with_fallback(iface_name_id, cn, method, true)
}

fn (mut g FlatGen) gen_interface_dispatch_with_fallback(iface_name_id u32, cn string, method string, panic_on_default bool) {
	iface_name := flat.source_type_name(iface_name_id)
	sid := if panic_on_default {
		g.intern_string('interface method ${cn}.${method} not implemented')
	} else {
		-1
	}
	mname := '${iface_name}.${method}'
	decl_key := g.interface_method_signature_key(iface_name_id, method) or { mname }
	impls := g.iface_impls[iface_name_id] or { []u32{} }
	if cn == 'IError' {
		ret_ct := if method == 'code' { g.int_ct } else { 'string' }
		g.writeln('${ret_ct} ${cn}__${method}(${cn}* i) {')
		for concrete_id in impls {
			id := g.iface_type_id(iface_name_id, concrete_id)
			call := g.ierror_method_call(concrete_id, method) or { continue }
			if id == 0 {
				continue
			}
			params := g.tc.fn_param_types[call.method_name] or { []types.Type{} }
			recv_is_ptr := params.len > 0 && params[0] is types.Pointer
			recv := g.ierror_method_receiver_expr(concrete_id, call.path, recv_is_ptr)
			g.writeln('\tif (i->_typ == ${id}) return ${g.interface_method_call_cname(call.method_name)}(${recv});')
		}
		if panic_on_default {
			g.writeln('\tv_panic(_s${sid});')
		}
		g.writeln('\treturn (${ret_ct}){0};')
		g.writeln('}')
		return
	}
	// Interface-declared method signatures store named params unreliably (a named
	// param like `node &ast.Node` can be split into two type-only params). The
	// concrete implementer's method is a real fn_decl with a correctly parsed
	// signature, so derive the dispatch parameter types from the first implementer
	// that has the method. The receiver convention is resolved per implementer.
	mut sig_key := ''
	for concrete_id in impls {
		concrete := flat.source_type_name(concrete_id)
		ck := '${concrete}.${method}'
		if ck in g.tc.fn_param_types {
			sig_key = ck
			break
		}
	}
	ret_type := g.interface_dispatch_return_type(iface_name_id, decl_key, sig_key)
	// Use the ABI return type, not the bare value type: a fixed-array return is its `_v_ret_*`
	// wrapper struct (a C function cannot return an array by value), matching what the concrete
	// implementer's method returns and what the call site unwraps.
	ret_ct := g.fn_return_type_name(ret_type)
	mut sig_params := g.interface_dispatch_param_types(iface_name_id, decl_key, sig_key)
	mut arg_names := []string{}
	storage_cn := g.interface_storage_c_name(iface_name_id)
	g.write('${g.interface_dispatch_linkage()}${ret_ct} ${g.cname(mname)}(${storage_cn}* i')
	for pi := 1; pi < sig_params.len; pi++ {
		pct := g.interface_dispatch_param_c_type(sig_params[pi])
		an := '_a${pi - 1}'
		arg_names << an
		g.write(', ${pct} ${an}')
	}
	g.writeln(') {')
	str_dispatch_is_boxed_only := g.interface_dispatch_can_use_implicit_str(method, ret_ct,
		sig_params)
	mut dispatched_ids := []int{}
	if impls.len > 0 {
		g.writeln('\tswitch (i->_typ) {')
		for concrete_id in impls {
			concrete := flat.source_type_name(concrete_id)
			id := g.iface_type_id(iface_name_id, concrete_id)
			if id == 0 {
				continue
			}
			concrete_type_for_dispatch := g.interface_concrete_type(concrete_id)
			concrete_is_fn_type := g.interface_unaliased_type(concrete_type_for_dispatch) is types.FnType
			if str_dispatch_is_boxed_only && concrete_id !in g.tc.interface_names
				&& !concrete_is_fn_type
				&& !g.interface_boxed_type_marked_for_dispatch(iface_name_id, concrete_id)
				&& !g.interface_method_is_in_cached_module(concrete_id, method) {
				continue
			}
			if concrete_id in g.tc.interface_names {
				decl := g.interface_method_signature_key(concrete_id, method) or { continue }
				// A method found through an embedded interface has a dispatcher of this
				// interface only when it is one of its abstract methods. `IError.str` is
				// a method of IError itself: `ESpeaker { IError }` has no `ESpeaker__str`.
				if decl != '${concrete}.${method}'
					&& method !in g.tc.interface_abstract_method_names(concrete_id) {
					continue
				}
				if !g.interface_dispatch_target_is_emitted('${concrete}.${method}')
					&& !g.interface_dispatch_target_is_emitted(decl) {
					continue
				}
				concrete_params := g.tc.fn_param_types[decl] or { []types.Type{} }
				if !g.interface_dispatch_signature_compatible(decl, ret_type, sig_params) {
					continue
				}
				recv_is_ptr := concrete_params.len > 0
					&& (concrete_params[0] is types.Pointer || indirect_value_parameter(concrete_params[0]))
				recv := if recv_is_ptr {
					'(${g.cname(concrete)}*)i->_object'
				} else {
					'*(${g.cname(concrete)}*)i->_object'
				}
				g.write('\t\tcase ${id}: ')
				dispatched_ids << id
				target_name := '${concrete}.${method}'
				mut call := '${g.cname(target_name)}(${recv}'
				for ai, an in arg_names {
					arg_idx := ai + 1
					concrete_param := if arg_idx < concrete_params.len {
						concrete_params[arg_idx]
					} else {
						types.Type(types.void_)
					}
					dispatch_param := if arg_idx < sig_params.len {
						sig_params[arg_idx]
					} else {
						concrete_param
					}
					if concrete_param is types.Pointer && dispatch_param !is types.Pointer {
						call += ', &${an}'
					} else if concrete_param !is types.Pointer && dispatch_param is types.Pointer {
						call += ', *${an}'
					} else {
						call += ', ${an}'
					}
				}
				call += ')'
				if ret_ct == 'void' {
					g.writeln('${call}; return;')
				} else if g.gen_interface_dispatch_optional_abi_return(call, ret_type, g.tc.fn_ret_types[decl] or {
					ret_type
				})
				{
				} else if g.gen_interface_dispatch_wrapped_return(call, ret_type, g.tc.fn_ret_types[decl] or {
					ret_type
				})
				{
				} else {
					g.writeln('return ${call};')
				}
				continue
			}
			concrete_key := '${concrete}.${method}'
			method_key := g.tc.concrete_method_signature_key(concrete_id, method) or { concrete_key }
			if method_key !in g.tc.fn_param_types
				|| !g.interface_dispatch_target_is_emitted(method_key) {
				if str_dispatch_is_boxed_only {
					mut str_stack := []InterfaceStringifyVisit{}
					if str_expr := g.interface_implicit_str_expr(g.interface_concrete_type(concrete_id),
						g.interface_dispatch_boxed_value_expr(concrete_id), false, mut str_stack)
					{
						g.writeln('\t\tcase ${id}: return ${str_expr};')
						dispatched_ids << id
					}
				}
				continue
			}
			concrete_params := g.tc.fn_param_types[method_key] or { []types.Type{} }
			if !g.interface_dispatch_signature_compatible(method_key, ret_type, sig_params) {
				continue
			}
			recv_is_ptr := concrete_params.len > 0
				&& (concrete_params[0] is types.Pointer || indirect_value_parameter(concrete_params[0]))
			recv := g.interface_dispatch_receiver_expr(concrete_id, concrete_params, recv_is_ptr)
			g.write('\t\tcase ${id}: ')
			dispatched_ids << id
			mut call := '${g.interface_method_call_cname(method_key)}(${recv}'
			for ai, an in arg_names {
				arg_idx := ai + 1
				concrete_param := if arg_idx < concrete_params.len {
					concrete_params[arg_idx]
				} else {
					types.Type(types.void_)
				}
				dispatch_param := if arg_idx < sig_params.len {
					sig_params[arg_idx]
				} else {
					concrete_param
				}
				if concrete_param is types.Pointer && dispatch_param !is types.Pointer {
					call += ', &${an}'
				} else if concrete_param !is types.Pointer && dispatch_param is types.Pointer {
					call += ', *${an}'
				} else if converted := g.interface_arg_conversion_expr(an, dispatch_param,
					concrete_param)
				{
					call += ', ${converted}'
				} else {
					call += ', ${an}'
				}
			}
			call += ')'
			if ret_ct == 'void' {
				g.writeln('${call}; return;')
			} else if g.gen_interface_dispatch_optional_abi_return(call, ret_type, g.tc.fn_ret_types[method_key] or {
				ret_type
			})
			{
			} else if g.gen_interface_dispatch_wrapped_return(call, ret_type, g.tc.fn_ret_types[method_key] or {
				ret_type
			})
			{
			} else {
				g.writeln('return ${call};')
			}
		}
		g.writeln('\t\tdefault: break;')
		g.writeln('\t}')
	}
	if panic_on_default {
		if g.is_shared {
			for id in dispatched_ids {
				g.interface_exports << '\t{"${cn}", "${method}", ${id}u, (void*)${g.cname(mname)}},'
			}
		}
		g.gen_interface_dispatch_export_lookup(cn, method, ret_ct, storage_cn, sig_params,
			arg_names)
		g.writeln('\tv_panic(_s${sid});')
	} else if ret_ct == 'void' {
		g.writeln('\treturn;')
	}
	if ret_ct != 'void' {
		g.writeln('\treturn (${ret_ct}){0};')
	}
	g.writeln('}')
}

// interface_export_find_cname names `dl.interface_export_find` when the program
// can load V shared libraries, whose concrete types it cannot dispatch itself.
fn (g &FlatGen) interface_export_find_cname() ?string {
	name := 'dl.interface_export_find'
	if name !in g.tc.fn_param_types {
		return none
	}
	if g.has_used_fn_filter() && !g.used_interface_dispatch_key(name) {
		return none
	}
	return g.cname(name)
}

// gen_interface_dispatch_export_lookup forwards a type tag that the program does
// not implement to the dispatcher of the loaded shared library that boxed it.
fn (mut g FlatGen) gen_interface_dispatch_export_lookup(cn string, method string, ret_ct string, storage_cn string, sig_params []types.Type, arg_names []string) {
	find_fn := g.interface_export_find_cname() or { return }
	mut param_cts := ['${storage_cn}*']
	for pi := 1; pi < sig_params.len; pi++ {
		param_cts << g.interface_dispatch_param_c_type(sig_params[pi])
	}
	mut args := ['i']
	args << arg_names
	call := '((${ret_ct} (*)(${param_cts.join(', ')}))_export)(${args.join(', ')})'
	g.writeln('\tvoid* _export = ${find_fn}("${cn}", "${method}", i->_typ);')
	g.writeln('\tif (_export != 0) {')
	if ret_ct == 'void' {
		g.writeln('\t\t${call};')
		g.writeln('\t\treturn;')
	} else {
		g.writeln('\t\treturn ${call};')
	}
	g.writeln('\t}')
}

// shared_exports_interface_table reports whether a shared library exports its
// interface dispatchers. It only depends on declarations, so the macOS export
// list can be decided before the dispatchers are generated.
fn (g &FlatGen) shared_exports_interface_table() bool {
	if !g.is_shared {
		return false
	}
	for name, _ in g.interfaces {
		if !g.is_ierror_type_name(name) {
			return true
		}
	}
	return false
}

// interface_exports_table exports the dispatchers of a shared library for the
// program that loads it (see `vlib/dl/interface_exports.c.v`).
fn (mut g FlatGen) interface_exports_table() {
	if !g.shared_exports_interface_table() {
		return
	}
	if g.cache_split {
		g.writeln('/* V3CACHE_MODULE main */')
	}
	g.writeln('struct _v_interface_export { const char* iface; const char* method; u32 typ; void* fn_ptr; };')
	g.writeln('${g.exported_symbol_attribute()}struct _v_interface_export _v_interface_exports[] = {')
	for entry in g.interface_exports {
		g.writeln(entry)
	}
	g.writeln('\t{0, 0, 0u, 0}')
	g.writeln('};')
}

// gen_interface_dispatch_optional_abi_return adapts specialized generic methods
// whose option/result C ABI differs from the interface dispatch ABI.
fn (mut g FlatGen) gen_interface_dispatch_optional_abi_return(call string, expected types.Type, actual types.Type) bool {
	expected_wrapped := optional_result_unalias_type(expected)
	actual_wrapped := optional_result_unalias_type(actual)
	if (expected_wrapped is types.OptionType) != (actual_wrapped is types.OptionType)
		|| (expected_wrapped is types.ResultType) != (actual_wrapped is types.ResultType) {
		return false
	}
	expected_base := interface_dispatch_wrapped_base_type(expected) or { return false }
	actual_base := interface_dispatch_wrapped_base_type(actual) or { return false }
	if expected_base is types.Void || expected_base is types.Unknown || actual_base is types.Void
		|| actual_base is types.Unknown {
		return false
	}
	if !g.type_names_match(actual_base, expected_base)
		&& g.value_c_type(actual_base) != g.value_c_type(expected_base) {
		return false
	}
	expected_ct := g.fn_return_type_name(expected)
	actual_ct := g.fn_return_type_name(actual)
	if actual_ct == expected_ct {
		return false
	}
	converted := g.optional_forward_return_abi_wrap_expr(actual_ct,
		expected_ct, expected_base, call)
	g.writeln('return ${converted};')
	return true
}

// gen_interface_dispatch_wrapped_return adapts an option/result whose successful
// concrete payload implements the interface returned by the dispatch signature.
fn (mut g FlatGen) gen_interface_dispatch_wrapped_return(call string, expected types.Type, actual types.Type) bool {
	if !g.interface_dispatch_wrapped_return_can_adapt(expected, actual) {
		return false
	}
	expected_base := interface_dispatch_wrapped_base_type(expected) or { return false }
	actual_base := interface_dispatch_wrapped_base_type(actual) or { return false }
	expected_iface_type := unalias_type(expected_base)
	if expected_iface_type !is types.Interface {
		return false
	}
	expected_iface := expected_iface_type as types.Interface
	actual_clean := unalias_type(actual_base)
	actual_value := if actual_clean is types.Pointer {
		actual_clean.base_type
	} else {
		actual_clean
	}
	if unalias_type(actual_value) is types.Interface {
		return false
	}
	type_id := g.iface_type_id_for_concrete(expected_iface.source_type_id(), actual_value)
	if type_id == 0 {
		return false
	}
	actual_ct := g.fn_return_type_name(actual)
	expected_ct := g.fn_return_type_name(expected)
	iface_ct := g.tc.c_type(expected_iface_type)
	concrete_ct := g.tc.c_type(actual_value)
	result := g.interface_tmp('iface_result')
	out := g.interface_tmp('iface_result_out')
	g.writeln('{')
	g.writeln('\t\t\t${actual_ct} ${result} = ${call};')
	error_field := g.optional_error_field(expected_ct, result)
	g.writeln('\t\t\tif (!${result}.ok) return (${expected_ct}){.ok = false${error_field}};')
	g.writeln('\t\t\t${expected_ct} ${out} = { .ok = true };')
	g.write('\t\t\t\t${out}.value = (${iface_ct}){._typ = ${type_id}, ._object = ')
	if actual_clean is types.Pointer {
		g.write('${result}.value, ._object_is_boxed = false')
	} else {
		g.write('memdup(&${result}.value, sizeof(${concrete_ct})), ._object_is_boxed = true')
	}
	for field in g.interface_cached_fields(expected_iface.source_type_id()) {
		field_ct := g.tc.c_type(field.typ)
		field_name := g.cname(field.name)
		if actual_clean is types.Pointer {
			g.write(', .${field_name} = ${result}.value ? ${result}.value->${field_name} : (${field_ct}){0}')
		} else {
			g.write(', .${field_name} = ${result}.value.${field_name}')
		}
	}
	g.writeln('};')
	g.writeln('\t\t\treturn ${out};')
	g.writeln('\t\t}')
	return true
}

fn (g &FlatGen) interface_dispatch_wrapped_return_can_adapt(expected &types.Type, actual &types.Type) bool {
	expected_base := interface_dispatch_wrapped_base_type(expected) or { return false }
	actual_base := interface_dispatch_wrapped_base_type(actual) or { return false }
	expected_iface_type := unalias_type(expected_base)
	if expected_iface_type !is types.Interface {
		return false
	}
	expected_iface := expected_iface_type as types.Interface
	actual_clean := unalias_type(actual_base)
	actual_value := if actual_clean is types.Pointer {
		actual_clean.base_type
	} else {
		actual_clean
	}
	if unalias_type(actual_value) is types.Interface {
		return false
	}
	return g.iface_type_id_for_concrete(expected_iface.source_type_id(), actual_value) != 0
}

fn interface_dispatch_wrapped_base_type(typ types.Type) ?types.Type {
	match typ {
		types.OptionType, types.ResultType {
			return *typ.base_type
		}
		else {
			return none
		}
	}
}

fn (mut g FlatGen) interface_dispatch_param_c_type(typ types.Type) string {
	if typ is types.Pointer && g.type_contains_generic_placeholder(typ) {
		return 'void*'
	}
	mut ct := if typ is types.OptionType || typ is types.ResultType {
		g.optional_type_name(typ)
	} else {
		g.parameter_c_type(typ)
	}
	if ct.starts_with('fn_ptr:') {
		ct = g.resolve_fn_ptr_type(ct)
	}
	return ct
}

// interface_dispatch_boxed_type_key retains both complete source spelling IDs.
fn interface_dispatch_boxed_type_key(iface_name_id u32, concrete_type_id u32) u64 {
	return (u64(iface_name_id) << 32) | u64(concrete_type_id)
}

fn (mut g FlatGen) interface_boxed_type_marked_for_dispatch(iface_name_id u32, concrete_id u32) bool {
	g.collect_interface_boxed_types_for_dispatch()
	return g.interface_boxed_type_collected_for_dispatch(iface_name_id, concrete_id)
}

fn (g &FlatGen) interface_boxed_type_collected_for_dispatch(iface_name_id u32, concrete_id u32) bool {
	concrete := flat.source_type_name(concrete_id)
	if g.interface_boxed_types[interface_dispatch_boxed_type_key(iface_name_id, concrete_id)]
		|| g.interface_boxed_types[interface_dispatch_boxed_type_key(iface_name_id, flat.source_type_id(c_name(concrete)))]
		|| g.interface_boxed_types[interface_dispatch_boxed_type_key(iface_name_id, flat.source_type_syntax(concrete_id).unqualified())] {
		return true
	}
	for candidate_id in [concrete_id, g.tc.qualify_type_name(concrete_id)] {
		if target_id := g.tc.type_aliases.type_id(candidate_id) {
			target := flat.source_type_name(target_id)
			if g.interface_boxed_types[interface_dispatch_boxed_type_key(iface_name_id, target_id)]
				|| g.interface_boxed_types[interface_dispatch_boxed_type_key(iface_name_id, flat.source_type_id(c_name(target)))]
				|| g.interface_boxed_types[interface_dispatch_boxed_type_key(iface_name_id, flat.source_type_syntax(target_id).unqualified())] {
				return true
			}
		}
	}
	return false
}

fn (mut g FlatGen) collect_interface_boxed_types_for_dispatch() {
	if g.interface_boxed_types_done {
		return
	}
	g.interface_boxed_types_done = true
	for node_idx in g.interface_boxing_candidate_nodes() {
		node := g.a.nodes[node_idx]
		if node.kind != .struct_init || node.children_count == 0 {
			continue
		}
		iface_name_id := if node.typ in g.interfaces {
			node.typ
		} else if node.source_value_id() in g.interfaces {
			node.source_value_id()
		} else {
			g.tc.qualify_type_name(node.source_value_id())
		}
		if iface_name_id !in g.interfaces {
			continue
		}
		for i in 0 .. node.children_count {
			field := g.a.child_node(&node, i)
			if field.kind != .field_init || field.value != '_object' || field.children_count == 0 {
				continue
			}
			mut obj_type := if field.typ != 0 {
				*g.tc.parse_type(field.typ)
			} else {
				g.tc.resolve_type(g.a.child(field, 0))
			}
			if obj_type is types.Unknown || obj_type is types.Void
				|| (obj_type is types.Pointer && (obj_type.base_type is types.Unknown
					|| obj_type.base_type is types.Void)) {
				obj_type = g.interface_source_type(g.a.child(field, 0))
			}
			concrete := types.unwrap_pointer(obj_type)
			concrete_name_id := concrete.source_type_id()
			if concrete_name_id == 0 {
				continue
			}
			for candidate in g.interface_semantic_application_candidates(iface_name_id, concrete_name_id) {
				g.mark_interface_boxed_type_for_dispatch(candidate, concrete_name_id)
			}
		}
	}
}

// interface_boxing_candidates_in returns, in order, the ids in `ids[start..end]`
// whose node is a struct literal with an `_object` field: the lowered form of an
// interface value, and the only literals collect_interface_boxed_types_for_dispatch
// records. The test is purely structural, so it is safe on any thread.
fn interface_boxing_candidates_in(a &flat.FlatAst, ids []i32, start int, end int) []i32 {
	mut found := []i32{}
	for pos in start .. end {
		node := unsafe { &a.nodes[ids[pos]] }
		if node.kind != .struct_init || node.children_count == 0 {
			continue
		}
		for i in 0 .. node.children_count {
			field := a.child_node(node, i)
			if field.kind == .field_init && field.value == '_object' && field.children_count > 0 {
				found << ids[pos]
				break
			}
		}
	}
	return found
}

fn (g &FlatGen) interface_semantic_application_candidates(iface_name_id u32, _concrete_name_id u32) []u32 {
	mut result := [iface_name_id]
	iface_syntax := flat.source_type_syntax(iface_name_id)
	base := if iface_syntax.cgen_raw_app_valid() {
		iface_syntax.cgen_raw_app_base()
	} else {
		iface_name_id
	}
	base_short := flat.source_type_syntax(base).unqualified()
	for candidate_id, _ in g.interfaces {
		candidate_syntax := flat.source_type_syntax(candidate_id)
		if !candidate_syntax.cgen_raw_app_valid()
			|| flat.source_type_syntax(candidate_syntax.cgen_raw_app_base()).unqualified() != base_short {
			continue
		}
		if candidate_id !in result {
			result << candidate_id
		}
	}
	return result
}

// Explicit cdecl and the default convention have the same ABI, even in nested
// callbacks. Keep their distinct typedefs and compare only the dispatch keys.
fn (mut g FlatGen) interface_callbacks_compatible(actual types.Type, expected types.Type) bool {
	left := g.fn_ptr_signature_type(actual) or { return false }
	if !left.starts_with('fn_ptr:') {
		return false
	}
	right := g.fn_ptr_signature_type(expected) or { return false }
	return left.replace('fn_ptr:[cdecl]', 'fn_ptr:') == right.replace('fn_ptr:[cdecl]', 'fn_ptr:')
}

fn (mut g FlatGen) interface_dispatch_signature_compatible(method_key string, expected_ret types.Type, sig_params []types.Type) bool {
	ret_type := g.tc.fn_ret_types[method_key] or { return false }
	if g.fn_return_type_name(ret_type) != g.fn_return_type_name(expected_ret)
		&& !g.interface_callbacks_compatible(ret_type, expected_ret)
		&& !g.interface_dispatch_wrapped_return_can_adapt(expected_ret, ret_type) {
		return false
	}
	params := g.tc.fn_param_types[method_key] or { return false }
	if params.len != sig_params.len {
		return false
	}
	for i in 1 .. params.len {
		// Type aliases name the same C ABI as their target, even when -autofree
		// emits a distinct typedef for the alias in main.
		param_ct := g.tc.c_type(cgen_unalias_type(params[i]))
		sig_ct := g.tc.c_type(cgen_unalias_type(sig_params[i]))
		if param_ct != sig_ct
			&& !g.interface_callbacks_compatible(params[i], sig_params[i])
			&& g.interface_arg_conversion_expr('_iface_arg', sig_params[i], params[i]) == none {
			return false
		}
	}
	return true
}

fn (mut g FlatGen) mark_interface_boxed_type_for_dispatch(iface_name_id u32, concrete_name_id u32) {
	concrete_name := flat.source_type_name(concrete_name_id)
	g.interface_boxed_types[interface_dispatch_boxed_type_key(iface_name_id, concrete_name_id)] = true
	g.interface_boxed_types[interface_dispatch_boxed_type_key(iface_name_id, flat.source_type_id(c_name(concrete_name)))] = true
	g.interface_boxed_types[interface_dispatch_boxed_type_key(iface_name_id, flat.source_type_syntax(concrete_name_id).unqualified())] = true
}

fn (g &FlatGen) interface_dispatch_can_use_implicit_str(method string, ret_ct string, sig_params []types.Type) bool {
	return method == 'str' && ret_ct == 'string' && sig_params.len == 1
}

fn (g &FlatGen) interface_dispatch_boxed_value_expr(concrete_id u32) string {
	ct := g.interface_concrete_storage_c_type(concrete_id)
	return '*(${ct}*)i->_object'
}

fn (g &FlatGen) interface_concrete_storage_c_type(concrete_id u32) string {
	concrete := flat.source_type_name(concrete_id)
	concrete_type := g.interface_concrete_type(concrete_id)
	if concrete_type is types.Unknown {
		if flat.source_type_query(concrete_id).has(.fn_ptr_prefix) {
			return naming.fn_ptr_type_name(concrete)
		}
		return g.cname(concrete)
	}
	return g.interface_storage_c_type(concrete_type)
}

fn (g &FlatGen) interface_storage_c_type(typ &types.Type) string {
	// A backed enum (`enum E as u8`), or an alias of one, is boxed in the enum's
	// emitted typedef, while `TypeChecker.c_type` spells every enum `int`. Reading
	// the box as an `int` reads past a 1 byte box, or truncates an `as i64` value.
	clean := cgen_unalias_type(typ)
	if clean is types.Enum {
		return g.enum_value_c_type(clean)
	}
	ct := g.tc.c_type(typ)
	if ct.starts_with('fn_ptr:') {
		return naming.fn_ptr_type_name(ct)
	}
	if flat.source_type_query(typ.source_type_id()).has(.fn_ptr_prefix) {
		return naming.fn_ptr_type_name(typ.name())
	}
	return ct
}

fn (g &FlatGen) interface_concrete_type(concrete_id u32) types.Type {
	if types.is_builtin_type_name_id(concrete_id) {
		return *g.tc.parse_type(concrete_id)
	}
	for candidate_id in [concrete_id, g.tc.qualify_type_name(concrete_id)] {
		if g.tc.type_aliases.contains(candidate_id) {
			return types.Type(types.Alias{
				name_id:   candidate_id
				base_type: g.tc.parse_type(g.tc.type_aliases.value_id(candidate_id))
			})
		}
		if candidate_id in g.tc.structs {
			return types.Type(types.Struct{
				name_id: candidate_id
			})
		}
		if candidate_id in g.tc.interface_names {
			return types.Type(types.Interface{
				name_id: candidate_id
			})
		}
		if g.tc.sum_types.contains(candidate_id) {
			return types.Type(types.SumType{
				name_id: candidate_id
			})
		}
		if candidate_id in g.tc.enum_names {
			return types.Type(types.Enum{
				name_id: candidate_id
			})
		}
	}
	return *g.tc.parse_type(concrete_id)
}

// short_module_type_ids_equal compares cached identifier suffixes and punctuation.
fn short_module_type_ids_equal(a_id u32, b_id u32) bool {
	a := flat.source_type_syntax(a_id)
	b := flat.source_type_syntax(b_id)
	if a.symbol_parts().len != b.symbol_parts().len {
		return false
	}
	for i, part in a.symbol_parts() {
		if a.symbol_is_name()[i] != b.symbol_is_name()[i] {
			return false
		}
		if a.symbol_is_name()[i] {
			if flat.source_type_syntax(part).unqualified() != flat.source_type_syntax(b.symbol_parts()[i]).unqualified() {
				return false
			}
		} else if part != b.symbol_parts()[i] {
			return false
		}
	}
	return true
}

// InterfaceStringifyVisit preserves the separate recursion namespaces of source type spellings.
enum InterfaceStringifyVisitKind {
	struct_type
	sum_type
	interface_type
}

struct InterfaceStringifyVisit {
	typ  u32
	kind InterfaceStringifyVisitKind
}

fn (mut g FlatGen) interface_implicit_str_expr(typ types.Type, expr string, quote_string bool, mut stack []InterfaceStringifyVisit) ?string {
	clean := g.interface_unaliased_type(typ)
	if types.is_custom_integer(clean) {
		return '${raw_integer_name(clean)}__str(${expr})'
	}
	if typ is types.Alias {
		if custom := g.interface_custom_str_expr(typ.source_type_id(), typ, expr) {
			return custom
		}
	}
	match clean {
		types.String {
			if quote_string {
				return g.interface_str_plus(g.interface_str_plus(g.interface_str_lit("'"), expr),
					g.interface_str_lit("'"))
			}
			return expr
		}
		types.Char, types.Rune {
			inner := 'rune__str((u32)(${expr}))'
			return g.interface_str_plus(g.interface_str_plus(g.interface_str_lit('`'), inner),
				g.interface_str_lit('`'))
		}
		types.ISize {
			return 'v_i64_zpad((i64)(${expr}), 0)'
		}
		types.USize {
			return 'u64__str((u64)(${expr}))'
		}
		types.Primitive {
			name_id := types.Type(clean).source_type_id()
			if clean.props.has(.float) {
				// An f32 widened to f64 would print the binary error of its
				// rounding (`1.2000000476837158` instead of `1.2`).
				if name_id == flat.source_type_f32 {
					return 'f32__str(${expr})'
				}
				return 'f64__str((double)(${expr}))'
			}
			if name_id == flat.source_type_bool {
				return '((${expr}) ? ${g.interface_str_lit('true')} : ${g.interface_str_lit('false')})'
			}
			if name_id in [flat.source_type_i8, flat.source_type_i16, flat.source_type_i32,
				flat.source_type_i64, flat.source_type_int] {
				return 'v_i64_zpad((i64)(${expr}), 0)'
			}
			if name_id in [flat.source_type_u8, flat.source_type_u16, flat.source_type_u32,
				flat.source_type_u64] {
				return 'u64__str((u64)(${expr}))'
			}
			if name_id in [cgen_u128_source_type, cgen_i128_source_type] {
				// The 128-bit types have no `(u)64` spelling that can carry them, so
				// they render through their own str method. Pass the value directly:
				// a C cast to its own type is invalid for the portable struct form.
				name := flat.source_type_name(name_id)
				return '${name}__str(${expr})'
			}
			return none
		}
		types.Pointer {
			return g.interface_pointer_str_expr(clean.base_type, expr, true, mut stack)
		}
		types.FnType {
			return g.interface_str_lit(types.Type(clean).name().replace('fn(', 'fn ('))
		}
		types.Array {
			return g.interface_array_str_expr(clean, expr, mut stack)
		}
		types.ArrayFixed {
			return g.interface_fixed_array_str_expr(clean, expr, mut stack)
		}
		types.Map {
			key_kind := map_str_kind(g.tc, clean.key_type)
			value_kind := map_str_kind(g.tc, clean.value_type)
			if key_kind != 0 && value_kind != 0 {
				fixed_len := map_str_fixed_len(clean.value_type)
				return 'v_map_str(${expr}, ${key_kind}, ${value_kind}, ${fixed_len})'
			}
			return g.interface_map_str_expr(clean, expr, mut stack)
		}
		types.OptionType {
			return g.interface_optional_str_expr(clean.base_type, expr, mut stack)
		}
		types.ResultType {
			return g.interface_result_str_expr(clean.base_type, expr, mut stack)
		}
		types.Enum {
			if custom := g.interface_custom_str_expr(clean.source_type_id(), types.Type(clean), expr) {
				return custom
			}
			return '${g.enum_autostr_c_name(clean.source_type_id())}__autostr(${expr})'
		}
		types.Struct {
			if custom := g.interface_custom_str_expr(clean.source_type_id(), types.Type(clean), expr) {
				return custom
			}
			return g.interface_struct_str_expr(clean.source_type_id(), expr, mut stack)
		}
		types.SumType {
			return g.interface_sum_str_expr(clean, expr, mut stack)
		}
		types.Interface {
			if g.is_ierror_type_name(clean.source_type_id()) {
				return 'IError__str(${expr})'
			}
			return g.interface_dynamic_str_expr(clean, expr, false, mut stack)
		}
		else {
			return none
		}
	}
}

fn (g &FlatGen) interface_unaliased_type(typ types.Type) types.Type {
	mut clean := typ
	for _ in 0 .. 100 {
		if clean is types.Alias {
			clean = clean.base_type
			continue
		}
		break
	}
	return clean
}

// interface_method_call_cname resolves a method to the symbol its definition is emitted
// under: autofree renames a `main` module method to `main__Recv_method`.
fn (g &FlatGen) interface_method_call_cname(method_key string) string {
	// Enum methods use `Enum_method`, since `Enum__name` is the C name of a value.
	if enum_method := g.enum_method_c_name_in_module('', method_key) {
		return enum_method
	}
	plain := g.cname(method_key)
	if !g.tc.autofree_mode {
		return plain
	}
	candidate := g.qualified_fn_name_in_module_c('main', method_key.trim_string_left('main.'))
	if candidate != plain && g.c_fn_symbol_exists(candidate) {
		return candidate
	}
	return plain
}

fn (mut g FlatGen) interface_custom_str_expr(type_name_id u32, typ types.Type, expr string) ?string {
	type_name := flat.source_type_name(type_name_id)
	method_key := g.tc.concrete_method_signature_key(type_name_id, 'str') or { return none }
	if g.tc.is_declared_unsafe_fn(method_key) {
		return none
	}
	if typ is types.Alias {
		direct_key := '${type_name}.str'
		qualified_key := '${flat.source_type_name(g.tc.qualify_type_name(type_name_id))}.str'
		if method_key != direct_key && method_key != qualified_key {
			return none
		}
	}
	if method_key !in g.tc.fn_param_types || !g.interface_dispatch_target_is_emitted(method_key) {
		return none
	}
	params := g.tc.fn_param_types[method_key] or { []types.Type{} }
	wants_ptr := params.len > 0 && params[0] is types.Pointer
	method := g.interface_method_call_cname(method_key)
	if wants_ptr && g.interface_unaliased_type(typ) is types.Enum {
		// An enum value can be a C constant, like `Color__red`, which has no address.
		tmp := g.interface_tmp('iface_str_enum')
		return '({ ${g.value_c_type(typ)} ${tmp} = ${expr}; ${method}(&${tmp}); })'
	}
	arg := if wants_ptr {
		if typ is types.Pointer { expr } else { '&(${expr})' }
	} else {
		if typ is types.Pointer { '*(${expr})' } else { expr }
	}
	return '${method}(${arg})'
}

fn (mut g FlatGen) interface_pointer_str_expr(base_type types.Type, expr string, prefix_pointer bool, mut stack []InterfaceStringifyVisit) ?string {
	ptr_type := types.Type(types.Pointer{
		base_type: types.new_type_reference(types.Type(base_type))
	})
	ptr_ct := g.value_c_type(ptr_type)
	tmp := g.interface_tmp('iface_str_ptr')
	out := g.interface_tmp('iface_str_out')
	mut inner := ''
	clean_base := g.interface_unaliased_type(base_type)
	use_custom := base_type is types.Alias || clean_base is types.Struct
	if use_custom {
		if custom := g.interface_custom_str_expr(base_type.source_type_id(), ptr_type, tmp) {
			inner = custom
		}
	}
	// A blank field can be an opaque handle placeholder. Restrict this
	// fallback to pointees so a C value still prints its actual member.
	if inner.len == 0 && clean_base is types.Struct
		&& flat.source_type_query(clean_base.source_type_id()).has(.c_prefix) {
		if fields := g.struct_fields_for_type(clean_base.source_type_id()) {
			if fields.len == 1 && fields[0].name == '_' {
				name := flat.source_type_name(clean_base.source_type_id()).all_after_last('.')
				inner = g.interface_str_lit('${name}{}')
			}
		}
	}
	if inner.len == 0 {
		inner = g.interface_implicit_str_expr(base_type, '*${tmp}', clean_base is types.String, mut
			stack) or { 'ptr_str(${tmp})' }
	}
	if prefix_pointer {
		inner = g.interface_str_plus(g.interface_str_lit('&'), inner)
	}
	return '({ ${ptr_ct} ${tmp} = (${ptr_ct})(${expr}); string ${out} = ${g.interface_str_lit('&nil')}; if (${tmp} != 0) { ${out} = ${inner}; } ${out}; })'
}

fn (mut g FlatGen) interface_optional_str_expr(base_type types.Type, expr string, mut stack []InterfaceStringifyVisit) ?string {
	clean_base := g.interface_unaliased_type(base_type)
	inner := g.interface_implicit_str_expr(base_type, '(${expr}).value',
		clean_base is types.String, mut stack) or { g.interface_str_lit('<option value>') }
	return g.interface_wrap_option_str(expr, inner)
}

fn (mut g FlatGen) interface_wrap_option_str(expr string, inner string) string {
	some := g.interface_str_plus(g.interface_str_plus(g.interface_str_lit('Option('), inner),
		g.interface_str_lit(')'))
	return '((${expr}).ok ? ${some} : ${g.interface_str_lit('Option(none)')})'
}

fn (mut g FlatGen) interface_result_str_expr(base_type types.Type, expr string, mut stack []InterfaceStringifyVisit) ?string {
	clean_base := g.interface_unaliased_type(base_type)
	inner := g.interface_implicit_str_expr(base_type, '(${expr}).value',
		clean_base is types.String, mut stack) or { g.interface_str_lit('<result value>') }
	ok := g.interface_str_plus(g.interface_str_plus(g.interface_str_lit('Result('), inner),
		g.interface_str_lit(')'))
	error_text := g.interface_str_plus(g.interface_str_lit('error: '), 'IError__str((${expr}).err)')
	failed := g.interface_str_plus(g.interface_str_plus(g.interface_str_lit('Result('), error_text),
		g.interface_str_lit(')'))
	return '((${expr}).ok ? ${ok} : ${failed})'
}

// interface_str_storage_c_type names the emitted storage of an element, key or value.
// The checker uses placeholder option/result payloads and spells backed enums as int;
// reading those layouts instead of the concrete C types can misread or truncate values.
fn (mut g FlatGen) interface_str_storage_c_type(typ types.Type) string {
	return g.value_c_type(typ)
}

fn (mut g FlatGen) interface_array_str_expr(arr types.Array, expr string, mut stack []InterfaceStringifyVisit) ?string {
	elem_ct := g.interface_str_storage_c_type(arr.elem_type)
	tmp := g.interface_tmp('iface_str_arr')
	out := g.interface_tmp('iface_str_out')
	idx := g.interface_tmp('iface_str_i')
	item := '*(${elem_ct}*)((u8*)${tmp}.data + ${idx} * ${tmp}.element_size)'
	mut item_str := g.interface_implicit_str_expr(arr.elem_type, item, true, mut stack) or {
		g.interface_str_lit('<array value>')
	}
	item_str = 'v_indent_multiline(${item_str})'
	return '({ Array ${tmp} = ${expr}; string ${out} = ${g.interface_str_lit('[')}; for (int ${idx} = 0; ${idx} < ${tmp}.len; ++${idx}) { if (${idx} > 0) ${out} = ${g.interface_str_plus(out, g.interface_str_lit(', '))}; ${out} = ${g.interface_str_plus(out, item_str)}; } ${g.interface_str_plus(out, g.interface_str_lit(']'))}; })'
}

fn (mut g FlatGen) interface_fixed_array_str_expr(arr types.ArrayFixed, expr string, mut stack []InterfaceStringifyVisit) ?string {
	elem_ct := if arr.is_packed { 'u8' } else { g.interface_str_storage_c_type(arr.elem_type) }
	tmp := g.interface_tmp('iface_str_fixed')
	out := g.interface_tmp('iface_str_out')
	idx := g.interface_tmp('iface_str_i')
	item := if arr.is_packed {
		width_pack('vbi_read_${raw_integer_name(arr.elem_type)}(${tmp}, ${idx})', arr.elem_type)
	} else {
		'${tmp}[${idx}]'
	}
	mut item_str := g.interface_implicit_str_expr(arr.elem_type, item, true, mut stack) or {
		g.interface_str_lit('<array value>')
	}
	item_str = 'v_indent_multiline(${item_str})'
	return '({ ${elem_ct}* ${tmp} = (${elem_ct}*)(${expr}); string ${out} = ${g.interface_str_lit('[')}; for (int ${idx} = 0; ${idx} < ${arr.len}; ++${idx}) { if (${idx} > 0) ${out} = ${g.interface_str_plus(out, g.interface_str_lit(', '))}; ${out} = ${g.interface_str_plus(out, item_str)}; } ${g.interface_str_plus(out, g.interface_str_lit(']'))}; })'
}

fn (mut g FlatGen) interface_map_str_expr(map_type types.Map, expr string, mut stack []InterfaceStringifyVisit) ?string {
	key_ct := g.interface_str_storage_c_type(map_type.key_type)
	value_ct := g.interface_str_storage_c_type(map_type.value_type)
	tmp := g.interface_tmp('iface_str_map')
	out := g.interface_tmp('iface_str_out')
	idx := g.interface_tmp('iface_str_i')
	key := '*(${key_ct}*)((u8*)${tmp}.data->key_values.keys + ${idx} * ${tmp}.data->key_values.key_bytes)'
	value := '*(${value_ct}*)((u8*)${tmp}.data->key_values.values + ${idx} * ${tmp}.data->key_values.value_bytes)'
	mut key_str := g.interface_implicit_str_expr(map_type.key_type, key, true, mut stack) or {
		g.interface_str_lit('<map key>')
	}
	mut value_str := g.interface_implicit_str_expr(map_type.value_type, value, true, mut stack) or {
		g.interface_str_lit('<map value>')
	}
	key_str = 'v_indent_multiline(${key_str})'
	value_str = 'v_indent_multiline(${value_str})'
	return '({ map ${tmp} = ${expr}; string ${out} = ${g.interface_str_lit('{')}; bool first = true; for (int ${idx} = 0; ${idx} < ${tmp}.data->key_values.len; ++${idx}) { if (${tmp}.data->key_values.deletes != 0 && ${tmp}.data->key_values.all_deleted != 0 && ${tmp}.data->key_values.all_deleted[${idx}] != 0) continue; if (!first) ${out} = ${g.interface_str_plus(out, g.interface_str_lit(', '))}; ${out} = ${g.interface_str_plus(out, key_str)}; ${out} = ${g.interface_str_plus(out, g.interface_str_lit(': '))}; ${out} = ${g.interface_str_plus(out, value_str)}; first = false; } ${g.interface_str_plus(out, g.interface_str_lit('}'))}; })'
}

fn (mut g FlatGen) interface_struct_str_expr(struct_name_id u32, expr string, mut stack []InterfaceStringifyVisit) ?string {
	struct_name := flat.source_type_name(struct_name_id)
	display_name := struct_name.all_after_last('.')
	empty_struct := '${display_name}{}'
	visit := InterfaceStringifyVisit{ typ: struct_name_id, kind: .struct_type }
	if visit in stack {
		return g.interface_str_lit(empty_struct)
	}
	fields := g.struct_fields_for_type(struct_name_id) or { return none }
	if fields.len == 0 {
		return g.interface_str_lit(empty_struct)
	}
	stack << visit
	defer {
		stack.delete_last()
	}
	tmp := g.interface_tmp('iface_str_struct')
	out := g.interface_tmp('iface_str_out')
	ct := g.tc.c_type(types.Type(types.Struct{
		name_id: struct_name_id
	}))
	mut body := '${ct} ${tmp} = ${expr}; string ${out} = ${g.interface_str_lit('${display_name}{\n')};'
	for field in fields {
		mut field_expr := '${tmp}.${c_field_name(field.name)}'
		if g.tc.struct_field_is_shared(struct_name_id, field.name) {
			field_expr += '->val'
		}
		field_clean_type := g.interface_unaliased_type(field.typ)
		mut field_str := if field_clean_type.source_type_id() == struct_name_id {
			g.interface_str_lit(empty_struct)
		} else if field.typ is types.Alias {
			if custom := g.interface_custom_str_expr(field.typ.source_type_id(), field.typ, field_expr) {
				custom
			} else if field_clean_type is types.Pointer {
				g.interface_pointer_str_expr(field_clean_type.base_type, field_expr, false, mut
					stack) or { g.interface_str_lit('<field value>') }
			} else {
				g.interface_implicit_str_expr(field.typ, field_expr,
					field_clean_type is types.String, mut stack) or {
					g.interface_str_lit('<field value>')
				}
			}
		} else if field_clean_type is types.Pointer {
			g.interface_pointer_str_expr(field_clean_type.base_type, field_expr, false, mut stack) or {
				g.interface_str_lit('<field value>')
			}
		} else {
			g.interface_implicit_str_expr(field.typ, field_expr, field_clean_type is types.String, mut
				stack) or { g.interface_str_lit('<field value>') }
		}
		field_str = 'v_indent_multiline(${field_str})'
		body += ' ${out} = ${g.interface_str_plus(out, g.interface_str_lit('    ${field.name}: '))};'
		body += ' ${out} = ${g.interface_str_plus(out, field_str)};'
		body += ' ${out} = ${g.interface_str_plus(out, g.interface_str_lit('\n'))};'
	}
	body += ' ${g.interface_str_plus(out, g.interface_str_lit('}'))};'
	return '({ ${body} })'
}

fn (mut g FlatGen) interface_sum_str_expr(sum_type types.SumType, expr string, mut stack []InterfaceStringifyVisit) ?string {
	sum_name_id := g.resolve_sum_name(sum_type.source_type_id())
	sum_name := flat.source_type_name(sum_name_id)
	stack_key := InterfaceStringifyVisit{ typ: sum_name_id, kind: .sum_type }
	if stack_key in stack {
		return none
	}
	stack << stack_key
	defer {
		stack.delete_last()
	}
	variants := g.tc.sum_types.type_ids(sum_name_id) or { return none }
	ct := g.tc.c_type(types.Type(sum_type))
	tmp := g.interface_tmp('iface_str_sum')
	out := g.interface_tmp('iface_str_out')
	display_name := sum_name.all_after_last('.')
	fallback := g.interface_str_lit('${display_name}(<unknown>)')
	mut body := '${ct} ${tmp} = ${expr}; string ${out} = ${fallback}; switch (${tmp}.typ) {'
	for variant in variants {
		resolved := g.resolve_variant(sum_name_id, variant)
		variant_type := g.tc.parse_type(resolved)
		idx := g.sum_type_index(sum_name_id, resolved)
		field := sum_field_name(flat.source_type_name(resolved))
		value_expr := g.sum_pointer_payload_expr(variant_type, '${tmp}.${field}')
		inner := g.interface_implicit_str_expr(variant_type, value_expr, false, mut stack) or {
			g.interface_str_lit('<value>')
		}
		wrapped := g.interface_str_plus(g.interface_str_plus(g.interface_str_lit('${display_name}('),
			inner), g.interface_str_lit(')'))
		body += ' case ${idx}: ${out} = ${wrapped}; break;'
	}
	body += ' default: break; } ${out};'
	return '({ ${body} })'
}

fn (mut g FlatGen) interface_dynamic_str_expr(iface types.Interface, expr string, only_boxed bool, mut stack []InterfaceStringifyVisit) ?string {
	iface_name_id := iface.source_type_id()
	iface_name := flat.source_type_name(iface_name_id)
	qualified_iface_id := g.tc.qualify_type_name(iface_name_id)
	stack_key := InterfaceStringifyVisit{ typ: qualified_iface_id, kind: .interface_type }
	if stack_key in stack {
		return none
	}
	stack << stack_key
	defer {
		stack.delete_last()
	}
	impls := g.iface_impls[iface_name_id] or {
		g.iface_impls[qualified_iface_id] or { return none }
	}
	ct := g.tc.c_type(types.Type(iface))
	tmp := g.interface_tmp('iface_str_dynamic')
	out := g.interface_tmp('iface_str_out')
	fallback := g.interface_str_lit('${iface_name.all_after_last('.')}{}')
	mut body := '${ct} ${tmp} = ${expr}; string ${out} = ${fallback}; if (${tmp}._object != 0) { switch (${tmp}._typ) {'
	// When printing a wrapped or nested interface, list only types boxed in it.
	// An empty interface's unboxed implementers can reference printers that the
	// compiler never emitted for this program.
	boxed_only := only_boxed || stack.len > 1
	for concrete_id in impls {
		id := g.iface_type_id(iface_name_id, concrete_id)
		if id == 0 {
			continue
		}
		if boxed_only && !g.interface_boxed_type_marked_for_dispatch(iface_name_id, concrete_id) {
			continue
		}
		concrete_type := g.interface_concrete_type(concrete_id)
		// An interface value is never boxed in another interface (the checker rejects
		// it), so such an implementer has no case to print. Expanding its own
		// implementers here, and theirs below, made the expression of a program with
		// several empty interfaces grow factorially (megabytes per `${value}`).
		if g.interface_unaliased_type(concrete_type) is types.Interface {
			continue
		}
		// The V declaration of a C struct names the fields that V code uses, not
		// necessarily those of the platform's header (`C.dirent` has macOS's
		// `d_seekoff`, which glibc lacks), so printing all of them may not compile.
		// Such a value prints as the interface's fallback.
		if flat.source_type_query(concrete_id).has(.c_prefix) {
			continue
		}
		// The checker spells every option and result `__v_option`/`__v_result`, whose
		// `value` is a placeholder; a boxed `?Named` is a `__Vo_Named`.
		clean_concrete := g.interface_unaliased_type(concrete_type)
		storage_ct := if clean_concrete is types.OptionType || clean_concrete is types.ResultType {
			g.optional_type_name(clean_concrete)
		} else {
			g.interface_concrete_storage_c_type(concrete_id)
		}
		inner := g.interface_implicit_str_expr(concrete_type, '*(${storage_ct}*)${tmp}._object',
			false, mut stack) or { continue }
		body += ' case ${id}: ${out} = ${inner}; break;'
	}
	body += ' default: break; } } ${out};'
	return '({ ${body} })'
}
