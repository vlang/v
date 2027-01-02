module transform

import v.gen.c.naming { sum_field_name }
import v.flat { NodeId, Node, Op, source_type_id, source_type_name, source_type_syntax, source_type_shape }
import v.types

// transform_without_pointer_prefix removes exactly one leading reference marker.
@[inline]
fn transform_without_pointer_prefix(typ u32) u32 {
	return if is_pointer_type(typ) {
		raw_base(typ)
	} else {
		typ
	}
}

struct FixedArraySumLiteral {
	variant u32
	expr    NodeId
}

fn (mut t Transformer) mark_sum_moving_read(source NodeId, value NodeId) NodeId {
	if isnil(t.tc) || !t.tc.ownership_sum_read_moves_value(source) { return value }
	typ := t.original_expr_type(source)
	if !t.is_sum_type_name(typ) { return value }
	return t.add_unary(value, Node{ kind: .paren, value: '__v_moved_sum_value', typ: typ })
}

// trim_pointer_type transforms trim pointer type data for transform.
@[direct_array_access]
fn (t &Transformer) trim_pointer_type(typ_id u32) u32 {
	if !is_pointer_type(typ_id) { return typ_id }
	if !isnil(t.alias_cache) {
		mut cache := t.alias_cache
		slot := typ_id & 1023
		if cache.pointer_keys[slot] == typ_id { return cache.pointer_vals[slot] }
		base := cache.pointer_bases[typ_id] or {
			computed := raw_base(typ_id)
			cache.pointer_bases[typ_id] = computed
			computed
		}
		cache.pointer_keys[slot] = typ_id
		cache.pointer_vals[slot] = base
		return base
	}
	return raw_base(typ_id)
}

fn (t &Transformer) trim_all_pointer_type(typ_id u32) u32 {
	mut clean := typ_id
	for {
		next := t.trim_pointer_type(clean)
		if next == clean { return clean }
		clean = next
	}
}

fn interface_pattern_is_collapsed_container_type(name_id u32) bool {
	shape := source_type_shape(name_id)
	if !shape.has(.padded) { return shape.has(.array_type) || shape.has(.map_type) }
	clean_shape := source_type_shape(transform_trimmed_type_id(name_id))
	return clean_shape.has(.array_type) || clean_shape.has(.map_type)
}

fn (mut t Transformer) pointer_sum_access_expr(expr_id NodeId, expr_type_id u32) (NodeId, u32, Op) {
	has_smartcast := t.expr_has_smartcast(expr_id)
	mut access := if has_smartcast {
		// A runtime tag check always starts from the stored sum/interface value.
		// Applying an active smartcast here would inspect the extracted variant.
		t.make_plain_expr_for_smartcast(expr_id)
	} else {
		t.transform_selector_base_expr(expr_id)
	}
	mut access_type := expr_type_id
	if has_smartcast {
		raw_type := t.raw_expr_type_without_smartcast(expr_id)
		if raw_type != 0 {
			access_type = raw_type
			if t.is_optional_type_name(raw_type) {
				// An unwrapped option keeps its interface value in the payload,
				// not in the `?T` wrapper itself.
				mut unwraps := []SmartcastContext{}
				for sc in t.smartcasts_for(t.expr_key(expr_id)) {
					if sc.sum_type_name == option_unwrap_marker_id {
						unwraps << sc
					}
				}
				if unwraps.len > 0 {
					access = t.apply_smartcast_contexts(access, raw_type, unwraps)
					access_type = t.smartcast_target_type(unwraps.last())
				}
			}
		}
	}
	for has_shape(access_type, .pointer_chain) {
		access = t.make_prefix(.mul, access)
		access_type = t.trim_pointer_type(access_type)
		t.annotate(access, access_type)
	}
	mut value_type := (if has_smartcast {
		access_type
	} else {
		t.node_type(access)
	})
	if value_type == 0 {
		value_type = access_type
	}
	op := if is_pointer_type(value_type) { Op.arrow } else { Op.dot }
	return access, value_type, op
}

// resolve_variant resolves resolve variant information for transform.
fn (t &Transformer) resolve_variant(sum_name_id u32, variant_id u32) u32 {
	for candidate_source_id in t.sum_subject_type_candidates(sum_name_id) {
		if resolved_id := t.generic_sum_arg_variant_for_pattern(candidate_source_id, variant_id) {
			return resolved_id
		}
		if resolved_variant_id := t.sum_variant_name(candidate_source_id, variant_id) {
			return resolved_variant_id
		}
	}
	if !isnil(t.tc) {
		if resolved_id := t.tc.sum_variant_type_for_pattern(sum_name_id, variant_id) {
			return resolved_id
		}
	}
	if is_dotted_type(variant_id) { return variant_id }
	resolved_sum_id := t.resolve_sum_name(sum_name_id)
	if resolved_variant_id := t.sum_variant_name(resolved_sum_id, variant_id) {
		return resolved_variant_id
	}
	if is_dotted_type(resolved_sum_id) {
		return qualified_type(source_type_syntax(resolved_sum_id).qualifier(), variant_id)
	}
	if is_dotted_type(sum_name_id) {
		return qualified_type(source_type_syntax(sum_name_id).qualifier(), variant_id)
	}
	return variant_id
}

fn (t &Transformer) generic_sum_arg_variant_for_pattern(sum_name_id u32, variant_id u32) ?u32 {
	syntax := source_type_syntax(sum_name_id)
	if !syntax.generic_app_valid() { return none }
	args := syntax.generic_app_args()
	params := t.sum_generic_params_for_base_id(syntax.generic_app_base())
	if params.len == args.len {
		concrete_pattern := substitute_generic_type_text_with_params(variant_id, args, params)
		for concrete_variant_source_id in t.concrete_sum_variants_for_candidate(sum_name_id) {
			if t.variant_names_match(concrete_variant_source_id, concrete_pattern)
				|| t.variant_names_match(concrete_variant_source_id, variant_id) {
				return concrete_variant_source_id
			}
		}
		if concrete_pattern != variant_id { return concrete_pattern }
	}
	variant_syntax := source_type_syntax(variant_id)
	variant_args := variant_syntax.generic_app_args()
	if variant_syntax.generic_app_valid() && variant_args.len == args.len
		&& t.generic_variant_args_are_open(variant_args) {
		concrete_pattern := substitute_generic_type_text_with_params(variant_id, args, flat.TypeTextList{ ids: variant_args }.names())
		for concrete_variant_source_id_2 in t.concrete_sum_variants_for_candidate(sum_name_id) {
			if t.variant_names_match(concrete_variant_source_id_2, concrete_pattern)
				|| t.concrete_variant_matches_generic_pattern(concrete_variant_source_id_2, concrete_pattern) {
				return concrete_variant_source_id_2
			}
		}
		if concrete_pattern != variant_id { return concrete_pattern }
	}
	for arg in args {
		if t.variant_names_match(arg, variant_id) { return arg }
	}
	return none
}

// resolve_sum_name resolves resolve sum name information for transform.
@[direct_array_access]
fn (t &Transformer) resolve_sum_name(type_id u32) u32 {
	if type_id == 0 { return 0 }
	if isnil(t.sum_cache) { return t.resolve_sum_name_uncached(type_id) }
	mut c := t.sum_cache
	if !same_transform_text(c.module, t.cur_module) {
		c.module = t.cur_module
		c.entries.clear()
		c.clear_recent()
	}
	slot := int(type_id & 1023)
	if c.recent_generations[slot] == c.recent_generation && c.recent_types[slot] == type_id {
		return c.recent_results[slot]
	}
	if cached := c.entries[type_id] {
		c.put_recent(type_id, cached)
		return cached
	}
	result := t.resolve_sum_name_uncached(type_id)
	c.entries[type_id] = result
	c.put_recent(type_id, result)
	return result
}

// bare_sum_name_names_local_type reports whether `name_id`, a key of the sum type
// table, is only the short name under which a module's sum type is also listed
// (`Any` for `json2.Any`), while the program declares a struct, interface or enum
// of that name, which the name then means.
fn (t &Transformer) bare_sum_name_names_local_type(name_id u32) bool {
	if isnil(t.tc) || is_dotted_type(name_id) || t.tc.sum_types.contains(name_id) {
		return false
	}
	return name_id in t.tc.structs || t.tc.interface_names[name_id] || name_id in t.tc.enum_names
}

// resolve_sum_name_uncached resolves resolve sum name uncached information for transform.
fn (t &Transformer) resolve_sum_name_uncached(sum_name_id u32) u32 {
	if sum_name_id == 0 { return 0 }
	shape := source_type_shape(sum_name_id)
	if shape.has(.pointer) || shape.has(.option_type) || shape.has(.result_type)
		|| shape.has(.leading_bracket) || shape.has(.map_type) {
		return 0
	}
	if t.sum_types.contains(sum_name_id) {
		if t.bare_sum_name_names_local_type(sum_name_id) { return 0 }
		return sum_name_id
	}
	// Do not let a short/suffix fallback reinterpret an exact concrete type as an
	// unrelated same-named sum type from another module.
	if sum_name_id in t.structs || (!isnil(t.tc) && (sum_name_id in t.tc.structs
		|| sum_name_id in t.tc.interface_names || sum_name_id in t.tc.enum_names)) {
		return 0
	}
	if resolved_c_name_id := t.resolve_sum_name_from_c_name(sum_name_id) {
		return resolved_c_name_id
	}
	// A container or function involving a sum type is not itself a sum type: `[]ast.Value` must
	// not resolve to `ast.Value` (the short-name and generic-application
	// fallbacks below would), or an or/assign lowering boxes the whole array
	// into one sum value.
	if shape.has(.array_type) || shape.has(.map_type) || shape.has(.leading_bracket)
		|| shape.has(.function_compact) || shape.has(.function_spaced) {
		return 0
	}
	// Neither is an option or result of a sum type: the short-name fallback below
	// would resolve `?css.StyleValue` (or `?&dom.StyleValue`) to the `StyleValue`
	// sum, and the value of an `x := if c { ?T(a) } else { ?T(none) }` would be
	// lowered into a payload-typed temporary.
	if shape.has(.option_type) || shape.has(.result_type) { return 0 }
	if !isnil(t.tc) && t.tc.sum_types.contains(sum_name_id) { return sum_name_id }
	syntax := source_type_syntax(sum_name_id)
	if syntax.generic_app_valid() {
		generic_base_id := syntax.generic_app_base()
		concrete_sum := t.resolve_concrete_generic_sum_name(sum_name_id, generic_base_id, syntax.generic_app_args())
		if concrete_sum != 0 { return concrete_sum }
		resolved_base := t.resolve_sum_name_uncached(generic_base_id)
		resolved_base_name := resolved_base
		if t.sum_types.contains(resolved_base_name) || (!isnil(t.tc) && t.tc.sum_types.contains(resolved_base)) {
			return resolved_base
		}
	}
	has_dot := shape.has(.dotted)
	if has_dot {
		// Import-aliased module path: `tast.Value` names `sub.tast.Value`.
		// The full-suffix match runs before the bare short-name fallback so an
		// unrelated short `Value` sum cannot shadow the aliased one; ambiguous
		// suffix matches resolve nothing.
		mut suffix_match := u32(0)
		mut suffix_ambiguous := false
		for key_id, _ in t.sum_types.ids {
			if sum_name_id in source_type_syntax(key_id).qualifier_suffixes() {
				if suffix_match != 0 && suffix_match != key_id {
					suffix_ambiguous = true
					break
				}
				suffix_match = key_id
			}
		}
		if !suffix_ambiguous && !isnil(t.tc) {
			for key_source_id, _ in t.tc.sum_types.ids {
				if sum_name_id in source_type_syntax(key_source_id).qualifier_suffixes() {
					key_id := key_source_id
					if suffix_match != 0 && suffix_match != key_id {
						suffix_ambiguous = true
						break
					}
					suffix_match = key_id
				}
			}
		}
		if !suffix_ambiguous && suffix_match != 0 { return suffix_match }
		short_sum_id := syntax.unqualified()
		if t.sum_types.contains(short_sum_id) {
			// `main.Name` is the program's own struct, not the sum type of another module.
			if syntax.qualifier() == transform_source_type_main
				&& t.bare_sum_name_names_local_type(short_sum_id) {
				return 0
			}
			return short_sum_id
		}
	}
	if !has_dot && qualifies_names(t.cur_module) {
		qsum_id := type_in_module(t.cur_module, sum_name_id)
		if t.sum_types.contains(qsum_id) { return qsum_id }
	}
	if !has_dot {
		mut found := u32(0)
		for key_id, _ in t.sum_types.ids {
			if is_dotted_type(key_id)
				&& unqualified_type(key_id) == sum_name_id {
				if found != 0 && found != key_id {
					found = 0
					break
				}
				found = key_id
			}
		}
		if found != 0 { return found }
	}
	if !isnil(t.tc) {
		if t.tc.sum_types.contains(sum_name_id) { return sum_name_id }
		if has_dot {
			short_sum_id := syntax.unqualified()
			if t.tc.sum_types.contains(short_sum_id) { return short_sum_id }
		}
		if !has_dot && qualifies_names(t.cur_module) {
			qsum_id := type_in_module(t.cur_module, sum_name_id)
			if t.tc.sum_types.contains(qsum_id) { return qsum_id }
		}
		if !has_dot {
			mut found := u32(0)
			for key_source_id, _ in t.tc.sum_types.ids {
				if is_dotted_type(key_source_id)
					&& unqualified_type(key_source_id) == sum_name_id {
					key_id := key_source_id
					if found != 0 && found != key_id {
						found = 0
						break
					}
					found = key_id
				}
			}
			if found != 0 { return found }
		}
	}
	return sum_name_id
}

fn (t &Transformer) resolve_sum_name_from_c_name(sum_name_id u32) ?u32 {
	if has_shape(sum_name_id, .bracketed) || !source_type_syntax(sum_name_id).underscored() {
		return none
	}
	for key_source_id, _ in t.sum_types.ids {
		if has_shape(key_source_id, .bracketed)
			&& source_type_id(t.lookup_c_name(source_type_name(key_source_id))) == sum_name_id {
			return key_source_id
		}
	}
	if !isnil(t.tc) {
		for key_source_id, _ in t.tc.sum_types.ids {
			if has_shape(key_source_id, .bracketed)
				&& source_type_id(t.lookup_c_name(source_type_name(key_source_id))) == sum_name_id {
				return key_source_id
			}
		}
	}
	return none
}

fn transform_sum_generic_type(base u32, args []u32) u32 {
	mut parts := []u32{cap: args.len + 1}
	parts << base
	parts << args
	return flat.source_type_composition(.generic, parts)
}

fn (t &Transformer) resolve_concrete_generic_sum_name(sum_name_id u32, base_id u32, args []u32) u32 {
	if !is_dotted_type(base_id) && t.cur_module.len > 0 && t.cur_module != 'main'
		&& t.cur_module != 'builtin' {
		qspec_id := transform_sum_generic_type(type_in_module(t.cur_module, base_id), args)
		if t.sum_types.contains(qspec_id) || (!isnil(t.tc) && t.tc.sum_types.contains(qspec_id)) {
			return qspec_id
		}
	}
	if !is_dotted_type(sum_name_id) {
		short_spec := t.find_sum_type_with_short_name(sum_name_id)
		if short_spec != 0 { return short_spec }
	}
	resolved_base := t.resolve_sum_name_uncached(base_id)
	if resolved_base != 0 && resolved_base != base_id {
		resolved_spec_id := transform_sum_generic_type(resolved_base, args)
		if t.sum_types.contains(resolved_spec_id) || (!isnil(t.tc) && t.tc.sum_types.contains(resolved_spec_id)) {
			return resolved_spec_id
		}
	}
	return 0
}

fn (t &Transformer) find_sum_type_with_short_name(short_name_id u32) u32 {
	mut found := u32(0)
	for key_source_id, _ in t.sum_types.ids {
		if is_dotted_type(key_source_id)
			&& unqualified_type(key_source_id) == short_name_id {
			if found != 0 && found != key_source_id { return 0 }
			found = key_source_id
		}
	}
	if !isnil(t.tc) {
		for key_source_id, _ in t.tc.sum_types.ids {
			if is_dotted_type(key_source_id)
				&& unqualified_type(key_source_id) == short_name_id {
				if found != 0 && found != key_source_id { return 0 }
				found = key_source_id
			}
		}
	}
	return found
}

fn (t &Transformer) sum_subject_type_candidates(subject_type_id u32) []u32 {
	clean_id := t.trimmed_type_id(t.trim_pointer_type(t.normalize_type_alias(subject_type_id)))
	if clean_id == 0 { return []u32{} }
	mut candidates := []u32{}
	mut seen := map[u32]bool{}
	syntax := source_type_syntax(clean_id)
	if syntax.generic_app_valid() {
		base := syntax.generic_app_base()
		args := syntax.generic_app_args()
		scoped_args := t.sum_subject_type_args_in_scope(args)
		plain := transform_sum_generic_type(base, args)
		scoped := transform_sum_generic_type(base, scoped_args)
		if scoped != plain { push_sum_subject_type_candidate(mut candidates, mut seen, scoped) }
		push_sum_subject_type_candidate(mut candidates, mut seen, clean_id)
		if !is_dotted_type(base) && qualifies_names(t.cur_module) {
			qualified := type_in_module(t.cur_module, base)
			push_sum_subject_type_candidate(mut candidates, mut seen, transform_sum_generic_type(qualified, args))
			if scoped != plain {
				push_sum_subject_type_candidate(mut candidates, mut seen, transform_sum_generic_type(qualified, scoped_args))
			}
		}
		resolved := t.resolve_sum_name(base)
		if resolved != 0 && resolved != base {
			push_sum_subject_type_candidate(mut candidates, mut seen, transform_sum_generic_type(resolved, args))
			if scoped != plain {
				push_sum_subject_type_candidate(mut candidates, mut seen, transform_sum_generic_type(resolved, scoped_args))
			}
		}
	} else {
		push_sum_subject_type_candidate(mut candidates, mut seen, clean_id)
		if !is_dotted_type(clean_id) && qualifies_names(t.cur_module) {
			push_sum_subject_type_candidate(mut candidates, mut seen, type_in_module(t.cur_module, clean_id))
		}
	}
	push_sum_subject_type_candidate(mut candidates, mut seen, t.resolve_sum_name(clean_id))
	return candidates
}

fn (t &Transformer) sum_subject_type_args_in_scope(args_ids []u32) []u32 {
	mut scoped := []u32{cap: args_ids.len}
	for arg_source_id in args_ids {
		scoped << t.sum_subject_type_arg_in_scope(arg_source_id)
	}
	return scoped.clone()
}

fn (t &Transformer) sum_subject_type_arg_in_scope(arg_id u32) u32 {
	clean := transform_trimmed_type_id(arg_id)
	if clean == 0 { return 0 }
	shape := source_type_shape(clean)
	syntax := source_type_syntax(clean)
	if shape.has(.pointer) || shape.has(.mutable_type) {
		return pointer_to(t.sum_subject_type_arg_in_scope(syntax.raw_base()))
	}
	if shape.has(.option_type) {
		return option_of(t.sum_subject_type_arg_in_scope(syntax.raw_base()))
	}
	if shape.has(.result_type) {
		return result_of(t.sum_subject_type_arg_in_scope(syntax.raw_base()))
	}
	if shape.has(.variadic) {
		return flat.source_type_composition_one(.variadic_parameter, t.sum_subject_type_arg_in_scope(syntax.raw_base()))
	}
	if shape.has(.array_type) {
		return array_of(t.sum_subject_type_arg_in_scope(syntax.raw_base()))
	}
	if shape.has(.map_type) && syntax.bracket_closed() {
		key := t.sum_subject_type_arg_in_scope(syntax.bracket_raw_inner())
		value := t.sum_subject_type_arg_in_scope(syntax.raw_base())
		return map_of(key, value)
	}
	if shape.has(.leading_bracket) && syntax.bracket_closed() {
		return flat.source_type_composition_two(.concat, syntax.bracket_prefix(), t.sum_subject_type_arg_in_scope(syntax.raw_base()))
	}
	if syntax.generic_app_valid() {
		mut args := []u32{cap: syntax.generic_app_args().len + 1}
		args << t.sum_subject_type_arg_base_in_scope(syntax.generic_app_base())
		for nested in syntax.generic_app_args() { args << t.sum_subject_type_arg_in_scope(nested) }
		return flat.source_type_composition(.generic, args)
	}
	return t.sum_subject_type_arg_base_in_scope(clean)
}

fn (t &Transformer) sum_subject_type_arg_base_in_scope(name_id u32) u32 {
	if is_dotted_type(name_id) || isnil(t.tc) {
		return t.normalize_sum_variant_type(name_id, t.cur_module, [])
	}
	for candidate in t.tc.file_selective_import_ids(t.cur_file, name_id) or { []u32{} } {
		if t.tc.type_aliases.contains(candidate) || candidate in t.tc.structs
			|| candidate in t.tc.interface_names || candidate in t.tc.flag_enums
			|| candidate in t.tc.enum_names || t.tc.sum_types.contains(candidate) {
			return candidate
		}
	}
	// A specialized sum keeps caller-owned type arguments. Declaration scoping
	// would invent `module.View` for a main `View` and select the wrong sum instance.
	if t.substituted_type_belongs_to_main_generic(name_id) {
		return name_id
	}
	return t.normalize_sum_variant_type(name_id, t.cur_module, [])
}

fn push_sum_subject_type_candidate(mut candidates []u32, mut seen map[u32]bool, candidate u32) {
	if candidate == 0 || seen[candidate] { return }
	seen[candidate] = true
	candidates << candidate
}

// is_sum_type_name reports whether is sum type name applies in transform.
fn (t &Transformer) is_sum_type_name(name_id u32) bool {
	if name_id == u32(0) { return false }
	return t.sum_types.contains(t.resolve_sum_name(name_id))
}

fn (t &Transformer) sum_target_accepts_variant_type(target_type_id u32, variant_type_id u32) bool {
	if target_type_id == u32(0) || variant_type_id == u32(0) { return false }
	resolved_raw_target := t.resolve_sum_name(t.trim_pointer_type(target_type_id))
	if t.sum_types.contains(resolved_raw_target) {
		for variant_source_id_3 in t.sum_types.type_ids(resolved_raw_target) or { []u32{} } {
			if t.variant_names_match(variant_source_id_3, t.trim_pointer_type(variant_type_id)) {
				return true
			}
			if t.sum_variant_type_accepts_value_type(variant_source_id_3, variant_type_id) {
				return true
			}
		}
	}
	clean_target_id := t.trim_pointer_type(t.normalize_type_alias(target_type_id))

	clean_variant_id := t.trim_pointer_type(t.normalize_type_alias(variant_type_id))

	if clean_target_id == 0 || clean_variant_id == 0 { return false }
	resolved_target_id := t.resolve_sum_name(clean_target_id)
	resolved_target := resolved_target_id
	if resolved_target_id == 0 || !t.sum_types.contains(resolved_target) { return false }
	if t.resolve_sum_name(clean_variant_id) == resolved_target_id { return true }
	if _ := t.resolve_sum_variant_pattern_for_subject(clean_target_id, clean_variant_id) {
		return true
	}
	if clean_target_id != resolved_target_id {
		if _ := t.resolve_sum_variant_pattern_for_subject(resolved_target_id, clean_variant_id) {
			return true
		}
	}
	variant_sum_comparison_type_id := t.resolve_sum_name(t.find_sum_type_for_variant(clean_variant_id))

	return variant_sum_comparison_type_id == resolved_target_id
}

fn (t &Transformer) sum_variant_type_accepts_value_type(variant_type_id u32, value_type_id u32) bool {
	mut clean_variant_type := t.trim_pointer_type(t.normalize_type_alias(variant_type_id))
	mut clean_value_type := t.trim_pointer_type(t.normalize_type_alias(value_type_id))
	if t.variant_names_match(clean_variant_type, clean_value_type) { return true }
	if is_array_type(clean_variant_type) && is_array_type(clean_value_type) {
		clean_variant_type = raw_base(clean_variant_type)
		clean_value_type = raw_base(clean_value_type)
		// Keep module-qualified recursive sum element types distinct. `[]a.Any`
		// and `[]b.Any` are not interchangeable merely because both elements have
		// the short name `Any`; only accept them when the target sum really accepts
		// the source element type.
		if t.is_sum_type_name(clean_variant_type) {
			return t.sum_target_accepts_variant_type(clean_variant_type, clean_value_type)
		}
		return t.variant_names_match(clean_variant_type, clean_value_type)
	}
	return false
}

// is_interface_type_name reports whether is interface type name applies in transform.
fn (t &Transformer) is_interface_type_name(name_id u32) bool {
	if name_id == u32(0) || isnil(t.tc) { return false }
	return (t.resolve_interface_type_name(name_id)) != 0
}

// interface_variant_type supports interface variant type handling for Transformer.
fn (t &Transformer) interface_variant_type(variant_id u32) u32 {
	if is_dotted_type(variant_id) || variant_id in t.structs { return variant_id }
	if qualifies_names(t.cur_module) {
		qualified := type_in_module(t.cur_module, variant_id)
		if qualified in t.structs { return qualified }
	}
	for candidate, _ in t.structs {
		if is_dotted_type(candidate) && unqualified_type(candidate) == variant_id {
			return candidate
		}
	}
	return variant_id
}

// smartcast_target_type supports smartcast target type handling for Transformer.
fn (t &Transformer) smartcast_target_type(sc SmartcastContext) u32 {
	if sc.sum_type_name == source_type_id(option_unwrap_marker) { return sc.variant_name }
	if is_pointer_type(sc.variant_name) {
		return pointer_to(t.resolve_variant(sc.sum_type_name, raw_base(sc.variant_name)))
	}
	if t.is_interface_type_name(sc.sum_type_name) {
		return t.interface_variant_type(sc.variant_name)
	}
	return t.resolve_variant(sc.sum_type_name, sc.variant_name)
}

// sum_type_index supports sum type index handling for Transformer.
fn (t &Transformer) sum_type_index(sum_name_id u32, variant_id u32) int {
	variants := t.sum_type_variants_for_index(sum_name_id)
	if variants.len == 0 { return 0 }
	concrete_variant := if t.active_specialization_args.ids.len > 0 {
		t.subst_type(variant_id, t.active_specialization_args.ids)
	} else {
		variant_id
	}
	return t.sum_type_index_in_variants(variants, concrete_variant)
}

fn (t &Transformer) sum_type_variants_for_index(sum_name_id u32) []u32 {
	// A bare name the checker registered is the storage name of a main or builtin sum
	// type, also inside an imported module's specialization. The candidate lookup below
	// would rebind it to a same-named sum of the current module (`Any` -> `json2.Any`)
	// and tag the value with that sum's variant indices.
	if !isnil(t.tc) && qualifies_names(t.cur_module) && !is_dotted_type(sum_name_id)
		&& t.tc.sum_types.contains(sum_name_id) && type_in_module(t.cur_module, sum_name_id) in t.tc.sum_types.ids {
		if variants := t.sum_types.type_ids(sum_name_id) { return variants.clone() }
	}
	_, variants_source_ids := t.concrete_sum_name_and_variants(sum_name_id)

	return variants_source_ids
}

fn (t &Transformer) concrete_sum_name_and_variants(sum_name_id u32) (u32, []u32) {
	for candidate in t.sum_subject_type_candidates(sum_name_id) {
		variants := t.concrete_sum_variants_for_candidate(candidate)
		if variants.len > 0 { return candidate, variants }
	}
	resolved := t.resolve_sum_name(sum_name_id)
	name := resolved
	if variants := t.sum_types.type_ids(name) { return resolved, variants.clone() }
	if !isnil(t.tc) {
		if variants := t.tc.sum_types.type_ids(resolved) { return resolved, variants.clone() }
	}
	return resolved, []u32{}
}

fn (t &Transformer) concrete_sum_variants_for_candidate(sum_name_id u32) []u32 {
	syntax := source_type_syntax(sum_name_id)
	args := syntax.generic_app_args()
	is_generic := syntax.generic_app_valid()
	if variants := t.sum_types.type_ids(sum_name_id) {
		// The table has the sum types of every module by their short names too.
		if !is_generic && t.bare_sum_name_names_local_type(sum_name_id) { return []u32{} }
		if is_generic {
			params := t.sum_generic_params_for_base_id(syntax.generic_app_base())
			if params.len == args.len && params.len > 0 {
				return substitute_sum_variant_list(variants, args, params)
			}
		}
		return variants.clone()
	}
	if !isnil(t.tc) {
		if variants := t.tc.sum_types.type_ids(sum_name_id) {
			if is_generic {
				params := t.sum_generic_params_for_base_id(syntax.generic_app_base())
				if params.len == args.len && params.len > 0 {
					return substitute_sum_variant_list(variants, args, params)
				}
			}
			return variants.clone()
		}
	}
	if !is_generic { return []u32{} }
	for candidate in t.sum_subject_type_candidates(syntax.generic_app_base()) {
		candidate_name := candidate
		params := t.sum_generic_params_for_base_id(candidate)
		if params.len == 0 || params.len != args.len { continue }
		if variants := t.sum_types.type_ids(candidate_name) {
			return substitute_sum_variant_list(variants, args, params)
		}
		if !isnil(t.tc) {
			if variants := t.tc.sum_types.type_ids(candidate) {
				return substitute_sum_variant_list(variants, args, params)
			}
		}
	}
	return []u32{}
}

fn (t &Transformer) sum_generic_params_for_base_id(base u32) []string {
	if isnil(t.tc) { return []string{} }
	if params := t.tc.sum_generic_params[base] { return types.generic_param_texts(params) }
	short := unqualified_type(base)
	if params := t.tc.sum_generic_params[short] { return types.generic_param_texts(params) }
	return []string{}
}

fn substitute_sum_variant_list(variants []u32, args []u32, params []string) []u32 {
	mut concrete := []u32{cap: variants.len}
	for variant in variants {
		concrete << substitute_generic_type_text_with_params(variant, args, params)
	}
	return concrete
}

// sum_type_index_in_variants supports sum type index in variants handling for transform.
fn (t &Transformer) sum_type_index_in_variants(variants_ids []u32, variant_id u32) int {
	for i, variant in variants_ids {
		if t.variant_names_match(variant, variant_id) { return i + 1 }
	}
	return 0
}

// is_index_backed_smartcast_source reports whether a smartcast subject is read
// through an index. Indexed subjects keep their existing lowering.
fn (t &Transformer) is_index_backed_smartcast_source(expr_id NodeId) bool {
	node := t.node_value(expr_id)
	if node.kind == .index {
		return true
	}
	if node.kind in [.selector, .paren] && node.children_count > 0 {
		return t.is_index_backed_smartcast_source(t.first_child(node))
	}
	return false
}

// is_sum_stored_is_subject reports whether a type test subject is stored as a sum
// and read directly, so a narrowing to an interface variant can use the extracted box.
fn (t &Transformer) is_sum_stored_is_subject(expr_id NodeId) bool {
	if t.is_index_backed_smartcast_source(expr_id) {
		return false
	}
	raw_type := t.normalize_type_alias(t.trim_all_pointer_type(t.raw_expr_type_without_smartcast(expr_id)))
	return t.sum_types.contains(t.resolve_sum_name(raw_type))
}

// narrowed_sum_interface_for_is returns the narrowed subject type after
// confirming that the subject is stored as a sum.
fn (t &Transformer) narrowed_sum_interface_for_is(expr_id NodeId) ?u32 {
	if !t.is_sum_stored_is_subject(expr_id) {
		return none
	}
	return t.node_type(expr_id)
}

// is_pattern_tested_on_narrowed_interface reports whether a type test or cast
// pattern is an interface or an implementation of the narrowed subject type.
fn (t &Transformer) is_pattern_tested_on_narrowed_interface(pattern_id u32, narrowed u32) bool {
	if pattern_id == flat.source_type_none
		&& t.is_builtin_ierror_interface_name(t.trim_pointer_type(narrowed)) {
		return true
	}
	pattern := t.trim_all_pointer_type(pattern_id)
	if _ := t.resolve_interface_pattern_interface(pattern) {
		return true
	}
	if _ := t.resolve_interface_pattern(pattern, narrowed) {
		return true
	}
	return false
}

// interface_is_access_expr returns the value whose tag an interface `is` test reads.
// An interface variant extracted from a sum already holds the runtime type tag, so
// a further interface or concrete implementation test uses that box.
fn (mut t Transformer) interface_is_access_expr(expr_id NodeId, expr_type_id u32, pattern_id u32) (NodeId, u32, Op) {
	if narrowed := t.narrowed_sum_interface_for_is(expr_id) {
		if t.is_pattern_tested_on_narrowed_interface(pattern_id, narrowed) {
			value := t.transform_expr(expr_id)
			value_type := t.node_type(value)
			return value, value_type, Op.dot
		}
	}
	return t.pointer_sum_access_expr(expr_id, expr_type_id)
}

// transform_is_expr transforms transform is expr data for transform.
fn (mut t Transformer) transform_is_expr(id NodeId, node Node) NodeId {
	if node.children_count == 0 { return id }
	expr_id := t.first_child(node)
	if check := t.smartcasted_sum_is_expr_check(expr_id, node.source_value_id()) { return check }
	mut expr_type := t.node_type(expr_id)
	if t.expr_has_smartcast(expr_id) {
		// Inside an `is` branch, `node_type` can report the smartcast target (an enum or
		// a fixed array) instead of the interface; test the tag of the stored box.
		raw_type := t.raw_expr_type_without_smartcast(expr_id)
		if raw_type != 0 && raw_type != expr_type
			&& t.is_interface_type_name(t.trim_pointer_type(raw_type)) {
			expr_type = raw_type
		}
	}
	expr_type_id := expr_type

	clean_type0_id := t.trim_pointer_type(expr_type)
	mut concrete_expr_type := t.normalize_type_alias(clean_type0_id)
	mut resolved_expr_sum_id := t.resolve_sum_name(concrete_expr_type)
	alias_type := t.normalize_type_alias_chain(concrete_expr_type)
	alias_sum := t.resolve_sum_name(alias_type)
	if t.sum_types.contains(alias_sum) {
		concrete_expr_type = alias_type
		resolved_expr_sum_id = alias_sum
	}

	// Inside a `$for v in T.variants` body the pattern is the loop variable;
	// the unroll substitutes it later, so there is nothing to validate yet.
	if t.cloning_comptime_for_depth == 0
		&& !t.validate_specialized_is_expr(concrete_expr_type, resolved_expr_sum_id, node.source_value_id()) {
		return t.make_bool_literal(false)
	}
	// Keep a concrete generic sum's arguments instead of its declaration key.
	clean_type := (if t.sum_types.contains(clean_type0_id) {
		clean_type0_id
	} else if t.sum_types.contains(resolved_expr_sum_id) {
		concrete_expr_type
	} else if _ := t.resolve_sum_variant_pattern_for_subject(clean_type0_id, node.source_value_id()) {
		clean_type0_id
	} else {
		t.find_sum_type_for_variant(node.source_value_id())
	})
	if t.is_builtin_ierror_interface_name(clean_type0_id) && node.source_value_id() == flat.source_type_none {
		new_expr0, value_type_source_id_2, op := t.interface_is_access_expr(expr_id, expr_type,
			flat.source_type_none)

		new_expr := t.stable_transformed_expr_for_reuse(new_expr0, value_type_source_id_2, 'ierror_is')
		typ := t.make_selector_op(new_expr, '_typ', flat.source_type_int, op)
		return t.make_ierror_none_type_check(typ, clean_type0_id)
	}
	if t.is_interface_type_name(clean_type0_id) {
		new_expr0, value_type_source_id_3, op := t.interface_is_access_expr(expr_id, expr_type,
			node.source_value_id())

		new_expr := t.stable_transformed_expr_for_reuse(new_expr0, value_type_source_id_3, 'iface_is')
		pattern_id := if t.is_builtin_ierror_interface_name(clean_type0_id) && node.source_value_id() == flat.source_type_none {
			source_type_id('None__')
		} else {
			node.source_value_id()
		}
		// Interface runtime tags describe the stored concrete value, not whether the
		// source pattern asks to expose that value through a pointer smartcast.
		// Resolve `is &Concrete` against `Concrete`, while retaining the original
		// pattern in the smartcast context.
		concrete_pattern_name_id := t.trim_all_pointer_type(pattern_id)

		if target_iface_id := t.resolve_interface_pattern_interface(concrete_pattern_name_id) {
			if check := t.make_interface_target_is_check(new_expr, expr_type, clean_type0_id,
				target_iface_id)
			{
				return check
			}
		}
		type_ids := t.interface_impl_type_ids(clean_type0_id, concrete_pattern_name_id)
		if type_ids.len > 0 {
			stable_expr := if type_ids.len > 1 {
				t.stable_transformed_expr_for_reuse(new_expr, expr_type, 'iface_is')
			} else {
				new_expr
			}
			typ := t.make_selector_op(stable_expr, '_typ', flat.source_type_int, op)
			mut check := t.make_infix(.eq, typ, t.make_int_literal(type_ids[0]))
			for i in 1 .. type_ids.len {
				next := t.make_infix(.eq, typ, t.make_int_literal(type_ids[i]))
				check = t.make_infix(.logical_or, check, next)
			}
			return check
		}
		if pattern_type := t.resolve_interface_pattern(concrete_pattern_name_id, clean_type0_id) {
			return t.add_unary(new_expr, Node{ kind: .is_expr, source_value: pattern_type, typ: flat.source_type_bool })
		}
		object := t.make_selector_op(new_expr, '_object', flat.source_type_voidptr, op)
		return t.make_infix(.ne, object, t.a.add(.nil_literal))
	}
	resolved_clean_type := t.resolve_sum_name(clean_type)
	if clean_type == 0 || !t.sum_types.contains(resolved_clean_type) {
		return t.make_bool_literal(true)
	}
	// Route a value-context `match`/`if` subject (e.g. `(match n { First { make_circle()!
	// } else { make_square()! } }) is Circle`) through value lowering so a propagating
	// branch tail is materialized as a value instead of in a value-less statement context.
	// `transform_value_operand` is a no-op for the common non-branch subjects.
	new_expr := t.transform_value_operand(expr_id)
	// Mutable array/map loop bindings are storage pointers, but their rvalue
	// transform above already loads the sum value. Build the tag/path checks from
	// the transformed storage type so the value is not dereferenced twice.
	mut check_expr_type := t.node_type(new_expr)
	if !is_known_type(check_expr_type) {
		check_expr_type = expr_type_id
	}
	if node.typ_text() != 'match_exact' {
		if check := t.make_sum_type_alias_pattern_check(new_expr, check_expr_type, clean_type,
			node.source_value_id())
		{
			return check
		}
	}
	if check := t.make_sum_type_pattern_check(new_expr, check_expr_type, clean_type, node.source_value_id()) {
		return check
	}
	return t.make_bool_literal(true)
}

fn (mut t Transformer) make_sum_type_alias_pattern_check(expr NodeId, expr_type_id u32, sum_name_id u32, pattern_id u32) ?NodeId {
	// A declared variant has its own tag, even when it aliases another variant.
	// Keep `is` consistent with the exact variant selected by `match`.
	if t.sum_variant_name(sum_name_id, pattern_id) != none {
		return none
	}
	variants := t.sum_alias_equivalent_variants(sum_name_id, pattern_id)
	if variants.len <= 1 { return none }
	stable_expr := t.stable_transformed_expr_for_reuse(expr, expr_type_id, 'sum_is')
	mut check := flat.empty_node
	for variant in variants {
		next := t.make_sum_type_pattern_check(stable_expr, expr_type_id, sum_name_id, variant) or {
			continue
		}
		if check < 0 {
			check = next
		} else {
			check = t.make_infix(.logical_or, check, next)
		}
	}
	if check < 0 { return none }
	return check
}

fn (t &Transformer) sum_alias_equivalent_variants(sum_name_id u32, pattern_id u32) []u32 {
	resolved_sum_id := t.resolve_sum_name(t.trim_pointer_type(sum_name_id))

	variants := t.sum_type_variants_for_index(resolved_sum_id)
	if variants.len == 0 {
		return []u32{}
	}
	mut pattern_forms := []AliasEquivalentForms{}
	for name_source_id in t.interface_alias_equivalent_names(pattern_id) {
		pattern_forms << t.alias_equivalent_forms(name_source_id)
	}
	mut result := []u32{}
	for variant in variants {
		if t.type_name_matches_any_alias_equivalent(variant, pattern_forms) {
			result << variant
		}
	}
	return result
}

// AliasEquivalentForms holds a type name, its spelling normalized in the current
// module, and the short names of both.
struct AliasEquivalentForms {
	name             u32
	normalized       u32
	short            u32
	normalized_short u32
}

fn (t &Transformer) alias_equivalent_forms(name_id u32) AliasEquivalentForms {
	normalized_id := t.normalize_type_in_module(name_id, t.cur_module)
	return AliasEquivalentForms{
		name:             name_id
		normalized:       normalized_id
		short:            t.variant_short_name(name_id)
		normalized_short: t.variant_short_name(normalized_id)
	}
}

fn (t &Transformer) type_name_matches_any_alias_equivalent(name_id u32, candidates []AliasEquivalentForms) bool {
	n := t.alias_equivalent_forms(name_id)
	for c in candidates {
		if n.name == c.name || n.name == c.normalized || n.normalized == c.name
			|| n.normalized == c.normalized || n.short == c.short || n.short == c.normalized_short
			|| n.normalized_short == c.short || n.normalized_short == c.normalized_short {
			return true
		}
	}
	return false
}

// smartcasted_sum_is_subject_type keeps branch smartcasts on the same sum whose
// tag the condition tests.
fn (t &Transformer) smartcasted_sum_is_subject_type(expr_id NodeId, pattern_id u32) ?u32 {
	key := t.expr_key(expr_id)
	if key.len == 0 { return none }
	sc := t.find_smartcast(key) or { return none }
	return t.smartcasted_sum_is_subject_type_in(expr_id, sc, pattern_id)
}

// smartcasted_sum_is_subject_type_in is smartcasted_sum_is_subject_type with `sc`
// as the narrowing active for the subject.
fn (t &Transformer) smartcasted_sum_is_subject_type_in(expr_id NodeId, sc SmartcastContext, pattern_id u32) ?u32 {
	raw_sum_id := t.trim_pointer_type(t.raw_expr_type_without_smartcast(expr_id))

	resolved_sum_id := t.resolve_sum_name(raw_sum_id)
	if resolved_sum_id == 0 || !t.sum_types.contains(resolved_sum_id)
		|| t.resolve_sum_name(sc.sum_type_name) != resolved_sum_id {
		return none
	}
	if _ := t.resolve_sum_variant_pattern_for_subject(raw_sum_id, pattern_id) {
		return raw_sum_id
	}
	return none
}

fn (mut t Transformer) smartcasted_sum_is_expr_check(expr_id NodeId, pattern_id u32) ?NodeId {
	sum_type := t.smartcasted_sum_is_subject_type(expr_id, pattern_id) or { return none }
	plain := t.make_plain_expr_for_smartcast(expr_id)
	return t.make_sum_type_pattern_check(plain, sum_type, sum_type, pattern_id)
}

fn (mut t Transformer) validate_specialized_is_expr(subject_type_id u32, resolved_sum_id u32, pattern_id u32) bool {
	pattern := source_type_name(pattern_id)
	subject_type := source_type_name(subject_type_id)
	if !t.validating_generic_spec || subject_type_id == u32(0)
		|| t.type_text_has_generic_placeholder(subject_type_id, t.cur_module) {
		return true
	}
	if t.sum_types.contains(resolved_sum_id) {
		if pattern_id == u32(0) || t.type_text_has_generic_placeholder(pattern_id, t.cur_module) {
			return true
		}
		if _ := t.resolve_sum_variant_pattern_for_subject(subject_type_id, pattern_id) {
			return true
		}
		t.record_monomorph_error('`${pattern}` is not a variant of sum type `${flat.source_type_name(resolved_sum_id)}`')
		return false
	}
	if t.is_interface_type_name(subject_type_id) {
		if pattern_id == u32(0) || t.type_text_has_generic_placeholder(pattern_id, t.cur_module) {
			return true
		}
		if t.is_builtin_ierror_interface_name(subject_type_id) && pattern_id == flat.source_type_none {
			return true
		}
		if _ := t.resolve_interface_pattern(pattern_id, subject_type_id) { return true }
		if _ := t.resolve_interface_pattern_interface(pattern_id) {
			// A test against another interface is valid even when no type implements both.
			return true
		}
		if t.is_builtin_ierror_interface_name(subject_type_id) {
			t.record_monomorph_error('`${pattern}` is not compatible with `IError`')
		} else if t.specialized_is_pattern_known(pattern_id) {
			t.record_monomorph_error('`${pattern}` is not compatible with interface `${subject_type}`')
		} else {
			t.record_monomorph_error('unknown type `${pattern}`')
		}
		return false
	}
	t.record_monomorph_error('`is` can only be used with sum type or interface values, not `${subject_type}`')
	return false
}

fn (t &Transformer) specialized_is_pattern_known(pattern_id u32) bool {
	for candidate in t.interface_pattern_candidates(pattern_id) {
		if types.is_builtin_type_name_id(candidate) || t.interface_pattern_candidate_known(candidate) {
			return true
		}
		clean := source_type_syntax(candidate).trimmed()
		shape := source_type_shape(clean)
		if shape.has(.array_type) || shape.has(.map_type) || shape.has(.leading_bracket)
			|| shape.has(.function_spaced) || shape.has(.function_compact) {
			if t.tc.parse_type(clean).source_type_id() != flat.source_type_unknown { return true }
		}
	}
	return false
}

fn (t &Transformer) interface_impl_type_id(iface_name_id u32, concrete_name_id u32) ?int {
	if iface_name_id == 0 || concrete_name_id == 0 || isnil(t.tc) { return none }
	iface_id := t.resolve_interface_type_name(iface_name_id)
	if iface_id == 0 { return none }
	concrete_id := t.interface_concrete_impl_name(concrete_name_id) or { return none }
	requested_qualified := is_dotted_type(concrete_name_id)
		|| concrete_id != concrete_name_id
	iface_candidates := t.interface_impl_type_id_iface_candidates(iface_id)
	for impl_iface_id in iface_candidates {
		if impl_index := t.interface_impl_indexes[impl_iface_id] {
			if type_id := impl_index.ids[concrete_id] { return type_id }
		}
	}
	if !requested_qualified {
		for impl_iface_id in iface_candidates {
			impl_index := t.interface_impl_indexes[impl_iface_id] or { continue }
			for impl_name_id in impl_index.names.ids {
				if unqualified_type(impl_name_id) == unqualified_type(concrete_id) {
					return impl_index.ids[impl_name_id]
				}
			}
		}
	}
	// Generic specialization can introduce a concrete implementation after the
	// immutable transform indexes were prepared. Fall back to the live checker
	// only for those late names.
	for impl_iface_id in iface_candidates {
		is_ierror := t.is_builtin_ierror_interface_name(impl_iface_id)
		impl_names := if is_ierror {
			t.tc.ierror_impl_names()
		} else {
			t.tc.interface_impl_names(impl_iface_id)
		}
		type_ids := if is_ierror {
			types.stable_interface_type_ids(impl_names)
		} else {
			t.tc.interface_type_ids(impl_iface_id)
		}
		for impl_name_id in impl_names {
			if impl_name_id == concrete_id { return type_ids[impl_name_id] }
		}
	}
	if !requested_qualified {
		for impl_iface_id in iface_candidates {
			is_ierror := t.is_builtin_ierror_interface_name(impl_iface_id)
			impl_names := if is_ierror {
				t.tc.ierror_impl_names()
			} else {
				t.tc.interface_impl_names(impl_iface_id)
			}
			type_ids := if is_ierror {
				types.stable_interface_type_ids(impl_names)
			} else {
				t.tc.interface_type_ids(impl_iface_id)
			}
			for impl_name_id in impl_names {
				if unqualified_type(impl_name_id) == unqualified_type(concrete_id) {
					return type_ids[impl_name_id]
				}
			}
		}
	}
	return none
}

fn (t &Transformer) interface_container_cast_type_id(iface_name_id u32, target_name_id u32) ?int {
	if type_id := t.interface_impl_type_id(iface_name_id, target_name_id) { return type_id }
	iface_id := t.resolve_interface_type_name(iface_name_id)

	if iface_id == 0 { return none }
	concrete_id := t.interface_concrete_impl_name(target_name_id) or { return none }
	if interface_pattern_is_collapsed_container_type(concrete_id) {
		type_idx := t.type_index(concrete_id, t.cur_module)
		if type_idx <= 0 { return none }
		// A late container (introduced by specialization after the immutable index
		// snapshot) has no dispatch ID. Its value type index leaves the
		// interface_dispatch_id_marker byte zero, which no dispatch ID does, so the
		// index itself is an unambiguous tag that type_idx() can return.
		if type_idx & types.interface_dispatch_id_marker != 0 { return none }
		return type_idx
	}
	index := t.interface_impl_index_for_transform(iface_id)
	mut impls := index.names.ids.clone()
	if concrete_id !in impls {
		impls << concrete_id
	}
	ids := types.stable_interface_type_ids_preserving_prefix(index.names.ids, impls)
	return ids[concrete_id] or { none }
}

fn (t &Transformer) interface_impl_type_id_iface_candidates(iface_id u32) []u32 {
	mut candidates := []u32{}
	syntax := source_type_syntax(iface_id)
	short := syntax.unqualified()
	if short != iface_id && (flat.source_type_query(iface_id).has(.main_prefix) || syntax.builtin_prefix()) {
		candidates << short
	}
	candidates << iface_id
	if !is_dotted_type(iface_id) {
		qualified := t.tc.qualify_type_name(iface_id)
		if qualified != iface_id { candidates << qualified }
	}
	mut result := []u32{}
	for candidate in candidates {
		if candidate == 0 || candidate in result { continue }
		candidate_syntax := source_type_syntax(candidate)
		if t.is_builtin_ierror_interface_name(candidate) || candidate in t.tc.interface_names
			|| (candidate_syntax.generic_app_valid()
				&& candidate_syntax.generic_app_base() in t.tc.interface_names) {
			result << candidate
		}
	}
	return result
}

fn (t &Transformer) interface_impl_type_ids(iface_name_id u32, concrete_name_id u32) []int {
	mut ids := []int{}
	for equivalent_name_source_id in t.interface_alias_equivalent_names(concrete_name_id) {
		id := t.interface_impl_type_id(iface_name_id, equivalent_name_source_id) or { continue }
		if id !in ids {
			ids << id
		}
	}
	// Boxing keeps array element aliases. Include registered array spellings
	// with the same underlying type in both directions, as for scalar aliases.
	if flat.source_type_shape(concrete_name_id).has(.leading_bracket) && !isnil(t.tc) {
		base := t.normalize_type_alias(concrete_name_id)
		index := t.interface_impl_index_for_transform(t.resolve_interface_type_name(iface_name_id))
		for name in index.names.ids {
			if flat.source_type_shape(name).has(.leading_bracket)
				&& t.normalize_type_alias(name) == base {
				if id := index.ids[name] {
					if id !in ids { ids << id }
				}
			}
		}
	}
	return ids
}

// interface_alias_equivalent_names returns `name`, its normalized spelling and the
// aliases equivalent to either, memoized for the current module and file.
fn (t &Transformer) interface_alias_equivalent_names(name_id u32) []u32 {
	if isnil(t.alias_equivalent_names_cache) {
		return t.interface_alias_equivalent_names_uncached(name_id)
	}
	mut cache := t.alias_equivalent_names_cache
	if !same_transform_text(cache.module, t.cur_module) || !same_transform_text(cache.file, t.cur_file) {
		cache.module = t.cur_module
		cache.file = t.cur_file
		cache.entries.clear()
	}
	if names := cache.entries[name_id] { return names.clone() }
	names := t.interface_alias_equivalent_names_uncached(name_id)
	cache.entries[name_id] = names.clone()
	return names
}

fn (t &Transformer) interface_alias_equivalent_names_uncached(name_id u32) []u32 {
	mut names := []u32{}
	mut seen := map[u32]bool{}
	t.push_interface_alias_equivalent_name(mut names, mut seen, name_id)
	if isnil(t.tc) { return names }
	normalized := t.normalize_type_in_module(name_id, t.cur_module)
	t.push_interface_alias_equivalent_name(mut names, mut seen, normalized)
	allow_short_match := !is_dotted_type(name_id) && !is_dotted_type(normalized)
	name_short := t.variant_short_name(name_id)
	normalized_short := t.variant_short_name(normalized)
	for alias_source_id, target in t.tc.type_aliases.ids {
		target_normalized := t.normalize_type_in_module(target, t.cur_module)
		target_short := t.variant_short_name(target)
		target_normalized_short := t.variant_short_name(target_normalized)
		if target == name_id || target == normalized || target_normalized == name_id || target_normalized == normalized
			|| (allow_short_match && (target_short == name_short || target_short == normalized_short || target_normalized_short == name_short || target_normalized_short == normalized_short)) {
			t.push_interface_alias_equivalent_name(mut names, mut seen, alias_source_id)
			t.push_interface_alias_equivalent_name(mut names, mut seen, target)
			t.push_interface_alias_equivalent_name(mut names, mut seen, target_normalized)
		}
	}
	return names
}

fn (t &Transformer) push_interface_alias_equivalent_name(mut names []u32, mut seen map[u32]bool, name u32) {
	if name == 0 || seen[name] { return }
	seen[name] = true
	names << name
}

fn (t &Transformer) interface_concrete_impl_name(name_id u32) ?u32 {
	if alias := t.function_alias_impl_name(name_id) { return alias }
	shape := source_type_shape(name_id)
	syntax := source_type_syntax(name_id)
	if shape.has(.array_type) {
		typ := t.tc.parse_type(name_id)
		if typ is types.Array { return typ.source_type_id() }
	}
	if shape.has(.map_type) {
		typ := t.tc.parse_type(name_id)
		if typ is types.Map { return typ.source_type_id() }
	}
	if shape.has(.leading_bracket) {
		typ := t.tc.parse_type(name_id)
		if typ is types.ArrayFixed { return typ.source_type_id() }
	}
	if interface_concrete_primitive_type(name_id) { return name_id }
	if syntax.builtin_prefix() && interface_concrete_primitive_type(syntax.builtin_base()) {
		return syntax.builtin_base()
	}
	if shape.has(.dotted) && interface_concrete_primitive_type(syntax.unqualified()) {
		return syntax.unqualified()
	}
	if syntax.generic_app_valid() && !t.generic_arg_is_unresolved(name_id) {
		base := syntax.generic_app_base()
		if base in t.tc.structs || t.tc.type_aliases.contains(base) { return name_id }
		if !is_dotted_type(base) && t.cur_module.len > 0 && t.cur_module !in [
			'main',
			'builtin',
		] {
			qualified := type_in_module(t.cur_module, base)
			if qualified in t.tc.structs || t.tc.type_aliases.contains(qualified) {
				return flat.source_type_composition_two(.concat, qualified, syntax.generic_app_legacy_suffix())
			}
		}
	}
	if !shape.has(.dotted) {
		if t.cur_file.len > 0 {
			for candidate in t.tc.file_selective_import_ids(t.cur_file, name_id) or { []u32{} } {
				if candidate in t.tc.structs || t.tc.type_aliases.contains(candidate) || candidate in t.tc.enum_names {
					return candidate
				}
			}
		}
		if qualifies_names(t.cur_module) {
			qualified := type_in_module(t.cur_module, name_id)
			if qualified in t.tc.structs || t.tc.type_aliases.contains(qualified) || qualified in t.tc.enum_names {
				return qualified
			}
		}
	}
	if name_id in t.tc.structs || t.tc.type_aliases.contains(name_id) || name_id in t.tc.enum_names {
		return name_id
	}
	for struct_name_source_id, _ in t.tc.structs {
		candidate := struct_name_source_id
		if unqualified_type(candidate) == name_id { return candidate }
	}
	for alias_name_source_id, _ in t.tc.type_aliases.ids {
		candidate := alias_name_source_id
		if unqualified_type(candidate) == name_id { return candidate }
	}
	return none
}

fn interface_concrete_primitive_type(id u32) bool {
	return id in [flat.source_type_bool, flat.source_type_int, flat.source_type_i8,
		flat.source_type_i16, flat.source_type_i32, flat.source_type_i64, flat.source_type_isize,
		flat.source_type_uint, flat.source_type_u8, flat.source_type_u16, flat.source_type_u32,
		flat.source_type_u64, flat.source_type_f32, flat.source_type_f64, flat.source_type_string,
		flat.source_type_char, flat.source_type_rune, flat.source_type_voidptr]
}

fn (t &Transformer) function_alias_impl_name(name_id u32) ?u32 {
	clean := source_type_syntax(name_id).trimmed()
	shape := source_type_shape(clean)
	if !shape.has(.function_compact) && !shape.has(.function_spaced) { return none }
	mut aliases := t.tc.type_aliases.keys()
	aliases.sort_with_compare(compare_helper_source_types)
	for alias in aliases {
		target := t.tc.type_aliases.type_id(alias) or { continue }
		if source_type_syntax(target).trimmed() == clean { return alias }
	}
	return none
}

// make_sum_is_check builds make sum is check data for transform.
fn (mut t Transformer) make_sum_is_check(expr NodeId, expr_type_id u32, sum_name_id u32, variant_id u32) NodeId {
	expr_type_shape := source_type_shape(expr_type_id)

	tag := t.make_sum_tag_selector(expr, if expr_type_shape.has(.pointer) {
		.arrow
	} else {
		.dot
	})
	return t.make_infix(.eq, tag, t.make_int_literal(t.sum_type_index(sum_name_id, variant_id)))
}

// sum_variant_path supports sum variant path handling for Transformer.
fn (t &Transformer) sum_variant_path(sum_name_id u32, variant_id u32) []u32 {
	clean_sum_id := t.trim_pointer_type(sum_name_id)

	for candidate_source_id_2 in t.sum_subject_type_candidates(clean_sum_id) {
		if direct_id := t.sum_variant_name(candidate_source_id_2, variant_id) {
			return [direct_id]
		}
	}
	mut visited := map[u32]bool{}
	return t.sum_variant_path_inner(sum_name_id, variant_id, mut visited).clone()
}

// sum_variant_path_inner supports sum variant path inner handling for Transformer.
fn (t &Transformer) sum_variant_path_inner(sum_name_id u32, variant_id u32, mut visited map[u32]bool) []u32 {
	clean_sum_id := t.trim_pointer_type(sum_name_id)

	for candidate_source_id_3 in t.sum_subject_type_candidates(clean_sum_id) {
		if direct_id := t.sum_variant_name(candidate_source_id_3, variant_id) {
			return [direct_id]
		}
	}
	resolved_sum_id := t.resolve_sum_name(clean_sum_id)
	if resolved_sum_id == 0 || resolved_sum_id in visited {
		return []u32{}
	}
	visited[resolved_sum_id] = true
	variants := t.concrete_sum_variants_for_candidate(clean_sum_id)
	if variants.len == 0 {
		return []u32{}
	}
	for direct in variants {
		direct_sum_id := t.resolve_sum_name(t.trim_pointer_type(direct))
		direct_sum := direct_sum_id
		if direct_sum_id == resolved_sum_id || !t.sum_types.contains(direct_sum) {
			continue
		}
		nested := t.sum_variant_path_inner(direct_sum_id, variant_id, mut visited)
		if nested.len == 0 { continue }
		mut path := []u32{cap: nested.len + 1}
		path << direct
		path << nested
		return path
	}
	return []u32{}
}

// sum_variant_pointer_expr turns `&Variant(value)` into the address of the
// variant inside the sum storage when `value` is a smartcast variant of a sum
// held behind a pointer. That address is as stable as the pointee, unlike a
// heap copy of the variant.
fn (mut t Transformer) sum_variant_pointer_expr(id NodeId, storage_type u32, sum_id u32) ?NodeId {
	if !is_pointer_type(storage_type) || is_pointer_type(t.trim_pointer_type(storage_type)) {
		return none
	}
	base_sum := t.resolve_sum_name(t.trim_pointer_type(storage_type))
	if base_sum == 0 || !t.sum_types.contains(base_sum) {
		return none
	}
	if t.sum_variant_path(base_sum, sum_id).len == 0 || t.smartcasts_for_expr(id).len == 0 {
		return none
	}
	value := t.transform_expr(id)
	if t.node_type(value) != sum_id {
		return none
	}
	return t.make_prefix_typed(.amp, value, pointer_to(sum_id))
}

// make_sum_type_pattern_check builds make sum type pattern check data for transform.
fn (mut t Transformer) make_sum_type_pattern_check(expr NodeId, expr_type_id u32, sum_name_id u32, variant_id u32) ?NodeId {
	clean_sum := t.trim_pointer_type(sum_name_id)
	path := t.sum_variant_path(clean_sum, variant_id)
	if path.len == 0 { return none }
	stable_expr := if path.len > 1 {
		t.stable_transformed_expr_for_reuse(expr, expr_type_id, 'sum_is')
	} else {
		expr
	}
	mut current := stable_expr
	mut current_type := expr_type_id
	mut current_sum := clean_sum
	mut chain := flat.empty_node
	for i, path_variant in path {
		cmp := t.make_sum_is_check(current, current_type, current_sum, path_variant)
		if chain < 0 { chain = cmp } else { chain = t.make_infix(.logical_and, chain, cmp) }
		if i == path.len - 1 { break }
		qv := t.resolve_variant(current_sum, path_variant)
		field_type := qv
		current = t.make_selector_op(current, sum_field_name(source_type_name(qv)), field_type, if is_pointer_type(current_type) {
			.arrow
		} else {
			.dot
		})
		current_type = field_type
		current_sum = t.trim_pointer_type(qv)
	}
	return chain
}

// transform_as_expr converts transform as expr data for transform.
fn (mut t Transformer) transform_as_expr(id NodeId, node Node) NodeId {
	if node.children_count == 0 { return id }
	first_child := t.first_child(node)
	if t.is_value_match_or_if_operand(first_child) {
		// A `match`/`if` operand of an `as` cast, e.g. `(match x { ... }) as Variant`,
		// is a value expression whose (possibly propagating) branch tails must be
		// lowered as values. Materialize it into a value temp first, then re-run the
		// `as` conversion over that temp (mirrors the option-source path below).
		mut operand_type := t.raw_expr_type_without_smartcast(first_child)
		if operand_type == 0 {
			operand_type = t.node_type(first_child)
		}
		if operand_type == 0 {
			operand_type = t.resolve_expr_type(first_child)
		}
		value := t.transform_expr_for_type(first_child, operand_type)
		start := t.a.children.len
		t.a.children << value
		return t.transform_as_expr(id, Node{
			kind:           .as_expr
			source_value:   node.source_value_id()
			typ:            node.typ
			children_start: start
			children_count: 1
			pos:            node.pos
		})
	}
	mut expr_id := t.first_child(node)
	mut unchecked_optional_unwrap := false
	expr_node := t.node_value(expr_id)
	if expr_node.kind == .or_expr && expr_node.value == '?' && expr_node.children_count > 0 {
		source_id := t.first_child(expr_node)
		mut source_type := t.raw_expr_type_without_smartcast(source_id)
		if source_type == 0 {
			source_type = t.node_type(source_id)
		}
		if t.is_optional_type_name(source_type) {
			expr_id = source_id
			unchecked_optional_unwrap = true
		}
	}
	// `as` converts from the expression's storage type. Inside an `is` branch,
	// `node_type` reports the smartcast target instead; using that here makes an
	// interface-to-interface cast look like a no-op and leaves the source box on
	// the RHS (for example `layout as Widget`).
	mut expr_type := t.raw_expr_type_without_smartcast(expr_id)
	if expr_type == 0 {
		expr_type = t.node_type(expr_id)
	}
	if t.is_optional_type_name(expr_type) {
		optional_type := t.qualify_optional_type(expr_type)

		target_type_type := t.qualify_optional_type(node.source_value_id())

		if t.is_optional_type_name(target_type_type)
			&& t.normalize_type_alias(optional_type) == t.normalize_type_alias(target_type_type) {
			return t.make_plain_expr_for_smartcast(expr_id)
		}
		payload_type := t.optional_base_type(optional_type)

		// `as` starts from the option's storage value. Inside nested `x != none`
		// and `x is Variant` branches, transforming `x` normally would apply both
		// smartcasts before this code selects `.value`, then extract the variant a
		// second time.
		source := if unchecked_optional_unwrap {
			t.transform_optional_wrapper_expr(expr_id)
		} else if t.expr_has_smartcast(expr_id) {
			t.make_plain_expr_for_smartcast(expr_id)
		} else {
			t.transform_expr(expr_id)
		}
		value := t.make_selector(source, 'value', payload_type)
		// The payload selector reads the option wrapper directly. Transforming it
		// again would apply the active option smartcast a second time.
		mut value_params := t.a.nodes[value].generic_params().clone()
		value_params << transformed_option_unwrap_access_marker
		t.set_node_generic_params(int(value), value_params)
		if t.normalize_type_alias(payload_type) == t.normalize_type_alias(node.source_value_id()) {
			return value
		}
		if t.sum_types.contains(t.resolve_sum_name(t.trim_pointer_type(payload_type))) {
			return t.project_sum_value(value, payload_type, node.source_value_id())
		}
		start := t.a.children.len
		t.a.children << value
		return t.transform_as_expr(id, Node{
			kind:           .as_expr
			source_value:   node.source_value_id()
			typ:            node.typ
			children_start: start
			children_count: 1
			pos:            node.pos
		})
	}
	// Inside a branch that narrowed a sum to an interface variant, convert from the
	// extracted interface box. The outer sum holds no interface `_typ` to test.
	mut iface_box := flat.empty_node
	if narrowed := t.narrowed_sum_interface_for_is(expr_id) {
		if t.is_interface_type_name(t.trim_pointer_type(narrowed))
			&& t.is_pattern_tested_on_narrowed_interface(node.source_value_id(), narrowed) {
			iface_box = t.transform_expr(expr_id)
			expr_type = t.node_type(iface_box)
		}
	}
	clean_type0_id := t.trim_pointer_type(expr_type)
	if t.is_interface_type_name(clean_type0_id) {
		target_is_pointer := is_pointer_type(node.source_value_id())
		target_pattern_id := t.trim_pointer_type(node.source_value_id())

		if target_iface_id := t.resolve_interface_pattern_interface(target_pattern_id) {

			// Use the raw interface expression here. Applying the active smartcast
			// first would build the target interface once, then the explicit `as`
			// conversion would incorrectly treat that value as the original source
			// (including using pointer selectors for a value temporary).
			child := if iface_box >= 0 {
				iface_box
			} else if t.expr_has_smartcast(expr_id) {
				t.make_plain_expr_for_smartcast(expr_id)
			} else {
				t.transform_expr(expr_id)
			}
			if converted := t.convert_interface_expr_to_interface(child, expr_type, target_iface_id,
				.checked)
			{
				if target_is_pointer {
					return t.heap_copy_interface_expr(converted, target_iface_id, node.source_value_id(), false)
				}
				return converted
			}
		}
		if !interface_pattern_is_collapsed_container_type(node.source_value_id()) {
			if qv_id := t.resolve_interface_pattern(target_pattern_id, clean_type0_id) {
				return t.interface_as_concrete(expr_id, iface_box, expr_type, clean_type0_id,
					qv_id, target_is_pointer)
			}
		}
		if interface_pattern_is_collapsed_container_type(node.source_value_id())
			&& t.tc.interface_abstract_method_names(clean_type0_id).len == 0
			&& t.tc.interface_field_list(clean_type0_id).len == 0 {
			target_type_id := t.tc.parse_type(node.source_value_id()).source_type_id()
			if type_id := t.interface_container_cast_type_id(clean_type0_id, target_type_id) {
				target_type := source_type_name(target_type_id)
				child := if iface_box >= 0 { iface_box } else { t.transform_expr(expr_id) }
				source := t.stable_transformed_expr_for_reuse(child, expr_type, 'iface_as')
				field_op := if is_pointer_type(expr_type) {
					Op.arrow
				} else {
					Op.dot
				}
				actual_type_id := t.make_selector_op(source, '_typ', flat.source_type_int, field_op)
				mismatch := t.make_infix(.ne, actual_type_id, t.make_int_literal(type_id))
				message := 'as cast: cannot cast interface value to `${target_type}`'
				// The checker did not see this `if`, so it must not take the drops of a source scope.
				t.pending_stmts << t.make_if_with_skip_ownership_drops(mismatch,
					t.make_block_skip_scope_drops([
						t.make_panic_stmt(message),
					]), t.make_empty())
				object := t.make_selector_op(source, '_object', flat.source_type_voidptr, field_op)
				pointer_type := pointer_to(target_type_id)
				cast := t.cast_to(pointer_type, object)
				current := t.make_deref(cast, target_type_id)
				return current
			}
		}
	}
	clean_type := (if t.sum_types.contains(clean_type0_id) {
		clean_type0_id
	} else if _ := t.resolve_sum_variant_pattern_for_subject(clean_type0_id, node.source_value_id()) {
		clean_type0_id
	} else {
		t.find_sum_type_for_variant(node.source_value_id())
	})
	resolved_clean_type := t.resolve_sum_name(clean_type)
	if clean_type == 0 || !t.sum_types.contains(resolved_clean_type) {
		child := t.transform_expr(expr_id)
		return t.add_unary(child, Node{
			kind:         .as_expr
			source_value: node.source_value_id()
			typ:          node.typ
			pos:          node.pos
		})
	}
	qv_type := t.resolve_variant(clean_type, node.source_value_id())
	if qv_type != 0 && t.normalize_type_alias(clean_type0_id) == t.normalize_type_alias(qv_type) {
		return t.transform_expr(expr_id)
	}
	sc_key := t.expr_key(expr_id)
	if sc_key.len > 0 {
		contexts := t.smartcasts_for(sc_key)
		mut matched_contexts := []SmartcastContext{}
		for i, sc in contexts {
			sc_variant := unqualified_type(sc.variant_name)
			target_variant := unqualified_type(node.source_value_id())
			if sc_variant == target_variant {
				end := i + 1
				matched_contexts = contexts[..end].clone()
			}
		}
		if matched_contexts.len > 0 {
			base := t.make_plain_expr_for_smartcast(expr_id)
			// The plain expression still stores the sum, even when the selector's
			// checked type is its pointer variant inside the `is` branch.
			return t.apply_smartcast_contexts(base, expr_type, matched_contexts)
		}
	}
	new_expr := t.transform_expr(expr_id)
	new_type := t.node_type(new_expr)
	source_type := if t.is_sum_type_name(t.trim_pointer_type(new_type)) {
		new_type
	} else {
		expr_type
	}
	return t.project_sum_value(new_expr, source_type, node.source_value_id())
}

fn (t &Transformer) sum_projection_source_type(id NodeId) u32 {
	mut typ := t.raw_expr_type_without_smartcast(id)
	if typ == 0 { typ = t.node_type(id) }
	typ = t.normalize_type_alias(typ)
	for t.is_optional_type_name(typ) { typ = t.normalize_type_alias(t.optional_base_type(typ)) }
	return typ
}

fn (t &Transformer) sum_projection_has_temporary_storage(id NodeId) bool {
	mut current := id
	mut projection := false
	for {
		node := t.a.node(current)
		if node.kind !in [.paren, .as_expr, .selector, .index] {
			return projection && !t.expr_can_take_address(current)
		}
		source := t.first_child(node)
		indirect := match node.kind {
			.as_expr { !t.is_sum_type_name(t.sum_projection_source_type(source)) }
			.index {
				// Fixed-array elements live inside their sum payload. Slices of
				// that array still borrow it; dynamic arrays and maps have separate storage.
				mut backing := t.unwrap_parens(source)
				for t.is_range_index_expr(backing) {
					backing = t.unwrap_parens(t.child(t.a.node(backing), 0))
				}
				if !t.is_fixed_array_type(t.sum_projection_source_type(backing)) {
					return projection && !t.expr_can_take_address(current)
				}
				false
			}
			.selector {
				is_pointer_type(t.normalized_node_type(source))
			}
			else { false }
		}
		if indirect { return false }
		projection = projection || node.kind == .as_expr
		current = source
	}
	return false
}

fn (mut t Transformer) project_sum_value(value NodeId, source_type u32, target u32) NodeId {
	mut source := value
	mut current_type := source_type
	if !is_pointer_type(source_type) && !t.is_stable_expr_for_reuse(value)
		&& t.expr_can_take_address(value) {
		source = t.make_prefix(.amp, value)
		current_type = pointer_to(source_type)
	}
	source = t.stable_transformed_expr_for_reuse(source, current_type, 'sum_as')
	sum_name := t.trim_pointer_type(source_type)
	if t.normalize_type_alias(sum_name) == t.normalize_type_alias(target) {
		if is_pointer_type(current_type) {
			source = t.make_prefix(.mul, source)
			t.annotate(source, target)
		}
		return source
	}
	mut path := t.sum_variant_path(sum_name, target)
	if path.len == 0 { path = [t.resolve_variant(sum_name, target)] }
	for variant in path {
		source = t.checked_sum_variant(source, current_type, variant)
		current_type = variant
	}
	return source
}

fn (mut t Transformer) checked_sum_variant(source NodeId, source_type u32, target u32) NodeId {
	sum_name := t.resolve_sum_name(t.trim_pointer_type(source_type))
	qv := t.resolve_variant(sum_name, target)
	field := sum_field_name(source_type_name(qv))
	variants := t.sum_type_variants_for_index(sum_name)
	op := if is_pointer_type(source_type) {
		Op.arrow
	} else {
		Op.dot
	}
	if variants.len > 0 {
		mut accepted_variants := t.sum_alias_equivalent_variants(sum_name, target)
		if accepted_variants.len == 0 { accepted_variants << qv }
		actual_name := t.new_temp('sum_as_type')
		mut mismatch_stmts := [t.make_decl_assign_typed(actual_name,
			t.make_string_literal(t.sum_as_display_type(variants[0])), flat.source_type_string)]
		for variant in variants {
			is_variant := t.make_infix(.eq, t.make_sum_tag_selector(source, op), t.make_int_literal(t.sum_type_index(sum_name, variant)))
			// These checks introduce no source scope or ownership cleanup entry.
			mismatch_stmts << t.make_if(is_variant, t.make_block_skip_scope_drops([
				t.make_assign(t.make_ident(actual_name), t.make_string_literal(t.sum_as_display_type(variant))),
			]), t.make_empty())
		}
		check := t.make_call_typed('__as_cast', [t.a.add(.nil_literal),
			t.make_sum_tag_selector(source, op), t.make_int_literal(t.sum_type_index(sum_name, qv)),
			t.make_ident(actual_name), t.make_string_literal(t.sum_as_display_type(qv))], flat.source_type_voidptr)
		mismatch_stmts << t.make_expr_stmt(check)
		mut mismatch := flat.empty_node
		for accepted_variant in accepted_variants {
			not_variant := t.make_infix(.ne, t.make_sum_tag_selector(source, op), t.make_int_literal(t.sum_type_index(sum_name, accepted_variant)))
			mismatch = if mismatch < 0 {
				not_variant
			} else {
				t.make_infix(.logical_and, mismatch, not_variant)
			}
		}
		t.pending_stmts << t.make_if(mismatch, t.make_block_skip_scope_drops(mismatch_stmts), t.make_empty())
	}
	return t.make_selector_op(source, field, qv, op)
}

// interface_as_concrete lowers `iface as Concrete` and `iface as &Concrete`. Unless an
// active smartcast already proves the dynamic type, the stored `_typ` is compared with
// the target's ids first, and a mismatch panics like a failed sum type `as` cast.
// `iface_box`, when set, is the interface box extracted from a sum subject.
fn (mut t Transformer) interface_as_concrete(expr_id NodeId, iface_box NodeId, expr_type u32, iface_id u32, concrete_id u32, target_is_pointer bool) NodeId {
	mut proven := false
	// An extracted box is only known to hold its interface, so its stored tag is checked.
	if iface_box < 0 {
		if sc := t.find_smartcast_for_expr(expr_id) {
			if t.variant_names_match(t.trim_pointer_type(t.smartcast_target_type(sc)), concrete_id) {
				if !target_is_pointer {
					value := t.transform_expr(expr_id)
					// A smartcast to a struct gives the pointer to the boxed object. Read the
					// value through it, so that `&(x as T)` is this pointer and not the address
					// of a copy.
					if is_pointer_type(t.node_type(value)) && !is_pointer_type(concrete_id) {
						return t.make_deref(value, concrete_id)
					}
					return value
				}
				proven = true
			}
		}
	}
	// Read the stored box: a smartcast to another interface has other `_typ` ids.
	child := if iface_box >= 0 {
		iface_box
	} else if t.expr_has_smartcast(expr_id) {
		t.make_plain_expr_for_smartcast(expr_id)
	} else {
		t.transform_expr(expr_id)
	}
	field_op := if is_pointer_type(expr_type) {
		Op.arrow
	} else {
		Op.dot
	}
	type_ids := if proven { []int{} } else { t.interface_impl_type_ids(iface_id, concrete_id) }
	source := if type_ids.len > 0 {
		t.stable_transformed_expr_for_reuse(child, expr_type, 'iface_as')
	} else {
		child
	}
	if type_ids.len > 0 {
		actual := t.make_selector_op(source, '_typ', flat.source_type_int, field_op)
		t.pending_stmts << t.make_interface_as_concrete_mismatch_panic(actual, iface_id, concrete_id,
			type_ids)
	}
	concrete_ptr_id := pointer_to(concrete_id)
	object := t.make_selector_op(source, '_object', flat.source_type_voidptr, field_op)
	cast := t.cast_to(concrete_ptr_id, object)
	if target_is_pointer { return cast }
	return t.make_deref(cast, concrete_id)
}

fn (t &Transformer) sum_as_display_type(name_id u32) string {
	name := source_type_name(name_id)
	if name_id == 0 || is_dotted_type(name_id) { return name }
	is_named_type := name_id in t.structs || t.sum_types.contains(name_id) || name_id in t.enum_types
		|| (!isnil(t.tc)
			&& (name_id in t.tc.interface_names || t.tc.type_aliases.contains(name_id)))
	if !is_named_type { return name }
	module_name := if t.cur_module.len > 0 { t.cur_module } else { 'main' }
	return '${module_name}.${name}'
}

// wrap_sum_return_expr transforms wrap sum return expr data for transform.
fn (mut t Transformer) wrap_sum_return_expr(expr_id NodeId) NodeId {
	was_return_expr := t.in_return_expr
	t.in_return_expr = true
	result := if t.cur_fn_ret_type == 0 || t.cur_fn_ret_type !in t.sum_types.ids {
		t.transform_expr(expr_id)
	} else {
		t.wrap_sum_value(expr_id, t.cur_fn_ret_type)
	}
	t.in_return_expr = was_return_expr
	return result
}

fn (mut t Transformer) fixed_array_sum_literal_expr(expr_id NodeId, expr Node, resolved_sum_id u32) ?FixedArraySumLiteral {
	mut literal_id := expr_id
	mut literal := expr
	if expr.kind == .postfix && expr.op == .not && expr.children_count == 1 {
		literal_id = t.first_child(expr)
		literal = t.a.nodes[literal_id]
	}
	if literal.kind != .array_literal { return none }
	variants := t.sum_types.type_ids(resolved_sum_id) or { return none }
	literal_len := literal.children_count
	literal_elem_id := t.array_literal_elem_type(literal)

	mut fallback_variant := u32(0)
	mut fallback_type := u32(0)
	mut fallback_count := 0
	for variant in variants {
		fixed_type := t.normalize_type_alias(variant)
		if !t.is_fixed_array_type(fixed_type) { continue }
		length_id := fixed_array_length_id(fixed_type)
		length_syntax := source_type_syntax(length_id)
		fixed_len := if length_syntax.decimal() {
			length_syntax.decimal_value()
		} else if !isnil(t.tc) {
			t.tc.const_int_value_in_module(source_type_name(length_id), t.cur_module, []string{}) or { continue }
		} else {
			continue
		}
		if fixed_len != literal_len { continue }
		elem_type := fixed_array_elem_type(fixed_type)
		if t.fixed_array_sum_literal_elem_matches(literal_elem_id, elem_type) {
			expr2 := t.transform_fixed_array_literal_for_type(literal_id, literal, fixed_type) or {
				continue
			}
			return FixedArraySumLiteral{
				variant: variant
				expr:    expr2
			}
		}
		if t.fixed_array_sum_literal_elem_unknown(literal_elem_id) {
			fallback_variant = variant
			fallback_type = fixed_type
			fallback_count++
		}
	}
	if fallback_count == 1 {
		expr2 := t.transform_fixed_array_literal_for_type(literal_id, literal, fallback_type) or {
			return none
		}
		return FixedArraySumLiteral{
			variant: fallback_variant
			expr:    expr2
		}
	}
	return none
}

fn (t &Transformer) fixed_array_sum_literal_elem_matches(literal_elem_id u32, variant_elem_id u32) bool {
	if t.fixed_array_sum_literal_elem_unknown(literal_elem_id) { return true }
	clean_literal_id := t.normalize_type_alias(literal_elem_id)

	clean_variant_id := t.normalize_type_alias(variant_elem_id)

	return clean_literal_id == clean_variant_id || t.variant_names_match(clean_literal_id, clean_variant_id)
}

fn (t &Transformer) fixed_array_sum_literal_elem_unknown(literal_elem_id u32) bool {
	return literal_elem_id == u32(0) || literal_elem_id in [flat.source_type_unknown,
		flat.source_type_void, transform_source_type_array]
}

fn (t &Transformer) single_pointer_sum_nil_variant(expr_id NodeId, sum_name_id u32) ?u32 {
	if !t.expr_is_nil_like(expr_id) { return none }
	_, variants_source_ids_2 := t.concrete_sum_name_and_variants(sum_name_id)
	// A checked scalar variant keeps its type even when its value is zero.
	// Only a null expression without a matching variant needs pointer inference.
	actual_type := t.normalize_type_alias(t.sum_nil_expr_type(expr_id))
	if actual_type != 0 && variants_source_ids_2.any(t.normalize_type_alias(it) == actual_type) {
		return none
	}
	mut pointer_variant := u32(0)
	for variant_source_id in variants_source_ids_2 {
		if !t.sum_variant_is_direct_pointer(variant_source_id) { continue }
		if pointer_variant != 0 { return none }
		pointer_variant = variant_source_id
	}
	if pointer_variant == 0 { return none }
	return pointer_variant
}

// sum_nil_expr_type retains scalar literal types beneath an expected sum type.
fn (t &Transformer) sum_nil_expr_type(id NodeId) u32 {
	node := t.node_value(id)
	if node.kind == .int_literal { return flat.source_type_int }
	// An explicit cast keeps its scalar/pointer identity even if expected-type
	// propagation annotated the node with the surrounding sum type.
	if node.kind == .cast_expr && node.source_value_id() != 0 {
		return t.normalize_type_alias(node.source_value_id())
	}
	if is_expr_wrapper(node) {
		return t.sum_nil_expr_type(t.first_child(node))
	}
	if node.kind == .block && node.children_count > 0 {
		return t.sum_nil_expr_type(t.last_child(node))
	}
	return t.raw_expr_type_without_smartcast(id)
}

fn (mut t Transformer) sum_storage_value(id NodeId, sum_name u32, variants []u32) ?NodeId {
	node := t.node_value(id)
	raw_type := t.raw_expr_type_without_smartcast(id)
	mut source_type := t.normalize_type_alias(raw_type)
	base := t.trim_all_pointer_type(source_type)
	if base != sum_name && t.resolve_sum_name(base) != sum_name { return none }
	if raw_type in variants
		|| variants.any(t.normalize_type_alias(it) == source_type) {
		return none
	}
	is_storage := node.kind in [.ident, .selector, .index]
	if !is_storage && !is_pointer_type(source_type) { return none }
	mut value := if is_storage {
		t.make_plain_expr_for_smartcast(id)
	} else {
		t.transform_expr_preserving_pointer_value(id)
	}
	t.annotate(value, source_type)
	for is_pointer_type(source_type) {
		source_type = t.trim_pointer_type(source_type)
		value = t.make_prefix(.mul, value)
		t.annotate(value, source_type)
	}
	if node.kind == .index {
		value = t.lower_owned_array_index_move(id, value)
	}
	return t.mark_sum_moving_read(id, value)
}

// wrap_sum_value transforms wrap sum value data for transform.
fn (mut t Transformer) wrap_sum_value(expr_id NodeId, target_sum_id u32) NodeId {
	return t.wrap_sum_value_with_storage(expr_id, target_sum_id, false)
}

fn (mut t Transformer) wrap_sum_value_for_storage(expr_id NodeId, target_sum_id u32) NodeId {
	return t.wrap_sum_value_with_storage(expr_id, target_sum_id, true)
}

// sum_cast_payload_is_copied reports that the checker asks for a copy of the value inside all
// nested casts to a sum type, such as `s` in `Outer(Any(s))`.
fn (mut t Transformer) sum_cast_payload_is_copied(id NodeId) bool {
	mut value := t.unwrap_parens(id)
	for t.node_value(value).kind == .cast_expr && t.node_value(value).children_count == 1 {
		value = t.unwrap_parens(t.first_child(t.node_value(value)))
	}
	return t.borrowed_projection_clone_required(value, t.node_type(value))
}

fn (mut t Transformer) wrap_sum_value_with_storage(expr_id NodeId, target_sum_id u32, storage_boundary bool) NodeId {
	resolved_sum_source_id_6, variants := t.concrete_sum_name_and_variants(target_sum_id)
	if variants.len == 0 { return t.transform_expr(expr_id) }
	detach_array_payload := storage_boundary && !t.borrowed_projection_clone_required(expr_id, target_sum_id)
	expr := t.node_value(expr_id)
	if expr.kind == .paren && expr.children_count == 1 {
		return t.wrap_sum_value_with_storage(t.first_child(expr), target_sum_id, storage_boundary)
	}
	if storage := t.sum_storage_value(expr_id, resolved_sum_source_id_6, variants) {
		return storage
	}
	constructor_type := match expr.kind {
		.cast_expr, .struct_init {
			t.normalize_type_alias(t.written_type_name(expr_id, expr.source_value_id()))
		}
		else { u32(0) }
	}
	if t.resolve_sum_name(constructor_type) == resolved_sum_source_id_6 {
		if expr.kind == .cast_expr && expr.children_count == 1 {
			// The checker asks for a copy of a borrowed value (see
			// ownership_return_clones_sum_cast_of_borrowing_guard).
			value_id := t.first_child(expr)
			// A smartcast value (`match primary { Name { Sum(primary) } }`) is its
			// variant, not its declared sum type.
			smartcast_type := t.smartcast_node_type(value_id)
			value_type := if smartcast_type != 0 { smartcast_type } else { t.node_type(value_id) }
			variant_id := t.resolve_variant(resolved_sum_source_id_6, value_type)
			if variant_id != 0 && t.resolve_sum_name(value_type) != resolved_sum_source_id_6
				&& t.borrowed_projection_clone_required(value_id, value_type) {
				value := t.clone_borrowed_projection(value_id, t.transform_expr(value_id), value_type)
				// The nested payload is already an independent clone, so the outer
				// storage boundary must not clone the new sum value a second time.
				return t.mark_owned_array_storage_value(t.make_sum_literal(resolved_sum_source_id_6,
					variant_id, value), resolved_sum_source_id_6)
			}
		}
		return t.transform_expr(expr_id)
	}
	if expr.kind == .cast_expr && t.resolve_sum_name(constructor_type) != 0
		&& t.sum_cast_payload_is_copied(expr_id) {
		// The value of another sum type is built here too, so that its payload gets the copy.
		variant_id := t.resolve_variant(resolved_sum_source_id_6, constructor_type)
		if variant_id != 0 {
			value := t.wrap_sum_value_with_storage(expr_id, constructor_type, storage_boundary)
			return t.mark_owned_array_storage_value(t.make_sum_literal(resolved_sum_source_id_6,
				variant_id, value), resolved_sum_source_id_6)
		}
	}
	if nil_variant_id := t.single_pointer_sum_nil_variant(expr_id, resolved_sum_source_id_6) {
		value := t.transform_expr_for_type(expr_id, nil_variant_id)
		return t.make_sum_literal(resolved_sum_source_id_6, nil_variant_id, value)
	}
	if expr.kind == .if_expr {
		branch_type := t.if_expr_branch_result_type(expr)

		if t.if_expr_branch_overrides_sum_target(branch_type, resolved_sum_source_id_6) {
			return t.transform_expr(expr_id)
		}
		if lowered := t.try_expand_if_expr_value_for_type(expr_id, expr, resolved_sum_source_id_6) {
			return lowered
		}
	}
	if expr.kind == .match_stmt {
		if lowered := t.transform_match_expr_for_type(expr_id, expr, resolved_sum_source_id_6) {
			return lowered
		}
	}
	if fixed := t.fixed_array_sum_literal_expr(expr_id, expr, resolved_sum_source_id_6) {
		return t.make_sum_literal(resolved_sum_source_id_6, fixed.variant, fixed.expr)
	}
	mut expr_type := t.node_type(expr_id)
	if expr.kind == .call && t.resolve_sum_name(expr_type) == resolved_sum_source_id_6 {
		call_type := t.get_call_return_type(expr_id, expr)
		if call_type != 0 {
			expr_type = call_type
		}
	}
	if expr.kind == .call && array_type_has_generic_placeholder(expr_type) {
		// A generic call is typed by its declared return (`[]T`); the variant is
		// its concrete return (`[]Sub`).
		concrete := t.concrete_generic_call_return_type(expr_id, expr)
		if concrete != 0 && !array_type_has_generic_placeholder(concrete) {
			expr_type = concrete
		}
	}
	if expr.kind in [.ident, .selector] {
		if expr.kind == .ident && expr.value.len > 0 {
			local_type := t.raw_var_type(expr.value)
			if local_type != 0 && t.sum_target_accepts_variant_type(resolved_sum_source_id_6, local_type) {
				expr_type = local_type
			}
		}
		if expr.kind == .selector {
			selector_type := t.raw_selector_type_without_smartcast(expr_id)
			if selector_type != 0 && t.sum_target_accepts_variant_type(resolved_sum_source_id_6, selector_type) {
				expr_type = selector_type
			}
		}
		if const_type := t.raw_const_type_name_for_expr(expr_id) {
			if t.sum_target_accepts_variant_type(resolved_sum_source_id_6, const_type) {
				expr_type = const_type
			}
		}
	}
	if expr.kind == .enum_val && t.resolve_sum_name(expr_type) == resolved_sum_source_id_6 {
		mut enum_type := u32(0)
		for candidate in variants {
			candidate_enum := t.enum_type_name_for_expected(candidate, t.cur_module)
			if candidate_enum != 0 {
				if enum_type != 0 {
					enum_type = 0
					break
				}
				enum_type = candidate_enum
			}
		}
		if enum_type != 0 { expr_type = enum_type }
	}
	mut variant := expr_type
	mut expr_smartcast := SmartcastContext{}
	key := t.expr_key(expr_id)
	if key.len > 0 {
		if sc := t.find_smartcast(key) {
			expr_smartcast = sc
		}
	}
	has_expr_smartcast := expr_smartcast.expr_name.len > 0
	if has_expr_smartcast {
		variant = t.smartcast_target_type(expr_smartcast)
	}
	if expr.kind == .prefix && expr.op == .mul && expr.children_count > 0 {
		inner_type := t.first_child_type(expr)
		if is_pointer_type(inner_type) {
			variant = t.trim_pointer_type(inner_type)
		}
	}
	if expr.kind == .struct_init || expr.kind == .cast_expr {
		variant = expr.source_value_id()
	} else if expr.kind == .as_expr && expr.source_value_id() != 0 {
		variant = expr.source_value_id()
	} else if expr.kind == .assoc && expr.source_value_id() != 0 {
		variant = expr.source_value_id()
	} else if expr.kind == .assoc && expr.children_count > 0 {
		variant = t.first_child_type(expr)
	}
	if expr.kind == .ident && expr.value.len > 0 {
		if smartcasted := t.smartcast_ident_value(expr.value) {
			smartcasted_type := t.node_type(smartcasted)

			if wrapper_value := t.single_value_wrapper_expr_value(smartcasted, smartcasted_type,
				resolved_sum_source_id_6)
			{
				return wrapper_value
			}
		}
	}
	if expr.kind !in [.assoc, .as_expr, .prefix, .struct_init, .cast_expr] && !has_expr_smartcast
		&& t.resolve_sum_name(expr_type) == resolved_sum_source_id_6 {
		if storage := t.pointer_storage_expr_for_value_target(expr_id, resolved_sum_source_id_6) {
			return storage
		}
		return t.transform_expr(expr_id)
	}
	if variant == 0 { return t.transform_expr(expr_id) }
	mut clean_variant := variant
	mut variant_source := variant
	ptr_base := source_type_syntax(variant_source).ptr_name_base()
	if ptr_base != 0 && is_dotted_type(ptr_base) {
		variant_source = ptr_base
		clean_variant = ptr_base
	}
	encoded_base := source_type_syntax(variant_source).ptr_name_base()
	if encoded_base != 0 && source_type_syntax(encoded_base).contains_doubleunderscore() {
		clean_variant = source_type_syntax(encoded_base).doubleunderscore_dotted()
	}

	if has_expr_smartcast {
		smartcast_variant_id := t.resolve_variant(expr_smartcast.sum_type_name,
			expr_smartcast.variant_name)

		if wrapper_value := t.single_value_wrapper_sum_value(expr_id, smartcast_variant_id,
			resolved_sum_source_id_6)
		{
			return wrapper_value
		}
	}
	if wrapper_value := t.single_value_wrapper_sum_value(expr_id, clean_variant, resolved_sum_source_id_6) {
		return wrapper_value
	}
	short_variant_comparison_type_id := t.variant_short_name(clean_variant)

	container_variant := is_array_type(clean_variant) || is_map_type(clean_variant)
		|| t.is_fixed_array_type(clean_variant)
	mut matches := false
	mut matched_variant := clean_variant
	for v_source_id in variants {
		short_v_comparison_type_id := t.variant_short_name(v_source_id)

		v_is_container := is_array_type(v_source_id) || is_map_type(v_source_id) || t.is_fixed_array_type(v_source_id)
		// Container element/value types are storage-significant. Do not make
		// `[]json2.Any` match `[]toml.Any` (or analogous maps/fixed arrays) just
		// because their nested types share the same short name.
		if t.variant_names_match(v_source_id, clean_variant)
			|| (!v_is_container && !container_variant && short_v_comparison_type_id == short_variant_comparison_type_id) {
			matches = true
			matched_variant = v_source_id
			break
		}
	}
	if !matches {
		for v_source_id_2 in variants {
			if t.sum_variant_type_accepts_value_type(v_source_id_2, clean_variant) {
				matches = true
				matched_variant = v_source_id_2
				break
			}
		}
	}
	if !matches && expr.kind == .int_literal {
		for candidate in variants {
			if is_float_type(candidate) {
				matches = true
				matched_variant = candidate
				break
			}
		}
	}
	if !matches && t.is_integer_type_name(clean_variant) {
		mut enum_variant := u32(0)
		for v_source_id_3 in variants {
			if (t.enum_type_name_for_expected(v_source_id_3, t.cur_module)) == 0 { continue }
			if enum_variant != 0 {
				enum_variant = 0
				break
			}
			enum_variant = v_source_id_3
		}
		if enum_variant != 0 {
			matches = true
			matched_variant = enum_variant
		}
	}
	if !matches {
		mut path := t.sum_variant_path(resolved_sum_source_id_6, clean_variant)
		if path.len == 0 && t.array_storage_source_is_mut_param(expr_id) {
			// A mutable array parameter borrows its caller's header. Match the
			// stored value before wrapping it in nested sum variants.
			path = t.sum_variant_path(resolved_sum_source_id_6,
				t.trim_pointer_type(clean_variant))
		}
		if path.len == 1 {
			matches = true
			matched_variant = path[0]
		} else if path.len > 1 {
			nested_sum_id := t.resolve_sum_name(t.trim_pointer_type(path[0]))
			if nested_sum_id != 0 && t.sum_types.contains(nested_sum_id) {
				nested_value := t.wrap_sum_value_with_storage(expr_id, nested_sum_id, detach_array_payload)
				return t.make_sum_literal(resolved_sum_source_id_6, path[0], nested_value)
			}
		}
	}
	if !matches { return t.transform_expr(expr_id) }
	matched_clean_id := t.trim_pointer_type(t.normalize_type_alias(matched_variant))

	value_clean_id := t.trim_pointer_type(t.normalize_type_alias(clean_variant))

	needs_variant_conversion := matched_clean_id != value_clean_id
		&& t.sum_variant_type_accepts_value_type(matched_clean_id, value_clean_id)
	mut inner := if expr.kind == .enum_val {
		t.transform_enum_shorthand(expr_id, expr, matched_variant)
	} else if needs_variant_conversion {
		// An array literal keeps its own element type (`[u8(1), 2]` holds two `u8`s)
		// and is converted element by element, instead of being retyped as `[]Sum`.
		if expr.kind == .array_literal {
			t.transform_array_value_for_dynamic_target(expr_id, matched_variant) or {
				t.transform_expr_for_type(expr_id, matched_variant)
			}
		} else {
			t.transform_expr_for_type(expr_id, matched_variant)
		}
	} else {
		t.transform_expr(expr_id)
	}
	if detach_array_payload {
		inner = t.sum_owned_value_payload(inner, matched_variant)
		// A pointer variant retains the caller's header; only value variants acquire storage.
		inner = t.clone_owned_array_storage_value(inner, matched_variant,
			t.array_storage_source_is_mut_param(expr_id)
				&& !t.sum_variant_is_direct_pointer(matched_variant))
	}
	return t.make_sum_literal(resolved_sum_source_id_6, matched_variant, inner)
}

fn (t &Transformer) single_value_wrapper_field_type(wrapper_type_id u32, target_sum_id u32) ?u32 {
	if wrapper_type_id == u32(0) || isnil(t.tc) { return none }
	lookup := t.lookup_struct_info_for_field(wrapper_type_id, 'value') or { return none }
	if lookup.info.fields.len != 1 { return none }
	value_type := t.lookup_struct_field_type(wrapper_type_id, 'value') or { return none }

	value_sum, variants := t.concrete_sum_name_and_variants(t.normalize_type_alias(value_type))
	if value_sum != target_sum_id { return none }
	// A recursive variant keeps its tag. Compare qualified type IDs because
	// a wrapper from a different module can share the variant's short name.
	wrapper := t.resolve_type_text_import_aliases(wrapper_type_id)
	if t.sum_subject_type_arg_in_scope(wrapper) in variants { return none }
	return value_type
}

fn (mut t Transformer) single_value_wrapper_sum_value(expr_id NodeId, wrapper_type_id u32, target_sum_id u32) ?NodeId {
	value_type := t.single_value_wrapper_field_type(wrapper_type_id, target_sum_id)?
	value := t.make_selector(t.transform_expr(expr_id), 'value', value_type)
	t.annotate(value, value_type)
	return value
}

fn (mut t Transformer) single_value_wrapper_expr_value(wrapper NodeId, wrapper_type_id u32, target_sum_id u32) ?NodeId {
	value_type := t.single_value_wrapper_field_type(wrapper_type_id, target_sum_id)?
	value := t.make_selector(wrapper, 'value', value_type)
	t.annotate(value, value_type)
	return value
}

// make_default_sum_value initializes a sum type with the zero value of its first variant.
fn (mut t Transformer) make_default_sum_value(typ_id u32) ?NodeId {
	resolved_sum_source_id, variants_source_ids_3 := t.concrete_sum_name_and_variants(t.normalize_type_alias(typ_id))

	if variants_source_ids_3.len == 0 { return none }
	variant_id := variants_source_ids_3[0]

	mut value := t.zero_value_for_type(variant_id)
	value_node := t.node_value(value)
	if value_node.kind == .struct_init && value_node.children_count == 0 {
		// A sum's default variant is a real zero-initialized V value, including
		// defaults declared on the variant's fields. The synthetic empty literal is
		// created after the ordinary expression walk, so expand those defaults here.
		value = t.transform_struct_init(value, value_node)
	}
	return t.make_sum_literal(resolved_sum_source_id, variant_id, value)
}

// By-value container variants own their boxes. ABI pointers borrow the caller
// header; nested sums also need independent active payload boxes before boxing.
fn (mut t Transformer) sum_owned_value_payload(value NodeId, variant_id u32) NodeId {
	variant_type := t.comptime_normalize_type_alias_chain(variant_id)
	value_type := t.comptime_normalize_type_alias_chain(t.node_type(value))
	mut payload_type := variant_type
	for t.is_optional_type_name(payload_type) {
		payload_type = t.comptime_normalize_type_alias_chain(t.optional_base_type(payload_type))
	}
	if is_pointer_type(value_type)
		&& t.trim_pointer_type(value_type) == variant_type
		&& (is_array_type(payload_type) || t.is_sum_type_name(payload_type)) {
		payload := t.array_lvalue_value(value, value_type)
		t.annotate(payload, variant_id)
		if t.is_owned_array_storage_value(value) {
			return t.mark_owned_array_storage_value(payload, variant_id)
		}
		if t.is_sum_type_name(variant_type) && !isnil(t.tc)
			&& t.tc.ownership_type_requires_destruction(t.tc.parse_type(variant_type)) {
			if _ := t.tc.ownership_default_clone_missing_method(t.tc.parse_type(variant_type)) {
				// An empty borrowed array can still be retained; its runtime guard rejects
				// nonempty uncloneable payloads without destroying the caller's boxes.
				return t.clone_owned_sum_array_views_for_storage(payload, variant_id, false, true)
			}
			cloned := t.make_compiler_default_borrowed_clone_value(payload, variant_id, true)
			return t.mark_owned_array_storage_value(cloned, variant_id)
		}
		return payload
	}
	return value
}

// make_sum_literal builds make sum literal data for transform.
fn (mut t Transformer) make_sum_literal(sum_name_id u32, variant_id u32, value NodeId) NodeId {
	qvariant := t.resolve_variant(sum_name_id, variant_id)
	typ_field := t.make_sum_literal_field('typ', t.make_int_literal(t.sum_type_index(sum_name_id, qvariant)), flat.source_type_int)
	value_field := t.make_sum_literal_field(sum_field_name(source_type_name(qvariant)), value, qvariant)
	return t.add_binary(typ_field, value_field, Node{ kind: .struct_init, source_value: sum_name_id, typ: sum_name_id })
}

// make_sum_literal_field builds make sum literal field data for transform.
fn (mut t Transformer) make_sum_literal_field(name string, value NodeId, typ_id u32) NodeId {
	return t.add_unary(value, Node{ kind: .field_init, value: name, typ: typ_id })
}

// trimmed_type_id preserves an existing identity unless endpoint whitespace is removed.
fn (t &Transformer) trimmed_type_id(id u32) u32 {
	return transform_trimmed_type_id(id)
}

fn transform_trimmed_type_id(id u32) u32 {
	if !has_shape(id, .padded) { return id }
	return source_type_syntax(id).trimmed()
}

fn (t &Transformer) unshared_type_id(id u32) u32 {
	if !has_shape(id, .shared_type) { return id }
	if !isnil(t.alias_cache) {
		if base := t.alias_cache.shared_bases[id] { return base }
	}
	base := source_type_syntax(raw_base(id)).trimmed()
	if !isnil(t.alias_cache) {
		mut cache := t.alias_cache
		cache.shared_bases[id] = base
	}
	return base
}

fn (t &Transformer) variadic_array_type_id(id u32) u32 {
	if !has_shape(id, .variadic) { return id }
	if !isnil(t.alias_cache) {
		if array := t.alias_cache.variadic_arrays[id] { return array }
	}
	elem := source_type_syntax(raw_base(id)).trimmed()
	array := array_of(elem)
	if !isnil(t.alias_cache) {
		mut cache := t.alias_cache
		cache.variadic_arrays[id] = array
	}
	return array
}
