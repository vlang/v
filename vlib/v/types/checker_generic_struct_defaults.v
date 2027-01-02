module types

import v.flat
import v.token

// check_generic_struct_field_defaults validates generic struct field defaults
// that are actually materialized (not explicitly supplied) at a concrete
// initialization site, recursing through omitted nested struct, fixed-array,
// and sum-type fields.
fn (mut tc TypeChecker) check_generic_struct_field_defaults(id flat.NodeId, pos token.Pos, struct_name_id u32, supplied map[string]bool, specialized bool) {
	if tc.struct_generic_params.len == 0 {
		return
	}
	clean_id := trimmed_source_type_id(struct_name_id)
	if clean_id == 0 {
		return
	}
	mut visited := []u32{}
	tc.check_struct_generic_field_defaults_guarded(id, pos, clean_id, supplied, specialized, mut
		visited)
}

// check_type_generic_struct_field_defaults validates generic struct field
// defaults materialized by default-initializing a value of type `typ`
// (for example array elements in `[]Box[int]{len: 1}`, `[2]Box[int]{}`,
// missing map lookups `m[k]`, or omitted struct fields).
fn (mut tc TypeChecker) check_type_generic_struct_field_defaults(id flat.NodeId, pos token.Pos, typ &Type, specialized bool) {
	if tc.struct_generic_params.len == 0 {
		return
	}
	mut visited := []u32{}
	tc.check_type_generic_struct_field_defaults_guarded(id, pos, typ, map[string]bool{}, specialized, mut
		visited)
}

// check_specialized_array_init checks default-initialized elements of a
// specialized array initializer (`[]Box[T]{len: 1}`, `[2]Box[T]{}`) once its
// element type has been resolved to concrete types.
pub fn (mut tc TypeChecker) check_specialized_array_init(id flat.NodeId, node flat.Node, typ u32) {
	if tc.struct_generic_params.len == 0 || typ == 0 {
		return
	}
	container := unalias_type(tc.parse_type(typ))
	elem_type := array_like_elem_type(container) or { return }
	is_fixed := container is ArrayFixed
	mut has_len := false
	mut has_init := false
	for i in 0 .. node.children_count {
		child := tc.child_of_kind(&node, i, .field_init) or { continue }
		if child.value == 'len' {
			has_len = true
		} else if child.value == 'init' {
			has_init = true
		}
	}
	if has_init || (!is_fixed && !has_len) {
		return
	}
	pos := if is_fixed { node.pos } else { tc.array_init_type_prefix_pos(node) }
	tc.check_type_generic_struct_field_defaults(id, pos, elem_type, true)
}

fn (mut tc TypeChecker) check_type_generic_struct_field_defaults_guarded(id flat.NodeId, pos token.Pos, typ &Type, supplied map[string]bool, specialized bool, mut visited []u32) {
	clean := unalias_type(typ)
	match clean {
		ArrayFixed {
			tc.check_type_generic_struct_field_defaults_guarded(id, pos, clean.elem_type,
				map[string]bool{}, specialized, mut visited)
		}
		SumType {
			base := tc.sum_base_name(clean.source_type_id())
			variants := tc.sum_types.type_ids(base) or { []u32{} }
			if variants.len > 0 {
				first_variant_id := tc.concrete_sum_variant_name(clean.source_type_id(),
					variants[0])
				tc.check_type_generic_struct_field_defaults_guarded(id, pos,
					tc.parse_type(first_variant_id), map[string]bool{}, specialized, mut visited)
			}
		}
		Struct {
			tc.check_struct_generic_field_defaults_guarded(id, pos,
				trimmed_source_type_id(clean.source_type_id()), supplied, specialized, mut visited)
		}
		else {}
	}
}

fn (mut tc TypeChecker) type_needs_generic_field_default_check(typ &Type, mut visiting []u32) (bool, bool) {
	clean := unalias_type(typ)
	match clean {
		ArrayFixed {
			return tc.type_needs_generic_field_default_check(clean.elem_type, mut visiting)
		}
		SumType {
			base := tc.sum_base_name(clean.source_type_id())
			variants := tc.sum_types.type_ids(base) or { []u32{} }
			if variants.len > 0 {
				first_variant_id := tc.concrete_sum_variant_name(clean.source_type_id(),
					variants[0])
				return tc.type_needs_generic_field_default_check(tc.parse_type(first_variant_id), mut
					visiting)
			}
			return false, false
		}
		Struct {
			return tc.struct_needs_generic_field_default_check(trimmed_source_type_id(clean.source_type_id()), mut
				visiting)
		}
		else {
			return false, false
		}
	}
}

fn (mut tc TypeChecker) struct_needs_generic_field_default_check(struct_name_id u32, mut visiting []u32) (bool, bool) {
	if struct_name_id == 0 {
		return false, false
	}
	if cached := tc.struct_needs_generic_default_check[struct_name_id] {
		return cached, false
	}
	if struct_name_id in visiting || visiting.len >= 16 {
		return false, true
	}
	decl_id := tc.source_struct_decl_id_for_name(struct_name_id) or {
		tc.struct_needs_generic_default_check[struct_name_id] = false
		return false, false
	}
	decl := tc.a.node(decl_id)
	if decl.value.starts_with('C.') || comma_attr_text_has(decl.typ_text(), 'c_anon') {
		tc.struct_needs_generic_default_check[struct_name_id] = false
		return false, false
	}
	visiting << struct_name_id
	defer {
		visiting.pop()
	}
	syntax := flat.source_type_syntax(struct_name_id)
	is_generic_app := syntax.application_valid()
	generic_args := if is_generic_app { syntax.application_args() } else { []u32{} }
	params := if is_generic_app {
		base_id := syntax.application_base()
		tc.struct_generic_params[base_id] or {
			tc.struct_generic_params[tc.qualify_type_name(base_id)] or {
				tc.struct_generic_params[flat.source_type_syntax(base_id).unqualified()] or {
					[]u32{}
				}
			}
		}
	} else {
		[]u32{}
	}
	has_concrete_generics := is_generic_app && params.len > 0 && params.len == generic_args.len
		&& tc.generic_args_are_concrete(generic_args)
		&& !generic_args.any(it in tc.fn_context.generic_params)
	mut param_set := map[u32]bool{}
	if has_concrete_generics {
		for p in params {
			param_set[p] = true
		}
	}
	mut local_cycle := false
	mut needs := false
	for i in 0 .. decl.children_count {
		field := tc.child_of_kind(decl, i, .field_decl) or { continue }
		field_type_id := if field.typ != 0 { field.typ } else { field.source_value_id() }
		if field.children_count > 0 {
			if has_concrete_generics {
				default_id := tc.a.child(field, 0)
				if type_id_names_any(field_type_id, param_set)
					|| tc.subtree_depends_on_type_params(default_id, map[string]bool{}, param_set) {
					needs = true
					break
				}
			}
			continue
		}
		field_type := tc.struct_field_type(struct_name_id, field.value) or {
			if has_concrete_generics {
				*tc.parse_type(subst_generic_text(field_type_id, generic_args, params))
			} else {
				*tc.parse_type(field_type_id)
			}
		}
		field_needs, field_cycle := tc.type_needs_generic_field_default_check(&field_type, mut
			visiting)
		if field_cycle {
			local_cycle = true
		}
		if field_needs {
			needs = true
			break
		}
	}
	if !local_cycle {
		tc.struct_needs_generic_default_check[struct_name_id] = needs
	}
	return needs, local_cycle
}

fn (mut tc TypeChecker) check_struct_generic_field_defaults_guarded(id flat.NodeId, pos token.Pos, struct_name_id u32, supplied map[string]bool, specialized bool, mut visited []u32) {
	if struct_name_id == 0 || struct_name_id in visited || visited.len >= 16 {
		return
	}
	mut visiting := []u32{}
	needs_check, _ := tc.struct_needs_generic_field_default_check(struct_name_id, mut visiting)
	if !needs_check {
		return
	}
	decl_id := tc.source_struct_decl_id_for_name(struct_name_id) or { return }
	decl := tc.a.node(decl_id)
	if decl.value.starts_with('C.') || comma_attr_text_has(decl.typ_text(), 'c_anon') {
		return
	}
	visited << struct_name_id
	defer {
		visited.pop()
	}
	syntax := flat.source_type_syntax(struct_name_id)
	is_generic_app := syntax.application_valid()
	generic_args := if is_generic_app { syntax.application_args() } else { []u32{} }
	params := if is_generic_app {
		base_id := syntax.application_base()
		tc.struct_generic_params[base_id] or {
			tc.struct_generic_params[tc.qualify_type_name(base_id)] or {
				tc.struct_generic_params[flat.source_type_syntax(base_id).unqualified()] or {
					[]u32{}
				}
			}
		}
	} else {
		[]u32{}
	}
	has_concrete_generics := is_generic_app && params.len > 0 && params.len == generic_args.len
		&& tc.generic_args_are_concrete(generic_args)
		&& !generic_args.any(it in tc.fn_context.generic_params)
		&& !generic_args.any(unalias_type(tc.parse_type(it)) is Unknown)
	mut param_set := map[u32]bool{}
	if has_concrete_generics {
		for p in params {
			param_set[p] = true
		}
	}
	mut embed_supplied := map[string]bool{}
	mut embed_supplied_ready := false
	for i in 0 .. decl.children_count {
		field := tc.child_of_kind(decl, i, .field_decl) or { continue }
		field_type_id := if field.typ != 0 { field.typ } else { field.source_value_id() }
		is_embed := source_field_decl_is_embed(field, field_type_id)
		init_name := struct_decl_field_init_name(field, is_embed)
		if init_name in supplied {
			continue
		}
		if field.children_count > 0 {
			if !has_concrete_generics {
				continue
			}
			default_id := tc.a.child(field, 0)
			if !type_id_names_any(field_type_id, param_set)
				&& !tc.subtree_depends_on_type_params(default_id, map[string]bool{}, param_set) {
				continue
			}
			errors := tc.check_generic_struct_field_default_expr(decl_id, decl, struct_name_id, i,
				field, field_type_id, default_id, params, generic_args)
			for msg in errors {
				tc.record_generic_struct_default_error(specialized, msg, id, pos)
			}
			continue
		}
		field_type := tc.struct_field_type(struct_name_id, field.value) or {
			if has_concrete_generics {
				*tc.parse_type(subst_generic_text(field_type_id, generic_args, params))
			} else {
				*tc.parse_type(field_type_id)
			}
		}
		if is_embed {
			if embed_field_is_supplied(field, init_name, &field_type, supplied) {
				continue
			}
			if !embed_supplied_ready {
				embed_supplied = tc.supplied_fields_for_embeds(*decl, supplied)
				embed_supplied_ready = true
			}
			tc.check_type_generic_struct_field_defaults_guarded(id, pos, &field_type,
				embed_supplied, specialized, mut visited)
		} else {
			tc.check_type_generic_struct_field_defaults_guarded(id, pos, &field_type,
				map[string]bool{}, specialized, mut visited)
		}
	}
}

fn (mut tc TypeChecker) check_generic_struct_field_default_expr(decl_id flat.NodeId, decl &flat.Node, struct_name_id u32, field_idx int, field &flat.Node, field_type_id u32, default_id flat.NodeId, params []u32, generic_args []u32) []string {
	default_node := tc.a.nodes[int(default_id)]
	if default_node.kind == .struct_init && default_node.value_text() in decl.generic_params() {
		// Already reported at the struct declaration in check_struct_field_defaults.
		return []string{}
	}
	qualified_args := generic_args.map(tc.explicit_generic_concrete_arg_text(it))
	cache_key := '${int(decl_id)}:${field_idx}:${qualified_args}:${generic_args}'
	if cached := tc.generic_struct_field_default_errors[cache_key] {
		return cached
	}
	mut texts := map[u32]u32{}
	for i, param in params {
		texts[param] = qualified_args[i]
	}
	mut w := tc.fork_for_parallel_check_sharing_summaries()
	w.valid_diagnostic_fast = false
	w.valid_resolution_fast = false
	w.diagnostic_files = map[string]bool{}
	w.type_param_texts = texts
	w.type_cache.parse_enabled = false
	w.fn_context.generic_params = []u32{}
	if file := tc.a.source_files[decl.pos.id] {
		w.cur_file = file.name
		w.cur_module = tc.file_modules[file.name] or { tc.struct_module_for_type(struct_name_id) }
	} else {
		w.cur_module = tc.struct_module_for_type(struct_name_id)
	}
	expected := w.parse_type(field_type_id)
	if expected is Unknown {
		tc.generic_struct_field_default_errors[cache_key] = []string{}
		return []string{}
	}
	clean_expected := unalias_type(expected)
	expected_name := flat.source_type_name(subst_generic_text(field_type_id, generic_args, params))
	mut errors := []string{}
	if default_node.kind == .nil_literal || w.expr_is_unsafe_nil(default_id) {
		if clean_expected is OptionType && unalias_type(clean_expected.base_type) is Pointer {
			errors << 'cannot assign `nil` to option value'
		} else if clean_expected !is Pointer && clean_expected !is FnType
			&& !(clean_expected is OptionType && unalias_type(clean_expected.base_type) is FnType) {
			errors << 'cannot assign `nil` to a non-pointer field'
		}
		if errors.len > 0 || clean_expected !is Pointer {
			tc.generic_struct_field_default_errors[cache_key] = errors
			return errors
		}
	}
	if default_node.kind == .none_expr {
		if clean_expected !is OptionType {
			errors << 'cannot initialize field `${field.value}` with `none`; expected `${expected_name}`'
		}
		tc.generic_struct_field_default_errors[cache_key] = errors
		return errors
	}
	if !decl.value.starts_with('C.')
		&& w.record_null_constant_reference_error(.assignment_mismatch, default_id, expected) {
		errors = w.errors.map(it.msg)
		tc.generic_struct_field_default_errors[cache_key] = errors
		return errors
	}
	w.annotate_expected_expr(default_id, expected)
	w.check_node_with_expected_context(default_id, expected)
	actual := w.resolve_expr(default_id, expected)
	if !w.node_is_in_translated_file(default_id) && type_is_unsigned_integer(expected) {
		if w.expr_is_negative_integer_literal(default_id) {
			w.record_error_at(.assignment_mismatch,
				'cannot assign negative value to unsigned integer type', default_id,
				default_node.pos)
		} else if !is_custom_integer(expected) {
			w.check_integer_literal_cast_overflow(default_id, default_node, default_id, expected)
		}
	}
	if clean_expected !is Pointer && clean_expected !is Interface
		&& unalias_type(actual) is Pointer {
		w.record_error_at(.assignment_mismatch, 'field is not reference but default value is reference',
			default_id, default_node.pos)
		errors = w.errors.map(it.msg)
		tc.generic_struct_field_default_errors[cache_key] = errors
		return errors
	}
	if expected.source_type_id() == flat.source_type_voidptr && unalias_type(actual).is_integer() {
		tc.generic_struct_field_default_errors[cache_key] = []string{}
		return []string{}
	}
	if clean_expected is Pointer && unalias_type(actual) !is Pointer
		&& default_node.kind in [.ident, .selector, .struct_init] {
		w.record_error_at(.assignment_mismatch, 'reference field must be initialized with reference',
			default_id, default_node.pos)
		errors = w.errors.map(it.msg)
		tc.generic_struct_field_default_errors[cache_key] = errors
		return errors
	}
	if (w.errors.len == 0 || actual !is Unknown)
		&& !w.expr_compatible(default_id, actual, expected)
		&& !w.pointer_value_compatible(actual, expected) {
		if !(unalias_type(actual) is OptionType && clean_expected !is OptionType) {
			w.record_error(.assignment_mismatch,
				'cannot initialize field `${field.value}` with `${actual.name()}`; expected `${expected_name}`',
				default_id)
		}
	}
	errors = w.errors.map(it.msg)
	tc.generic_struct_field_default_errors[cache_key] = errors
	return errors
}

fn embed_field_is_supplied(field &flat.Node, init_name string, concrete_field_type &Type, supplied map[string]bool) bool {
	if init_name in supplied || field.value in supplied {
		return true
	}
	clean := unalias_type(concrete_field_type)
	type_name := clean.name()
	if type_name in supplied {
		return true
	}
	base := type_name.all_before('[')
	short_base := base.all_after_last('.')
	if base in supplied || short_base in supplied {
		return true
	}
	if type_name.contains('[') {
		short_full := short_base + type_name[base.len..]
		if short_full in supplied {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) record_generic_struct_default_error(specialized bool, msg string, id flat.NodeId, pos token.Pos) {
	if tc.errors.any(it.msg == msg && it.pos == pos) {
		return
	}
	before := tc.errors.len
	tc.record_struct_init_error(specialized, .assignment_mismatch, msg, id, pos)
	if tc.checking_concrete_members && tc.errors.len > before {
		for idx in before .. tc.errors.len {
			tc.concrete_generic_default_errors[idx] = true
		}
	}
}
