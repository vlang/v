module types

import strconv
import strings
import v.errors as compiler_errors
import v.flat
import v.pref
import v.scanner
import v.token
import v.util

const comptime_source_type_byte = flat.source_type_id('byte')
const comptime_source_type_void_pointer = flat.source_type_id('&void')
const comptime_source_type_any = flat.source_type_id('any')
const comptime_source_type_time = flat.source_type_id('time.Time')
const comptime_source_type_flag = flat.source_type_id('flag')
const comptime_source_type_strings = flat.source_type_id('[]string')
const comptime_source_type_function_data = flat.source_type_id('FunctionData')
const comptime_source_type_function_param = flat.source_type_id('FunctionParam')
const comptime_source_type_attribute = flat.source_type_id('VAttribute')
const comptime_source_type_enum_data = flat.source_type_id('EnumData')
const comptime_source_type_variant_data = flat.source_type_id('VariantData')
const comptime_source_type_field_data = flat.source_type_id('FieldData')
const comptime_source_type_function_params = flat.source_type_id('[]FunctionParam')
const comptime_source_type_attributes = flat.source_type_id('[]VAttribute')
const comptime_source_type_attribute_kind = flat.source_type_id('AttributeKind')

const pointer_binding_unknown_value_prefix = '@unknown:'
const pointer_binding_parameter_value_prefix = '@parameter:'
const pointer_binding_global_value_prefix = '@global:'
const pointer_binding_literal_value_prefix = '@value:'
const locked_shared_storage_key_prefix = '@storage:'

fn pointer_binding_unknown_value(storage_key string) string {
	return '${pointer_binding_unknown_value_prefix}${storage_key}'
}

fn pointer_binding_parameter_value(storage_key string) string {
	return '${pointer_binding_parameter_value_prefix}${storage_key}'
}

fn pointer_binding_global_value(storage_key string) string {
	return '${pointer_binding_global_value_prefix}${storage_key}'
}

fn locked_shared_storage_key(storage_key string) string {
	return '${locked_shared_storage_key_prefix}${storage_key}'
}

fn (mut tc TypeChecker) initialize_pointer_parameter_binding(owner ScopeBindingOwner, typ Type) {
	key := owner.storage_key()
	if unalias_type(typ) is Pointer && key.len > 0 {
		// Distinct parameter bindings may receive the same pointer at a call site.
		tc.prepare_pointer_binding_write()
		tc.fn_context.pointer_binding_value_keys[key] = [
			pointer_binding_parameter_value(key),
		]
	}
}

fn (mut tc TypeChecker) initialize_unknown_pointer_binding(owner ScopeBindingOwner, typ Type) {
	key := owner.storage_key()
	if unalias_type(typ) is Pointer && key.len > 0 {
		tc.prepare_pointer_binding_write()
		tc.fn_context.pointer_binding_value_keys[key] = [
			pointer_binding_unknown_value(key),
		]
	}
}

fn (mut tc TypeChecker) check_comptime_static_metadata_if(node flat.Node, var_name string, loop_kind string, field_cases ComptimeStaticFieldCases, value_cases ComptimeStaticValueCases) {
	if loop_kind == 'values' {
		tc.check_comptime_static_value_metadata_if(node, var_name, loop_kind, field_cases, value_cases)
		return
	}
	if !field_cases.known {
		for i in 0 .. node.children_count {
			tc.check_comptime_static_body(tc.a.child(&node, i), var_name, loop_kind, field_cases, value_cases)
		}
		return
	}
	mut then_cases := []ComptimeStaticFieldCase{}
	mut else_cases := []ComptimeStaticFieldCase{}
	for f in field_cases.cases {
		cond := if loop_kind == 'variants' {
			tc.comptime_static_subst_variant_cond(node.value, var_name, f)
		} else {
			tc.comptime_static_subst_field_cond(node.value, var_name, f)
		}
		if loop_kind == 'variants' && tc.comptime_static_condition_needs_value(cond) {
			// Earlier declarations are evaluated while the concrete loop body is unrolled.
			continue
		}
		if comptime_text_references_var(cond, var_name) {
			then_cases << f
			else_cases << f
			continue
		}
		taken := tc.comptime_static_eval_field_cond(cond) or {
			if loop_kind == 'variants' {
				// Check dependent branches once their condition can be resolved by unrolling.
				continue
			}
			then_cases << f
			else_cases << f
			continue
		}
		if taken {
			then_cases << f
		} else {
			else_cases << f
		}
	}
	if then_cases.len > 0 && node.children_count > 0 {
		tc.check_comptime_static_body(tc.a.child(&node, 0), var_name, loop_kind, ComptimeStaticFieldCases{
			known: true
			cases: then_cases
		}, value_cases)
	}
	if else_cases.len > 0 && node.children_count > 1 {
		tc.check_comptime_static_body(tc.a.child(&node, 1), var_name, loop_kind, ComptimeStaticFieldCases{
			known: true
			cases: else_cases
		}, value_cases)
	}
}

fn (mut tc TypeChecker) check_comptime_static_value_metadata_if(node flat.Node, var_name string, loop_kind string, field_cases ComptimeStaticFieldCases, value_cases ComptimeStaticValueCases) {
	if !value_cases.known {
		for i in 0 .. node.children_count {
			tc.check_comptime_static_body(tc.a.child(&node, i), var_name, loop_kind, field_cases, value_cases)
		}
		return
	}
	mut check_then := false
	mut check_else := false
	for item in value_cases.cases {
		cond := comptime_static_subst_value_cond(node.value, var_name, item)
		if comptime_text_references_var(cond, var_name) {
			check_then = true
			check_else = true
			continue
		}
		taken := tc.comptime_static_eval_field_cond(cond) or {
			check_then = true
			check_else = true
			continue
		}
		if taken {
			check_then = true
		} else {
			check_else = true
		}
	}
	if check_then && node.children_count > 0 {
		tc.check_comptime_static_body(tc.a.child(&node, 0), var_name, loop_kind, field_cases, value_cases)
	}
	if check_else && node.children_count > 1 {
		tc.check_comptime_static_body(tc.a.child(&node, 1), var_name, loop_kind, field_cases, value_cases)
	}
}

fn (tc &TypeChecker) comptime_subtree_references_var(id flat.NodeId, var_name string) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .comptime_for && comptime_for_declares_var_in_value(node.value, var_name) {
		return false
	}
	if node.kind == .ident && node.value == var_name {
		return true
	}
	if node.kind == .comptime_if && comptime_text_references_var(node.value, var_name) {
		return true
	}
	for i in 0 .. node.children_count {
		if tc.comptime_subtree_references_var(tc.a.child(&node, i), var_name) {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) check_comptime_static_call(id flat.NodeId, node flat.Node, var_name string, loop_kind string, field_cases ComptimeStaticFieldCases, value_cases ComptimeStaticValueCases) {
	if node.children_count == 0 {
		return
	}
	callee_id := tc.a.child(&node, 0)
	if loop_kind == 'methods' && tc.comptime_static_is_method_var_call(node, var_name) {
		tc.check_comptime_static_call_args(node, var_name, loop_kind, field_cases, value_cases)
		tc.check_comptime_static_method_var_call(id, node, value_cases)
		return
	}
	callee_node := tc.a.child_node(&node, 0)
	if loop_kind == 'methods' && callee_node.kind == .ident
		&& callee_node.value in ['print', 'println', 'eprint', 'eprintln']
		&& node.children_count > 1
		&& tc.comptime_static_expr_has_void_method_call(tc.call_arg_value(tc.a.child(&node, 1)), var_name, value_cases) {
		tc.check_comptime_static_call_args(node, var_name, loop_kind, field_cases, value_cases)
		tc.record_error_at(.call_arg_mismatch, '`${callee_node.value}` can not print void expressions', id, node.pos)
		return
	}
	if tc.comptime_subtree_references_var(callee_id, var_name) {
		tc.check_comptime_static_call_args(node, var_name, loop_kind, field_cases, value_cases)
		return
	}
	if _ := tc.sum_constructor_call_name(node) {
		tc.check_comptime_static_call_args(node, var_name, loop_kind, field_cases, value_cases)
		return
	}
	if info0 := tc.resolve_call_info(id, node) {
		if tc.record_empty_array_generic_call_errors(node, info0) {
			return
		}
		info := tc.specialized_plain_generic_call_info(node, info0)
		if info.name in tc.a.disabled_fns
			|| tc.canonical_symbol(info.name) in tc.a.disabled_fns
			|| (info.name in tc.source_no_body_fns && !tc.v_source_fn_has_body(info.name)) {
			mut callee := tc.a.child_node(&node, 0)
			if callee.kind == .index && callee.children_count > 0 {
				callee = tc.a.child_node(callee, 0)
			}
			if callee.kind == .selector {
				name_pos := tc.method_call_name_pos(node, callee)
				tc.record_error_at(.unknown_fn, 'cannot call a method that does not have a body', id, token.new_span(name_pos.id, name_pos.offset, node.pos.end))
			} else {
				tc.record_error_at(.unknown_fn, 'cannot call a function that does not have a body', id, node.pos)
			}
			return
		}
		if info.name.len > 0 && !is_array_dsl_call_name(info.name) {
			tc.remember_resolved_call(id, info.name)
		}
		if info.return_type !is Void && info.return_type !is Unknown {
			tc.remember_expr_type(id, info.return_type)
		}
		tc.check_comptime_static_call_metadata_arg_types(id, node, info, var_name, loop_kind)
		tc.check_comptime_static_call_args(node, var_name, loop_kind, field_cases, value_cases)
		return
	}
	if tc.is_unsupported_hex_call(node) {
		if tc.should_diagnose(id) {
			tc.record_error(.unknown_fn, 'unknown function: ${tc.call_display_name(node)}', id)
		}
		return
	}
	if tc.call_has_ambiguous_selective_import(node) {
		tc.record_error(.unknown_fn, 'ambiguous selective import `${tc.call_display_name(node)}`', id)
		return
	}
	if tc.should_diagnose(id) && !tc.is_known_call(node)
		&& !tc.call_generic_args_have_placeholders(node) {
		tc.record_error(.unknown_fn, 'unknown function: ${tc.call_display_name(node)}', id)
	}
	tc.check_comptime_static_call_args(node, var_name, loop_kind, field_cases, value_cases)
}

fn (tc &TypeChecker) comptime_static_is_method_var_call(node flat.Node, var_name string) bool {
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	callee := tc.a.child_node(&node, 0)
	if callee.kind != .selector || callee.value != '$' || callee.children_count < 2 {
		return false
	}
	method_name := tc.a.child_node(callee, 1)
	if method_name.kind == .ident {
		return method_name.value == var_name
	}
	if method_name.kind == .selector && method_name.value == 'name'
		&& method_name.children_count > 0 {
		base := tc.a.child_node(method_name, 0)
		return base.kind == .ident && base.value == var_name
	}
	return false
}

fn (tc &TypeChecker) comptime_static_expr_has_void_method_call(id flat.NodeId, var_name string, value_cases ComptimeStaticValueCases) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if tc.comptime_static_is_method_var_call(*node, var_name) {
		return value_cases.cases.any(it.return_type == 0 || it.return_type == flat.source_type_void)
	}
	if node.kind == .paren && node.children_count > 0 {
		return tc.comptime_static_expr_has_void_method_call(tc.a.child(node, 0), var_name, value_cases)
	}
	return false
}

fn (tc &TypeChecker) comptime_static_method_condition_has_metadata(id flat.NodeId, var_name string) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .selector && node.value == '$' {
		// The reflected callee's method binding is not a runtime metadata guard.
		return node.children_count > 0
			&& tc.comptime_static_method_condition_has_metadata(tc.a.child(node, 0), var_name)
	}
	if node.kind == .selector && node.value != '$' && node.children_count > 0 {
		base := tc.a.child_node(node, 0)
		if base.kind == .ident && base.value == var_name {
			return true
		}
	}
	for i in 0 .. node.children_count {
		if tc.comptime_static_method_condition_has_metadata(tc.a.child(node, i), var_name) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) comptime_static_method_int_value(id flat.NodeId, var_name string, item ComptimeStaticValueCase) ?i64 {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
		return tc.comptime_static_method_int_value(tc.a.child(node, 0), var_name, item)
	}
	if node.kind == .int_literal {
		return strconv.parse_int(node.value.replace('_', ''), 0, 64) or { return none }
	}
	if node.kind == .selector && node.value == 'len' && node.children_count > 0 {
		collection := tc.a.child_node(node, 0)
		if collection.kind == .selector && collection.value in ['args', 'params']
			&& collection.children_count > 0 {
			base := tc.a.child_node(collection, 0)
			if base.kind == .ident && base.value == var_name {
				return i64(item.param_types.ids.len)
			}
		}
	}
	return none
}

fn (tc &TypeChecker) comptime_static_method_min_arg_count(receiver_name_id u32, method ComptimeStaticValueCase) int {
	mut count := method.param_types.ids.len
	if count > 0 && flat.source_type_shape(method.param_types.ids[count - 1]).has(.variadic) {
		return count - 1
	}
	for count > 0 {
		typ := tc.comptime_static_method_param_type(receiver_name_id, method, count - 1)
		// Match lowering: only a parameter written as `?T` can omit its option argument.
		if flat.source_type_shape(method.param_types.ids[count - 1]).has(.option_type)
			|| tc.params_structs[unalias_and_unwrap_pointer_type(typ).source_type_id()] {
			count--
			continue
		}
		break
	}
	return count
}

fn (mut tc TypeChecker) check_comptime_static_method_var_call(id flat.NodeId, node flat.Node, value_cases ComptimeStaticValueCases) {
	if !value_cases.known || value_cases.cases.len == 0 || node.children_count == 0 {
		return
	}
	callee := tc.a.child_node(&node, 0)
	if callee.children_count == 0 {
		return
	}
	receiver_id := tc.a.child(callee, 0)
	receiver_type := unalias_and_unwrap_pointer_type(tc.resolve_type(receiver_id))
	receiver_name_id := receiver_type.source_type_id()
	receiver_name := flat.source_type_name(receiver_name_id)
	actual_count := int(node.children_count) - 1
	mut fixed_arg_count := actual_count
	for arg_index in 0 .. actual_count {
		arg_id := tc.call_arg_value(tc.a.child(&node, arg_index + 1))
		if tc.arg_is_spread(arg_id) {
			// The transformer expands the spread into the remaining method parameters.
			fixed_arg_count = arg_index
			break
		}
	}
	mut return_type := u32(0)
	for method in value_cases.cases {
		method_key := tc.concrete_method_signature_key(receiver_name_id, method.name) or {
			'${receiver_name}.${method.name}'
		}
		has_implicit_ctx := tc.fn_implicit_veb_ctx[method_key]
		params := tc.fn_param_types[method_key] or { []Type{} }
		mut explicit_ctx := has_implicit_ctx && fixed_arg_count == actual_count
			&& actual_count > method.param_types.ids.len
		if has_implicit_ctx && fixed_arg_count > 0 && params.len > 1 {
			first_arg := tc.call_arg_value(tc.a.child(&node, 1))
			actual := tc.resolve_type(first_arg)
			ctx_matches := tc.receiver_compatible(actual, params[1])
				|| tc.type_compatible(actual, params[1])
			if fixed_arg_count < actual_count {
				explicit_ctx = ctx_matches
			} else if !explicit_ctx && ctx_matches && method.param_types.ids.len > 0 {
				first_route_param := tc.comptime_static_method_param_type(receiver_name_id, method, 0)
				explicit_ctx = !tc.receiver_compatible(actual, first_route_param)
					&& !tc.type_compatible(actual, first_route_param)
			}
		}
		param_offset := if explicit_ctx { 1 } else { 0 }
		param_count := method.param_types.ids.len + param_offset
		min_count := tc.comptime_static_method_min_arg_count(receiver_name_id, method) + param_offset
		is_variadic := method.param_types.ids.len > 0
			&& flat.source_type_shape(method.param_types.ids.last()).has(.variadic)
		if (!is_variadic && fixed_arg_count > param_count)
			|| (fixed_arg_count == actual_count && actual_count < min_count) {
			if method.runtime_dispatch {
				// Runtime metadata dispatch retains branches while the transformer
				// removes calls whose argument list cannot invoke this method.
				continue
			}
			mut pos := node.pos
			if file := tc.a.source_files[node.pos.id] {
				if source := tc.source_texts_by_file[file.name] {
					start := int_max(0, node.pos.offset)
					end := int_min(source.len, node.pos.end)
					if start < end {
						if relative := source[start..end].index('.$') {
							pos = token.new_span(node.pos.id, start + relative + 1, end)
						}
					}
				}
			}
			tc.record_error_severity_at(.call_arg_mismatch, 'expected ${param_count} arguments to method ${receiver_name}.${method.name}, but got ${actual_count}', id, pos, 'cgen error:')
			return
		}
		if explicit_ctx && params.len > 1 {
			arg_id := tc.call_arg_value(tc.a.child(&node, 1))
			actual := tc.resolve_type(arg_id)
			if actual !is Unknown && !tc.receiver_compatible(actual, params[1])
				&& !tc.type_compatible(actual, params[1]) {
				tc.record_error_at(.call_arg_mismatch, 'cannot use `${actual.name()}` as `${call_argument_type_name(params[1])}` in argument 1 to `${receiver_name}.${method.name}`', arg_id, tc.a.node(arg_id).pos)
				return
			}
			if !tc.a.node(arg_id).is_mut && !tc.disable_explicit_mutability {
				tc.record_error_at(.call_arg_mismatch, 'method `${method.name}` parameter `ctx` is `mut`, so use `mut ${tc.source_text_for_node(arg_id)}` instead', arg_id, tc.call_argument_diagnostic_pos(arg_id))
				return
			}
		}
		for arg_index in 0 .. fixed_arg_count {
			param_index := arg_index - param_offset
			if param_index < 0 {
				continue
			}
			raw_arg_id := tc.a.child(&node, arg_index + 1)
			raw_arg := tc.a.child_node(&node, arg_index + 1)
			arg_id := tc.call_arg_value(raw_arg_id)
			actual := tc.resolve_type(arg_id)
			if raw_arg.kind !in [.prefix, .array_literal]
				&& unalias_type(actual).source_type_id() == comptime_source_type_strings {
				tc.record_error_at(.call_arg_mismatch, 'to auto-expand `[]string` arguments in comptime method calls, use `...${tc.source_text_for_node(arg_id)}`', arg_id, tc.a.node(arg_id).pos)
				return
			}
			if param_index < method.param_is_mut_ref.len && method.param_is_mut_ref[param_index]
				&& !tc.a.node(arg_id).is_mut && !tc.disable_explicit_mutability {
				expected := tc.comptime_static_method_param_type(receiver_name_id, method,
					param_index)
				param_name := if param_index < method.param_names.len {
					method.param_names[param_index]
				} else {
					''
				}
				msg := if tc.mut_pointer_slot_arg_needs_ref(arg_id, expected) {
					tc.mut_pointer_slot_arg_error_msg('method', '${receiver_name}.${method.name}',
						param_name, arg_index + 1, expected, arg_id)
				} else {
					param_label := if param_name.len > 0 {
						'`${param_name}`'
					} else {
						'${arg_index + 1}'
					}
					arg_text := tc.source_text_for_node(arg_id)
					'method `${method.name}` parameter ${param_label} is `mut`, so use `mut ${arg_text}` instead'
				}
				tc.record_error_at(.call_arg_mismatch, msg, arg_id, tc.call_argument_diagnostic_pos(arg_id))
				return
			}
			if param_index < method.param_is_mut_ref.len && method.param_is_mut_ref[param_index]
				&& tc.a.node(arg_id).is_mut && param_index < method.param_types.ids.len {
				expected := tc.comptime_static_method_param_type(receiver_name_id, method,
					param_index)
				if tc.mut_pointer_slot_arg_rejected(arg_id, expected) {
					param_name := if param_index < method.param_names.len {
						method.param_names[param_index]
					} else {
						''
					}
					msg := tc.mut_pointer_slot_arg_error_msg('method', '${receiver_name}.${method.name}',
						param_name, arg_index + 1, expected, arg_id)
					tc.record_error_at(.call_arg_mismatch, msg, arg_id, tc.a.node(arg_id).pos)
					return
				}
			} else if param_index < method.param_is_mut.len && method.param_is_mut[param_index]
				&& tc.a.node(arg_id).is_mut && param_index < method.param_types.ids.len {
				// A `mut param T` parameter gets the address of `arg`, or the `&T`
				// that `arg` already holds, so it has to be a `T`.
				expected := tc.comptime_static_method_param_type(receiver_name_id, method,
					param_index)
				source := tc.mut_pointer_slot_arg_source_type(arg_id)
				value := if source is Pointer { *source.base_type } else { source }
				// The transformer passes the embedded struct of the first argument
				// when that is what the method expects (`&ctx->veb__Context`), see
				// transform_comptime_method_embedded_arg.
				passes_embedded := arg_index == 0 && !has_implicit_ctx && expected is Pointer
					&& tc.receiver_embeds(value, expected)
				if expected is Pointer && !passes_embedded
					&& !tc.type_compatible(value, expected.base_type) {
					mut actual_ref := source
					if source !is Pointer {
						actual_ref = Type(Pointer{
							base_type: &source
						})
					}
					tc.record_error_at(.call_arg_mismatch, 'cannot use `${tc.diagnostic_expr_type_name(arg_id, actual_ref)}` as `${call_argument_type_name(expected)}` in argument ${arg_index + 1} to `${receiver_name}.${method.name}`',
						arg_id, tc.a.node(arg_id).pos)
					return
				}
			}
		}
		if method.return_type != 0 && method.return_type != flat.source_type_void {
			if return_type == 0 {
				return_type = method.return_type
			} else if return_type != method.return_type {
				return_type = 0
				break
			}
		}
	}
	if return_type != 0 {
		tc.remember_expr_type(id, tc.parse_type(return_type))
	}
}

// comptime_static_method_param_type returns the checked type of a parameter of a
// method iterated by `$for method in T.methods`.
fn (tc &TypeChecker) comptime_static_method_param_type(receiver_name_id u32, method ComptimeStaticValueCase, arg_index int) Type {
	// The checked signature also lists the receiver, as its first parameter.
	method_key := tc.concrete_method_signature_key(receiver_name_id, method.name) or {
		'${flat.source_type_name(receiver_name_id)}.${method.name}'
	}
	params := tc.fn_param_types[method_key] or { []Type{} }
	if tc.fn_implicit_veb_ctx[method_key] && params.len == method.param_types.ids.len + 2 {
		return params[arg_index + 2]
	}
	if params.len == method.param_types.ids.len + 1 {
		return params[arg_index + 1]
	}
	return *tc.parse_type(method.param_types.ids[arg_index])
}

fn (mut tc TypeChecker) check_comptime_static_call_metadata_arg_types(id flat.NodeId, node flat.Node, info CallInfo, var_name string, loop_kind string) {
	if !info.params_known {
		return
	}
	mut field_init_args := 0
	for i in 1 .. node.children_count {
		if tc.a.child_node(&node, i).kind == .field_init {
			field_init_args++
		}
	}
	collapsed := if field_init_args > 0 { 1 } else { 0 }
	recv_extra := if info.has_receiver { 1 } else { 0 }
	mut actual_count := node.children_count - 1 - info.arg_offset - field_init_args + collapsed + recv_extra
	ctx_count := if info.has_implicit_veb_ctx { 1 } else { 0 }
	ctx_omitted := ctx_count > 0 && actual_count < info.params.len
	for i in 1 + info.arg_offset .. node.children_count {
		raw_arg := tc.a.child_node(&node, i)
		if raw_arg.kind == .field_init {
			continue
		}
		arg_shift := if ctx_omitted { ctx_count } else { 0 }
		param_idx := i - 1 - info.arg_offset + (if info.has_receiver { 1 } else { 0 }) + arg_shift
		if info.is_c_variadic && param_idx >= c_variadic_fixed_param_count(info) {
			continue
		}
		if param_idx >= info.params.len {
			continue
		}
		arg_id := tc.call_arg_value(tc.a.child(&node, i))
		actual := tc.comptime_static_metadata_expr_type(arg_id, var_name, loop_kind) or { continue }
		expected := tc.call_arg_expected_type(info, param_idx)
		// V1 treats the first argument to builtin panic like print/println: the
		// backend auto-stringifies it instead of requiring an explicit string.
		if param_idx == 0 && is_builtin_panic_fn_name(info.name) {
			continue
		}
		if !tc.receiver_compatible(actual, expected) && !tc.type_compatible(actual, expected) {
			if expected is Pointer && tc.expr_tail_is_nil(arg_id) {
				continue
			}
			if voidptr_arg_compatible(expected, actual) {
				continue
			}
			// A `voidptr`/`&void` argument is accepted where a function-pointer type
			// is expected (e.g. a `map[string]EasingFN` whose first literal element is
			// `voidptr(fn)`, making the map value type `voidptr`). voidptr and function
			// pointers are interchangeable in C; matches v1.
			if is_fn_pointer_type(expected) && fn_param_is_voidptr_type(actual) {
				continue
			}
			if !info.name.starts_with('C.') && fn_param_is_voidptr_type(expected)
				&& tc.expr_can_take_address(arg_id) {
				continue
			}
			if fn_param_is_voidptr_type(expected) && info.name.ends_with('Channel.push') {
				continue
			}
			tc.type_mismatch(.call_arg_mismatch, 'cannot use `${actual.name()}` as argument ${param_idx + 1} to `${tc.call_display_name(node)}`; expected `${expected.name()}`', id)
		}
	}
}

fn (tc &TypeChecker) comptime_static_metadata_expr_type(id flat.NodeId, var_name string, loop_kind string) ?Type {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .paren && node.children_count > 0 {
		return tc.comptime_static_metadata_expr_type(tc.a.child(&node, 0), var_name, loop_kind)
	}
	if node.kind == .index && node.value == 'range' && node.children_count > 0 {
		return tc.comptime_static_metadata_expr_type(tc.a.child(&node, 0), var_name, loop_kind)
	}
	if node.kind == .ident && node.value == var_name {
		return *tc.parse_type(comptime_static_metadata_type_id(loop_kind))
	}
	if node.kind == .selector && node.children_count > 0 {
		base := tc.a.child_node(&node, 0)
		if base.kind == .ident && base.value == var_name {
			return tc.comptime_static_metadata_member_type(node.value, loop_kind)
		}
	}
	return none
}

fn comptime_static_metadata_type_id(loop_kind string) u32 {
	return match loop_kind {
		'methods' { comptime_source_type_function_data }
		'params' { comptime_source_type_function_param }
		'attributes' { comptime_source_type_attribute }
		'values' { comptime_source_type_enum_data }
		'variants' { comptime_source_type_variant_data }
		else { comptime_source_type_field_data }
	}
}

fn (tc &TypeChecker) comptime_static_metadata_member_type(member string, loop_kind string) ?Type {
	if loop_kind == 'methods' {
		return match member {
			'name', 'location' {
				*tc.parse_type(flat.source_type_string)
			}
			'is_pub' {
				*tc.parse_type(flat.source_type_bool)
			}
			'return_type', 'typ' {
				*tc.parse_type(flat.source_type_int)
			}
			'args', 'params' {
				*tc.parse_type(comptime_source_type_function_params)
			}
			'attrs' {
				*tc.parse_type(comptime_source_type_strings)
			}
			'attributes' {
				*tc.parse_type(comptime_source_type_attributes)
			}
			else {
				none
			}
		}
	}
	if loop_kind == 'params' {
		return match member {
			'name' {
				*tc.parse_type(flat.source_type_string)
			}
			'typ' {
				*tc.parse_type(flat.source_type_int)
			}
			else {
				none
			}
		}
	}
	if loop_kind == 'attributes' {
		// A schema can use the metadata member names too. After narrowing its
		// declared field type takes precedence over the VAttribute view.
		if typ := tc.comptime_attribute_union_member_type(member) {
			return typ
		}
		return match member {
			'name', 'arg' {
				*tc.parse_type(flat.source_type_string)
			}
			'has_arg' {
				*tc.parse_type(flat.source_type_bool)
			}
			'kind' {
				*tc.parse_type(comptime_source_type_attribute_kind)
			}
			else {
				if typ := tc.comptime_attribute_union_member_type(member) {
					typ
				} else {
					none
				}
			}
		}
	}
	if loop_kind == 'variants' {
		return match member {
			'typ' {
				*tc.parse_type(flat.source_type_int)
			}
			else {
				none
			}
		}
	}
	if loop_kind == 'values' {
		return match member {
			'name' {
				*tc.parse_type(flat.source_type_string)
			}
			'value' {
				*tc.parse_type(flat.source_type_i64)
			}
			'attrs' {
				*tc.parse_type(comptime_source_type_strings)
			}
			'attributes' {
				*tc.parse_type(comptime_source_type_attributes)
			}
			else {
				none
			}
		}
	}
	return match member {
		'name' {
			*tc.parse_type(flat.source_type_string)
		}
		'typ', 'unaliased_typ' {
			*tc.parse_type(flat.source_type_int)
		}
		'attrs' {
			*tc.parse_type(comptime_source_type_strings)
		}
		'attributes' {
			*tc.parse_type(comptime_source_type_attributes)
		}
		'indirections' {
			*tc.parse_type(flat.source_type_u8)
		}
		'is_option', 'is_opt', 'is_embed', 'is_array', 'is_map', 'is_chan', 'is_struct', 'is_enum',
		'is_alias', 'is_shared', 'is_atomic', 'is_mut', 'is_pub' {
			*tc.parse_type(flat.source_type_bool)
		}
		else {
			none
		}
	}
}

fn (mut tc TypeChecker) check_comptime_static_call_args(node flat.Node, var_name string, loop_kind string, field_cases ComptimeStaticFieldCases, value_cases ComptimeStaticValueCases) {
	for i in 1 .. node.children_count {
		tc.check_comptime_static_body(tc.call_arg_value(tc.a.child(&node, i)), var_name, loop_kind, field_cases, value_cases)
	}
}

fn (mut tc TypeChecker) comptime_static_enum_value_cases(base_type_id u32) ComptimeStaticValueCases {
	source_type := tc.comptime_static_for_base_type(base_type_id)
	enum_name_id := tc.comptime_static_enum_name(source_type) or { return ComptimeStaticValueCases{} }
	names := tc.enum_fields[enum_name_id] or {
		return ComptimeStaticValueCases{
			known: true
		}
	}
	metas := tc.comptime_static_enum_decl_value_cases(enum_name_id)
	if metas.len > 0 {
		return ComptimeStaticValueCases{
			known: true
			cases: metas
		}
	}
	mut cases := []ComptimeStaticValueCase{cap: names.len}
	is_flag := enum_name_id in tc.flag_enums
	for idx, name in names {
		cases << ComptimeStaticValueCase{
			name:      name
			value:     if is_flag { 1 << idx } else { idx }
			has_value: true
		}
	}
	return ComptimeStaticValueCases{
		known: true
		cases: cases
	}
}

fn (tc &TypeChecker) comptime_static_enum_name(raw_id u32) ?u32 {
	mut cur := trimmed_source_type_id(raw_id)
	mut seen := map[u32]bool{}
	for cur != 0 && cur !in seen {
		seen[cur] = true
		for candidate in [cur, tc.qualify_type_name(cur)] {
			if candidate in tc.enum_names { return candidate }
		}
		if resolved_id := tc.resolve_selective_import_type_symbol_id(cur) {
			if resolved_id in tc.enum_names { return resolved_id }
		}
		next := tc.alias_target_type_text(cur) or { break }
		if next == cur { break }
		cur = trimmed_source_type_id(next)
	}
	return none
}

fn comptime_static_subst_value_cond(cond string, var_name string, item ComptimeStaticValueCase) string {
	mut c := cond
	if item.has_value && !item.value_from_c {
		c = c.replace('${var_name}.value', item.value.str())
	}
	c = c.replace('${var_name}.name', "'${item.name}'")
	c = comptime_static_replace_bare_ident(c, var_name, 'EnumData')
	return c
}

fn comptime_text_references_member(cond string, var_name string) bool {
	prefix := '${var_name}.'
	mut offset := 0
	for offset < cond.len {
		if cond[offset] == `'` || cond[offset] == `"` {
			offset = comptime_cond_skip_string(cond, offset)
			continue
		}
		if offset + prefix.len > cond.len || cond[offset..offset + prefix.len] != prefix {
			offset++
			continue
		}
		if offset > 0 && comptime_cond_name_char(cond[offset - 1]) {
			offset++
			continue
		}
		member_start := offset + prefix.len
		if member_start < cond.len && comptime_cond_name_char(cond[member_start]) {
			return true
		}
		offset = member_start
	}
	return false
}

fn comptime_text_references_var(cond string, var_name string) bool {
	if var_name == '' {
		return false
	}
	mut offset := 0
	for offset < cond.len {
		if cond[offset] == `'` || cond[offset] == `"` {
			offset = comptime_cond_skip_string(cond, offset)
			continue
		}
		if offset + var_name.len <= cond.len && cond[offset..offset + var_name.len] == var_name {
			before_ok := offset == 0 || !comptime_cond_name_char(cond[offset - 1])
			after := offset + var_name.len
			after_ok := after >= cond.len || !comptime_cond_name_char(cond[after])
			if before_ok && after_ok {
				return true
			}
		}
		offset++
	}
	return false
}

fn (mut tc TypeChecker) comptime_static_field_cases(base_type_id u32) ComptimeStaticFieldCases {
	source_type := tc.comptime_static_for_base_type(base_type_id)
	struct_name := tc.comptime_static_struct_name(source_type) or {
		return ComptimeStaticFieldCases{}
	}
	fields := tc.structs[struct_name] or {
		return ComptimeStaticFieldCases{
			known: true
		}
	}
	decl_metas := tc.comptime_static_field_decl_metas(struct_name)
	mut cases := []ComptimeStaticFieldCase{cap: fields.len}
	for field in fields {
		typ := field.typ.source_type_id()
		unaliased_typ := tc.comptime_type_match_type(typ).source_type_id()
		core_type := comptime_static_unwrap_field_type(field.typ)
		decl_meta := decl_metas[field.name] or { ComptimeStaticFieldDeclMeta{} }
		raw_typ_id := if decl_meta.raw_typ != 0 { decl_meta.raw_typ } else { typ }
		type_flags := comptime_static_field_type_flags(raw_typ_id)
		cases << ComptimeStaticFieldCase{
			name:          comptime_static_reflected_field_name(field.name, raw_typ_id, decl_meta.is_embed)
			typ:           typ
			unaliased_typ: unaliased_typ
			is_option:     field.typ is OptionType || tc.comptime_type_match_type(typ) is OptionType
			is_embed:      decl_meta.is_embed
			is_array:      core_type is Array || core_type is ArrayFixed
			is_map:        core_type is Map
			is_chan:       core_type is Channel
			is_struct:     tc.comptime_static_type_is_struct(core_type, typ, raw_typ_id)
			is_enum:       core_type is Enum && core_type.source_type_id() in tc.enum_names
			is_alias:      field.typ is Alias || tc.type_aliases.contains(typ)
				|| tc.qualify_type_name(typ) in tc.type_aliases.ids
			is_shared:     type_flags.is_shared
			is_atomic:     type_flags.is_atomic
			is_mut:        decl_meta.is_mut
			is_pub:        decl_meta.is_pub
			has_decl_meta: field.name in decl_metas
			indirections:  type_flags.indirections
		}
	}
	return ComptimeStaticFieldCases{
		known: true
		cases: cases
	}
}

fn (mut tc TypeChecker) comptime_static_variant_cases(base_type_id u32) ComptimeStaticFieldCases {
	source_type := unalias_and_unwrap_pointer_type(tc.parse_type(tc.comptime_static_for_base_type(base_type_id)))
	if source_type !is SumType {
		return ComptimeStaticFieldCases{}
	}
	variants := tc.sum_types.type_ids(tc.sum_base_name(source_type.source_type_id())) or {
		return ComptimeStaticFieldCases{}
	}
	mut cases := []ComptimeStaticFieldCase{cap: variants.len}
	for variant in variants {
		typ := tc.concrete_sum_variant_name(source_type.source_type_id(), variant)
		cases << ComptimeStaticFieldCase{
			typ:           typ
			unaliased_typ: tc.comptime_type_match_type(typ).source_type_id()
		}
	}
	return ComptimeStaticFieldCases{ known: true, cases: cases }
}

// check_comptime_static_variant_if_guard introduces unwrapped payloads only in the success branch.
fn (mut tc TypeChecker) check_comptime_static_variant_if_guard(node flat.Node, var_name string, field_cases ComptimeStaticFieldCases, value_cases ComptimeStaticValueCases) {
	condition_id := tc.a.child(&node, 0)
	saved_owners_shared := tc.fn_context.mut_local_owners_shared
	saved_owners := tc.share_mut_local_owners()
	bindings := tc.check_if_guard(condition_id, *tc.a.node(condition_id))
	saved_smartcasts := clone_smartcasts(tc.smartcasts)
	defer {
		tc.fn_context.mut_local_owners = saved_owners
		tc.fn_context.mut_local_owners_shared = saved_owners_shared
		tc.smartcasts = saved_smartcasts
	}
	for i in 1 .. node.children_count {
		tc.fn_context.mut_local_owners = saved_owners
		tc.fn_context.mut_local_owners_shared = true
		tc.smartcasts = clone_smartcasts(saved_smartcasts)
		tc.push_scope()
		branch_id := tc.a.child(&node, i)
		if i == 1 {
			for binding in bindings {
				$if ownership ? {
					tc.ownership_note_binding(binding.name, binding.typ, condition_id)
				}
				owner := tc.cur_scope.insert_with_owner_id(flat.source_type_id(binding.name), binding.name, binding.typ)
				tc.initialize_unknown_pointer_binding(owner, binding.typ)
				tc.smartcasts.delete(binding.name)
				if binding.is_mut {
					tc.prepare_mut_local_owner_write()
					tc.fn_context.mut_local_owners[binding.name] = owner
				}
			}
		} else if tc.a.node(branch_id).kind != .if_expr && tc.failure_has_error(condition_id)
			&& tc.has_ierror_interface() {
			tc.cur_scope.insert_id(flat.source_type_id('err'), 'err', tc.parse_type(ierror_source_interface_name))
		}
		tc.check_comptime_static_body(branch_id, var_name, 'variants', field_cases, value_cases)
		tc.pop_scope()
	}
}

fn (mut tc TypeChecker) check_comptime_static_variant_guard(id flat.NodeId, var_name string, field_cases ComptimeStaticFieldCases, value_cases ComptimeStaticValueCases, smartcasts []LocalBinding) {
	saved_trust := tc.trust_checked_expr_types
	tc.trust_checked_expr_types = false
	mut memo := tc.body_resolve_memo
	saved_memo_active := !isnil(memo) && memo.active
	if !isnil(memo) {
		memo.active = false
	}
	defer {
		tc.trust_checked_expr_types = saved_trust
		if !isnil(memo) {
			memo.active = saved_memo_active
			memo.advance_context()
		}
	}
	reflected := smartcasts.any(type_names_comptime_variant_var(it.typ, var_name))
	variants := if reflected && field_cases.known {
		field_cases.cases
	} else {
		[ComptimeStaticFieldCase{}]
	}
	for variant in variants {
		// Each pass shares syntax, but its inferred expression types belong to this payload only.
		tc.invalidate_subtree_expr_types(id)
		saved_smartcasts := clone_smartcasts(tc.smartcasts)
		tc.push_scope()
		for binding in smartcasts {
			typ := if type_names_comptime_variant_var(binding.typ, var_name) {
				if variant.typ != 0 {
					*tc.parse_type(variant.typ)
				} else {
					unknown_type('reflected sum variant')
				}
			} else {
				binding.typ
			}
			tc.smartcasts[binding.name] = typ
		}
		tc.check_comptime_static_body(id, var_name, 'variants', if reflected && field_cases.known {
			ComptimeStaticFieldCases{ known: true, cases: [variant] }
		} else {
			field_cases
		}, value_cases)
		tc.pop_scope()
		tc.smartcasts = saved_smartcasts
	}
	tc.invalidate_subtree_expr_types(id)
}

// type_names_comptime_variant_var reports whether `typ`, the type of a smartcast, names the
// `$for` loop variable `var_name`. Outside `main`, `value is variant` resolves the name
// in the current module, so it arrives qualified as `mod.variant`.
fn type_names_comptime_variant_var(typ Type, var_name string) bool {
	id := typ.source_type_id()
	if id == flat.source_type_id(var_name) {
		return true
	}
	syntax := flat.source_type_syntax(id)
	return flat.source_type_shape(id).has(.dotted)
		&& flat.source_type_name(syntax.unqualified()) == var_name
}

// comptime_static_condition_has_outer_metadata avoids evaluating an enclosing loop's
// metadata spelling as though it were a literal value in the inner loop.
fn (tc &TypeChecker) comptime_static_condition_has_outer_metadata(id flat.NodeId, cond string, var_name string) bool {
	mut parent := tc.direct_parent_id(id)
	for tc.valid_node_id(parent) {
		node := tc.a.node(parent)
		if node.kind == .comptime_for {
			parts := node.value.split('|')
			if parts.len == 2 && parts[0] != var_name && comptime_text_references_var(cond, parts[0]) {
				return true
			}
		}
		parent = tc.direct_parent_id(parent)
	}
	return false
}

// comptime_static_condition_needs_value recognizes bindings whose values are not
// available to the preflight text evaluator. Quoted text and member names are not bindings.
fn (tc &TypeChecker) comptime_static_condition_needs_value(cond string) bool {
	mut i := 0
	for i < cond.len {
		if cond[i] in [`\'`, `"`, `\``] {
			i = comptime_cond_skip_string(cond, i)
			continue
		}
		if !comptime_cond_name_char(cond[i]) || cond[i].is_digit() {
			i++
			continue
		}
		start := i
		for i < cond.len && (comptime_cond_name_char(cond[i]) || cond[i] == `.`) {
			i++
		}
		mut prev := start
		for prev > 0 && cond[prev - 1].is_space() { prev-- }
		if prev > 0 && cond[prev - 1] in [`.`, `$`] { continue }
		name := cond[start..i]
		root := name.all_before('.')
		if tc.non_file_scope_type(root) != none {
			return true
		}
		qualified := tc.qualify_name(name)
		if name in tc.const_types || qualified in tc.const_types
			|| tc.global_names[name] || tc.global_names[qualified] {
			return true
		}
	}
	return false
}

// comptime_static_variant_type_index follows reflected metadata's wrapper normalization.
fn (tc &TypeChecker) comptime_static_variant_type_index(typ u32) int {
	mut key := trimmed_source_type_id(typ)
	for flat.source_type_shape(key).has(.optional) {
		key = trimmed_source_type_id(flat.source_type_syntax(key).raw_base())
	}
	return tc.type_index(key)
}

// Numeric comparisons use runtime type indexes; type comparisons use the spelling.
fn (mut tc TypeChecker) comptime_static_subst_variant_cond(cond string, var_name string, variant ComptimeStaticFieldCase) string {
	clean := comptime_condition_strip_outer_parens(trimmed_space(cond))
	for op in ['||', '&&'] {
		idx := comptime_condition_top_level_index(clean, op)
		if idx >= 0 {
			left := tc.comptime_static_subst_variant_cond(clean[..idx], var_name, variant)
			right := tc.comptime_static_subst_variant_cond(clean[idx + op.len..], var_name, variant)
			return '(${left}) ${op} (${right})'
		}
	}
	if clean.starts_with('!') {
		return '!(' + tc.comptime_static_subst_variant_cond(clean[1..], var_name, variant) + ')'
	}
	for op in [' == ', ' != ', ' <= ', ' >= ', ' < ', ' > '] {
		idx := comptime_condition_top_level_index(clean, op)
		if idx >= 0 {
			left := trimmed_space(clean[..idx])
			right := trimmed_space(clean[idx + op.len..])
			member := '${var_name}.typ'
			if left == member && comptime_static_is_int(right) {
				return '${tc.comptime_static_variant_type_index(variant.typ)}${op}${right}'
			}
			if right == member && comptime_static_is_int(left) {
				return '${left}${op}${tc.comptime_static_variant_type_index(variant.typ)}'
			}
		}
	}
	return tc.comptime_static_subst_field_cond(cond, var_name, variant)
}

fn (tc &TypeChecker) comptime_static_type_is_struct(typ Type, typ_name u32, raw_typ_id u32) bool {
	if typ is Struct && tc.comptime_static_type_name_is_struct(typ.source_type_id()) {
		return true
	}
	if tc.comptime_static_type_name_is_struct(typ_name) {
		return true
	}
	return tc.comptime_static_type_name_is_struct(raw_typ_id)
}

fn (tc &TypeChecker) comptime_static_type_name_is_struct(name_id u32) bool {
	clean_id := comptime_static_unwrap_type_id(name_id)
	if clean_id == 0 {
		return false
	}
	if clean_id in tc.structs {
		return true
	}
	syntax := flat.source_type_syntax(clean_id)
	if !syntax.application_valid() {
		return false
	}
	base_id := syntax.application_base()
	if base_id in tc.structs || base_id in tc.struct_generic_params {
		return true
	}
	qbase := tc.qualify_type_name(base_id)
	if qbase in tc.structs || qbase in tc.struct_generic_params {
		return true
	}
	if resolved_id := tc.resolve_selective_import_type_symbol_id(base_id) {
		return resolved_id in tc.structs || resolved_id in tc.struct_generic_params
	}
	return false
}

fn comptime_static_unwrap_type_id(name_id u32) u32 {
	mut clean_id := trimmed_source_type_id(name_id)
	for _ in 0 .. 16 {
		shape := flat.source_type_shape(clean_id)
		if shape.has(.optional) || shape.has(.shared_type) || shape.has(.atomic_type)
			|| shape.has(.pointer) {
			clean_id = trimmed_source_type_id(flat.source_type_syntax(clean_id).raw_base())
		} else {
			break
		}
	}
	return clean_id
}

fn (tc &TypeChecker) comptime_static_for_base_type(raw_id u32) u32 {
	return tc.comptime_static_for_value_source_type(raw_id) or { raw_id }
}

fn (tc &TypeChecker) comptime_static_for_value_source_type(raw_id u32) ?u32 {
	clean_id := trimmed_source_type_id(raw_id)
	if clean_id == 0 {
		return none
	}
	parts := flat.source_type_syntax(clean_id).dotted_parts()
	if parts.len == 0 {
		return none
	}
	mut typ := tc.comptime_static_for_var_source_type(flat.source_type_name(parts[0])) or { return none }
	for field in parts[1..] {
		typ = tc.comptime_static_for_field_source_type(typ, flat.source_type_name(field)) or { return none }
	}
	return typ
}

fn (tc &TypeChecker) comptime_static_for_var_source_type(name string) ?u32 {
	if tc.cur_scope != unsafe { nil } {
		if typ := tc.cur_scope.lookup_id(flat.source_type_id(name)) {
			return comptime_static_source_type_name(typ)
		}
	}
	if tc.file_scope != unsafe { nil } {
		if typ := tc.file_scope.lookup_id(flat.source_type_id(name)) {
			return comptime_static_source_type_name(typ)
		}
		qname := tc.qualify_name(name)
		if qname != name {
			if typ := tc.file_scope.lookup_id(flat.source_type_id(qname)) {
				return comptime_static_source_type_name(typ)
			}
		}
	}
	return none
}

fn (tc &TypeChecker) comptime_static_enum_decl_value_cases(enum_name u32) []ComptimeStaticValueCase {
	mut resolving := map[string]bool{}
	return tc.comptime_static_enum_decl_value_cases_resolving(enum_name, '', mut resolving)
}

fn (tc &TypeChecker) comptime_static_enum_decl_value_cases_resolving(enum_name u32, stop_at string, mut resolving map[string]bool) []ComptimeStaticValueCase {
	mut cur_mod := ''
	if tc.top_level_idx.len > 0 {
		indexes := tc.top_level_check_decl_indexes()
		if !isnil(indexes) && indexes.enum_decls_complete {
			decl := indexes.enum_decls[enum_name] or { return []ComptimeStaticValueCase{} }
			// The indexed declaration has the spelling `enum_name`, so it matches.
			return tc.comptime_static_enum_decl_value_cases_for_node(enum_name, decl.module_name,
				tc.a.nodes[decl.idx], stop_at, mut resolving) or { []ComptimeStaticValueCase{} }
		}
		for idx in tc.top_level_idx {
			kind := tc.a.nodes[idx].kind
			if kind == .file {
				cur_mod = ''
				continue
			}
			if kind == .module_decl {
				cur_mod = tc.a.nodes[idx].value
				continue
			}
			if kind != .enum_decl {
				continue
			}
			if cases := tc.comptime_static_enum_decl_value_cases_for_node(enum_name, cur_mod, tc.a.nodes[idx], stop_at, mut resolving) {
				return cases
			}
		}
		return []ComptimeStaticValueCase{}
	}
	for idx in 0 .. tc.a.nodes.len {
		kind := tc.a.nodes[idx].kind
		if kind == .file {
			cur_mod = ''
			continue
		}
		if kind == .module_decl {
			cur_mod = tc.a.nodes[idx].value
			continue
		}
		if kind != .enum_decl {
			continue
		}
		if cases := tc.comptime_static_enum_decl_value_cases_for_node(enum_name, cur_mod, tc.a.nodes[idx], stop_at, mut resolving) {
			return cases
		}
	}
	return []ComptimeStaticValueCase{}
}

// comptime_enum_decl_field_value returns a field's value when its initializer is known in V.
pub fn (tc &TypeChecker) comptime_enum_decl_field_value(enum_name u32, field_name string) ?i64 {
	mut resolving := map[string]bool{}
	for item in tc.comptime_static_enum_decl_value_cases_resolving(enum_name, field_name, mut resolving) {
		if item.name == field_name && item.has_value && !item.value_from_c {
			return item.value
		}
	}
	return none
}

// comptime_enum_decl_field_values returns enum field values known in V, excluding C expressions.
pub fn (tc &TypeChecker) comptime_enum_decl_field_values(enum_name u32) map[string]i64 {
	mut values := map[string]i64{}
	for item in tc.comptime_static_enum_decl_value_cases(enum_name) {
		if item.has_value && !item.value_from_c {
			values[item.name] = item.value
		}
	}
	return values
}

fn (tc &TypeChecker) comptime_static_enum_decl_value_cases_for_node(enum_name u32, cur_mod string, node flat.Node, stop_at string, mut resolving map[string]bool) ?[]ComptimeStaticValueCase {
	qualified := if cur_mod != '' && cur_mod != 'main' && cur_mod != 'builtin' {
		'${cur_mod}.${node.value}'
	} else {
		node.value
	}
	// A spelling that was never interned cannot name the requested enum.
	qualified_id := flat.source_type_existing_id(qualified) or { return none }
	if enum_name != qualified_id {
		return none
	}
	// Initializers resolve aliases and imports in the enum's declaration context,
	// even when another module requests this enum's statically known values.
	file := if source := tc.a.source_files[node.pos.id] { source.name } else { tc.cur_file }
	view := if tc.cur_file == file && tc.cur_module == cur_mod {
		tc
	} else {
		tc.fork_type_parse_view(file, cur_mod)
	}
	is_flag := node.typ == comptime_source_type_flag
	mut field_order := []string{}
	mut field_exprs := map[string]flat.NodeId{}
	for i in 0 .. node.children_count {
		f := tc.a.child_node(&node, i)
		if f.kind != .enum_field {
			continue
		}
		field_order << f.value
		if f.children_count > 0 {
			field_exprs[f.value] = tc.a.child(f, 0)
		}
	}
	mut out := []ComptimeStaticValueCase{}
	mut field_values := map[string]i64{}
	mut next_val := i64(0)
	mut next_from_c := false
	for field_name in field_order {
		mut val := next_val
		mut from_c := next_from_c
		if expr_id := field_exprs[field_name] {
			key := '${qualified}.${field_name}'
			if resolving[key] {
				from_c = true
			} else {
				resolving[key] = true
				if ev := view.comptime_static_enum_field_value(expr_id, cur_mod, enum_name, mut field_values, field_exprs, mut resolving) {
					val = ev
					from_c = false
				} else {
					from_c = true
				}
				resolving.delete(key)
			}
		}
		if !from_c {
			field_values[field_name] = val
		}
		out << ComptimeStaticValueCase{
			name:         field_name
			value:        if is_flag { i64(u64(1) << val) } else { val }
			has_value:    true
			value_from_c: from_c
		}
		if field_name == stop_at {
			break
		}
		next_val = val + 1
		next_from_c = from_c
	}
	return out
}

// comptime_enum_decl_first_value returns the value of an enum's first member, which is
// its default value, or 0 for an enum that has no members. It is none when V does not
// know that value, because it comes from C (`a = C.FOO`).
pub fn (tc &TypeChecker) comptime_enum_decl_first_value(enum_name u32) ?i64 {
	cases := tc.comptime_static_enum_decl_value_cases(enum_name)
	if cases.len == 0 {
		return 0
	}
	if cases[0].value_from_c {
		return none
	}
	return cases[0].value
}

fn (tc &TypeChecker) comptime_static_enum_field_value(id flat.NodeId, enum_module string, enum_name u32, mut field_values map[string]i64, field_exprs map[string]flat.NodeId, mut resolving map[string]bool) ?i64 {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return none
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.int_literal {
			if v := comptime_enum_integer_literal(node.value) {
				return v
			}
		}
		.ident {
			if value := tc.const_int_value_in_module(node.value, enum_module, []string{}) {
				return value
			}
			if ev := tc.comptime_static_enum_field_ref_value(node.value, enum_module, enum_name, mut field_values, field_exprs, mut resolving) {
				return ev
			}
			return none
		}
		.enum_val {
			if ev := tc.comptime_static_enum_field_ref_value(node.value, enum_module, enum_name, mut field_values, field_exprs, mut resolving) {
				return ev
			}
			return none
		}
		.paren {
			if node.children_count > 0 {
				return tc.comptime_static_enum_field_value(tc.a.child(&node, 0), enum_module, enum_name, mut field_values, field_exprs, mut resolving)
			}
		}
		.cast_expr {
			if node.children_count == 0 {
				return none
			}
			cast_type := unalias_type(tc.parse_type(node.source_value_id()))
			if !cast_type.is_integer() {
				return none
			}
			value := tc.comptime_static_enum_field_value(tc.a.child(&node, 0), enum_module, enum_name, mut field_values, field_exprs, mut resolving) or { return none }
			return comptime_enum_integer_cast(value, cast_type.source_type_id())
		}
		.call {
			return tc.comptime_static_enum_call_value(id, enum_module, enum_name, mut field_values, field_exprs, mut resolving)
		}
		.prefix {
			if node.children_count == 0 {
				return none
			}
			value := tc.comptime_static_enum_field_value(tc.a.child(&node, 0), enum_module, enum_name, mut field_values, field_exprs, mut resolving) or { return none }
			return match node.op {
				.minus { -value }
				.plus { value }
				.bit_not { ~value }
				else { none }
			}
		}
		.infix {
			if node.children_count < 2 {
				return none
			}
			mut left := tc.comptime_static_enum_field_value(tc.a.child(&node, 0), enum_module, enum_name, mut field_values, field_exprs, mut resolving) or { return none }
			mut right := tc.comptime_static_enum_field_value(tc.a.child(&node, 1), enum_module, enum_name, mut field_values, field_exprs, mut resolving) or { return none }
			if node.op in [.div, .mod] {
				typ := unalias_type(tc.comptime_enum_local_expr_type(id, map[string]Type{})).source_type_id()
				left = comptime_enum_integer_cast(left, typ)
				right = comptime_enum_integer_cast(right, typ)
			}
			if (node.op == .div || node.op == .mod) && right == 0 {
				return none
			}
			if (node.op == .left_shift || node.op == .right_shift
				|| node.op == .right_shift_unsigned) && (right < 0 || right >= 64) {
				return none
			}
			return match node.op {
				.plus { left + right }
				.minus { left - right }
				.mul { left * right }
				.div {
					comptime_enum_integer_division(left, right, unalias_type(tc.comptime_enum_local_expr_type(id, map[string]Type{})).source_type_id(), false)
				}
				.mod {
					comptime_enum_integer_division(left, right, unalias_type(tc.comptime_enum_local_expr_type(id, map[string]Type{})).source_type_id(), true)
				}
				.left_shift { i64(u64(left) << right) }
				.right_shift {
					typ := unalias_type(tc.comptime_enum_local_expr_type(tc.a.child(node, 0), map[string]Type{})).source_type_id()
					if typ in [flat.source_type_u64, flat.source_type_uint] {
						i64(u64(left) >> right)
					} else {
						left >> right
					}
				}
				.right_shift_unsigned {
					comptime_enum_unsigned_right_shift(left, right, unalias_type(tc.comptime_enum_local_expr_type(tc.a.child(&node, 0), map[string]Type{})).source_type_id())
				}
				.amp { left & right }
				.pipe { left | right }
				.xor { left ^ right }
				.power { i64(const_int_power(int(left), int(right))) }
				else { none }
			}
		}
		.selector {
			if field := tc.comptime_static_enum_selector_ref_field(id, enum_module, enum_name) {
				return tc.comptime_static_enum_field_ref_value(field, enum_module, enum_name, mut field_values, field_exprs, mut resolving)
			}
			prefix := tc.comptime_static_enum_selector_base_text(tc.a.child(&node, 0))
			file := if source := tc.a.source_files[node.pos.id] { source.name } else { tc.cur_file }
			qualified := if !prefix.contains('.') {
				local_name := if enum_module !in ['', 'main', 'builtin'] {
					'${enum_module}.${prefix}'
				} else {
					prefix
				}
				local_name_id := flat.source_type_id(local_name)
				if tc.type_symbol_known(local_name_id) {
					local_name_id
				} else if prefix_id := flat.source_type_existing_id(prefix) {
					tc.resolve_selective_import_type_symbol_in_file_id(prefix_id, file) or { local_name_id }
				} else {
					local_name_id
				}
			} else {
				tc.resolve_imported_type_text_in_file(flat.source_type_id(prefix), file)
			}
			enum_type := unalias_type(tc.parse_type(qualified))
			if enum_type is Enum {
				field_name := tc.enum_field_name(enum_type.source_type_id(), node.value) or { node.value }
				for item in tc.comptime_static_enum_decl_value_cases_resolving(enum_type.source_type_id(), field_name, mut resolving) {
					if item.name == field_name && !item.value_from_c {
						return item.value
					}
				}
			}
			return none
		}
		else {}
	}

	return none
}

// comptime_enum_call_value folds an enum helper using its checked declaration context.
// Arguments retain the enum initializer's source context.
pub fn (tc &TypeChecker) comptime_enum_call_value(id flat.NodeId, enum_module string, enum_name u32, mut field_values map[string]i64, field_exprs map[string]flat.NodeId, mut resolving map[string]bool) ?i64 {
	file := if source := tc.a.source_files[tc.a.node(id).pos.id] {
		source.name
	} else {
		tc.cur_file
	}
	view := if tc.cur_file == file && tc.cur_module == enum_module {
		tc
	} else {
		tc.fork_type_parse_view(file, enum_module)
	}
	return view.comptime_static_enum_call_value(id, enum_module, enum_name, mut field_values, field_exprs, mut resolving)
}

fn (tc &TypeChecker) comptime_static_enum_call_value(id flat.NodeId, enum_module string, enum_name u32, mut field_values map[string]i64, field_exprs map[string]flat.NodeId, mut resolving map[string]bool) ?i64 {
	call := tc.a.node(id)
	if call.children_count == 0 {
		return none
	}
	decl := tc.comptime_static_enum_helper_decl(id, enum_module) or { return none }
	fn_id := flat.NodeId(decl.idx)
	if !tc.declaration_has_attribute(fn_id, 'comptime') {
		return none
	}
	fn_node := tc.a.node(fn_id)
	file := if source := tc.a.source_files[fn_node.pos.id] { source.name } else { tc.cur_file }
	helper := if tc.cur_file == file && tc.cur_module == decl.mod {
		tc
	} else {
		tc.fork_type_parse_view(file, decl.mod)
	}
	// This is a straight-line integer evaluator, not an interpreter. Validate the
	// complete body before folding so no skipped statement can change its result.
	mut has_return := false
	for i in 0 .. fn_node.children_count {
		stmt := tc.a.child_node(fn_node, i)
		if has_return {
			return none
		}
		match stmt.kind {
			.param {}
			.decl_assign, .assign {
				if stmt.children_count != 2 || (stmt.kind == .assign && stmt.op != .assign) {
					return none
				}
				lhs := tc.a.child_node(stmt, 0)
				if lhs.kind != .ident || lhs.value.len == 0 || lhs.value == '_' {
					return none
				}
			}
			.return_stmt {
				if stmt.children_count != 1 {
					return none
				}
				has_return = true
			}
			else { return none }
		}
	}
	if !has_return {
		return none
	}
	mut locals := map[string]i64{}
	mut local_types := map[string]Type{}
	mut arg_idx := 1
	for i in 0 .. fn_node.children_count {
		param := tc.a.child_node(fn_node, i)
		if param.kind != .param {
			continue
		}
		if arg_idx >= call.children_count {
			return none
		}
		arg_id := tc.a.child(call, arg_idx)
		arg := tc.comptime_static_enum_field_value(arg_id, enum_module, enum_name, mut field_values, field_exprs, mut resolving) or { return none }
		param_type := helper.parse_type(param.typ)
		local_types[param.value] = param_type
		locals[param.value] = comptime_enum_integer_cast(arg, unalias_type(param_type).source_type_id())
		arg_idx++
	}
	if arg_idx != call.children_count {
		return none
	}
	for i in 0 .. fn_node.children_count {
		stmt := tc.a.child_node(fn_node, i)
		if stmt.kind in [.decl_assign, .assign] {
			if !helper.comptime_static_enum_update_locals(stmt, mut locals, mut local_types, decl.mod) {
				return none
			}
			continue
		}
		if stmt.kind == .return_stmt && stmt.children_count > 0 {
			value := helper.comptime_static_enum_local_expr_value(tc.a.child(stmt, 0), locals, local_types, decl.mod) or { return none }
			return comptime_enum_integer_cast(value, unalias_type(helper.parse_type(fn_node.typ)).source_type_id())
		}
	}
	return none
}

// comptime_enum_integer_literal keeps all 64 bits of an integer literal used by enum evaluation.
pub fn comptime_enum_integer_literal(value string) ?i64 {
	mut clean := value.to_lower().replace('_', '')
	for suffix in ['u8', 'u16', 'u32', 'u64', 'i8', 'i16', 'i32', 'i64'] {
		if clean.ends_with(suffix) {
			clean = clean[..clean.len - suffix.len]
			break
		}
	}
	base := if clean.starts_with('0x') || clean.starts_with('0o') || clean.starts_with('0b') {
		0
	} else {
		10
	}
	parsed := strconv.common_parse_uint(clean, base, 64, true, true) or { return none }
	return i64(parsed)
}

// comptime_enum_integer_division uses unsigned arithmetic for unsigned 64-bit operands.
// typ_id is a process-wide source-spelling ID.
pub fn comptime_enum_integer_division(left i64, right i64, typ_id u32, remainder bool) i64 {
	if typ_id in [flat.source_type_u64, flat.source_type_uint] {
		return if remainder { i64(u64(left) % u64(right)) } else { i64(u64(left) / u64(right)) }
	}
	return if remainder { left % right } else { left / right }
}

// comptime_enum_integer_cast applies the conversion used at integer parameter/return boundaries.
// typ_id is a process-wide source-spelling ID.
pub fn comptime_enum_integer_cast(value i64, typ_id u32) i64 {
	if typ_id in [flat.source_type_u8, comptime_source_type_byte] { return i64(u8(value)) }
	if typ_id == flat.source_type_i8 { return i64(i8(value)) }
	if typ_id == flat.source_type_u16 { return i64(u16(value)) }
	if typ_id == flat.source_type_i16 { return i64(i16(value)) }
	if typ_id == flat.source_type_u32 { return i64(u32(value)) }
	if typ_id == flat.source_type_i32 { return i64(i32(value)) }
	if typ_id == flat.source_type_int && platform_int_bits() == 32 { return i64(i32(value)) }
	return value
}

// comptime_enum_unsigned_right_shift shifts the bit pattern at the operand's storage width.
// typ_id is a process-wide source-spelling ID.
pub fn comptime_enum_unsigned_right_shift(value i64, shift i64, typ_id u32) i64 {
	if typ_id in [flat.source_type_i8, flat.source_type_u8, comptime_source_type_byte] {
		return i64(u64(u8(value)) >> shift)
	}
	if typ_id in [flat.source_type_i16, flat.source_type_u16] {
		return i64(u64(u16(value)) >> shift)
	}
	if typ_id in [flat.source_type_i32, flat.source_type_u32] || (typ_id == flat.source_type_int && platform_int_bits() == 32) {
		return i64(u64(u32(value)) >> shift)
	}
	return i64(u64(value) >> shift)
}

fn (tc &TypeChecker) comptime_static_enum_helper_decl(id flat.NodeId, enum_module string) ?VisibleMutationFnDecl {
	call := tc.a.node(id)
	if call.children_count == 0 {
		return none
	}
	// Before call checking has cached an identity, use the same lexical/import
	// lookup order. Never select an unrelated declaration by its short suffix.
	name := tc.resolved_call_name(id) or {
		mut view := tc.fork_type_parse_view(tc.cur_file, enum_module)
		info := view.resolve_call_info_uncached(id, call) or { return none }
		if info.has_receiver {
			return none
		}
		info.name
	}
	if name.len == 0 {
		return none
	}
	module_name := tc.fn_type_modules[name] or {
		if name.contains('.') { name.all_before_last('.') } else { enum_module }
	}
	decl := tc.visible_mutation_fn_decl(name, module_name) or { return none }
	if checker_qualified_fn_name(decl.mod, tc.a.nodes[decl.idx].value) != name {
		return none
	}
	return decl
}

fn (tc &TypeChecker) comptime_static_enum_update_locals(stmt flat.Node, mut locals map[string]i64, mut local_types map[string]Type, enum_module string) bool {
	if stmt.children_count != 2 || (stmt.kind == .assign && stmt.op != .assign) {
		return false
	}
	lhs := tc.a.child_node(stmt, 0)
	if lhs.kind != .ident || lhs.value.len == 0 || lhs.value == '_' {
		return false
	}
	rhs_id := tc.a.child(stmt, 1)
	value := tc.comptime_static_enum_local_expr_value(rhs_id, locals, local_types, enum_module) or { return false }
	typ := if stmt.kind == .decl_assign {
		tc.comptime_enum_local_expr_type(rhs_id, local_types)
	} else {
		local_types[lhs.value] or { return false }
	}
	locals[lhs.value] = comptime_enum_integer_cast(value, unalias_type(typ).source_type_id())
	local_types[lhs.value] = typ
	return true
}

fn (tc &TypeChecker) comptime_static_enum_local_expr_value(id flat.NodeId, locals map[string]i64, local_types map[string]Type, enum_module string) ?i64 {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	match node.kind {
		.int_literal {
			return comptime_enum_integer_literal(node.value)
		}
		.ident {
			if value := locals[node.value] {
				return value
			}
			return i64(tc.const_int_value_in_module(node.value, enum_module, []string{}) or { return none })
		}
		.paren, .cast_expr {
			if node.children_count == 0 {
				return none
			}
			value := tc.comptime_static_enum_local_expr_value(tc.a.child(node, 0), locals, local_types, enum_module) or { return none }
			return if node.kind == .cast_expr {
				comptime_enum_integer_cast(value, unalias_type(tc.parse_type(node.source_value_id())).source_type_id())
			} else {
				value
			}
		}
		.prefix {
			if node.children_count == 0 {
				return none
			}
			value := tc.comptime_static_enum_local_expr_value(tc.a.child(node, 0), locals, local_types, enum_module) or { return none }
			result := match node.op {
				.plus { value }
				.minus { -value }
				.bit_not { ~value }
				else { return none }
			}
			// C promotes narrow integer operands for unary arithmetic.
			typ := unalias_type(tc.comptime_enum_local_expr_type(id, local_types)).source_type_id()
			return comptime_enum_integer_cast(result, if typ in [
				flat.source_type_i8,
				flat.source_type_u8,
				comptime_source_type_byte,
				flat.source_type_i16,
				flat.source_type_u16,
			] {
				flat.source_type_int
			} else {
				typ
			})
		}
		.infix {
			if node.children_count < 2 {
				return none
			}
			mut left := tc.comptime_static_enum_local_expr_value(tc.a.child(node, 0), locals, local_types, enum_module) or { return none }
			mut right := tc.comptime_static_enum_local_expr_value(tc.a.child(node, 1), locals, local_types, enum_module) or { return none }
			if node.op in [.div, .mod] {
				// The runtime division helpers convert operands to the expression type first.
				typ := unalias_type(tc.comptime_enum_local_expr_type(id, local_types)).source_type_id()
				left = comptime_enum_integer_cast(left, typ)
				right = comptime_enum_integer_cast(right, typ)
			}
			if (node.op in [.div, .mod] && right == 0)
				|| (node.op in [.left_shift, .right_shift, .right_shift_unsigned] && (right < 0
					|| right >= 64)) {
				return none
			}
			result := match node.op {
				.plus { left + right }
				.minus { left - right }
				.mul { left * right }
				.power { i64(const_int_power(int(left), int(right))) }
				.div {
					comptime_enum_integer_division(left, right, unalias_type(tc.comptime_enum_local_expr_type(id, local_types)).source_type_id(), false)
				}
				.mod {
					comptime_enum_integer_division(left, right, unalias_type(tc.comptime_enum_local_expr_type(id, local_types)).source_type_id(), true)
				}
				.amp { left & right }
				.pipe { left | right }
				.xor { left ^ right }
				.left_shift { i64(u64(left) << right) }
				.right_shift {
					typ := unalias_type(tc.comptime_enum_local_expr_type(tc.a.child(node, 0), local_types)).source_type_id()
					if typ in [flat.source_type_u64, flat.source_type_uint] {
						i64(u64(left) >> right)
					} else {
						left >> right
					}
				}
				.right_shift_unsigned {
					comptime_enum_unsigned_right_shift(left, right, unalias_type(tc.comptime_enum_local_expr_type(tc.a.child(node, 0), local_types)).source_type_id())
				}
				else { return none }
			}
			return comptime_enum_integer_cast(result, unalias_type(tc.comptime_enum_local_expr_type(id, local_types)).source_type_id())
		}
		else {
			return none
		}
	}
}

// Helper bodies may not be checked yet when enum reflection first evaluates them.
// Track their local types so arithmetic conversions agree with the checked backend.
fn (tc &TypeChecker) comptime_enum_local_expr_type(id flat.NodeId, local_types map[string]Type) Type {
	node := tc.a.node(id)
	if node.kind == .ident {
		if typ := local_types[node.value] {
			return typ
		}
	}
	if node.kind == .cast_expr {
		return *tc.parse_type(node.source_value_id())
	}
	if node.kind in [.paren, .prefix] && node.children_count > 0 {
		return tc.comptime_enum_local_expr_type(tc.a.child(node, 0), local_types)
	}
	if node.kind == .infix && node.op == .right_shift_unsigned && node.children_count >= 2 {
		// Precheck annotations can still retain the signed operand type for `>>>`.
		return unsigned_shift_result_type(tc.comptime_enum_local_expr_type(tc.a.child(node, 0), local_types))
	}
	if typ := tc.expr_type(id) {
		return typ
	}
	if node.kind == .infix && node.children_count >= 2 {
		left_id := tc.a.child(node, 0)
		right_id := tc.a.child(node, 1)
		left := tc.comptime_enum_local_expr_type(left_id, local_types)
		right := tc.comptime_enum_local_expr_type(right_id, local_types)
		if node.op in [.left_shift, .right_shift] {
			return left
		}
		if promoted := tc.int_literal_promoted_infix_type(left_id, right_id, left, right) {
			return promoted
		}
		if promoted := tc.int_literal_promoted_infix_type(right_id, left_id, right, left) {
			return promoted
		}
		return infix_integer_promotion_type(left, right) or { left }
	}
	return builtin_int_type
}

fn (tc &TypeChecker) comptime_static_enum_field_ref_value(field_ref string, enum_module string, enum_name u32, mut field_values map[string]i64, field_exprs map[string]flat.NodeId, mut resolving map[string]bool) ?i64 {
	qualified_name := if flat.source_type_shape(enum_name).has(.dotted) || enum_module in ['',
		'main', 'builtin'] {
		enum_name
	} else {
		flat.source_type_composition_two(.qualified, flat.source_type_id(enum_module), enum_name)
	}
	field_name := tc.enum_field_name(qualified_name, field_ref) or { field_ref }
	if field_name in field_values {
		return field_values[field_name]
	}
	expr_id := field_exprs[field_name] or { return none }
	key := '${flat.source_type_name(qualified_name)}.${field_name}'
	if resolving[key] {
		return none
	}
	resolving[key] = true
	val := tc.comptime_static_enum_field_value(expr_id, enum_module, enum_name, mut field_values, field_exprs, mut resolving) or {
		resolving.delete(key)
		return none
	}
	resolving.delete(key)
	field_values[field_name] = val
	return val
}

fn (tc &TypeChecker) comptime_static_enum_selector_ref_field(id flat.NodeId, enum_module string, enum_name u32) ?string {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return none
	}
	node := tc.a.nodes[int(id)]
	if node.kind != .selector || node.children_count == 0 {
		return none
	}
	prefix := tc.comptime_static_enum_selector_base_text(tc.a.child(&node, 0))
	if !comptime_static_enum_ref_prefix_matches(flat.source_type_id(prefix), flat.source_type_id(enum_module), enum_name) {
		return none
	}
	return node.value
}

fn (tc &TypeChecker) comptime_static_enum_selector_base_text(id flat.NodeId) string {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return ''
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.ident {
			return node.value_text()
		}
		.selector {
			if node.children_count == 0 {
				return node.value_text()
			}
			base := tc.comptime_static_enum_selector_base_text(tc.a.child(&node, 0))
			if base.len == 0 {
				return node.value_text()
			}
			return '${base}.${node.value_text()}'
		}
		else {
			return ''
		}
	}
}

fn comptime_static_enum_ref_prefix_matches(prefix u32, enum_module u32, enum_name u32) bool {
	if prefix == 0 || enum_name == 0 { return false }
	short := flat.source_type_syntax(enum_name).unqualified()
	return prefix == enum_name || prefix == short || (enum_module != 0
		&& prefix == flat.source_type_composition_two(.qualified, enum_module, short))
}

fn (tc &TypeChecker) comptime_static_for_field_source_type(owner_type_id u32, field_name string) ?u32 {
	struct_name := tc.comptime_static_struct_name(owner_type_id) or { return none }
	typ := tc.struct_field_type(struct_name, field_name) or { return none }
	return comptime_static_source_type_name(typ)
}

fn comptime_static_source_type_name(typ Type) u32 {
	mut cur := typ
	for _ in 0 .. 16 {
		if cur is Pointer {
			cur = cur.base_type
			continue
		}
		if cur is OptionType {
			cur = cur.base_type
			continue
		}
		if cur is ResultType {
			cur = cur.base_type
			continue
		}
		return cur.source_type_id()
	}
	return cur.source_type_id()
}

fn (tc &TypeChecker) comptime_static_struct_name(raw_id u32) ?u32 {
	mut cur := trimmed_source_type_id(raw_id)
	mut seen := map[u32]bool{}
	for cur != 0 && cur !in seen {
		seen[cur] = true
		for candidate in [cur, tc.qualify_type_name(cur)] {
			if candidate in tc.structs { return candidate }
		}
		if resolved_id := tc.resolve_selective_import_type_symbol_id(cur) {
			if resolved_id in tc.structs { return resolved_id }
		}
		next := tc.alias_target_type_text(cur) or { break }
		if next == cur { break }
		cur = trimmed_source_type_id(next)
	}
	return none
}

fn (tc &TypeChecker) comptime_static_field_decl_metas(base_type_id u32) map[string]ComptimeStaticFieldDeclMeta {
	mut out := map[string]ComptimeStaticFieldDeclMeta{}
	decl_id := flat.source_type_syntax(trimmed_source_type_id(base_type_id)).generic_base()
	decl_len := if decl_id == 0 { 0 } else { flat.source_type_syntax(decl_id).byte_len() }
	mut cur_mod := ''
	if tc.top_level_idx.len > 0 {
		for idx in tc.top_level_idx {
			kind := tc.a.nodes[idx].kind
			if kind == .module_decl {
				cur_mod = tc.a.nodes[idx].value
				continue
			}
			if kind != .struct_decl {
				continue
			}
			if metas := tc.comptime_static_field_decl_metas_for_node(decl_id, decl_len, cur_mod,
				tc.a.nodes[idx]) {
				return metas
			}
		}
		return out
	}
	for idx in 0 .. tc.a.nodes.len {
		kind := tc.a.nodes[idx].kind
		if kind == .module_decl {
			cur_mod = tc.a.nodes[idx].value
			continue
		}
		if kind != .struct_decl {
			continue
		}
		if metas := tc.comptime_static_field_decl_metas_for_node(decl_id, decl_len, cur_mod,
			tc.a.nodes[idx]) {
			return metas
		}
	}
	return out
}

// comptime_static_decl_name_matches reports whether `decl_id`, a spelling of
// `decl_len` bytes, spells the declaration `name` of module `cur_mod`, bare or
// module-qualified. The byte length rules out most declarations without hashing;
// a spelling that was never interned differs from every interned one.
fn comptime_static_decl_name_matches(decl_id u32, decl_len int, cur_mod string, name string) bool {
	if name.len == decl_len {
		name_id := flat.source_type_existing_id(name) or { return false }
		return name_id == decl_id
	}
	if cur_mod == '' || cur_mod == 'main' || cur_mod == 'builtin'
		|| cur_mod.len + 1 + name.len != decl_len {
		return false
	}
	qualified_id := flat.source_type_existing_id('${cur_mod}.${name}') or { return false }
	return qualified_id == decl_id
}

fn (tc &TypeChecker) comptime_static_field_decl_metas_for_node(decl_id u32, decl_len int, cur_mod string, node flat.Node) ?map[string]ComptimeStaticFieldDeclMeta {
	if !comptime_static_decl_name_matches(decl_id, decl_len, cur_mod, node.value) {
		return none
	}
	mut out := map[string]ComptimeStaticFieldDeclMeta{}
	for i in 0 .. node.children_count {
		f := tc.a.child_node(&node, i)
		if f.kind != .field_decl {
			continue
		}
		raw_typ := if f.typ != 0 { f.typ } else { f.source_value_id() }
		mut is_mut := false
		mut is_pub := false
		if f.generic_params().len > 0 {
			flags := f.generic_params()[0]
			is_mut = flags.contains('m')
			is_pub = flags.contains('p')
		}
		out[f.value] = ComptimeStaticFieldDeclMeta{
			is_mut:   is_mut
			is_pub:   is_pub
			is_embed: source_field_decl_is_embed(f, raw_typ)
			raw_typ:  raw_typ
		}
	}
	return out
}

fn comptime_static_unwrap_field_type(typ Type) Type {
	mut cur := typ
	for _ in 0 .. 16 {
		if cur is Alias {
			cur = cur.base_type
			continue
		}
		if cur is OptionType {
			cur = cur.base_type
			continue
		}
		if cur is Pointer {
			cur = cur.base_type
			continue
		}
		return cur
	}
	return cur
}

fn comptime_static_field_type_flags(raw_id u32) ComptimeStaticFieldTypeFlags {
	mut core_id := trimmed_source_type_id(raw_id)
	mut flags := ComptimeStaticFieldTypeFlags{}
	if flat.source_type_shape(core_id).has(.option_type) {
		core_id = trimmed_source_type_id(flat.source_type_syntax(core_id).raw_base())
	}
	if flat.source_type_shape(core_id).has(.shared_type) {
		flags.is_shared = true
		flags.indirections++
		core_id = trimmed_source_type_id(flat.source_type_syntax(core_id).raw_base())
	} else if flat.source_type_shape(core_id).has(.atomic_type) {
		flags.is_atomic = true
		core_id = trimmed_source_type_id(flat.source_type_syntax(core_id).raw_base())
	}
	for flat.source_type_shape(core_id).has(.pointer) {
		flags.indirections++
		core_id = trimmed_source_type_id(flat.source_type_syntax(core_id).raw_base())
	}
	return flags
}

fn comptime_static_reflected_field_name(name string, raw_id u32, is_embed bool) string {
	if !is_embed {
		return name
	}
	mut core_id := trimmed_source_type_id(raw_id)
	if flat.source_type_shape(core_id).has(.option_type) {
		core_id = trimmed_source_type_id(flat.source_type_syntax(core_id).raw_base())
	}
	if flat.source_type_shape(core_id).has(.shared_type) || flat.source_type_shape(core_id).has(.atomic_type) {
		core_id = trimmed_source_type_id(flat.source_type_syntax(core_id).raw_base())
	}
	core_id = flat.source_type_syntax(core_id).pointer_raw_base()
	base_id := flat.source_type_syntax(core_id).generic_base()
	if base_id != 0 {
		core_id = base_id
	}
	return flat.source_type_name(flat.source_type_syntax(core_id).unqualified())
}

fn (mut tc TypeChecker) comptime_static_subst_field_cond(cond string, var_name string, field ComptimeStaticFieldCase) string {
	mut c := cond
	c = c.replace('${var_name}.unaliased_typ', field.unaliased_typ_text())
	c = c.replace('${var_name}.is_option', field.is_option.str())
	c = c.replace('${var_name}.is_opt', field.is_option.str())
	if field.has_decl_meta {
		c = c.replace('${var_name}.is_embed', field.is_embed.str())
		c = c.replace('${var_name}.is_mut', field.is_mut.str())
		c = c.replace('${var_name}.is_pub', field.is_pub.str())
	}
	c = c.replace('${var_name}.is_array', field.is_array.str())
	c = c.replace('${var_name}.is_map', field.is_map.str())
	c = c.replace('${var_name}.is_chan', field.is_chan.str())
	c = c.replace('${var_name}.is_struct', field.is_struct.str())
	c = c.replace('${var_name}.is_enum', field.is_enum.str())
	c = c.replace('${var_name}.is_alias', field.is_alias.str())
	c = c.replace('${var_name}.is_shared', field.is_shared.str())
	c = c.replace('${var_name}.is_atomic', field.is_atomic.str())
	c = c.replace('${var_name}.indirections', field.indirections.str())
	c = c.replace('${var_name}.typ', field.typ_text())
	c = c.replace('${var_name}.name', "'${field.name}'")
	c = comptime_static_replace_bare_ident(c, var_name, field.typ_text())
	return c
}

fn comptime_static_replace_bare_ident(cond string, ident string, replacement string) string {
	if ident == '' {
		return cond
	}
	mut out := ''
	mut offset := 0
	for offset < cond.len {
		if cond[offset] == `'` || cond[offset] == `"` {
			end := comptime_cond_skip_string(cond, offset)
			out += cond[offset..end]
			offset = end
			continue
		}
		if offset + ident.len <= cond.len && cond[offset..offset + ident.len] == ident {
			before_ok := offset == 0 || !comptime_cond_name_char(cond[offset - 1])
			after := offset + ident.len
			after_ok := after >= cond.len
				|| (!comptime_cond_name_char(cond[after]) && cond[after] != `.`)
			if before_ok && after_ok {
				out += replacement
				offset = after
				continue
			}
		}
		out += cond[offset..offset + 1]
		offset++
	}
	return out
}

fn (mut tc TypeChecker) comptime_static_eval_field_cond(cond string) ?bool {
	clean := comptime_condition_strip_outer_parens(trimmed_space(cond))
	if clean == 'threads' {
		return tc.threads_condition_value()
	}
	if clean == 'true' {
		return true
	}
	if clean == 'false' {
		return false
	}
	or_idx := comptime_condition_top_level_index(clean, '||')
	if or_idx >= 0 {
		left := tc.comptime_static_eval_field_cond(clean[..or_idx]) or { return none }
		if left {
			return true
		}
		return tc.comptime_static_eval_field_cond(clean[or_idx + 2..])
	}
	and_idx := comptime_condition_top_level_index(clean, '&&')
	if and_idx >= 0 {
		left := tc.comptime_static_eval_field_cond(clean[..and_idx]) or { return none }
		if !left {
			return false
		}
		return tc.comptime_static_eval_field_cond(clean[and_idx + 2..])
	}
	for op in [' !is ', ' is '] {
		op_idx := comptime_condition_top_level_index(clean, op)
		if op_idx >= 0 {
			left := trimmed_space(clean[..op_idx])
			right := trimmed_space(clean[op_idx + op.len..])
			// The condition text is source input; both sides enter as spellings.
			left_id := flat.source_type_id(left)
			right_id := flat.source_type_id(right)
			matches := if left.starts_with('$') && !right.starts_with('$') {
				tc.comptime_type_matches(right_id, left_id) or { return none }
			} else {
				tc.comptime_type_matches(left_id, right_id) or { return none }
			}
			return if op == ' is ' { matches } else { !matches }
		}
	}
	for op in [' != ', ' == '] {
		op_idx := comptime_condition_top_level_index(clean, op)
		if op_idx >= 0 {
			left := comptime_static_unquote(trimmed_space(clean[..op_idx]))
			right := comptime_static_unquote(trimmed_space(clean[op_idx + op.len..]))
			eq := left == right
			return if op == ' == ' { eq } else { !eq }
		}
	}
	for op in [' !in', ' in'] {
		op_idx := comptime_condition_top_level_index(clean, op)
		if op_idx >= 0 {
			after := op_idx + op.len
			if after < clean.len && clean[after] != ` ` && clean[after] != `[`
				&& clean[after] != `(` {
				continue
			}
			needle := comptime_static_unquote(trimmed_space(clean[..op_idx]))
			found := comptime_static_list_contains(trimmed_space(clean[after..]), needle)
			return if op == ' in' { found } else { !found }
		}
	}
	for op in [' <= ', ' >= ', ' < ', ' > '] {
		op_idx := comptime_condition_top_level_index(clean, op)
		if op_idx >= 0 {
			left := trimmed_space(clean[..op_idx])
			right := trimmed_space(clean[op_idx + op.len..])
			if !comptime_static_is_int(left) || !comptime_static_is_int(right) {
				return none
			}
			l := left.int()
			r := right.int()
			return match op {
				' <= ' { l <= r }
				' >= ' { l >= r }
				' < ' { l < r }
				else { l > r }
			}
		}
	}
	if clean.starts_with('!') {
		value := tc.comptime_static_eval_field_cond(clean[1..]) or { return none }
		return !value
	}
	return none
}

fn comptime_static_list_contains(list_text string, needle string) bool {
	clean := trimmed_space(list_text)
	if !clean.starts_with('[') || !clean.ends_with(']') {
		return false
	}
	mut rest := clean[1..clean.len - 1]
	for {
		// Split on top-level commas only; a literal can contain one (`'a,b'`).
		comma := comptime_condition_top_level_index(rest, ',')
		part := if comma >= 0 { rest[..comma] } else { rest }
		if comptime_static_unquote(trimmed_space(part)) == needle {
			return true
		}
		if comma < 0 {
			return false
		}
		rest = rest[comma + 1..]
	}
	return false
}

fn comptime_static_is_int(s string) bool {
	if s == '' {
		return false
	}
	start := if s[0] == `-` || s[0] == `+` { 1 } else { 0 }
	if start >= s.len {
		return false
	}
	for i in start .. s.len {
		if !s[i].is_digit() {
			return false
		}
	}
	return true
}

fn comptime_static_unquote(s string) string {
	if s.len >= 2 && (s[0] == `'` || s[0] == `"`) && s[s.len - 1] == s[0] {
		return comptime_static_unescape(s[1..s.len - 1])
	}
	return s
}

fn comptime_static_string_literal(value string) string {
	mut out := strings.new_builder(value.len + 2)
	out.write_u8(`'`)
	for i := 0; i < value.len; i++ {
		if value[i] == `\\` || value[i] == `'` {
			out.write_u8(`\\`)
		}
		out.write_u8(value[i])
	}
	out.write_u8(`'`)
	return out.str()
}

fn comptime_static_unescape(value string) string {
	if !value.contains('\\') {
		return value
	}
	mut out := strings.new_builder(value.len)
	mut i := 0
	for i < value.len {
		if value[i] != `\\` || i + 1 >= value.len {
			out.write_u8(value[i])
			i++
			continue
		}
		next := value[i + 1]
		if next == `\n` {
			i += 2
			for i < value.len && value[i] in [` `, `\t`, `\r`] {
				i++
			}
			continue
		}
		if next == `\r` && i + 2 < value.len && value[i + 2] == `\n` {
			i += 3
			for i < value.len && value[i] in [` `, `\t`] {
				i++
			}
			continue
		}
		if next == `x` && i + 3 < value.len {
			if code := comptime_static_fixed_hex(value, i + 2, 2) {
				out.write_u8(u8(code))
				i += 4
				continue
			}
		}
		if next == `u` && i + 5 < value.len {
			if code := comptime_static_fixed_hex(value, i + 2, 4) {
				out.write_rune(rune(code))
				i += 6
				continue
			}
		}
		if next == `U` && i + 9 < value.len {
			if code := comptime_static_fixed_hex(value, i + 2, 8) {
				out.write_rune(rune(code))
				i += 10
				continue
			}
		}
		decoded := match next {
			`n` { int(`\n`) }
			`t` { int(`\t`) }
			`r` { int(`\r`) }
			`\\` { int(`\\`) }
			`'` { int(`'`) }
			`"` { int(`"`) }
			`$` { int(`$`) }
			`0` { 0 }
			`a` { 7 }
			`b` { 8 }
			`f` { 12 }
			`v` { 11 }
			else { -1 }
		}

		if decoded >= 0 {
			out.write_u8(u8(decoded))
		} else {
			out.write_u8(`\\`)
			out.write_u8(next)
		}
		i += 2
	}
	return out.str()
}

fn comptime_static_fixed_hex(value string, start int, count int) ?u32 {
	mut code := u32(0)
	for i in 0 .. count {
		if start + i >= value.len {
			return none
		}
		digit := comptime_static_hex_digit(value[start + i]) or { return none }
		code = (code << 4) | digit
	}
	return code
}

fn comptime_static_hex_digit(c u8) ?u32 {
	if c >= `0` && c <= `9` {
		return u32(c - `0`)
	}
	if c >= `a` && c <= `f` {
		return u32(c - `a` + 10)
	}
	if c >= `A` && c <= `F` {
		return u32(c - `A` + 10)
	}
	return none
}

fn (tc &TypeChecker) const_decl_is_in_top_level_comptime(id flat.NodeId) bool {
	mut current := id
	mut saw_comptime := false
	for _ in 0 .. 32 {
		parent_id := tc.direct_parent_id(current)
		if !tc.valid_node_id(parent_id) {
			break
		}
		parent := tc.a.node(parent_id)
		if parent.kind in [.fn_decl, .fn_literal, .lambda_expr] {
			return false
		}
		if parent.kind == .comptime_if {
			saw_comptime = true
		}
		current = parent_id
	}
	if saw_comptime {
		return true
	}
	// Selected top-level comptime branches are also indexed as independent
	// top-level nodes, so their parent link may be absent. Source containment
	// still distinguishes them from a const nested in a function.
	node := tc.a.node(id)
	for candidate in tc.a.nodes {
		if candidate.kind !in [.fn_decl, .fn_literal, .lambda_expr]
			|| candidate.pos.id != node.pos.id {
			continue
		}
		if candidate.pos.offset <= node.pos.offset && candidate.pos.end >= node.pos.end {
			return false
		}
	}
	return true
}

// check_node validates check node state for types.
@[direct_array_access; inline]
fn (mut tc TypeChecker) check_node(id flat.NodeId) {
	idx := int(id)
	if idx < 0 {
		return
	}
	if !isnil(tc.storage_query_probe) {
		tc.storage_query_probe.recheck_requested = true
		return
	}
	// Leaf nodes cannot recurse. Keep them out of the large statement checker
	// and its re-entry bookkeeping; their diagnostics still run on every visit.
	node := tc.a.node(id)
	if node.kind == .string_literal {
		tc.check_string_literal_node(id, *node)
		return
	}
	kind_id := int(node.kind)
	if kind_id == 1 {
		tc.check_untyped_integer_literal_overflow(id)
		return
	}
	if kind_id == 2 || kind_id == 3 || kind_id == 4 || kind_id == 5 || kind_id == 28
		|| kind_id == 29 {
		return
	}
	tc.check_nonliteral_node(id)
}

fn (mut tc TypeChecker) check_string_literal_node(id flat.NodeId, node flat.Node) {
	literal_pos := tc.string_literal_diagnostic_pos(node)
	if !tc.string_literal_source_is_valid_utf8(literal_pos) {
		tc.record_notice_at(.unknown_ident, 'invalid utf8 byte sequence in string literal', id, literal_pos)
	}
}

fn (mut tc TypeChecker) check_nonliteral_node(id flat.NodeId) {
	idx := int(id)
	if tc.parallel_check_sparse {
		if tc.in_check_range(idx) && idx < tc.checking_nodes.len {
			if tc.checking_nodes[idx] {
				return
			}
			tc.checking_nodes[idx] = true
			defer {
				tc.checking_nodes[idx] = false
			}
		} else {
			if tc.sparse_checking_nodes[idx] {
				return
			}
			tc.sparse_checking_nodes[idx] = true
			defer {
				tc.sparse_checking_nodes.delete(idx)
			}
		}
	} else {
		if idx >= tc.checking_nodes.len {
			tc.extend_node_caches(tc.a.nodes.len)
		}
		if idx < tc.checking_nodes.len {
			if tc.checking_nodes[idx] {
				return
			}
			tc.checking_nodes[idx] = true
			defer {
				tc.checking_nodes[idx] = false
			}
		}
	}
	node := tc.a.nodes[idx]
	if node.kind == .paren && node.value in ['__v3_comptime', '__v3_comptime_value'] {
		// Check every source expression normally, including its call arguments and
		// generic instances, but do not make compile-time calls runtime dependencies.
		if node.value == '__v3_comptime_value' && node.children_count == 2 {
			tc.check_node(tc.a.child(&node, 0))
		}
		if node.children_count > 0 {
			fn_id := tc.fn_context.node_id
			method_count := tc.method_values_by_fn[fn_id].len
			tc.meta_evaluation_depth++
			tc.check_node(tc.a.child(&node, node.children_count - 1))
			tc.meta_evaluation_depth--
			if method_count == 0 {
				tc.method_values_by_fn.delete(fn_id)
			} else {
				tc.method_values_by_fn[fn_id] = tc.method_values_by_fn[fn_id][..method_count]
			}
		}
		return
	}
	kind_id := node_kind_id(node)
	// A function literal's return type names its own parameters; it is checked
	// after they are bound, in check_fn_literal.
	if node.kind != .fn_literal {
		tc.check_node_inferred_type_witnesses(&node)
	}
	if node.kind in [.break_stmt, .continue_stmt] {
		tc.check_loop_control_statement(id, node)
		return
	}
	mut shared_map_autolock_key := ''
	if tc.shared_map_autolock_possible() {
		if tc.lock_depth == 0 {
			if autolock := tc.shared_map_autolock(id, node) {
				tc.enter_shared_map_autolock(autolock)
				shared_map_autolock_key = autolock.key
			}
		} else if tc.autolocked_map.len > 0 {
			tc.check_nested_shared_map_autolock(id, node)
		}
	}
	defer {
		if shared_map_autolock_key.len > 0 {
			tc.leave_shared_map_autolock(shared_map_autolock_key)
		}
	}
	if node.kind == .const_decl {
		if tc.const_decl_is_in_top_level_comptime(id) {
			for i in 0 .. node.children_count {
				tc.check_node(tc.a.child(&node, i))
			}
			return
		}
		tc.record_error_at(.duplicate_decl, 'const can only be defined at the top level (outside of functions)', id, token.new_span(node.pos.id, node.pos.offset, node.pos.offset + 5))
		for i in 0 .. node.children_count {
			field := tc.a.child_node(&node, i)
			if field.kind != .const_field || field.value.len == 0 || field.value == '_' {
				continue
			}
			typ := if field.children_count > 0 {
				expr_id := tc.a.child(field, 0)
				tc.check_node(expr_id)
				tc.resolve_type(expr_id)
			} else {
				*tc.parse_type(field.typ)
			}
			tc.cur_scope.insert_id(field.name_id(), field.value, typ)
		}
		return
	}
	if kind_id == 45 {
		tc.check_block(id, node)
		return
	}
	if node.kind == .comptime_if {
		tc.check_comptime_if(id, node)
		return
	}
	if node.kind == .comptime_for {
		// The body references the loop variable (`field.name`, `field.typ_text()`, ...) which only
		// exists once the transformer unrolls the loop against a concrete type, so it cannot
		// be type-checked here. Validate the known compile-time member surface, then skip it;
		// the unrolled statements are concrete.
		tc.check_comptime_for_global_shadowing(id, node)
		tc.check_comptime_for_members(id, node)
		return
	}
	if node.kind == .asm_stmt {
		tc.check_asm_stmt(id, node)
		return
	}
	if node.kind == .sql_expr {
		tc.check_sql_expr(id, node)
		return
	}
	if node.kind == .lock_expr {
		tc.check_lock_expr(id, node)
		return
	}
	if kind_id == 46 {
		tc.check_for_stmt(id, node)
		return
	}
	if kind_id == 47 {
		tc.check_for_in_stmt(node)
		return
	}
	if kind_id == 41 {
		tc.check_decl_assign(id, node)
		return
	}
	if kind_id == 40 || kind_id == 42 || kind_id == 43 {
		tc.check_assign(id, node)
		return
	}
	if kind_id == 44 {
		tc.check_return(id, node)
		return
	}
	if kind_id == 12 {
		tc.check_call(id, node)
		if tc.errors.len > 0 {
			tc.mark_unresolved_receiver_call(id, node)
		}
		return
	}
	if kind_id == 21 {
		tc.check_fn_literal(id, node)
		return
	}
	if kind_id == 32 {
		tc.check_lambda_expr(id, node)
		return
	}
	if kind_id == 15 {
		tc.check_if_expr(id, node)
		return
	}
	if kind_id == 22 {
		tc.check_or_expr(id, node)
		return
	}
	if kind_id == 50 {
		tc.check_match_stmt(id, node)
		return
	}
	if kind_id == 37 {
		tc.check_is_expr(id, node)
		return
	}
	if kind_id == 10 {
		tc.check_postfix(id, node)
		return
	}
	if kind_id == 16 || kind_id == 26 {
		tc.check_struct_init(id, node)
		return
	}
	if kind_id == 13 {
		tc.check_selector(id, node)
		$if ownership ? {
			tc.ownership_check_expr(id)
		}
		return
	}
	if kind_id == 14 {
		tc.check_index(id, node)
		$if ownership ? {
			tc.ownership_check_expr(id)
		}
		return
	}
	if kind_id == 7 {
		tc.check_ident(id, node)
		return
	}
	if node.kind == .defer_result {
		tc.check_defer_result(id, node)
		return
	}
	if node.kind == .cast_expr {
		tc.check_cast_expr(id, node)
		return
	}
	if node.kind == .prefix {
		tc.check_prefix_expr(id, node)
		return
	}
	if node.kind == .as_expr {
		tc.check_as_expr(id, node)
		return
	}
	if node.kind == .sizeof_expr {
		if node.children_count > 0 {
			if tc.sizeof_arg_is_type(node) {
				return
			}
			tc.check_node(tc.a.child(&node, 0))
			return
		}
		if flat.source_type_syntax(node.source_value_id()).named_type() && !tc.type_name_known(node.source_value_id())
			&& !tc.sizeof_value_selector_known(node.value_text())
			&& !tc.sizeof_is_comptime_reflection_var(id, node.value_text()) {
			pos := tc.sizeof_type_diagnostic_pos(id, node.value_text())
			if node.value_text().len == 1 {
				// v1 classifies a lone unresolved generic-looking placeholder
				// in sizeof as a cgen error.
				tc.record_error_severity_at(.compile_error, 'unknown type `${node.value_text()}`', id, pos, 'cgen error:')
			} else {
				tc.record_error_at(.unknown_type, tc.unknown_type_message(node.value_text(), id), id, pos)
			}
		}
		return
	}
	if node.kind == .in_expr {
		tc.check_in_expr(id, node)
		return
	}
	if node.kind == .dump_expr {
		tc.check_dump_expr(node)
		return
	}
	if node.kind == .assert_stmt {
		tc.check_assert_stmt(node)
		return
	}
	if node.kind == .array_init {
		tc.check_missing_array_init_interface_type_args(id, node)
		tc.check_array_init(id, node)
		array_type := unalias_type(tc.resolve_type(id))
		if array_type is Array && tc.array_init_may_allocate(node) {
			tc.warn_alloc('array initialization', id, node.pos)
		}
		if array_type is Array || array_type is ArrayFixed {
			// `[]datatypes.Set[S]{len: 1}` stores maps with a struct key.
			mut seen := []u32{}
			if key := tc.unsupported_struct_map_key(array_type, mut seen, 0) {
				tc.record_error_at(.unknown_type, 'map key type `${key.name()}` not supported', id, node.pos)
			}
		}
		$if ownership ? {
			if !tc.ownership_aggregate_consumption_deferred(id) {
				tc.ownership_consume_array_init_expr(node)
			}
		}
		return
	}
	if node.kind == .select_stmt {
		tc.check_select_stmt(node)
		return
	}
	if node.kind == .defer_stmt {
		if node.value.starts_with('invalid:') {
			mode := node.value.all_after(':')
			tc.record_error_at(.unknown_ident, 'unknown `defer` mode: `${mode}`', id, tc.defer_mode_diagnostic_pos(node, mode))
			return
		}
		if node.value == 'function' && tc.fn_context.node_id >= 0 {
			if tc.lock_depth > 0 {
				tc.record_error_at(.assignment_mismatch, '`defer(fn)`s are not allowed in lock statements', id, node.pos)
			} else if tc.cur_scope != unsafe { nil }
				&& voidptr(tc.cur_scope.parent) == voidptr(tc.file_scope)
				&& !tc.current_fn_has_invalid_defer_mode() {
				tc.record_warning_at(.assignment_mismatch, '`defer` is already in function scope; just use `defer {` instead', id, node.pos)
			}
		}
		unsafe_alias_state := tc.fn_context.unsafe_reference_alias_owners.clone()
		pointer_alias_state :=
			snapshot_pointer_binding_value_keys(tc.fn_context.pointer_binding_value_keys)
		$if ownership ? {
			tc.ownership_check_defer_stmt(id, node)
		} $else {
			tc.check_defer_stmt(node)
		}
		tc.fn_context.unsafe_reference_alias_owners = unsafe_alias_state.clone()
		tc.fn_context.pointer_binding_value_keys =
			snapshot_pointer_binding_value_keys(pointer_alias_state)
		return
	}
	if node.kind == .spawn_expr {
		tc.check_spawn_expr(id, node)
		return
	}
	if node.kind == .string_interp {
		mut specialized_invalid_selector := false
		for i in 0 .. node.children_count {
			part_id := tc.a.child(&node, i)
			part := tc.a.node(part_id)
			expr_id := if part.kind == .directive && part.value == 'string_interp_format'
				&& part.children_count > 0 {
				tc.a.child(part, 0)
			} else {
				part_id
			}
			tc.check_node(expr_id)
			if access := tc.unlocked_shared_read_access(expr_id) {
				tc.record_error_at(.call_arg_mismatch, '`${access.name}` is `shared` and must be `rlock`ed or `lock`ed to be used as non-mut interpolation object', expr_id, access.pos)
			}
			expr := tc.a.node(expr_id)
			expr_type := tc.resolve_type(expr_id)
			invalid_selector := expr.kind == .selector && expr.children_count > 0
				&& tc.resolve_type(tc.a.child(expr, 0)) !is Unknown
				&& tc.selector_type(expr_id, *expr) == none
			undefined_self_reference := expr_type is Unknown && expr.kind == .ident
				&& tc.errors.any(it.node == expr_id && it.msg.starts_with('undefined variable:'))
			if (expr_type is Void && !tc.expr_subtree_has_undefined_variable_error(expr_id))
				|| (expr_type is MultiReturn && expr_type.types.len == 0)
				|| invalid_selector
				|| (expr_type is Unknown && expr.kind == .ident && tc.cur_scope.lookup_id(expr.name_id()) == none
					&& !undefined_self_reference) {
				message := if expr.kind == .ident && tc.ident_is_mutable_lvalue(expr.value) {
					'no known default format for type `void`'
				} else {
					'expression does not return a value'
				}
				mut diagnostic_pos := if invalid_selector {
					tc.node_value_diagnostic_pos(expr_id)
				} else {
					tc.string_interpolation_expr_pos(expr_id)
				}
				diagnostic_pos = tc.checker_fixture_template_ident_pos(expr_id, diagnostic_pos)
				tc.record_error_at(.call_arg_mismatch, message, expr_id, diagnostic_pos)
				specialized_invalid_selector = specialized_invalid_selector
					|| (invalid_selector && tc.current_fn_is_specialized_generic())
			} else if unalias_type(expr_type) is Char {
				tc.record_error_at(.call_arg_mismatch, 'expression returning type `char` cannot be used in string interpolation directly, print its address or cast it to an integer instead', expr_id, tc.string_interpolation_expr_pos(expr_id))
			}
			if part.kind == .directive && part.value == 'string_interp_format' {
				tc.check_string_interpolation_format(part_id, part, expr_id)
			}
		}
		if specialized_invalid_selector {
			tc.record_enclosing_print_void(id)
		}
		tc.warn_alloc('string interpolation', id, node.pos)
		return
	}
	if node.kind == .paren && node.value == '__v3_comptime_d' && node.children_count > 0 {
		default_id := tc.a.child(&node, 0)
		default := tc.a.node(default_id)
		if default.kind !in [.bool_literal, .char_literal, .float_literal, .string_literal,
			.int_literal] {
			tc.record_error_at(.assignment_mismatch, '$d() values can only be pure literals', id, node.pos)
		}
		tc.check_node(default_id)
		return
	}
	if node.kind == .paren && node.value !in ['_likely_', '_unlikely_']
		&& tc.paren_expr_has_redundant_parentheses(id) {
		tc.record_notice_at(.unknown_ident, 'redundant parentheses are used', id, node.pos)
	}
	// A method value stored in a container escapes the single-use guarantee of its per-site
	// static receiver, so reject `[obj.method]` / `arr << obj.method` / `{'k': obj.method}`.
	if node.kind == .array_literal {
		if unalias_type(tc.resolve_type(id)) is Array && !tc.array_literal_is_inferred_fixed(id) {
			tc.warn_alloc('array initialization', id, node.pos)
		}
		if expected := tc.expected_context_for_expr(id) {
			context_type := unalias_type(contextual_payload_type(expected) or { expected })
			if elem_type := array_like_elem_type(context_type) {
				for i in 0 .. node.children_count {
					tc.annotate_expected_expr(tc.a.child(&node, i), elem_type)
				}
			}
		}
		for i in 0 .. node.children_count {
			tc.reject_stored_method_value(tc.a.child(&node, i))
			tc.reject_stored_capturing_fn_literal(tc.a.child(&node, i))
		}
		$if ownership ? {
			tc.check_ownership_array_spread_clone(id, node)
		}
	} else if node.kind == .map_init {
		map_type := unalias_type(tc.parse_type(node.source_value_id()))
		if map_type is Map {
			if fn_type := fn_type_from_type(unalias_type(map_type.value_type)) {
				if fn_type.params.any(unalias_type(it.typ) is ResultType) {
					tc.record_error_at(.unknown_type, 'result type arguments are not supported', id, node.pos)
				}
			}
		}
		if generic_name_id := tc.bare_generic_decl_type_name_id(node.source_value_id()) {
			qualified := tc.qualify_type_name(generic_name_id)
			if generic_name_id in tc.struct_generic_params || qualified in tc.struct_generic_params {
				generic_name := flat.source_type_name(generic_name_id)
				tc.record_error_at(.unknown_type, 'generic struct `${generic_name}` must specify type parameter, e.g. ${generic_name}[int]', id, node.pos)
			}
		}
		if type_id_contains_any(node.source_value_id()) {
			tc.record_notice_at(.unknown_type, 'the `any` type is deprecated and will be removed soon - either use an empty interface, or a sum type', id, node.pos)
			tc.record_error(.unknown_type, 'cannot use type `any` here', id)
		}
		tc.check_map_duplicate_keys(node)
		// children alternate key, value, key, value, ...; check the value positions.
		for j := 1; j < node.children_count; j += 2 {
			tc.reject_stored_method_value(tc.a.child(&node, j))
			tc.reject_stored_capturing_fn_literal(tc.a.child(&node, j))
		}
		$if ownership ? {
			tc.check_ownership_map_spread_clone(id, node)
		}
	} else if node.kind == .infix && node.op == .left_shift && node.children_count >= 2 {
		if unwrap_pointer(tc.resolve_type(tc.a.child(&node, 0))) is Array {
			tc.reject_stored_method_value(tc.a.child(&node, 1))
			tc.reject_stored_capturing_fn_literal(tc.a.child(&node, 1))
		}
	}
	if node.kind == .infix && node.op in [.pipe, .amp, .xor] {
		if expected := tc.expected_context_for_expr(id) {
			clean_expected := unalias_type(contextual_payload_type(expected) or { expected })
			if clean_expected is Enum && clean_expected.is_flag {
				_ = tc.resolve_expr(id, expected)
			}
		}
	}
	if node.kind == .infix && node.op in [.logical_and, .logical_or] && node.children_count >= 2 {
		lhs_id := tc.a.child(&node, 0)
		rhs_id := tc.a.child(&node, 1)
		smartcasts := if node.op == .logical_and {
			tc.extract_smartcasts(lhs_id)
		} else {
			tc.extract_else_branch_smartcasts(lhs_id)
		}
		if smartcasts.len > 0 {
			tc.check_node(lhs_id)
			unsafe_alias_skipped_rhs := tc.fn_context.unsafe_reference_alias_owners.clone()
			pointer_alias_skipped_rhs :=
				snapshot_pointer_binding_value_keys(tc.fn_context.pointer_binding_value_keys)
			saved_smartcasts := clone_smartcasts(tc.smartcasts)
			for sc in smartcasts {
				if valid_string_data(sc.name) {
					tc.smartcasts[sc.name] = sc.typ
				}
			}
			tc.check_node(rhs_id)
			tc.merge_unsafe_reference_alias_short_circuit_state(node.op, lhs_id, unsafe_alias_skipped_rhs)
			tc.merge_pointer_binding_short_circuit_state(node.op, lhs_id, pointer_alias_skipped_rhs)
			tc.smartcasts = clone_smartcasts(saved_smartcasts)
			return
		}
	}

	// These read-only placeholders are replaced by snapshots before checking a
	// short-circuit RHS. Other nodes never use them, so need no empty map headers.
	mut unsafe_alias_skipped_rhs := tc.fn_context.unsafe_reference_alias_owners
	mut pointer_alias_skipped_rhs := tc.fn_context.pointer_binding_value_keys
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		mut infix_expected := builtin_void_type
		mut has_infix_expected := false
		if node.kind == .infix && node.op in [.eq, .ne] && node.children_count >= 2 {
			child := tc.a.node(child_id)
			if child.kind == .struct_init
				&& tc.is_contextual_anonymous_struct_literal(child.source_value_id()) {
				other_idx := if i == 0 { 1 } else { 0 }
				other_type := tc.resolve_type(tc.a.child(&node, other_idx))
				if tc.anonymous_struct_literal_compatible(child, other_type) {
					infix_expected = other_type
					has_infix_expected = true
				}
			} else if child.kind in [.if_expr, .match_stmt, .paren] {
				other_idx := if i == 0 { 1 } else { 0 }
				other_type := tc.infix_read_type(tc.a.child(&node, other_idx))
				if unalias_type(other_type) is Enum
					&& tc.a.node(tc.unwrap_paren_expr_id(child_id)).kind in [.if_expr, .match_stmt] {
					infix_expected = other_type
					has_infix_expected = true
				}
			}
		}
		if node.kind == .infix && node.op == .left_shift && i == 1
			&& tc.a.node(tc.unwrap_paren_expr_id(child_id)).kind in [.if_expr, .match_stmt] {
			if lhs_array := array_type_from_receiver(tc.infix_read_type(tc.a.child(&node, 0))) {
				if unalias_type(lhs_array.elem_type) is Enum {
					infix_expected = lhs_array.elem_type
					has_infix_expected = true
				}
			}
		}
		if node.kind == .infix && node.op in [.eq, .ne] && i == 1 {
			lhs_type := unalias_type(tc.resolve_type(tc.a.child(&node, 0)))
			if lhs_type is Array || lhs_type is ArrayFixed {
				tc.annotate_expected_expr(child_id, lhs_type)
			}
		}
		if node.kind == .infix && node.op in [.logical_and, .logical_or] && i == 1 {
			unsafe_alias_skipped_rhs = tc.fn_context.unsafe_reference_alias_owners.clone()
			pointer_alias_skipped_rhs =
				snapshot_pointer_binding_value_keys(tc.fn_context.pointer_binding_value_keys)
		}
		previous_channel_send_or_expr_id := tc.channel_send_or_expr_id
		if node.kind == .infix && node.op == .arrow && i == 1 {
			child := tc.a.node(child_id)
			if child.kind == .or_expr {
				tc.channel_send_or_expr_id = int(child_id)
			}
		}
		$if ownership ? {
			defer_append_rhs := node.kind == .infix && node.op == .left_shift
				&& node.children_count >= 2 && i == 1
				&& unwrap_pointer(tc.resolve_type(tc.a.child(&node, 0))) is Array
			if has_infix_expected {
				tc.ownership_check_node_with_expected_context_and_aggregate_consumption_mode(child_id, infix_expected, defer_append_rhs)
			} else {
				tc.ownership_check_node_with_aggregate_consumption_mode(child_id, defer_append_rhs)
			}
		} $else {
			if has_infix_expected {
				tc.check_node_with_expected_context(child_id, infix_expected)
			} else if node.kind == .array_literal {
				if expected := tc.expected_context_for_expr(id) {
					context_type := unalias_type(contextual_payload_type(expected) or { expected })
					if elem_type := array_like_elem_type(context_type) {
						tc.check_node_with_expected_context(child_id, elem_type)
					} else {
						tc.check_node(child_id)
					}
				} else {
					tc.check_node(child_id)
				}
			} else if node.kind == .infix && node.op == .left_shift && i == 1 {
				lhs_type := unwrap_pointer(tc.resolve_type(tc.a.child(&node, 0)))
				if lhs_type is Array {
					rhs_depth := tc.array_expr_nesting_depth(child_id)
					expected := if rhs_depth >= type_array_nesting_depth(lhs_type)
						|| tc.array_literal_first_elem_fits(child_id, lhs_type.elem_type) {
						Type(lhs_type)
					} else {
						*lhs_type.elem_type
					}
					tc.check_node_with_expected_context(child_id, expected)
				} else {
					tc.check_node(child_id)
				}
			} else {
				tc.check_node(child_id)
			}
		}
		if has_infix_expected && unalias_type(infix_expected) is Enum {
			// Resolve branch tails after their local declarations have been checked.
			conditional_id := tc.unwrap_paren_expr_id(child_id)
			checked_type := tc.infix_read_type(child_id)
			if tc.branches_compatible_with(conditional_id, infix_expected) {
				_ = tc.resolve_expr(child_id, infix_expected)
			} else {
				// A failed probe can still type shorthand tails; preserve the checked result.
				tc.register_synth_type(conditional_id, checked_type)
			}
		}
		if node.kind == .infix && node.op in [.logical_and, .logical_or] && i == 1 {
			tc.merge_unsafe_reference_alias_short_circuit_state(node.op, tc.a.child(&node, 0), unsafe_alias_skipped_rhs)
			tc.merge_pointer_binding_short_circuit_state(node.op, tc.a.child(&node, 0), pointer_alias_skipped_rhs)
		}
		tc.channel_send_or_expr_id = previous_channel_send_or_expr_id
	}
	if node.kind == .array_literal {
		tc.check_array_literal_element_types(id, node)
	}
	if node.kind == .map_init {
		tc.check_map_none_values(node)
		has_unhandled_result := tc.check_map_literal_result_elements(node)
		map_type := unalias_type(tc.resolve_type(id))
		if map_type is Map && unalias_type(map_type.value_type) is ResultType
			&& node.children_count == 0 {
			tc.record_error_at(.unknown_type, 'cannot use Result type as map value type', id, node.pos)
		}
		if map_type is Map {
			// The key, or a value such as `datatypes.Set[S]` that stores a map.
			mut seen := []u32{}
			if key := tc.unsupported_struct_map_key(map_type, mut seen, 0) {
				tc.record_error_at(.unknown_type, 'map key type `${key.name()}` not supported', id, node.pos)
			}
		}
		if !has_unhandled_result {
			tc.check_map_literal_element_types(id, node)
		}
	}
	if node.kind == .infix {
		tc.check_infix(id, node)
		tc.check_const_int_overflow(id, node)
	}
	$if ownership ? {
		if !tc.ownership_aggregate_consumption_deferred(id) {
			if node.kind == .array_literal {
				for i in 0 .. node.children_count {
					elem_id := tc.a.child(&node, i)
					tc.ownership_consume_expr(elem_id, 'array element', elem_id)
				}
			} else if node.kind == .map_init {
				for j := 0; j < node.children_count; j += 2 {
					key_id := tc.a.child(&node, j)
					tc.ownership_consume_expr(key_id, 'map key', key_id)
					if j + 1 < node.children_count {
						val_id := tc.a.child(&node, j + 1)
						tc.ownership_consume_expr(val_id, 'map value', val_id)
					}
				}
			}
		}
		if node.kind == .infix && node.op == .left_shift && node.children_count >= 2 {
			array_id := tc.a.child(&node, 0)
			if unwrap_pointer(tc.resolve_type(array_id)) is Array {
				elem_id := tc.a.child(&node, 1)
				tc.ownership_mark_array_append_expr(array_id, elem_id, id)
			}
		} else if node.kind == .infix && node.op == .arrow && node.children_count >= 2 {
			value_id := tc.a.child(&node, 1)
			tc.ownership_consume_expr(value_id, 'channel send', id)
		}
	}
}

fn (tc &TypeChecker) array_expr_nesting_depth(id flat.NodeId) int {
	if !tc.valid_node_id(id) {
		return 0
	}
	node := tc.a.node(id)
	if node.kind != .array_literal {
		return type_array_nesting_depth(tc.array_literal_child_elem_type(id))
	}
	mut child_depth := 0
	for i in 0 .. node.children_count {
		depth := tc.array_expr_nesting_depth(tc.a.child(node, i))
		child_depth = int_max(child_depth, depth)
	}
	return child_depth + 1
}

// array_literal_first_elem_fits reports whether the first element of the array
// literal `id` is not itself a literal and already has the type `elem_type`. An
// appended `[row]` with `row []string` then appends rows to a `[][]string`, even
// though the literal is nested less deeply than the array it is appended to.
fn (tc &TypeChecker) array_literal_first_elem_fits(id flat.NodeId, elem_type Type) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind != .array_literal || node.children_count == 0 {
		return false
	}
	first_id := tc.a.child(node, 0)
	clean_elem := unalias_type(elem_type)
	if tc.a.node(first_id).kind == .array_literal
		|| (clean_elem !is Array && clean_elem !is ArrayFixed) {
		return false
	}
	first_type := tc.resolve_type(first_id)
	clean_first := unalias_type(first_type)
	return (clean_first is Array || clean_first is ArrayFixed)
		&& tc.type_compatible(first_type, elem_type)
}

fn type_array_nesting_depth(typ &Type) int {
	clean := unalias_type(typ)
	return match clean {
		Array, ArrayFixed { 1 + type_array_nesting_depth(clean.elem_type) }
		else { 0 }
	}
}

fn (mut tc TypeChecker) check_loop_control_statement(id flat.NodeId, node flat.Node) {
	if node.value.len > 0 {
		if depth := tc.labelled_loop_control_depth(id, node.value) {
			if node.kind == .break_stmt {
				tc.record_unsafe_reference_alias_loop_break_state_at_depth(depth)
				tc.record_pointer_binding_loop_break_state_at_depth(depth)
			} else {
				tc.record_pointer_binding_loop_continue_state_at_depth(depth)
			}
		} else if tc.diagnostic_files.len == 0 {
			tc.record_invalid_loop_label(id, node)
		}
		return
	}
	mut current := id
	for _ in 0 .. 64 {
		parent_id := tc.direct_parent_id(current)
		if !tc.valid_node_id(parent_id) {
			break
		}
		parent := tc.a.node(parent_id)
		if parent.kind in [.for_stmt, .for_in_stmt] {
			if node.kind == .break_stmt {
				tc.record_unsafe_reference_alias_loop_break_state()
				tc.record_pointer_binding_loop_break_state()
			} else {
				tc.record_pointer_binding_loop_continue_state()
			}
			return
		}
		if parent.kind == .comptime_for {
			keyword := if node.kind == .break_stmt { 'break' } else { 'continue' }
			tc.record_error_at(.assignment_mismatch, '${keyword} is not allowed within a compile-time loop', id, tc.loop_control_keyword_pos(id, keyword))
			return
		}
		if parent.kind == .defer_stmt {
			keyword := if node.kind == .break_stmt { 'break' } else { 'continue' }
			tc.record_error_at(.assignment_mismatch, '`${keyword}` is not allowed in defer statements', id, tc.loop_control_keyword_pos(id, keyword))
			break
		}
		if parent.kind in [.fn_decl, .fn_literal, .lambda_expr] {
			break
		}
		current = parent_id
	}
	keyword := if node.kind == .break_stmt { 'break' } else { 'continue' }
	tc.record_error_at(.assignment_mismatch, '${keyword} statement not within a loop', id, tc.loop_control_keyword_pos(id, keyword))
}

fn (mut tc TypeChecker) check_labelled_loop_controls() {
	if tc.diagnostic_files.len == 0 {
		return
	}
	mut diagnosed := map[string]bool{}
	mut controls := tc.preflight_nodes(.break_stmt)
	controls << tc.preflight_nodes(.continue_stmt)
	controls.sort()
	for index in controls {
		node := tc.a.nodes[index]
		if index < tc.a.user_code_start
			|| node.value.len == 0 || !tc.node_is_in_selected_input_file(flat.NodeId(index))
			|| tc.valid_labelled_loop_control(flat.NodeId(index), node.value) {
			continue
		}
		key := '${node.pos.id}:${node.pos.offset}:${node.kind}'
		if diagnosed[key] {
			continue
		}
		diagnosed[key] = true
		tc.record_invalid_loop_label(flat.NodeId(index), node)
	}
}

fn (mut tc TypeChecker) record_invalid_loop_label(id flat.NodeId, node flat.Node) {
	keyword := if node.kind == .break_stmt { 'break' } else { 'continue' }
	pos := tc.loop_control_keyword_pos(id, keyword)
	message := 'invalid label name `${node.value}`'
	if tc.errors.any(it.msg == message && it.pos.id == pos.id && it.pos.offset == pos.offset
		&& it.pos.end == pos.end) {
		return
	}
	tc.errors << tc.make_type_error_at(.unknown_ident, message, id, pos)
}

// valid_labelled_loop_control walks the break/continue statement's ancestor
// chain looking for an enclosing loop whose preceding sibling is a matching
// label. The old implementation scanned every AST node per candidate label and
// brace-matched raw source text, which multiplied into full-AST scans for every
// labelled loop control statement.
fn (tc &TypeChecker) valid_labelled_loop_control(id flat.NodeId, name string) bool {
	return tc.labelled_loop_control_depth(id, name) != none
}

// labelled_loop_control_depth returns the target loop's depth from the
// innermost active loop, which mirrors the loop alias-state stack ordering.
fn (tc &TypeChecker) labelled_loop_control_depth(id flat.NodeId, name string) ?int {
	mut current := id
	mut depth := 0
	for _ in 0 .. 256 {
		parent_id := tc.direct_parent_id(current)
		if !tc.valid_node_id(parent_id) {
			return none
		}
		parent := tc.a.node(parent_id)
		if parent.kind in [.fn_decl, .fn_literal, .lambda_expr] {
			return none
		}
		if parent.kind in [.for_stmt, .for_in_stmt] {
			if tc.loop_has_label(parent_id, name) {
				return depth
			}
			depth++
		}
		current = parent_id
	}
	return none
}

// loop_has_label reports whether the label statement immediately preceding
// loop_id among its parent's children carries the given name.
fn (tc &TypeChecker) loop_has_label(loop_id flat.NodeId, name string) bool {
	parent_id := tc.direct_parent_id(loop_id)
	if !tc.valid_node_id(parent_id) {
		return false
	}
	parent := tc.a.node(parent_id)
	if parent.kind == .block && parent.value == 'for_c_style_multi' {
		for i in 0 .. parent.children_count {
			if tc.a.child(parent, i) == loop_id {
				return tc.node_has_preceding_label(parent_id, name)
			}
		}
	}
	return tc.node_has_preceding_label(loop_id, name)
}

fn (tc &TypeChecker) node_has_preceding_label(id flat.NodeId, name string) bool {
	parent_id := tc.direct_parent_id(id)
	if !tc.valid_node_id(parent_id) {
		return false
	}
	parent := tc.a.node(parent_id)
	for i in 1 .. int(parent.children_count) {
		if tc.a.child(parent, i) == id {
			prev := tc.a.node(tc.a.child(parent, i - 1))
			return prev.kind == .label_stmt && prev.value == name
		}
	}
	return false
}

fn (tc &TypeChecker) label_starts_loop(id flat.NodeId) bool {
	parent_id := tc.direct_parent_id(id)
	if !tc.valid_node_id(parent_id) {
		return false
	}
	parent := tc.a.node(parent_id)
	for i in 0 .. int(parent.children_count) - 1 {
		if tc.a.child(parent, i) == id {
			next := tc.a.node(tc.a.child(parent, i + 1))
			if next.kind in [.for_stmt, .for_in_stmt] {
				return true
			}
			if next.kind == .block && next.value == 'for_c_style_multi' {
				for j in 0 .. next.children_count {
					if tc.a.child_node(next, j).kind == .for_stmt {
						return true
					}
				}
			}
			return false
		}
	}
	return false
}

fn (tc &TypeChecker) loop_control_keyword_pos(id flat.NodeId, keyword string) token.Pos {
	node := tc.a.node(id)
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	return closest_identifier_span(source, keyword, node.pos.offset, node.pos.id) or { node.pos }
}

fn (tc &TypeChecker) statement_exits_sequence(id flat.NodeId, node flat.Node) bool {
	if node.kind == .return_stmt {
		return true
	}
	if node.kind !in [.break_stmt, .continue_stmt] {
		return false
	}
	mut current := id
	for _ in 0 .. 64 {
		parent_id := tc.direct_parent_id(current)
		if !tc.valid_node_id(parent_id) {
			return false
		}
		parent := tc.a.node(parent_id)
		if parent.kind in [.for_stmt, .for_in_stmt] {
			return true
		}
		if parent.kind in [.comptime_for, .fn_decl, .fn_literal, .lambda_expr] {
			return false
		}
		current = parent_id
	}
	return false
}

fn (mut tc TypeChecker) check_missing_array_init_interface_type_args(id flat.NodeId, node flat.Node) {
	name_id := trimmed_source_type_id(node.source_value_id())
	if name_id == 0 || flat.source_type_shape(name_id).has(.bracketed) || !tc.should_diagnose(id) {
		return
	}
	qualified := tc.qualify_type_name(name_id)
	if name_id !in tc.interface_generic_params && qualified !in tc.interface_generic_params {
		return
	}
	name := flat.source_type_name(name_id)
	tc.record_error_at(.unknown_type, 'generic interface `${name}` must specify type parameter, e.g. ${name}[int]', id, tc.type_diagnostic_pos(id, name))
}

fn (mut tc TypeChecker) check_map_none_values(node flat.Node) {
	mut first_none_id := flat.empty_node
	mut inferred := builtin_void_type
	mut none_ids := []flat.NodeId{}
	for i := 1; i < node.children_count; i += 2 {
		value_id := tc.a.child(node, i)
		value := tc.a.node(value_id)
		if value.kind == .none_expr {
			if !tc.valid_node_id(first_none_id) {
				first_none_id = value_id
			}
			none_ids << value_id
			continue
		}
		if inferred is Void {
			inferred = tc.resolve_type(value_id)
		}
	}
	if none_ids.len == 0 {
		return
	}
	if inferred is Void {
		tc.record_error_at(.assignment_mismatch, 'map value cannot be only `none`', first_none_id, tc.a.node(first_none_id).pos)
		return
	}
	if unalias_type(inferred) is OptionType {
		return
	}
	for none_id in none_ids {
		tc.record_error_at(.assignment_mismatch, 'invalid map value: expected `${inferred.name()}`, not `none`', none_id, tc.a.node(none_id).pos)
	}
}

fn (mut tc TypeChecker) check_map_literal_result_elements(node flat.Node) bool {
	mut found := false
	for i in 0 .. node.children_count {
		element_id := tc.a.child(&node, i)
		element := tc.a.node(element_id)
		element_type := unalias_type(tc.resolve_type(element_id))
		if element.kind != .call || tc.call_has_postfix_propagation(element) {
			continue
		}
		if element_type is ResultType {
			tc.record_unhandled_result_call(element_id, element_type)
			found = true
		}
	}
	return found
}

fn (tc &TypeChecker) map_literal_has_element_diagnostic(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	root := tc.a.node(id)
	return tc.errors.any(it.pos.id == root.pos.id && it.pos.offset >= root.pos.offset
		&& it.pos.end <= root.pos.end && (it.msg.starts_with('invalid map value: ')
		|| it.msg.starts_with('invalid map key: ')
		|| it.msg.starts_with('invalid map update: ')))
}

fn (mut tc TypeChecker) check_map_literal_element_types(id flat.NodeId, node flat.Node) {
	if node.children_count < 2 {
		return
	}
	for i := 0; i + 1 < node.children_count; i += 2 {
		key_id := tc.a.child(&node, i)
		key := tc.a.node(key_id)
		if key.kind != .prefix || key.value != '...' || key.children_count == 0 {
			continue
		}
		update_id := tc.a.child(key, 0)
		if map_type_from_receiver(tc.resolve_type(update_id)) == none {
			update := tc.a.node(update_id)
			tc.record_error_at(.assignment_mismatch, 'invalid map update: non-map type', update_id, update.pos)
		}
	}
	mut expected_key := builtin_void_type
	mut expected_value := builtin_void_type
	// The entries of `map[K]V{...}` must fit its own key and value types, whatever
	// the context expects; a mismatch with the context is reported for the literal.
	if node.source_value_id() != 0 {
		if declared_map := map_type_from_receiver(tc.parse_type(node.source_value_id())) {
			expected_key = declared_map.key_type
			expected_value = declared_map.value_type
		}
	} else if expected := tc.expected_context_for_expr(id) {
		if expected_map := map_type_from_receiver(expected) {
			expected_key = expected_map.key_type
			expected_value = expected_map.value_type
		}
	}
	if expected_key is Void || expected_value is Void {
		for i := 0; i + 1 < node.children_count; i += 2 {
			key_id := tc.a.child(&node, i)
			key := tc.a.node(key_id)
			if key.kind == .prefix && key.value == '...' && key.children_count > 0 {
				update_id := tc.a.child(key, 0)
				if update_type := map_type_from_receiver(tc.resolve_type(update_id)) {
					expected_key = update_type.key_type
					expected_value = update_type.value_type
					break
				}
				continue
			}
			key_type := tc.resolve_type(key_id)
			expected_key = tc.mut_param_expr_base(key_id, key_type) or { key_type }
			value_id := tc.a.child(&node, i + 1)
			value_type := tc.resolve_type(value_id)
			expected_value = tc.mut_param_expr_base(value_id, value_type) or { value_type }
			break
		}
	}
	if expected_key is Void || expected_value is Void {
		return
	}
	for i := 0; i + 1 < node.children_count; i += 2 {
		key_id := tc.a.child(&node, i)
		key := tc.a.node(key_id)
		if key.kind == .prefix && key.value == '...' && key.children_count > 0 {
			update_id := tc.a.child(key, 0)
			if update_type := map_type_from_receiver(tc.resolve_type(update_id)) {
				if !tc.receiver_compatible(update_type.key_type, expected_key)
					|| !tc.receiver_compatible(update_type.value_type, expected_value)
					|| tc.container_elem_layouts_differ(update_type.key_type, expected_key)
					|| tc.container_elem_layouts_differ(update_type.value_type, expected_value) {
					expected_map := Type(Map{
						key_type:   tc.intern_type_reference(expected_key)
						value_type: tc.intern_type_reference(expected_value)
					})
					actual_map := Type(update_type)
					tc.record_error_at(.assignment_mismatch, 'invalid map update: expected `${expected_map.name()}`, not `${actual_map.name()}`', update_id, tc.node_value_diagnostic_pos(update_id))
				}
			}
			continue
		}
		value_id := tc.a.child(&node, i + 1)
		tc.check_map_literal_slot_type(key_id, expected_key, 'key')
		if tc.a.node(value_id).kind != .none_expr {
			tc.check_map_literal_slot_type(value_id, expected_value, 'value')
		}
	}
}

fn (mut tc TypeChecker) check_map_literal_slot_type(value_id flat.NodeId, expected Type, slot string) {
	raw_actual := tc.resolve_expr(value_id, expected)
	actual := tc.mut_param_expr_base(value_id, raw_actual) or { raw_actual }
	value := tc.a.node(value_id)
	mut compatible := tc.expr_compatible(value_id, actual, expected)
	if expected is OptionType && actual !is OptionType {
		compatible = false
	}
	if slot == 'value' && value.kind == .float_literal && unalias_type(expected).source_type_id() == flat.source_type_f32 {
		compatible = false
	}
	if value.kind == .char_literal && unalias_type(expected) !is Rune {
		compatible = false
	}
	if compatible {
		return
	}
	tc.record_error_at(.assignment_mismatch, 'invalid map ${slot}: expected `${expected.name()}`, not `${tc.diagnostic_expr_type_name(value_id, actual)}`', value_id, value.pos)
}

fn (mut tc TypeChecker) check_spawn_expr(id flat.NodeId, node flat.Node) {
	if node.children_count == 0 {
		return
	}
	child_id := tc.a.child(node, 0)
	child := tc.a.node(child_id)
	if child.kind == .or_expr && child.children_count >= 2 {
		call_id := tc.a.child(child, 0)
		call := tc.a.node(call_id)
		if call.kind == .call {
			tc.check_node(child_id)
			fallback_id := tc.a.child(child, 1)
			tc.record_error_at(.call_arg_mismatch, 'option handling cannot be done in `spawn` call. Do it when calling `.wait()`', child_id, tc.or_block_operator_pos(call_id, fallback_id))
			return
		}
	}
	error_count := tc.errors.len
	if child.kind != .call {
		tc.record_error_at(.call_arg_mismatch, 'expression in `spawn` must be a function call', child_id, child.pos)
	}
	if child.kind == .call {
		if info := tc.resolve_call_info(child_id, *child) {
			callee := tc.a.child_node(child, 0)
			if callee.kind == .selector && callee.children_count > 0
				&& tc.mut_receiver_methods[info.name] {
				receiver_id := tc.a.child(callee, 0)
				receiver_type := unalias_type(tc.resolve_type(receiver_id))
				if receiver_type !is Pointer
					&& tc.mut_param_expr_base(receiver_id, receiver_type) == none {
					tc.record_error_at(.call_arg_mismatch, 'method in `spawn` statement cannot have non-reference mutable receiver', receiver_id, tc.a.node(receiver_id).pos)
				}
			}
			for i in 1 .. child.children_count {
				arg_id := tc.call_arg_value(tc.a.child(child, i))
				arg := tc.a.node(arg_id)
				param_idx := i - 1 + if info.has_receiver { 1 } else { 0 }
				arg_type := unalias_type(tc.resolve_type(arg_id))
				if arg.is_mut && tc.call_param_is_mut(info, param_idx)
					&& !tc.call_param_requires_mut_pointer_slot(info, param_idx)
					&& arg_type !is Pointer && arg_type !is Array && arg_type !is Map
					&& tc.mut_param_expr_base(arg_id, arg_type) == none {
					tc.record_error_at(.call_arg_mismatch, 'function in `spawn` statement cannot contain mutable non-reference arguments', arg_id, arg.pos)
				}
			}
		}
	}
	tc.check_node(child_id)
	if child.kind == .call && tc.new_error_kind_since(error_count, .unknown_fn)
		&& !tc.call_targets_later_local_binding(child) {
		tc.record_error_at(.assignment_mismatch, 'invalid expr', child_id, child.pos)
	}
	_ = id
}

fn (tc &TypeChecker) call_targets_later_local_binding(call flat.Node) bool {
	if call.children_count == 0 || tc.fn_context.node_id < 0 {
		return false
	}
	callee := tc.a.child_node(&call, 0)
	if callee.kind != .ident {
		return false
	}
	fn_id := flat.NodeId(tc.fn_context.node_id)
	if !tc.valid_node_id(fn_id) {
		return false
	}
	mut stack := []flat.NodeId{}
	stack << fn_id
	for stack.len > 0 {
		current_id := stack.pop()
		current := tc.a.node(current_id)
		if current.kind == .decl_assign && current.pos.offset > call.pos.offset {
			for i := 0; i + 1 < current.children_count; i += 2 {
				lhs := tc.a.child_node(current, i)
				if lhs.kind == .ident && lhs.value == callee.value {
					return true
				}
			}
		}
		for i in 0 .. current.children_count {
			stack << tc.a.child(current, i)
		}
	}
	return false
}

// text_is_a_single_parenthesised_group reports whether `text` is one `(...)`
// group, i.e. whether its opening parenthesis is closed by its last character.
// `(a + b)` is, `(a) + (b)` is not.
fn text_is_a_single_parenthesised_group(text string) bool {
	// A comment is not part of the expression, at either end of it: the inner
	// group of `((input) /* explanation */)` still spans the whole of it.
	first, last := code_bounds_of(text)
	if first < 0 || last <= first || text[first] != `(` || text[last] != `)` {
		return false
	}
	mut depth := 0
	mut i := first
	for i <= last {
		// A parenthesis of a comment or of a literal is not syntax:
		// `((value /* ) */))` is still one group wrapped in another.
		skipped := skip_non_code_at(text, i)
		if skipped > i {
			i = skipped
			continue
		}
		c := text[i]
		if c == `(` {
			depth++
		} else if c == `)` {
			depth--
			if depth == 0 {
				return i == last
			}
		}
		i++
	}
	return false
}

// skip_non_code_at returns the index just past the comment or string literal
// starting at `i`, and `i` itself when `source[i]` starts neither. Its callers
// only ask where code resumes, so what a literal holds - escapes, `${..}`
// interpolations and all - is stepped over without being looked at.
fn skip_non_code_at(source string, i int) int {
	if i + 1 < source.len && source[i] == `/` && source[i + 1] == `/` {
		return source.index_after('\n', i) or { source.len }
	}
	if i + 1 < source.len && source[i] == `/` && source[i + 1] == `*` {
		mut nesting := 1
		mut j := i + 2
		for j + 1 < source.len && nesting > 0 {
			if source[j] == `/` && source[j + 1] == `*` && (j + 2 >= source.len
				|| source[j + 2] != `/`) {
				// `Scanner.comment` opens a nested comment only when the `/*` is
				// not immediately followed by a `/`, which is what lets the
				// `/*/` idiom close the comment it stands in.
				nesting++
				j += 2
			} else if source[j] == `*` && source[j + 1] == `/` {
				nesting--
				j += 2
			} else {
				j++
			}
		}
		return j
	}
	// `r'..'`, `c'..'` and `js'..'` prefix their quote directly. A raw string
	// has no escapes, so a trailing backslash does not swallow its quote.
	mut opening := i
	mut has_escapes := true
	mut has_interpolation := true
	if (source[i] == `r` || source[i] == `c`) && i + 1 < source.len
		&& (source[i + 1] == `'` || source[i + 1] == `"`) {
		opening = i + 1
		has_escapes = source[i] == `c`
		// A raw string has neither escapes nor interpolations, and a C string
		// is scanned by scan_char_literal, which escapes but never interpolates.
		has_interpolation = false
	} else if source[i] == `j` && i + 2 < source.len && source[i + 1] == `s`
		&& (source[i + 2] == `'` || source[i + 2] == `"`) {
		opening = i + 2
	}
	quote := source[opening]
	if quote != `'` && quote != `"` && quote != `\`` {
		return i
	}
	mut j := opening + 1
	for j < source.len && source[j] != quote {
		if has_escapes && source[j] == `\\` {
			j += 2
			continue
		}
		if has_interpolation && source[j] == `$` && j + 1 < source.len && source[j + 1] == `{` {
			// An interpolation holds code, which may hold a literal of its own,
			// quoted the same way: `'${f('}')}'` ends at the second `}` and not
			// at the quote before it.
			mut braces := 0
			mut k := j + 1
			for k < source.len {
				skipped := skip_non_code_at(source, k)
				if skipped > k {
					k = skipped
					continue
				}
				if source[k] == `{` {
					braces++
				} else if source[k] == `}` {
					braces--
					if braces == 0 {
						k++
						break
					}
				}
				k++
			}
			j = k
			continue
		}
		j++
	}
	return int_min(j + 1, source.len)
}

// code_bounds_of returns the first and the last index of `text` that hold code,
// skipping the comments, the literals and the spaces around it. Both are -1 for
// a text that holds none.
fn code_bounds_of(text string) (int, int) {
	mut first := -1
	mut last := -1
	mut i := 0
	for i < text.len {
		skipped := skip_non_code_at(text, i)
		if skipped > i {
			i = skipped
			continue
		}
		if text[i] !in [` `, `\t`, `\n`, `\r`] {
			if first < 0 {
				first = i
			}
			last = i
		}
		i++
	}
	return first, last
}

fn (tc &TypeChecker) paren_expr_has_redundant_parentheses(id flat.NodeId) bool {
	parent_id := tc.direct_parent_id(id)
	if tc.valid_node_id(parent_id) && tc.a.node(parent_id).kind == .paren {
		return false
	}
	// The parser folds `((x))` into a single paren node, so redundancy can only
	// be seen in the source text — but the inner group has to span the whole
	// expression. Merely starting with `((` also matches the meaningful
	// parentheses of `m * ((n - 1) / m)`.
	text := tc.source_text_for_node(id).trim_space()
	if !text_is_a_single_parenthesised_group(text) {
		return false
	}
	return text_is_a_single_parenthesised_group(text[1..text.len - 1].trim_space())
}

fn (mut tc TypeChecker) check_map_duplicate_keys(node flat.Node) {
	mut seen := map[string]bool{}
	mut seen_floats := []f64{}
	for i := 0; i + 1 < node.children_count; i += 2 {
		key_id := tc.a.child(&node, i)
		key := tc.a.node(key_id)
		mut duplicate := false
		mut display := key.value
		match key.kind {
			.string_literal {
				map_key := 'string:${key.value}'
				duplicate = seen[map_key]
				seen[map_key] = true
			}
			.int_literal {
				value := v_int_literal_value(key.value) or { continue }
				map_key := 'int:${value}'
				duplicate = seen[map_key]
				seen[map_key] = true
			}
			.float_literal {
				value := key.value.f64()
				for previous in seen_floats {
					if previous == value {
						duplicate = true
						break
					}
				}
				seen_floats << value
			}
			else {
				continue
			}
		}
		if duplicate {
			tc.record_error_at(.duplicate_decl, 'duplicate key "${display}" in map literal', key_id, key.pos)
		}
	}
}

// Already-inferred numeric fixed arrays have no method values, allocation, or contextual
// branches. Validate their literal ranges and publish the same checked expression types.
fn (mut tc TypeChecker) check_known_numeric_const_initializer(id flat.NodeId, typ Type) bool {
	$if ownership ? {
		return false
	}
	if tc.fn_context.node_id >= 0 || tc.expected_expr_id >= 0
		|| tc.node_is_from_translated_file(tc.a.nodes[int(id)])
		|| !tc.known_numeric_const_initializer(id, typ) {
		return false
	}
	tc.extend_node_caches(tc.a.nodes.len)
	tc.check_known_numeric_const_array(id, typ)
	return true
}

fn (tc &TypeChecker) known_numeric_const_initializer(id flat.NodeId, typ Type) bool {
	if typ !is ArrayFixed {
		return false
	}
	node := tc.a.node(id)
	if node.kind != .postfix || node.op != .not || node.children_count != 1
		|| node.value == 'ragged_inferred_fixed_array' {
		return false
	}
	array_id := tc.a.child(node, 0)
	array := tc.a.node(array_id)
	if array.kind != .array_literal || array.typ != 0 || array.children_count == 0
		|| typ.len != int(array.children_count) || typ.len_expr.len > 0 {
		return false
	}
	if array_type := tc.expr_type(array_id) {
		if array_type !is Array && array_type !is ArrayFixed {
			return false
		}
		array_elem := array_like_elem_type(array_type) or { return false }
		if !semantic_types_equal(array_elem, typ.elem_type) {
			return false
		}
	}
	elem := typ.elem_type
	if elem is ArrayFixed {
		for i in 0 .. array.children_count {
			if !tc.known_numeric_const_initializer(tc.a.child(array, i), elem) {
				return false
			}
		}
		return true
	}
	if elem !is Primitive || elem.props.has(.boolean)
		|| (!elem.props.has(.integer) && !elem.props.has(.float))
		|| (elem.size !in [u8(8), 16, 32, 64] && elem.size != 0) {
		return false
	}
	name_id := elem.source_type_id()
	target := tc.parse_type(name_id)
	if target !is Primitive || target.props != elem.props || target.size != elem.size
		|| name_id in tc.sum_generic_params || name_id in tc.interface_generic_params {
		return false
	}
	for i in 0 .. array.children_count {
		child_id := tc.a.child(array, i)
		child := tc.a.node(child_id)
		if child.kind == .prefix {
			if cached := tc.expr_type(child_id) {
				if cached !is Primitive || cached.props.has(.boolean)
					|| (!cached.props.has(.integer) && !cached.props.has(.float)) {
					return false
				}
			}
		}
		if child.kind in [.int_literal, .float_literal] && child.children_count == 0 {
			if child.kind == .float_literal && !elem.props.has(.float) {
				return false
			}
			if i == 0 && name_id != if child.kind == .int_literal {
				flat.source_type_int
			} else {
				flat.source_type_f64
			} {
				return false
			}
			if cached := tc.expr_type(child_id) {
				if cached !is Primitive || cached.props.has(.boolean)
					|| (!cached.props.has(.integer) && !cached.props.has(.float)) {
					return false
				}
			}
			continue
		}
		if child.kind == .prefix && child.op in [.plus, .minus] && child.children_count == 1 {
			literal := tc.a.child_node(child, 0)
			if i > 0 && literal.kind in [.int_literal, .float_literal]
				&& literal.children_count == 0
				&& (literal.kind == .int_literal || elem.props.has(.float)) {
				continue
			}
		}
		if child.kind != .cast_expr || child.source_value_id() != name_id || child.children_count != 1 {
			return false
		}
		literal_id := tc.a.child(child, 0)
		literal := tc.a.node(literal_id)
		if literal.kind !in [.int_literal, .float_literal] || literal.children_count != 0 {
			return false
		}
		if cached := tc.expr_type(literal_id) {
			if cached !is Primitive || cached.props.has(.boolean)
				|| (!cached.props.has(.integer) && !cached.props.has(.float)) {
				return false
			}
		}
		if cached := tc.expr_type(child_id) {
			if cached !is Primitive || cached.props != elem.props || cached.size != elem.size {
				return false
			}
		}
	}
	return true
}

fn (mut tc TypeChecker) check_known_numeric_const_array(id flat.NodeId, typ Type) {
	if typ !is ArrayFixed {
		return
	}
	array_id := tc.a.child(&tc.a.nodes[int(id)], 0)
	array := tc.a.node(array_id)
	elem := typ.elem_type
	for i in 0 .. array.children_count {
		child_id := tc.a.child(array, i)
		child := tc.a.node(child_id)
		if elem is ArrayFixed {
			tc.check_known_numeric_const_array(child_id, elem)
		} else if child.kind == .cast_expr {
			literal_id := tc.a.child(child, 0)
			_ = tc.resolve_type(literal_id)
			tc.check_integer_literal_cast_overflow(child_id, child, literal_id, elem)
			tc.register_synth_type(child_id, elem)
		} else if child.kind == .prefix {
			tc.check_node_with_expected_context(child_id, elem)
			_ = tc.resolve_expr(child_id, elem)
		} else {
			if child.kind == .int_literal {
				tc.check_untyped_integer_literal_overflow(child_id)
			}
			if i > 0 {
				tc.register_synth_type(child_id, elem)
			}
		}
	}
	array_type := tc.expr_type(array_id) or { Type(Array{ elem_type: elem }) }
	tc.register_synth_type(array_id, array_type)
	tc.register_synth_type(id, typ)
}

fn (mut tc TypeChecker) check_array_literal_element_types(id flat.NodeId, node flat.Node) {
	if node.children_count == 0 {
		if node.typ == 0 {
			if expected := tc.expected_context_for_expr(id) {
				context_type := unalias_type(contextual_payload_type(expected) or { expected })
				if context_type is Array {
					tc.register_synth_type(id, context_type)
					return
				}
				if context_type is ArrayFixed {
					if expected_len := tc.fixed_array_len_value(context_type) {
						if expected_len == 0 {
							tc.register_synth_type(id, context_type)
							return
						}
					}
				}
			}
			tc.record_error_at(.assignment_mismatch, 'array_init: no type specified (maybe: `[]Type{}` instead of `[]`)', id, node.pos)
		}
		return
	}
	if node.typ != 0 {
		declared := unalias_type(tc.parse_type(node.typ))
		declared_len := if declared is ArrayFixed {
			tc.fixed_array_len_value(declared) or { declared.len }
		} else {
			0
		}
		if declared is ArrayFixed && declared_len != int(node.children_count) {
			tc.record_error_at(.assignment_mismatch, 'fixed array expects ${declared_len} value(s), but got ${node.children_count}', id, tc.fixed_array_value_list_pos(node))
		}
	}
	first_id := tc.a.child(&node, 0)
	if tc.a.nodes[int(first_id)].kind == .none_expr {
		tc.record_error(.assignment_mismatch, 'invalid expression `none`, it is not an array of Option type', first_id)
		return
	}
	mut array_type := *unalias_type(tc.resolve_type(id))
	// A literal with a different number of values than an expected `[N]T` keeps its
	// own dynamic type: its elements are still checked against `T` below, but the
	// literal must not satisfy the fixed array it does not fill.
	mut record_array_type := true
	if node.typ == 0 {
		if expected := tc.expected_context_for_expr(id) {
			context_type := unalias_type(contextual_payload_type(expected) or { expected })
			if context_type is Array && context_type.elem_type !is Void {
				array_type = context_type
				tc.register_synth_type(id, context_type)
			} else if context_type is ArrayFixed {
				array_type = context_type
				record_array_type = false
				if expected_len := tc.fixed_array_len_value(context_type) {
					if expected_len == node.children_count {
						tc.register_synth_type(id, context_type)
						record_array_type = true
					}
				}
			}
		}
		if tc.type_contains_open_generic_placeholder(array_type) {
			refined := Type(Array{
				elem_type: tc.intern_type_reference(tc.array_literal_elem_type(node))
			})
			if !tc.type_contains_open_generic_placeholder(refined) {
				array_type = refined
				tc.register_synth_type(id, refined)
			}
		}
	}
	elem_type := match array_type {
		Array { *array_type.elem_type }
		ArrayFixed { *array_type.elem_type }
		else {
			return
		}
	}
	// Record what this pass resolved while the enclosing function's scope is still
	// current. `resolve_type_uncached` re-derives an array literal's element type
	// from the bare name of its first element, so a later phase that asks for the
	// type after checking has moved on resolves a parameter that shadowed a
	// module-level function to that function instead, and types the literal as an
	// array of function pointers.
	if record_array_type {
		tc.register_synth_type(id, array_type)
	}
	if elem_type is Unknown {
		return
	}
	if elem_type is Void {
		if tc.expr_subtree_has_undefined_variable_error(first_id) {
			return
		}
		tc.record_error(.assignment_mismatch, 'invalid void array element type', tc.a.child(&node, 0))
		return
	}
	elem_range := integer_type_range(elem_type)
	// The first element is checked as well, since the element type can come from
	// the context (`[]Bar([Foo{1}])`) instead of from that element.
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		if spread_id := tc.spread_arg_value(child_id) {
			spread_type := unalias_type(tc.resolve_type(spread_id))
			spread_elem_type := match spread_type {
				Array { *spread_type.elem_type }
				ArrayFixed { *spread_type.elem_type }
				else { tc.resolve_type(child_id) }
			}
			if spread_type is Array || spread_type is ArrayFixed {
				if !tc.type_compatible(spread_elem_type, elem_type) {
					tc.record_error_at(.assignment_mismatch, 'invalid array spread element: expected `${elem_type.name()}`, not `${spread_elem_type.name()}`', child_id, tc.array_element_diagnostic_pos(child_id))
				}
				continue
			}
		}
		// An integer literal takes the integer element type only when its bits fit;
		// otherwise it is an `int`, and building the array would truncate it.
		if type_range := elem_range {
			if literal := tc.integer_literal_source(child_id) {
				if integer_literal_loses_bits(literal.replace('_', ''), type_range.bits) {
					tc.record_error_at(.assignment_mismatch, 'invalid array element: expected `${tc.array_literal_elem_diagnostic_name(node, i, elem_type)}`, not `int`', child_id, tc.array_element_diagnostic_pos(child_id))
					continue
				}
			}
		}
		// The first element is first taken as it is: without a context the element
		// type was taken from it, and resolving it against that type would retype it.
		mut actual := if i == 0 {
			tc.resolve_type(child_id)
		} else {
			tc.resolve_expr(child_id, elem_type)
		}
		if i == 0 && actual !is Unknown && !tc.array_elem_type_fits(child_id, actual, elem_type) {
			if tc.array_first_elem_keeps_its_type(child_id, actual, elem_type) {
				continue
			}
			// The element type comes from the context: type the element in it, as the
			// later elements are.
			actual = tc.resolve_expr(child_id, elem_type)
		}
		is_option_mismatch := (actual is OptionType) != (elem_type is OptionType)
		is_pointer_mismatch := elem_type is Pointer && actual !is Pointer
		child := tc.a.node(child_id)
		if elem_type is OptionType && actual !is OptionType
			&& tc.expr_compatible(child_id, actual, elem_type.base_type)
			&& (i == 0 || child.kind in [.int_literal, .float_literal, .bool_literal, .char_literal,
				.string_literal, .none_expr]) {
			// Literal values are lifted into an Option when the array's element type
			// is fixed by an earlier explicit Option element. The first element can
			// only be of an Option type it was not written with through the context
			// (`[]?int([x])`), which lifts any value.
			continue
		}
		// `()` is the value of a call to an unknown function or method, which is
		// reported already.
		if actual is Unknown || (actual is MultiReturn && actual.types.len == 0)
			|| (tc.expr_compatible(child_id, actual, elem_type) && !is_option_mismatch
				&& !is_pointer_mismatch) {
			continue
		}
		if child.kind == .postfix && child.op == .not && actual is ArrayFixed
			&& elem_type is ArrayFixed && actual.len <= elem_type.len
			&& tc.receiver_compatible(actual.elem_type, elem_type.elem_type) {
			continue
		}
		actual_name := tc.array_element_diagnostic_type_name(child_id, actual)
		elem_name := tc.array_literal_elem_diagnostic_name(node, i, elem_type)
		if actual is OptionType && elem_type !is OptionType {
			tc.record_error_at(.assignment_mismatch, 'cannot use `?${actual.base_type.name()}` as `${elem_name}`, it must be unwrapped first', child_id, tc.array_element_value_pos(child_id))
			continue
		}
		if elem_type is OptionType && actual !is OptionType {
			tc.record_error_at(.assignment_mismatch, 'cannot use `${actual_name}` as `?${elem_type.base_type.name()}`', child_id, tc.array_element_value_pos(child_id))
			continue
		}
		if elem_type is Pointer && elem_type.base_type is Interface && actual !is Pointer
			&& tc.type_compatible(actual, elem_type.base_type) {
			continue
		}
		if elem_type is Pointer && elem_type.base_type !is Void && actual !is Pointer {
			tc.record_error(.assignment_mismatch, 'cannot have non-pointer of type `${actual_name}` in a pointer array of type `&${elem_type.base_type.name()}`', child_id)
			continue
		}
		tc.record_error_at(.assignment_mismatch, 'invalid array element: expected `${elem_name}`, not `${actual_name}`', child_id, tc.array_element_diagnostic_pos(child_id))
	}
}

fn (tc &TypeChecker) fixed_array_value_list_pos(node flat.Node) token.Pos {
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	start := int_max(0, int_min(node.pos.offset, source.len))
	end := int_max(start, int_min(node.pos.end, source.len))
	if start < end {
		first := source[start..end].index('[') or { return node.pos }
		after_first := start + first + 1
		if after_first < end {
			if second := source[after_first..end].index('[') {
				value_start := after_first + second
				return token.new_span(node.pos.id, value_start, end)
			}
		}
	}
	return node.pos
}

fn (tc &TypeChecker) array_element_value_pos(id flat.NodeId) token.Pos {
	node := tc.a.nodes[int(id)]
	if node.kind in [.ident, .selector] {
		return tc.node_value_diagnostic_pos(id)
	}
	return node.pos
}

fn (tc &TypeChecker) index_suffix_diagnostic_pos(id flat.NodeId) token.Pos {
	if !tc.valid_node_id(id) {
		return token.Pos{}
	}
	node := tc.a.node(id)
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	start := int_max(0, int_min(node.pos.offset, source.len))
	end := int_max(start, int_min(node.pos.end, source.len))
	if relative := source[start..end].last_index('[') {
		suffix_start := start + relative
		return token.new_span(node.pos.id, suffix_start, end)
	}
	return node.pos
}

fn (tc &TypeChecker) slice_expr_base_is_mutable(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind != .index || node.value != 'range' || node.children_count < 1 {
		return false
	}
	return tc.expr_root_is_mutable_lvalue(tc.a.child(node, 0))
}

fn (mut tc TypeChecker) record_implicit_slice_clone_notice(id flat.NodeId) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.node(id)
	if node.kind != .index || node.value != 'range' || node.children_count < 1 {
		return
	}
	// Keep the mutability decision for generic slices whose concrete type is not
	// known yet, and for files whose notices are suppressed.
	tc.a.nodes[int(id)].flags |= flat.node_flag_implicit_slice_clone
	// Only array slices are implicitly cloned. `s[..n]` on a string or on a
	// map/struct index yields no hidden copy, so reporting one there is wrong.
	if unalias_type(tc.resolve_type(id)) !is Array {
		return
	}
	// The detail reads the source file; build it only for a notice that is reported.
	if !tc.should_diagnose_notice(id) {
		return
	}
	pos := tc.index_suffix_diagnostic_pos(id)
	file := tc.a.source_files[pos.id] or { return }
	detail := compiler_errors.formatted_source_error('details:', 'To silence this notice, use either an explicit `a[..].clone()`,\nor use an explicit `unsafe{ a[..] }`, if you do not want a copy of the slice.', file, pos)
	tc.record_notice_with_details_at(.assignment_mismatch, 'an implicit clone of the slice was done here', id, pos, [
		detail,
	])
}

// array_elem_type_fits reports whether an element of type `actual` can be stored
// in an array of `elem_type` as it is.
fn (tc &TypeChecker) array_elem_type_fits(id flat.NodeId, actual Type, elem_type Type) bool {
	if (actual is OptionType) != (elem_type is OptionType) {
		return false
	}
	if elem_type is Pointer && actual !is Pointer {
		return false
	}
	return tc.expr_compatible(id, actual, elem_type)
}

// array_first_elem_keeps_its_type reports whether the first element of an array
// literal is stored as it is although its type differs from `elem_type`: the
// element type was derived from it (`[v, 5]` with a `for mut v` binding), or it is
// a value stored by reference in an array of pointers to its type (#29074).
fn (tc &TypeChecker) array_first_elem_keeps_its_type(id flat.NodeId, actual Type, elem_type Type) bool {
	derived := tc.array_literal_child_elem_type(id)
	if derived !is Unknown && tc.array_elem_type_fits(id, derived, elem_type) {
		return true
	}
	clean_elem := unalias_type(elem_type)
	if clean_elem !is Pointer || unalias_type(actual) is Pointer {
		return false
	}
	return tc.type_compatible(actual, unwrap_all_pointers(clean_elem))
}

// integer_literal_loses_bits reports whether the integer literal `literal` needs
// more than `bits` bits, in two's complement or unsigned, so that storing it in an
// integer of that width changes it beyond a reinterpretation of its bits:
// `300` or `-129` for 8 bits, but not `255` or `-128`. 64-bit literals are left
// to the checks of the literal itself.
fn integer_literal_loses_bits(literal string, bits int) bool {
	if literal == '' || bits <= 0 || bits >= 64 {
		return false
	}
	is_negative := literal[0] == `-`
	mut magnitude := literal
	if literal[0] == `-` || literal[0] == `+` {
		magnitude = literal[1..]
	}
	if magnitude.len == 0 {
		return false
	}
	value, parse_error := strconv.common_parse_uint2(magnitude, util.v_literal_parse_base(magnitude), 64)
	if parse_error == -3 {
		return true
	}
	if parse_error != 0 {
		return false
	}
	if is_negative {
		return value > u64(1) << (bits - 1)
	}
	return value > (u64(1) << bits) - 1
}

// array_literal_elem_diagnostic_name spells the element type an array literal
// expects when its element `index` does not fit. Later elements name it after the
// first one; the first element itself is the mismatch, so only the type remains.
fn (tc &TypeChecker) array_literal_elem_diagnostic_name(node flat.Node, index int, elem_type Type) string {
	if index > 0 {
		return tc.array_element_diagnostic_type_name(tc.a.child(&node, 0), elem_type)
	}
	return tc.diagnostic_type_name(elem_type).replace_once('fn(', 'fn (')
}

fn (tc &TypeChecker) array_element_diagnostic_type_name(id flat.NodeId, typ Type) string {
	node := tc.a.nodes[int(id)]
	if node.kind == .block && node.value == 'unsafe' && tc.node_contains_nil_literal(id) {
		return 'voidptr'
	}
	if node.kind == .int_literal {
		return typ.name()
	}
	return tc.diagnostic_expr_type_name(id, typ)
}

fn (tc &TypeChecker) node_contains_nil_literal(id flat.NodeId) bool {
	node := tc.a.nodes[int(id)]
	if node.kind == .nil_literal {
		return true
	}
	for i in 0 .. node.children_count {
		if tc.node_contains_nil_literal(tc.a.child(&node, i)) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) array_element_diagnostic_pos(id flat.NodeId) token.Pos {
	node := tc.a.nodes[int(id)]
	if node.kind != .block || node.value != 'unsafe' {
		return node.pos
	}
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	position := file.position(node.pos)
	line_start := file.line_start(position.line)
	line_end := source.index_after('\n', line_start) or { source.len }
	line := source[line_start..line_end]
	if unsafe_start := line.index('unsafe {') {
		start := line_start + unsafe_start
		return token.new_span(node.pos.id, start, start + 'unsafe'.len)
	}
	return node.pos
}

fn (mut tc TypeChecker) check_dump_expr(node flat.Node) {
	if node.children_count == 0 {
		return
	}
	expr_id := tc.a.child(&node, 0)
	invalid_import_function := tc.invalid_unknown_import_function_print_arg(expr_id)
	error_count := tc.errors.len
	tc.check_node(expr_id)
	expr_type := tc.resolve_type(expr_id)
	expr := tc.a.node(expr_id)
	deprecation_error := tc.errors.any(it.pos.id == expr.pos.id && it.pos.offset >= expr.pos.offset
		&& it.pos.end <= expr.pos.end && it.msg.contains(' has been deprecated since '))
	if unalias_type(expr_type) is Char {
		tc.record_error_at(.assignment_mismatch, '`char` values cannot be dumped directly, use dump(u8(x)) or dump(int(x)) instead', expr_id, tc.a.node(expr_id).pos)
		return
	}
	mut private_type := unalias_type(expr_type)
	for private_type is OptionType || private_type is ResultType || private_type is Pointer {
		private_type = match private_type {
			OptionType { unalias_type(private_type.base_type) }
			ResultType { unalias_type(private_type.base_type) }
			Pointer { unalias_type(private_type.base_type) }
			else { private_type }
		}
	}
	private_type_ref := private_type
	if private_type is Struct {
		if visibility := tc.private_type_declaration(private_type.source_type_id()) {
			if tc.concrete_method_signature_key(private_type.source_type_id(), 'str') == none {
				type_name := tc.diagnostic_type_name(private_type_ref)
				module_name := if type_name.contains('.') {
					type_name.all_before_last('.')
				} else {
					visibility.module_name
				}
				tc.record_error_at(.assignment_mismatch, 'cannot dump private type `${type_name}` outside module `${module_name}` without an explicit `str()` method', expr_id, tc.a.node(expr_id).pos)
				return
			}
		}
	}
	if !deprecation_error && (expr_type is Void || (expr_type is Unknown && (invalid_import_function
		|| tc.expr_subtree_has_error(expr_id)))
		|| tc.new_error_kind_since(error_count, .unknown_fn)) {
		pos := if expr.kind == .call {
			if callee, _, _ := tc.unknown_import_function_call_parts(expr) {
				tc.method_call_name_pos(expr, callee)
			} else {
				expr.pos
			}
		} else if expr.kind == .selector {
			tc.node_value_diagnostic_pos(expr_id)
		} else {
			expr.pos
		}
		tc.record_error_at(.assignment_mismatch, 'dump expression can not be void', expr_id, pos)
	}
}

// assert_side_effect returns the first part of an `assert` condition that changes state. A `-prod`
// build removes the assert with its condition, so the change does not happen there. A channel
// receive, an assignment, an increment and a `wait()` are always a change. A call that modifies
// its receiver, or takes a `mut` argument, is reported only when `certain_only` is false: many
// methods take a `mut` receiver to read (`load`, `get`, `next`), and `-prod` is the build that
// drops them. The operand of `typeof`, `sizeof` and `__offsetof` is read for its type and never
// evaluated, so nothing inside it happens in any build: `typeof(<-ch).name` receives nothing.
fn (mut tc TypeChecker) assert_side_effect(id flat.NodeId, certain_only bool) ?(flat.NodeId, string) {
	node := tc.a.node(id)
	match node.kind {
		.fn_literal, .lambda_expr, .typeof_expr, .sizeof_expr, .offsetof_expr {
			return none
		}
		.prefix {
			if node.op == .arrow {
				return id, 'a channel receive'
			}
		}
		.postfix {
			if node.op in [.inc, .dec] {
				return id, 'an increment'
			}
		}
		.assign, .selector_assign, .index_assign {
			// not `.decl_assign`: `assert if v := f() {` binds, it does not change state
			return id, 'an assignment'
		}
		.call {
			fn_node := tc.a.child_node(node, 0)
			if fn_node.kind == .selector && fn_node.children_count > 0 {
				if fn_node.value == 'wait' {
					return id, 'a `wait()` call'
				}
				if !certain_only {
					recv_type := unalias_and_unwrap_pointer_type(tc.resolve_type(tc.a.child(fn_node, 0)))
					if (recv_type is Array && checker_builtin_array_method_mutates(fn_node.value))
						|| (recv_type is Map
							&& fn_node.value in ['clear', 'delete', 'move', 'reserve']) {
						return id, 'a call that modifies its receiver'
					}
				}
			}
			if !certain_only {
				if info := tc.resolve_call_info(id, *node) {
					if tc.mut_receiver_methods[info.name] {
						return id, 'a call that modifies its receiver'
					}
				}
				for i in 1 .. node.children_count {
					if tc.a.node(tc.a.child(node, i)).is_mut {
						return id, 'a call with a `mut` argument'
					}
				}
			}
		}
		else {}
	}
	for i in 0 .. node.children_count {
		if found_id, what := tc.assert_side_effect(tc.a.child(node, i), certain_only) {
			return found_id, what
		}
	}
	return none
}

fn (mut tc TypeChecker) check_assert_stmt(node flat.Node) {
	if node.children_count == 0 {
		return
	}
	unsafe_alias_state := tc.fn_context.unsafe_reference_alias_owners.clone()
	condition_id := tc.a.child(&node, 0)
	errors_before := tc.errors.len
	tc.check_node(condition_id)
	tc.fn_context.unsafe_reference_alias_owners = unsafe_alias_state.clone()
	// A condition that already has an error is not analysed: resolving its calls again would
	// change the diagnostics.
	if tc.errors.len == errors_before {
		if node.value == flat.fn_contract_runtime_marker {
			tc.check_fn_contract(condition_id)
		} else if effect_id, what := tc.assert_side_effect(condition_id, !tc.is_prod) {
			tc.record_notice_at(.condition_mismatch, 'assert contains ${what}, which a `-prod` build drops together with the assert; bind the value first (`value := ...`) and assert on `value`', effect_id, tc.a.node(effect_id).pos)
		}
	}
	if node.children_count > 1 {
		message_id := tc.a.child(&node, 1)
		tc.check_node(message_id)
		tc.fn_context.unsafe_reference_alias_owners = unsafe_alias_state.clone()
		message_type := tc.resolve_type(message_id)
		if !unalias_type(message_type).is_string() {
			tc.record_error_at(.condition_mismatch, 'assert allows only a single string as its second argument, but found `${tc.diagnostic_expr_type_name(message_id, message_type)}` instead', message_id, tc.a.node(message_id).pos)
		}
	}
	condition_type := if tc.expr_has_multi_match_member_error(condition_id) {
		builtin_void_type
	} else {
		tc.resolve_type(condition_id)
	}
	if tc.expr_contains_invalid_variable_error(condition_id)
		|| tc.expr_contains_unknown_enum_error(condition_id) {
		tc.record_error_at(.condition_mismatch, 'assert can be used only with `bool` expressions, but found `void` instead', condition_id, tc.assert_condition_diagnostic_pos(condition_id))
		return
	}
	if condition_type is Unknown {
		if condition_type.reason != 'invalid variable'
			&& !tc.expr_contains_invalid_variable_binding(condition_id) {
			return
		}
		tc.record_error_at(.condition_mismatch, 'assert can be used only with `bool` expressions, but found `void` instead', condition_id, tc.assert_condition_diagnostic_pos(condition_id))
		return
	}
	if unalias_type(condition_type).source_type_id() == flat.source_type_bool
		|| tc.translated_condition_compatible(condition_id, condition_type) {
		return
	}
	clean_condition := unalias_type(condition_type)
	condition_name := if clean_condition is OptionType
		&& unalias_type(clean_condition.base_type).source_type_id() == flat.source_type_bool {
		'bool'
	} else {
		condition_type.name()
	}
	tc.record_error_at(.condition_mismatch, 'assert can be used only with `bool` expressions, but found `${condition_name}` instead', condition_id, tc.assert_condition_diagnostic_pos(condition_id))
}

fn (tc &TypeChecker) expr_contains_unknown_enum_error(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if tc.errors.any(it.node == id && it.msg.starts_with('unknown enum `')) {
		return true
	}
	for i in 0 .. node.children_count {
		if tc.expr_contains_unknown_enum_error(tc.a.child(node, i)) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) expr_contains_invalid_variable_error(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if tc.errors.any(it.node == id && (it.msg.starts_with('invalid variable `')
		|| it.msg.starts_with('undefined ident:') || it.msg.starts_with('undefined variable:'))) {
		return true
	}
	for i in 0 .. node.children_count {
		if tc.expr_contains_invalid_variable_error(tc.a.child(node, i)) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) expr_has_multi_match_member_error(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	root := tc.a.node(id)
	return tc.errors.any(it.pos.id == root.pos.id && it.pos.offset >= root.pos.offset
		&& it.pos.end <= root.pos.end && (it.msg.contains(' has no field or method `')
		|| it.msg.starts_with('unknown method: `') || (it.msg.starts_with('field `')
		&& it.msg.contains(' does not exist or have the same type in these sumtype `'))))
}

fn (tc &TypeChecker) expr_contains_multi_pattern_subject_member(id flat.NodeId) bool {
	// A subject is named by a match branch with several patterns above the
	// member, in the function's node range.
	if tc.fn_range_lacks_multi_pattern_match(int(id)) {
		return false
	}
	return tc.expr_contains_multi_pattern_subject_member_walk(id)
}

fn (tc &TypeChecker) expr_contains_multi_pattern_subject_member_walk(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .selector && node.children_count > 0
		&& tc.ident_is_multi_pattern_match_subject(tc.a.child(node, 0)) {
		return true
	}
	for i in 0 .. node.children_count {
		if tc.expr_contains_multi_pattern_subject_member_walk(tc.a.child(node, i)) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) assert_condition_diagnostic_pos(condition_id flat.NodeId) token.Pos {
	condition := tc.a.nodes[int(condition_id)]
	file := tc.a.source_files[condition.pos.id] or { return condition.pos }
	source := tc.source_texts_by_file[file.name] or { return condition.pos }
	position := file.position(condition.pos)
	line_start := file.line_start(position.line)
	line_end := source.index_after('\n', line_start) or { source.len }
	if line_start < line_end {
		line := source[line_start..line_end]
		assert_relative := line.index('assert ') or { return condition.pos }
		start := line_start + assert_relative + 'assert '.len
		end := line_start + line.trim_right(' \t\r\n').len
		return token.new_span(condition.pos.id, start, end)
	}
	return condition.pos
}

fn valid_utf8_string(value string) bool {
	mut i := 0
	for i < value.len {
		first := value[i]
		if first < 0x80 {
			i++
			continue
		}
		mut continuation_count := 0
		mut second_min := u8(0x80)
		mut second_max := u8(0xbf)
		if first >= 0xc2 && first <= 0xdf {
			continuation_count = 1
		} else if first >= 0xe0 && first <= 0xef {
			continuation_count = 2
			if first == 0xe0 {
				second_min = 0xa0
			} else if first == 0xed {
				second_max = 0x9f
			}
		} else if first >= 0xf0 && first <= 0xf4 {
			continuation_count = 3
			if first == 0xf0 {
				second_min = 0x90
			} else if first == 0xf4 {
				second_max = 0x8f
			}
		} else {
			return false
		}
		if i + continuation_count >= value.len {
			return false
		}
		second := value[i + 1]
		if second < second_min || second > second_max {
			return false
		}
		for j in 2 .. continuation_count + 1 {
			if value[i + j] < 0x80 || value[i + j] > 0xbf {
				return false
			}
		}
		i += continuation_count + 1
	}
	return true
}

fn (tc &TypeChecker) string_literal_source_is_valid_utf8(pos token.Pos) bool {
	file := tc.a.source_files[pos.id] or { return true }
	source := tc.source_texts_by_file[file.name] or { return true }
	if pos.offset < 0 || pos.end > source.len || pos.offset >= pos.end {
		return true
	}
	return valid_utf8_string(source[pos.offset..pos.end])
}

fn (tc &TypeChecker) string_literal_diagnostic_pos(node flat.Node) token.Pos {
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	start := int_max(0, int_min(node.pos.offset, source.len))
	if start >= source.len || source[start] !in [`'`, `"`] {
		return node.pos
	}
	quote := source[start]
	mut i := start + 1
	for i < source.len {
		if source[i] == `\\` {
			i += 2
			continue
		}
		if source[i] == quote {
			return token.new_span(node.pos.id, start, i + 1)
		}
		if source[i] == `\n` {
			break
		}
		i++
	}
	return node.pos
}

fn (tc &TypeChecker) string_interpolation_expr_pos(expr_id flat.NodeId) token.Pos {
	expr := tc.a.nodes[int(expr_id)]
	if expr.kind == .call && expr.children_count > 0 {
		callee := tc.a.child_node(&expr, 0)
		if callee.kind == .selector {
			return tc.method_call_name_pos(expr, callee)
		}
	}
	file := tc.a.source_files[expr.pos.id] or { return expr.pos }
	source := tc.source_texts_by_file[file.name] or { return expr.pos }
	mut start := int_max(0, expr.pos.offset)
	mut end := int_min(expr.pos.end, source.len)
	if start + 3 <= end && source[start] in [`'`, `"`] && source[start + 1] == `$`
		&& source[start + 2] == `{` {
		start += 2
	} else if start + 2 <= end && source[start] == `$` && source[start + 1] == `{` {
		start += 2
	}
	if start < end && source[end - 1] == `}` {
		end--
	}
	return token.new_span(expr.pos.id, start, end)
}

fn (mut tc TypeChecker) check_string_interpolation_format(id flat.NodeId, node flat.Node, expr_id flat.NodeId) {
	fmt := node.typ_text()
	if fmt.len == 0 {
		return
	}
	mut letters := []u8{}
	mut paren_depth := 0
	mut invalid_idx := -1
	for i, ch in fmt {
		if ch == `(` {
			paren_depth++
			continue
		}
		if ch == `)` {
			if paren_depth > 0 {
				paren_depth--
				continue
			}
			invalid_idx = i
			break
		}
		if paren_depth > 0 {
			continue
		}
		if (ch >= `a` && ch <= `z`) || (ch >= `A` && ch <= `Z`) {
			letters << ch
		} else if ch != `-` && ch != `+` && ch != `.` && !(ch >= `0` && ch <= `9`) {
			// Flags outside parentheses are limited to `-`, `0`/`+` padding and
			// the `+` sign flag; anything else (e.g. `>`, `<`, `^`, fill
			// characters) was silently ignored by the backends.
			invalid_idx = i
			break
		}
	}
	if invalid_idx >= 0 {
		bad := fmt[invalid_idx]
		bad_pos := token.new_span(node.pos.id, node.pos.offset + invalid_idx, node.pos.offset +
			invalid_idx + 1)
		tc.record_error_at(.call_arg_mismatch, 'unknown character `${bad.ascii_str()}` in the format of a string interpolation', id, bad_pos)
		return
	}
	if paren_depth > 0 {
		tc.record_error_at(.call_arg_mismatch, 'unclosed `(` in the format of a string interpolation', id, node.pos)
		return
	}
	if letters.len > 1 {
		tc.record_error_at(.call_arg_mismatch, 'format specifier may only be one letter', id, node.pos)
		return
	}
	if letters.len == 0 {
		return
	}
	spec := letters[0]
	spec_pos := token.new_span(node.pos.id, node.pos.end - 1, node.pos.end)
	known := spec in [`d`, `u`, `x`, `X`, `o`, `b`, `c`, `s`, `S`, `e`, `E`, `f`, `F`, `g`, `G`,
		`r`, `R`, `p`]
	if !known {
		tc.record_error_at(.call_arg_mismatch, 'unknown format specifier `${spec.ascii_str()}`', id, spec_pos)
	}
	actual := tc.resolve_type(expr_id)
	mut clean := unalias_type(actual)
	if clean is Pointer && spec != `p` {
		clean = unalias_type(clean.base_type)
	}
	if fmt.contains('.') && !clean.is_float() {
		tc.record_error_at(.call_arg_mismatch, 'precision specification only valid for float types', id, spec_pos)
		return
	}
	mut allowed := false
	if spec == `p`
		&& (unalias_type(actual) is Pointer || tc.mut_param_expr_base(expr_id, actual) != none
			|| (tc.a.node(expr_id).kind == .ident
				&& tc.current_fn_param_is_mut_receiver(tc.a.node(expr_id).value))) {
		allowed = true
	} else if actual.source_type_id() == flat.source_type_voidptr && spec in [`x`, `X`] {
		allowed = true
	} else if spec in [`s`, `S`] && unalias_type(actual) is Pointer {
		allowed = true
	} else if spec in [`s`, `S`] && actual is Alias {
		allowed = true
	} else if clean.is_string() {
		allowed = spec in [`s`, `S`, `r`, `R`]
	} else if clean.is_float() {
		allowed = spec in [`e`, `E`, `f`, `F`, `g`, `G`]
	} else if clean.is_integer() {
		is_unsigned := if clean is Primitive { clean.props.has(.unsigned) } else { clean is USize }
		allowed = if is_unsigned {
			spec in [`u`, `x`, `X`, `o`, `b`, `c`]
		} else {
			spec in [`d`, `x`, `X`, `o`, `b`, `c`]
		}
	} else if spec in [`s`, `S`] {
		// Composite values use their generated/custom `str()` representation. Match
		// V1, where width/alignment with `s` is valid for arrays, maps, structs,
		// interfaces, sum types, options/results, and function values.
		allowed = clean !is Void && clean !is Char
	}
	if !allowed {
		actual_name := if tc.a.node(expr_id).kind == .none_expr { 'none' } else { actual.name() }
		tc.record_error_at(.call_arg_mismatch, 'illegal format specifier `${spec.ascii_str()}` for type `${actual_name}`', id, spec_pos)
	}
}

fn (mut tc TypeChecker) check_prefix_expr(id flat.NodeId, node flat.Node) {
	if node.children_count == 0 {
		return
	}
	if cast := tc.translated_pointer_cast_node(id, node) {
		tc.check_cast_expr(id, cast)
		tc.remember_expr_type(id, tc.parse_type(cast.source_value_id()))
		tc.remember_resolved_call(tc.a.child(&node, 0), cast.value_text())
		return
	}
	child_id := tc.a.child(&node, 0)
	child := tc.a.node(child_id)
	if node.op == .minus && child.kind == .int_literal {
		tc.check_untyped_integer_literal_overflow(id)
	}
	if node.value == 'unexpected_amp' {
		tc.record_error_at(.assignment_mismatch, 'unexpected `&`, expecting expression', id, node.pos)
		return
	}
	if node.op == .amp && child.kind == .nil_literal {
		tc.record_error_at(.assignment_mismatch, 'invalid operation: cannot take address of nil', id, tc.address_operator_pos(id))
		return
	}
	if node.op == .amp && child.kind == .struct_init {
		// `&T{}` is always a heap allocation.
		tc.warn_alloc('struct on the heap', id, node.pos)
	}
	if node.op == .amp && child.kind == .paren && child.children_count == 1 {
		inner := tc.a.child_node(child, 0)
		if inner.kind == .struct_init {
			tc.record_notice_at(.assignment_mismatch, 'unnecessary `()`, use `&${inner.value_text()}{....}` instead of `&(${inner.value_text()}{....})`', child_id, child.pos)
		}
	}
	if node.op == .amp && tc.address_operand_is_method_value(child_id) {
		display := strip_redundant_outer_parens(tc.source_text_for_node(child_id))
		tc.record_error_at(.assignment_mismatch, 'cannot take the address of ${display}', id, tc.address_operator_pos(id))
		return
	}
	if node.op == .amp && child.kind == .cast_expr && child.children_count == 1
		&& tc.expr_tail_is_nil(tc.a.child(child, 0))
		&& (tc.unsafe_depth > 0 || tc.expr_is_inside_unsafe_block(id)) {
		// A qualified null pointer cast such as `&os.Process(nil)` is parsed as
		// address-of a value cast. It has the same semantics as the direct
		// pointer cast used for unqualified types.
		return
	}
	tc.check_node(child_id)
	child_type := unalias_type(tc.resolve_type(child_id))
	if child_type is Unknown {
		return
	}
	if child_type is Void && tc.expr_subtree_has_error(child_id) {
		tc.register_synth_type(id, builtin_void_type)
		return
	}
	$if ownership ? {
		if node.op == .amp && child_type is String {
			tc.check_ownership_addressed_string_range(id, child_id)
		}
	}
	if node.op == .amp && tc.node_source_starts_with(id, '&') && tc.unsafe_depth == 0
		&& !tc.expr_is_inside_unsafe_block(id) && !tc.node_is_c_source(id) {
		if fixed_array_id := tc.fixed_array_reference_ident(child_id) {
			if tc.fixed_array_reference_has_static_storage(fixed_array_id) {
				// Fixed-array globals and constants have static storage, so pointers to their
				// elements do not escape a stack allocation.
			} else if tc.fixed_array_reference_is_call_borrow(id) {
				// A pointer into a fixed array can be borrowed for the duration of
				// a direct call; only storing or returning it risks escaping.
			} else {
				name := tc.a.node(fixed_array_id).value
				tc.record_error_at(.assignment_mismatch, 'cannot reference fixed array `${name}` outside `unsafe` blocks as it is supposed to be stored on stack', fixed_array_id, tc.node_value_diagnostic_pos(fixed_array_id))
				return
			}
		}
	}
	if node.op == .arrow {
		channel_type := unalias_and_unwrap_pointer_type(child_type)
		if channel_type !is Channel {
			tc.record_error_at(.assignment_mismatch, 'operator `<-` can only be used with `chan` types, but the value after `<-` is of type `${child_type.name()}` instead', id, tc.prefix_operator_pos(id, '<-'))
		}
		return
	}
	if node.op in [.plus, .minus] && !infix_power_type_is_numeric(child_type)
		&& !tc.prefix_wraps_numeric_literal_str_call(child)
		&& !(tc.node_is_in_translated_file(child_id) && translated_numeric_type(child_type)) {
		op := if node.op == .minus { '-' } else { '+' }
		tc.record_error_at(.assignment_mismatch, 'operator `${op}` can only be used with numeric types, but the value after `${op}` is of type `${child_type.name()}` instead', id, tc.prefix_operator_pos(id, op))
		return
	}
	if node.op == .bit_not && child_type is Enum
		&& !tc.node_is_in_translated_file(child_id) {
		if !child_type.is_flag {
			tc.record_error_at(.assignment_mismatch, 'operator `~` can only be used with `@[flag]` tagged enums', id, tc.prefix_operator_pos(id, '~'))
		}
		return
	}
	if node.op == .bit_not && !child_type.is_integer()
		&& !(tc.node_is_in_translated_file(child_id) && translated_integer_type(child_type)) {
		tc.record_error_at(.assignment_mismatch, 'operator `~` can only be used with integer types, but the value after `~` is of type `${tc.diagnostic_expr_type_name(child_id, child_type)}` instead', id, tc.prefix_operator_pos(id, '~'))
		return
	}
	implicit_bool_pointer := child_type is Pointer
		&& tc.type_compatible(child_type.base_type, builtin_bool_type)
	if node.op == .not && !tc.type_compatible(child_type, builtin_bool_type) && !implicit_bool_pointer
		&& !tc.translated_condition_compatible(child_id, child_type) {
		tc.record_error_at(.assignment_mismatch, 'operator `!` can only be used with bool types, but the value after `!` is of type `${tc.diagnostic_expr_type_name(child_id, child_type)}` instead', id, tc.prefix_operator_pos(id, '!'))
		return
	}
	implicit_mut_pointer := tc.mut_param_expr_base(child_id, child_type) != none
	if node.op == .mul && child_type !is Pointer && child_type !is OptionType
		&& !implicit_mut_pointer {
		tc.record_error_at(.assignment_mismatch, 'invalid indirect of `${child_type.name()}`, the type `${child_type.name()}` is not a pointer', id, tc.prefix_operator_pos(id, '*'))
		return
	}
	if node.op == .mul && child_type is Pointer {
		if child.kind == .nil_literal {
			tc.record_error_at(.assignment_mismatch, 'cannot deference a `nil` pointer', child_id, child.pos)
			return
		}
		if tc.pointer_diagnostic_binding_type_id(child_id, child_type) == flat.source_type_nil {
			tc.record_error_at(.assignment_mismatch, 'cannot deference a `nil` pointer', id, tc.node_value_diagnostic_pos(child_id))
			return
		}
		if unalias_type(child_type.base_type) is Void {
			tc.record_error_at(.assignment_mismatch, 'cannot dereference to void', id, tc.prefix_operator_pos(id, '*'))
			return
		}
	}
	if node.op == .mul && child_type is OptionType {
		payload := unalias_type(child_type.base_type)
		if payload is Pointer {
			child_text := tc.source_text_for_node(child_id)
			tc.record_error_at(.assignment_mismatch, 'type `?${payload.base_type.name()}` is an Option, it must be unwrapped first; use `*${child_text}?` to do it', child_id, tc.node_value_diagnostic_pos(child_id))
			tc.register_synth_type(id, Type(OptionType{
				base_type: payload.base_type
			}))
			return
		}
	}
	mut address_child := tc.a.nodes[int(child_id)]
	for address_child.kind in [.paren, .postfix] && address_child.children_count > 0 {
		address_child = *tc.a.child_node(&address_child, 0)
	}
	if node.op == .amp && child.kind == .prefix && child.op == .amp {
		if tc.expr_subtree_has_error(child_id) {
			return
		}
		tc.record_error_at(.assignment_mismatch, 'unexpected `&`, expecting expression', child_id, token.new_span(child.pos.id, child.pos.offset, child.pos.offset + 1))
		return
	}
	if node.op == .amp && address_child.kind == .prefix && address_child.op == .amp {
		tc.record_error_at(.assignment_mismatch, 'cannot take the address of this expression', id, token.new_span(address_child.pos.id, address_child.pos.offset, address_child.pos.offset + 1))
		return
	}
	if node.op == .amp && address_child.kind == .selector && address_child.children_count > 0 {
		selector_base_id := tc.a.child(&address_child, 0)
		selector_base := tc.a.node(selector_base_id)
		if selector_base.kind in [.int_literal, .float_literal, .bool_literal, .char_literal,
			.string_literal, .string_interp] {
			operator_pos := tc.address_operator_pos(id)
			tc.record_error_at(.assignment_mismatch, 'cannot take the address of a literal value', id, token.new_span(node.pos.id, operator_pos.offset, address_child.pos.end))
			return
		}
		if declared := tc.selector_declared_value_type(address_child) {
			if unalias_type(declared) is OptionType {
				tc.record_error_at(.assignment_mismatch, 'cannot take the address of an Option field', id, node.pos)
				return
			}
		}
		if selector_base.kind == .struct_init {
			tc.record_error_at(.assignment_mismatch, 'should not create object instance on the heap to simply access a member', id, node.pos)
			return
		}
	}
	if node.op == .amp && address_child.kind == .index && address_child.children_count > 0 {
		base_id := tc.a.child(&address_child, 0)
		raw_base_type := tc.resolve_type(base_id)
		base_pointer_depth, base_type := type_pointer_depth_and_base(raw_base_type)
		if base_type is Map && tc.unsafe_depth == 0 && !tc.expr_is_inside_unsafe_block(id) {
			tc.record_error_at(.assignment_mismatch, 'cannot take the address of map values outside `unsafe`', child_id, tc.index_brackets_pos(address_child))
			return
		}
		base := tc.a.node(base_id)
		// Like V1, translated files take the address of a global array's elements
		// outside `unsafe` (C translated by c2v: `&sqlite3_str_binary[0]`).
		if raw_base_type !is Alias && base_type is Array
			&& unalias_type(base_type.elem_type) !is Pointer
			&& base.kind == .ident
			&& (base_pointer_depth > 0 || tc.ident_is_mutable_lvalue(base.value))
			&& !(tc.node_is_in_translated_file(id) && tc.ident_is_global_binding(base.value))
			&& tc.unsafe_depth == 0 && !tc.expr_is_inside_unsafe_block(id) {
			tc.record_error_at(.assignment_mismatch, 'cannot take the address of mutable array elements outside unsafe blocks', child_id, tc.index_brackets_pos(address_child))
			return
		}
	}
	if node.op == .amp && tc.unsafe_depth == 0 && !tc.expr_is_inside_unsafe_block(id)
		&& tc.address_path_contains_map_index(child_id) {
		tc.record_error_at(.assignment_mismatch, 'cannot take the address of map values outside `unsafe`', id, tc.address_operator_pos(id))
		return
	}
	if node.op == .amp && (tc.unsafe_depth > 0 || tc.expr_is_inside_unsafe_block(id))
		&& tc.address_path_contains_map_index(child_id) {
		return
	}
	if node.op == .amp && tc.pointer_to_array_reinterpret_cast(child_id) {
		return
	}
	if node.op == .amp && address_child.kind == .cast_expr
		&& tc.unsafe_struct_pointer_cast(address_child) {
		return
	}
	if node.op == .amp && address_child.kind == .cast_expr
		&& unalias_type(tc.parse_type(address_child.source_value_id())) is Interface {
		return
	}
	if node.op == .amp && address_child.kind == .as_expr {
		// An interface `as` expression yields a concrete temporary. The transform
		// pass materializes it before taking the address.
		return
	}
	if node.op == .amp && address_child.kind in [.array_literal, .array_init, .map_init] {
		return
	}
	if node.op == .amp && address_child.kind == .index && address_child.value == 'range' {
		// A slice expression produces an array value. Transform materializes that
		// value before taking its address, matching V1's `&array[lo..hi]` behavior.
		return
	}
	if node.op == .amp && address_child.kind == .or_expr && tc.unsafe_depth > 0
		&& address_child.children_count > 0 {
		source := tc.a.child_node(&address_child, 0)
		if source.kind == .index && source.children_count > 0
			&& unalias_and_unwrap_pointer_type(tc.resolve_type(tc.a.child(source, 0))) is Map {
			return
		}
	}
	if node.op == .amp && child_type is Struct && tc.source_text_for_node(child_id).contains('{') {
		return
	}
	if node.op == .amp && ((address_child.kind == .postfix && address_child.value == '?')
		|| (address_child.kind == .or_expr && address_child.value == '?')) {
		return
	}
	if node.op != .amp || tc.expr_can_take_address(child_id)
		|| address_child.kind in [.struct_init, .assoc]
		|| (tc.node_is_c_source(id) && address_child.kind in [.selector, .index]) {
		return
	}
	display := strip_redundant_outer_parens(tc.source_text_for_node(child_id))
	tc.record_error_at(.assignment_mismatch, 'cannot take the address of ${display}', id, tc.address_operator_pos(id))
}

// voidptr_cast_needs_unsafe reports whether a cast from voidptr outside `unsafe` is
// warned about. Like V1, that is only a cast of a variable or of another cast to an
// explicit `&T`, where `T` is not a struct or an interface: `&u8(buf)` warns, while
// `&u8(obj.data)`, `&u64(alloc())`, `charptr(buf)` and `&Node(buf)` do not.
fn (tc &TypeChecker) voidptr_cast_needs_unsafe(child_id flat.NodeId, target_name_id u32, target_base Type) bool {
	if !flat.source_type_shape(target_name_id).has(.pointer) {
		return false
	}
	clean_base := unalias_type(target_base)
	if clean_base is Struct || clean_base is Interface {
		return false
	}
	// Parentheses do not change the operand: `&u32((ptr))` warns like `&u32(ptr)`.
	return tc.a.node(tc.unwrap_paren_expr_id(child_id)).kind in [.ident, .cast_expr]
}

fn (tc &TypeChecker) fixed_array_reference_is_call_borrow(id flat.NodeId) bool {
	mut current := id
	for _ in 0 .. 64 {
		if tc.expr_is_direct_call_argument(current) {
			return true
		}
		parent_id := tc.direct_parent_id(current)
		if !tc.valid_node_id(parent_id) {
			return false
		}
		parent := tc.a.node(parent_id)
		// A branch value of an `if`/`match` that is itself the call argument, e.g.
		// `f(if c { &buf[0] } else { unsafe { nil } })`, is also only borrowed.
		if parent.kind in [.expr_stmt, .block, .if_expr, .match_branch, .match_stmt]
			&& tc.expr_is_value_tail_of(parent_id, current) {
			current = parent_id
			continue
		}
		// Like V1, a cast such as `voidptr(&buf[0])` or `u64(&buf[0]) + 8` that
		// goes straight into a call is still only a borrow for that call, and so
		// is a comparison such as `voidptr(&buf[0]) == p`, whose bool result
		// cannot carry the pointer anywhere.
		if parent.kind != .paren && parent.kind != .cast_expr
			&& !(parent.kind == .infix && parent.op in [.plus, .minus, .eq, .ne, .lt, .gt, .le,
				.ge]) {
			return false
		}
		current = parent_id
	}
	return false
}

fn (tc &TypeChecker) fixed_array_reference_has_static_storage(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	name := tc.a.node(id).value
	if owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(name)) {
		if !tc.binding_owner_is_file_scope(owner) {
			return false
		}
	}
	if tc.ident_is_global_binding(name) {
		return true
	}
	qname := tc.shadowed_builtin_const_key(name) or { tc.qualify_name(name) }
	typ := tc.const_types[qname] or { tc.const_types[name] or { return false } }
	return typ is ArrayFixed
}

fn (tc &TypeChecker) prefix_wraps_numeric_literal_str_call(node flat.Node) bool {
	if node.kind != .call || node.children_count != 1 {
		return false
	}
	callee := tc.a.child_node(&node, 0)
	if callee.kind != .selector || callee.value != 'str' || callee.children_count != 1 {
		return false
	}
	receiver := tc.a.child_node(callee, 0)
	return receiver.kind in [.int_literal, .float_literal]
}

fn (tc &TypeChecker) unsafe_struct_pointer_cast(node flat.Node) bool {
	if node.kind != .cast_expr || node.children_count == 0 {
		return false
	}
	if struct_type_from_type(tc.parse_type(node.source_value_id())) == none {
		return false
	}
	child_id := tc.a.child(&node, 0)
	if tc.unsafe_depth == 0 && !tc.expr_is_inside_unsafe_block(tc.direct_parent_id(child_id))
		&& !tc.expr_is_unsafe_nil(child_id) {
		return false
	}
	return true
}

fn (tc &TypeChecker) pointer_to_array_reinterpret_cast(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind != .cast_expr || node.children_count == 0 {
		return false
	}
	target := unalias_type(tc.parse_type(node.source_value_id()))
	if target !is Array && target !is ArrayFixed {
		return false
	}
	actual := unalias_type(tc.resolve_type(tc.a.child(node, 0)))
	if actual !is Pointer {
		return false
	}
	actual_pointer := actual as Pointer
	return unalias_type(actual_pointer.base_type).source_type_id() == target.source_type_id()
}

fn (tc &TypeChecker) fixed_array_reference_ident(id flat.NodeId) ?flat.NodeId {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind in [.paren, .index] && node.children_count > 0 {
		return tc.fixed_array_reference_ident(tc.a.child(node, 0))
	}
	if node.kind != .ident {
		return none
	}
	raw := tc.resolve_type(id)
	candidate := if raw is Pointer {
		raw.base_type
	} else {
		unalias_type(raw)
	}
	if unalias_type(candidate) is ArrayFixed {
		return id
	}
	return none
}

fn (tc &TypeChecker) address_path_contains_map_index(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind !in [.index, .selector, .paren, .or_expr] || node.children_count == 0 {
		return false
	}
	base_id := tc.a.child(node, 0)
	if node.kind == .index {
		base_type := unalias_and_unwrap_pointer_type(tc.resolve_type(base_id))
		if base_type is Map {
			return true
		}
	}
	return tc.address_path_contains_map_index(base_id)
}

fn (tc &TypeChecker) infix_is_or_expr_source(id flat.NodeId) bool {
	mut current_id := id
	for {
		parent_id := tc.direct_parent_id(current_id)
		if !tc.valid_node_id(parent_id) {
			return false
		}
		parent := tc.a.node(parent_id)
		if parent.children_count == 0 || tc.a.child(parent, 0) != current_id {
			return false
		}
		if parent.kind == .or_expr {
			return true
		}
		if parent.kind !in [.paren, .expr_stmt] {
			return false
		}
		current_id = parent_id
	}
	return false
}

fn strip_redundant_outer_parens(text string) string {
	mut clean := text.trim_space()
	for clean.len >= 2 && clean[0] == `(` && clean[clean.len - 1] == `)` {
		mut depth := 0
		mut encloses_all := true
		for i, ch in clean {
			if ch == `(` {
				depth++
			} else if ch == `)` {
				depth--
				if depth == 0 && i != clean.len - 1 {
					encloses_all = false
					break
				}
			}
		}
		if !encloses_all || depth != 0 {
			break
		}
		clean = clean[1..clean.len - 1].trim_space()
	}
	return clean
}

fn (tc &TypeChecker) address_operand_is_method_value(id flat.NodeId) bool {
	mut operand_id := id
	for tc.valid_node_id(operand_id) {
		operand := tc.a.node(operand_id)
		if operand.kind != .paren || operand.children_count == 0 {
			break
		}
		operand_id = tc.a.child(operand, 0)
	}
	if !tc.valid_node_id(operand_id) {
		return false
	}
	if tc.source_text_for_node(operand_id).contains('{') {
		return false
	}
	selector := tc.a.node(operand_id)
	if selector.kind != .selector || selector.children_count == 0 {
		return false
	}
	if tc.selector_declared_value_type(selector) != none {
		return false
	}
	base_type := unalias_and_unwrap_pointer_type(tc.resolve_type(tc.a.child(selector, 0)))
	type_name := resolve_type_name_for_method(base_type)
	if type_name == 0 {
		return false
	}
	method_name := '${flat.source_type_name(type_name)}.${selector.value}'
	return method_name in tc.fn_ret_types || tc.cached_c_name(method_name) in tc.fn_ret_types
}

fn (tc &TypeChecker) index_brackets_pos(node flat.Node) token.Pos {
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	start := int_max(0, node.pos.offset)
	end := int_min(node.pos.end, source.len)
	if start < end {
		if open_relative := source[start..end].last_index('[') {
			open := start + open_relative
			if close_relative := source[open..end].index(']') {
				return token.new_span(node.pos.id, open, open + close_relative + 1)
			}
		}
	}
	return node.pos
}

fn (tc &TypeChecker) invalid_address_expr_pos(id flat.NodeId) token.Pos {
	if !tc.valid_node_id(id) {
		return token.Pos{}
	}
	mut node := tc.a.nodes[int(id)]
	if node.kind == .paren && node.children_count > 0 {
		node = *tc.a.child_node(&node, 0)
	}
	if node.kind == .prefix && node.op == .amp {
		file := tc.a.source_files[node.pos.id] or { return node.pos }
		source := tc.source_texts_by_file[file.name] or { return node.pos }
		start := int_max(0, node.pos.offset)
		end := int_min(node.pos.end, source.len)
		if start < end {
			if relative := source[start..end].index('&') {
				op_start := start + relative
				return token.new_span(node.pos.id, op_start, op_start + 1)
			}
		}
	}
	return node.pos
}

fn (mut tc TypeChecker) check_ownership_array_spread_clone(id flat.NodeId, node flat.Node) {
	mut has_spread := false
	for i in 0 .. node.children_count {
		child := tc.a.child_node(&node, i)
		if child.kind == .prefix && child.value == '...' && child.children_count > 0 {
			has_spread = true
			break
		}
	}
	if !has_spread {
		return
	}
	array_type := array_type_from_receiver(tc.resolve_type(id)) or { return }
	if bad_type := tc.ownership_default_clone_missing_method(array_type.elem_type) {
		tc.record_error(.call_arg_mismatch, 'cannot clone array spread elements: `${bad_type}` requires ownership destruction but has no `clone()` method', id)
	}
}

fn (mut tc TypeChecker) check_ownership_map_spread_clone(id flat.NodeId, node flat.Node) {
	if node.children_count == 0 {
		return
	}
	first := tc.a.child_node(&node, 0)
	if first.kind != .prefix || first.value != '...' || first.children_count == 0 {
		return
	}
	map_type := map_type_from_receiver(tc.resolve_type(id)) or { return }
	if bad_type := tc.ownership_default_clone_missing_method(map_type.key_type) {
		tc.record_error(.call_arg_mismatch, 'cannot clone map spread keys: `${bad_type}` requires ownership destruction but has no `clone()` method', id)
	}
	if bad_type := tc.ownership_default_clone_missing_method(map_type.value_type) {
		tc.record_error(.call_arg_mismatch, 'cannot clone map spread values: `${bad_type}` requires ownership destruction but has no `clone()` method', id)
	}
}

fn (tc &TypeChecker) translated_pointer_cast_node(id flat.NodeId, node flat.Node) ?flat.Node {
	if node.op != .amp || node.children_count != 1 {
		return none
	}
	call_id := tc.a.child(&node, 0)
	call := tc.a.node(call_id)
	if call.kind != .call {
		return none
	}
	type_name_id := tc.translated_named_cast_call_name_id(id, *call) or { return none }
	return flat.Node{
		...node
		kind:           .cast_expr
		value:          ''
		source_value:   flat.source_type_composition_one(.pointer, type_name_id)
		children_start: call.children_start + 1
		children_count: 1
	}
}

fn (mut tc TypeChecker) check_cast_expr(id flat.NodeId, node flat.Node) {
	if node.children_count == 0 {
		return
	}
	child_id := tc.a.child(&node, 0)
	target := tc.parse_type(node.source_value_id())
	cast_child := tc.a.node(child_id)
	if cast_child.kind == .empty {
		// `Type()` has no value to check; it is reported below, after the target type.
	} else if cast_child.kind in [.array_literal, .array_init]
		&& array_like_elem_type(unalias_type(target)) != none {
		tc.annotate_expected_expr(child_id, unalias_type(target))
		tc.check_node_with_expected_context(child_id, unalias_type(target))
	} else if cast_child.kind == .postfix && cast_child.op == .not
		&& cast_child.children_count == 1
		&& tc.a.node(tc.a.child(cast_child, 0)).kind == .array_literal
		&& unalias_type(target) is ArrayFixed {
		// `[2]u8([1, 2]!)` types the fixed array literal as the target, as
		// `[]u8([1, 2])` does for a dynamic one.
		tc.check_node_with_expected_context(child_id, unalias_type(target))
	} else if cast_child.kind == .struct_init
		&& tc.is_contextual_anonymous_struct_literal(cast_child.source_value_id())
		&& tc.anonymous_struct_literal_compatible(cast_child, unalias_type(target)) {
		// An alias cast supplies the otherwise unnamed struct literal's shape:
		// `AliasToAnon(struct { ... })` initializes the alias target directly.
		tc.check_node_with_expected_context(child_id, unalias_type(target))
	} else if cast_child.kind == .enum_val && unalias_type(target) is Enum {
		// A short enum value takes its type from the cast target. This also applies
		// when the target is an alias, e.g. `EnumAlias(.value)`.
		_ = tc.resolve_expr(child_id, unalias_type(target))
	} else if cast_child.kind == .or_expr {
		tc.check_node_with_expected_context(child_id, target)
	} else {
		tc.check_node(child_id)
	}
	// Canonical primitive spellings without generic declarations need only range checks.
	// Retain literal checking above and the same integer range diagnostic below.
	if cast_child.kind in [.int_literal, .float_literal] && cast_child.children_count == 0
		&& target is Primitive && !target.props.has(.boolean)
		&& !tc.node_is_from_translated_file(node) {
		canonical_numeric_target := if target.props.has(.integer) {
			target.size in [u8(8), 16, 32, 64]
				|| (target.size == 0 && !target.props.has(.unsigned))
		} else {
			target.props.has(.float) && target.size in [u8(32), 64]
		}
		if canonical_numeric_target && target.source_type_id() == node.source_value_id()
			&& node.source_value_id() !in tc.sum_generic_params && node.source_value_id() !in tc.interface_generic_params {
			literal_type := tc.resolve_type(child_id)
			if literal_type is Primitive && !literal_type.props.has(.boolean)
				&& (literal_type.props.has(.integer) || literal_type.props.has(.float)) {
				tc.check_integer_literal_cast_overflow(id, node, child_id, target)
				return
			}
		}
	}
	if node.source_value_id() == checker_tail_source_any {
		tc.record_error(.unknown_type, 'cannot use type `any` here', id)
		return
	}
	if generic_name_id := tc.bare_generic_decl_type_name_id(node.source_value_id()) {
		generic_name := flat.source_type_name(generic_name_id)
		qualified := tc.qualify_type_name(generic_name_id)
		sum_params := tc.sum_generic_params[generic_name_id] or {
			tc.sum_generic_params[qualified] or { []u32{} }
		}
		if sum_params.len > 0 {
			tc.record_error_at(.unknown_type, 'generic sumtype `${generic_name}` must specify type parameter, e.g. ${generic_name}[int]', id, node.pos)
			return
		}
		params := tc.interface_generic_params[generic_name_id] or {
			tc.interface_generic_params[qualified] or { []u32{} }
		}
		if params.len > 0 {
			if cast_child.kind == .empty {
				tc.check_cast_without_argument(id, node, target)
				return
			}
			actual := tc.resolve_type(child_id)
			actual_name_id := method_type_name(unwrap_pointer(actual))
			interface_name := if generic_name_id in tc.interface_names {
				generic_name_id
			} else {
				qualified
			}
			for method in tc.interface_abstract_method_names(interface_name) {
				if tc.concrete_method_signature_key(actual_name_id, method) == none {
					tc.record_error_at(.assignment_mismatch, 'can not find method `${method}` on `${flat.source_type_name(actual_name_id).all_after_last('.')}`, needed for interface: `${generic_name.all_after_last('.')}`', id, node.pos)
					return
				}
			}
			tc.record_error_at(.unknown_type, 'could not infer generic type `${flat.source_type_name(params[0])}` in interface `${generic_name}`', id, node.pos)
			return
		}
	}
	generic_name_id := flat.source_type_syntax(node.source_value_id()).unqualified()
	generic_name := flat.source_type_name(generic_name_id)
	target_is_generic_param := flat.source_type_syntax(generic_name_id).bare_generic()
		&& (tc.active_generic_param_id(generic_name_id)
			|| tc.node_has_enclosing_generic_param(id, generic_name)
			|| tc.source_enclosing_fn_has_generic_param(id, generic_name))
	if target is Unknown {
		if target_is_generic_param {
			actual_generic_source := tc.resolve_type(child_id)
			if fn_param_is_voidptr_type(actual_generic_source) {
				tc.record_error_at(.assignment_mismatch, 'cannot cast `voidptr` to struct', id, node.pos)
			}
			return
		}
		tc.record_error_at(.unknown_type, tc.unknown_type_message(node.value_text(), id), id,
			tc.unknown_cast_type_diagnostic_pos(node, node.value_text()))
		return
	}
	if target is Struct && flat.source_type_syntax(node.source_value_id()).named_type() && !tc.type_name_known(node.source_value_id())
		&& !target_is_generic_param {
		tc.record_error_at(.unknown_type, tc.unknown_type_message(node.value_text(), id), id,
			tc.unknown_cast_type_diagnostic_pos(node, node.value_text()))
		return
	}
	if target is Pointer {
		target_base := unalias_type(target.base_type)
		target_base_id := flat.source_type_syntax(node.source_value_id()).pointer_raw_base()
		if (target_base is Struct || target_base is Unknown)
			&& flat.source_type_syntax(target_base_id).named_type() && !tc.type_name_known(target_base_id)
			&& !target_is_generic_param {
			target_base_name := flat.source_type_name(target_base_id)
			tc.record_error_at(.unknown_type, tc.unknown_type_message(target_base_name, id), id,
				tc.unknown_cast_type_diagnostic_pos(node, target_base_name))
			if tc.cast_operand_is_zero(child_id) && tc.unsafe_depth == 0 {
				target_name := if node.value_text().len > 0 {
					node.value_text()
				} else {
					target.name()
				}
				tc.record_error_at(.assignment_mismatch, 'cannot null cast a pointer, use ${target_name}(unsafe { nil })',
					id, tc.cast_expression_diagnostic_pos(node, target_name))
			}
			return
		}
	}
	if target is Alias && target.base_type is OptionType
		&& !flat.source_type_shape(node.source_value_id()).has(.option_type) {
		tc.record_error(.assignment_mismatch, 'alias to Option type requires to be used as Option type (?${node.value_text()}(...))', id)
		return
	}
	if cast_child.kind == .empty {
		tc.check_cast_without_argument(id, node, target)
		return
	}
	actual := tc.resolve_type(child_id)
	if actual is Void {
		tc.record_error_at(.assignment_mismatch, 'expression does not return a value so it cannot be cast', child_id, tc.a.nodes[int(child_id)].pos)
		return
	}
	if node.is_mut && node.source_value_id() == checker_source_u8_reference && actual is String {
		// Production `$embed_file` materializes its internal byte buffer using
		// this parser-marked cast. It is compiler-owned, not a user pointer cast.
		tc.register_synth_type(id, target)
		return
	}
	if target_struct := struct_type_from_type(target) {
		actual_is_voidptr := fn_param_is_voidptr_type(actual)
			|| (tc.expr_tail_is_nil(child_id) && tc.node_source_starts_with(child_id, 'unsafe'))
		if actual_is_voidptr {
			parent_id := tc.direct_parent_id(id)
			if tc.valid_node_id(parent_id) {
				parent := tc.a.node(parent_id)
				if parent.kind == .prefix && parent.op == .amp
					&& (tc.unsafe_depth > 0 || tc.expr_is_inside_unsafe_block(parent_id)
						|| tc.expr_is_unsafe_nil(child_id)) {
					return
				}
			}
			if target is Alias {
				tc.record_error_at(.assignment_mismatch, 'cannot cast `voidptr` to `${target.name()}` (alias to `${target.base_type.name()}`)', id, node.pos)
			} else {
				tc.record_error_at(.assignment_mismatch, 'cannot cast `voidptr` to struct', id, node.pos)
			}
			_ = target_struct
			return
		}
	}
	if unalias_type(target) is OptionType
		&& (actual is None || tc.a.node(child_id).kind == .none_expr) {
		tc.register_synth_type(id, target)
		return
	}
	if is_ierror_type(target) && (actual is None || tc.a.node(child_id).kind == .none_expr) {
		tc.register_synth_type(id, target)
		return
	}
	if actual is None || tc.a.nodes[int(child_id)].kind == .none_expr {
		target_name := if target_fn := fn_type_from_type(target) {
			Type(target_fn).name().replace('fn(', 'fn (')
		} else if node.value_text().len > 0 {
			node.value_text()
		} else {
			target.name()
		}
		tc.record_error_at(.assignment_mismatch, 'cannot cast `none` to `${target_name}`', id, node.pos)
		return
	}
	if actual is OptionType && target !is OptionType && target !is Alias {
		clean_target := unalias_type(target)
		if clean_target !is SumType || !tc.sum_type_contains_variant(clean_target, actual) {
			tc.record_error_at(.assignment_mismatch, 'cannot type cast an Option', id,
				node.pos)
			return
		}
	}
	if target is OptionType {
		clean_payload := unalias_type(target.base_type)
		if clean_payload is SumType {
			clean_actual := unalias_type(actual)
			if (clean_actual is SumType && clean_actual.name_id == clean_payload.name_id)
				|| tc.sum_type_contains_variant(clean_payload, actual)
				|| tc.sum_fn_alias_variant(clean_payload, actual) != none {
				tc.register_synth_type(id, target)
				return
			}
			target_name := '?${target.base_type.name()}'
			tc.record_error_at(.assignment_mismatch, 'cannot cast `${actual.name()}` to `${target_name}`', id, tc.cast_expression_diagnostic_pos(node, target.base_type.name()))
			return
		}
		if actual is OptionType
			&& tc.option_cast_payload_compatible(actual.base_type, target.base_type) {
			tc.register_synth_type(id, target)
			return
		}
		if actual !is OptionType && tc.option_cast_payload_compatible(actual, target.base_type) {
			tc.register_synth_type(id, target)
			return
		}
		if actual is OptionType && clean_payload is Pointer
			&& tc.type_compatible(unalias_type(actual.base_type), unalias_type(clean_payload.base_type)) {
			tc.register_synth_type(id, target)
			return
		}
	}
	if actual is OptionType {
		if tc.option_cast_payload_compatible(actual.base_type, target) {
			tc.register_synth_type(id, target)
			return
		}
		actual_payload := unalias_type(actual.base_type)
		if actual_payload is SumType && tc.sum_type_contains_variant(actual_payload, target) {
			tc.register_synth_type(id, target)
			return
		}
		if target is OptionType {
			clean_target_payload := unalias_type(target.base_type)
			if clean_target_payload is Pointer
				&& tc.type_compatible(actual.base_type, clean_target_payload.base_type) {
				tc.register_synth_type(id, target)
				return
			}
		}
		clean_target := unalias_type(target)
		if clean_target is SumType && tc.sum_type_contains_variant(clean_target, actual) {
			tc.register_synth_type(id, target)
			return
		}
		if target is Alias {
			return
		}
		tc.record_error_at(.assignment_mismatch, 'cannot type cast an Option', id, node.pos)
		return
	}
	if actual is ResultType && tc.a.nodes[int(child_id)].kind == .call {
		tc.record_unhandled_result_call(child_id, actual)
		return
	}
	if tc.check_function_cast(id, node, child_id, actual, target) {
		return
	}
	if tc.expr_tail_is_nil(child_id) {
		tc.record_null_constant_reference_error(.assignment_mismatch, child_id, target)
		return
	}
	if actual is Unknown || type_contains_unknown(actual) {
		return
	}
	clean_pointer_target := unalias_type(target)
	if clean_pointer_target is Pointer {
		target_pointer := clean_pointer_target as Pointer
		target_source_id := node.source_value_id()
		target_name_id := if target_source_id != 0 {
			target_source_id
		} else {
			target.source_type_id()
		}
		target_name := flat.source_type_name(target_name_id)
		target_base := unalias_type(target_pointer.base_type)
		if target_base is SumType && !fn_param_is_voidptr_type(actual)
			&& tc.sum_type_contains_variant(target_base, unalias_type(actual)) {
			return
		}
		alias_name_id := flat.source_type_syntax(target_name_id).pointer_raw_base()
		alias_target_id := tc.type_aliases.type_id(alias_name_id) or {
			tc.type_aliases.type_id(tc.qualify_type_name(alias_name_id)) or { u32(0) }
		}
		if flat.source_type_shape(target_name_id).has(.pointer)
			&& flat.source_type_shape(alias_target_id).has(.map_type)
			&& unalias_type(actual) is Map {
			alias_target_text := flat.source_type_name(alias_target_id)
			tc.record_error_at(.assignment_mismatch, 'cannot cast to alias pointer `${target_name}` because `${alias_target_text}` is a value', id, tc.cast_expression_diagnostic_pos(node, target_name))
			return
		}
		if target_base is Alias && unalias_type(target_base.base_type) is Map
			&& unalias_type(actual) is Map {
			tc.record_error_at(.assignment_mismatch, 'cannot cast to alias pointer `${target_name}` because `${target_base.base_type.name()}` is a value', id, node.pos)
			return
		}
		if infix_power_type_is_numeric(actual) && !fn_param_is_voidptr_type(target)
			&& target_name_id !in [flat.source_type_byteptr, flat.source_type_charptr]
			&& !tc.translated_files[tc.cur_file]
			&& !tc.cur_file.ends_with('.c.v') {
			if tc.cast_operand_is_zero(child_id) && tc.unsafe_depth == 0 {
				kind := if struct_type_from_type(target_base) != none {
					'a struct pointer'
				} else {
					'a pointer'
				}
				tc.record_error_at(.assignment_mismatch, 'cannot null cast ${kind}, use ${target_name}(unsafe { nil })', id, tc.cast_expression_diagnostic_pos(node, target_name))
				return
			}
			// Like V1, a computed address such as `&Entry(u64(buffer) + offset)` may be
			// cast to a struct pointer; a literal or a plain number may not, with or
			// without parentheses around it.
			is_struct_target := struct_type_from_type(target_base) != none
			operand_kind := tc.a.node(tc.unwrap_paren_expr_id(child_id)).kind
			if tc.unsafe_depth == 0
				&& (!is_struct_target || operand_kind in [.int_literal, .ident]) {
				message := if is_struct_target {
					'cannot cast int to a struct pointer outside `unsafe`'
				} else {
					'cannot cast a number to `${target_name}` outside `unsafe`'
				}
				tc.record_error_at(.assignment_mismatch, message, id, node.pos)
				return
			}
		}
		// Match the established checker: only raw void pointers require an unsafe cast.
		// Pointer aliases retain their declared type, and void-pointer aliases are valid
		// cast targets without an unsafe block.
		if tc.unsafe_depth == 0 && !tc.expr_is_inside_unsafe_block(id)
			&& !tc.expr_is_explicit_unsafe_value(child_id) && actual.source_type_id() in [
			flat.source_type_voidptr,
			comptime_source_type_void_pointer,
		]
			&& !fn_param_is_voidptr_type(target) {
			if unalias_type(target_base) is SumType {
				tc.record_error_at(.assignment_mismatch, 'cannot cast voidptr to `${target_name}` outside `unsafe`', id, node.pos)
			} else if tc.voidptr_cast_needs_unsafe(child_id, target_name_id, target_base) {
				tc.record_warning_at(.assignment_mismatch, 'casting voidptr to `${target_name}` is only allowed in `unsafe` code', id, node.pos)
			}
			return
		}
		clean_actual := unalias_type(actual)
		// `Ref(&inode)` with `type Ref = &Inode` only renames the pointer type. An
		// alias of the pointee (`&LocalMessage(msg)`) is a distinct type and still warns.
		same_pointee := clean_actual is Pointer
			&& clean_actual.base_type.source_type_id() == target_pointer.base_type.source_type_id()
		if tc.unsafe_depth == 0 && !(target is Alias && tc.alias_type_is_shared(target))
			&& clean_actual is Pointer && struct_type_from_type(target_base) != none
			&& actual.source_type_id() != target_name_id && !same_pointee {
			tc.record_warning_at(.assignment_mismatch, 'casting `${actual.name()}` to `${target_name}` is only allowed in `unsafe` code', id, node.pos)
			return
		}
	}
	tc.check_integer_literal_cast_overflow(id, node, child_id, target)
	if tc.container_cast_reinterprets_elems(child_id, actual, target) {
		mut alias_target := target
		mut pos := node.pos
		if target is OptionType {
			alias_target = target.base_type
			pos = tc.cast_expression_diagnostic_pos(node, target.base_type.name())
		}
		if alias_target is Alias {
			tc.record_error_at(.assignment_mismatch, 'cannot cast `${actual.name()}` to `${target.name()}` (alias to `${unalias_type(alias_target).name()}`)', id, pos)
		} else if alias_target is Map {
			tc.record_error_at(.assignment_mismatch, 'cannot cast map `${actual.name()}` to `${target.name()}`', id, pos)
		} else {
			tc.record_error_at(.assignment_mismatch, 'cannot cast array `${actual.name()}` to `${target.name()}`', id, pos)
		}
		return
	}
	clean_target := unalias_type(target)
	clean_actual := unalias_type(actual)
	if clean_actual is Map && clean_target is Pointer {
		tc.record_error_at(.assignment_mismatch, 'cannot cast map `${actual.name()}` to `${target.name()}`', id, node.pos)
		return
	}
	if clean_target is SumType && (actual.source_type_id() == target.source_type_id()
		|| clean_actual.source_type_id() == clean_target.source_type_id()) {
		return
	}
	if (target is Alias || clean_target.source_type_id() in tc.c_fn_referenced_types)
		&& clean_target is Struct && flat.source_type_syntax(clean_target.source_type_id()).c_qualified()
		&& clean_target.source_type_id() !in tc.structs
		&& (infix_power_type_is_numeric(clean_actual) || clean_actual is Enum || clean_actual is Rune
			|| (clean_actual is Struct && flat.source_type_syntax(clean_actual.source_type_id()).c_qualified())) {
		// A V alias or C signature can name a typedef supplied only by its header.
		// C validates scalar conversions and aliases of the same native struct.
		return
	}
	if clean_actual is Struct
		&& (clean_actual.source_type_id() in tc.c_typedef_structs
			|| clean_actual.source_type_id() in tc.c_fn_referenced_types)
		&& (tc.structs[clean_actual.source_type_id()] or { []StructField{} }).len == 0
		&& (infix_power_type_is_numeric(clean_target) || clean_target is Rune) {
		// Empty typedef declarations and opaque types from C signatures can describe
		// scalars. Their headers define the representation; C validates conversion.
		return
	}
	if clean_actual is ArrayFixed && clean_target is Pointer && tc.unsafe_depth == 0
		&& !tc.node_is_in_translated_file(id) {
		tc.record_warning_at(.assignment_mismatch, 'cannot cast a fixed array (use e.g. `&arr[0]` instead)', id, node.pos)
	}
	if (clean_target is Array || clean_target is ArrayFixed)
		&& (clean_actual is Pointer || fn_param_is_voidptr_type(clean_actual)) {
		mut points_to_target := false
		if clean_actual is Pointer {
			actual_pointer := clean_actual as Pointer
			actual_base := unalias_type(actual_pointer.base_type)
			points_to_target = actual_base.source_type_id() == clean_target.source_type_id()
		}
		if !points_to_target {
			full_pos := tc.cast_expression_diagnostic_pos(node, node.value_text())
			tc.record_error_at(.assignment_mismatch, 'cannot cast pointer type `${actual.name()}` to array type `${target.name()}`', id, token.new_pos(full_pos.id, full_pos.offset))
			return
		}
	}
	if clean_target is SumType {
		// A reference to a value variant can construct the sum, as with ordinary
		// assignments. Keep explicit pointer variants and mismatched pointees distinct.
		pointee_is_variant := clean_actual is Pointer
			&& tc.sum_type_contains_variant(clean_target, clean_actual.base_type)
		if !tc.sum_type_contains_variant(clean_target, actual) && !pointee_is_variant
			&& tc.sum_fn_alias_variant(clean_target, actual) == none
			&& !tc.smartcast_wrapper_cast_payload_compatible(child_id, actual, target)
			&& !tc.sum_array_variant_accepts_elements(clean_target, actual) {
			if !tc.named_variant_init_was_reported(child_id) {
				tc.record_error_at(.assignment_mismatch, 'cannot cast `${actual.name()}` to `${target.name()}`', id, node.pos)
			}
			return
		}
	}
	if clean_target is Enum && infix_power_type_is_numeric(clean_actual) && tc.unsafe_depth == 0
		&& !tc.node_is_in_translated_file(id) {
		tc.record_error_at(.assignment_mismatch, 'casting numbers to enums, should be done inside `unsafe{}` blocks', id, node.pos)
		return
	}
	if clean_target is Enum && infix_power_type_is_numeric(clean_actual) && tc.unsafe_depth > 0 {
		tc.warn_invalid_enum_cast(id, node, child_id, clean_target)
	}
	if tc.a.node(child_id).kind in [.int_literal, .float_literal, .bool_literal, .char_literal,
		.string_literal]
		&& (clean_target is Array || clean_target is ArrayFixed || clean_target is Map) {
		tc.record_error_at(.assignment_mismatch, 'cannot cast literal value to ${target.name()} type', id, node.pos)
		return
	}
	if clean_target is Primitive && clean_target.props.has(.boolean) && !(clean_actual is Primitive
		&& clean_actual.props.has(.boolean)) && tc.unsafe_depth == 0
		&& !(tc.node_is_in_translated_file(id) && infix_power_type_is_numeric(clean_actual)) {
		tc.record_error_at(.assignment_mismatch, 'cannot cast to bool - use e.g. `some_int != 0` instead', id, node.pos)
		return
	}
	if clean_target is Primitive
		&& (clean_target.props.has(.integer) || clean_target.props.has(.float)) {
		if clean_actual is Array {
			tc.record_error_at(.assignment_mismatch, 'cannot cast array `${actual.name()}` to `${target.name()}`', id, node.pos)
			return
		}
		if clean_actual is FnType {
			tc.record_error_at(.assignment_mismatch, 'cannot cast function `${tc.source_text_for_node(child_id)}` to `${target.name()}`', id, node.pos)
			return
		}
		// A `mut` struct parameter is a pointer, so it casts to an integer
		// address, but a pointer cannot be cast to a float.
		if clean_actual is Struct && !(clean_target.props.has(.integer)
			&& tc.expr_is_mut_struct_param(child_id)) {
			message := if flat.source_type_syntax(clean_actual.source_type_id()).c_qualified() {
				'cannot cast type `${actual.name()}` to `${target.name()}`'
			} else {
				'cannot cast struct `${actual.name()}` to `${target.name()}`'
			}
			tc.record_error_at(.assignment_mismatch, message, id, node.pos)
			return
		}
		if clean_actual is SumType {
			tc.record_error_at(.assignment_mismatch, 'cannot cast `${actual.name()}` sum type value to `${target.name()}`, use `${tc.source_text_for_node(child_id)} as ${target.name()}` instead', id, node.pos)
			return
		}
	}
	if clean_target is Rune && clean_actual is Struct {
		tc.record_error_at(.assignment_mismatch, 'cannot cast struct `${actual.name()}` to `rune`', id, node.pos)
		return
	}
	if target is Alias && unalias_type(target.base_type) is String && clean_actual !is String {
		tc.record_error_at(.assignment_mismatch, 'cannot cast `${tc.diagnostic_expr_type_name(child_id, actual)}` to `${target.name()}` (alias to `${target.base_type.name()}`)', id, node.pos)
		return
	}
	if tc.check_cast_to_string(id, node, child_id, actual, target) {
		return
	}
	if tc.check_cast_from_string(id, node, child_id, actual, target) {
		return
	}
	if is_ierror_type(target)
		&& (actual is None || (actual is OptionType && actual.base_type is Void)) {
		return
	}
	if target_struct := struct_type_from_type(target) {
		clean_actual_pointer := unalias_type(actual)
		if target is Alias && clean_actual_pointer is Pointer {
			actual_base := struct_type_from_type(clean_actual_pointer.base_type)
			if source_struct := actual_base {
				if source_struct.name_id == target_struct.name_id {
					if tc.alias_type_is_shared(target) {
						return
					}
					tc.record_error_at(.assignment_mismatch, 'cannot cast `${actual.name()}` to `${target.name()}`, you must dereference it first (e.g. ${target.name()}(*var))', id, node.pos)
					return
				}
			}
		}
		actual_struct := struct_type_from_type(actual)
		if source_struct := actual_struct {
			if source_struct.name_id == target_struct.name_id {
				return
			}
			tc.record_warning_at(.assignment_mismatch, 'casting to struct is deprecated, use e.g. `Struct{...expr}` instead', id, node.pos)
			if source_struct.name_id != target_struct.name_id {
				tc.record_error(.assignment_mismatch, 'cannot convert struct `${actual.name()}` to struct `${target.name()}`', id)
			}
			return
		}
		actual_name := tc.diagnostic_expr_type_name(child_id, actual)
		tc.record_error(.assignment_mismatch, 'cannot cast `${actual_name}` to struct', id)
		if unalias_type(actual) is SumType {
			tc.record_error(.assignment_mismatch, 'cannot cast `${actual.name()}` sum type value to `${target.name()}`, use `${tc.source_text_for_node(child_id)} as ${target.name()}` instead', id)
		}
		return
	}
	target_iface := cast_target_interface(target) or { return }
	mut embedding_path := map[u32]bool{}
	if tc.interface_embedding_exceeds(target_iface.source_type_id(), 0, mut embedding_path) {
		decl_id, decl_pos := tc.interface_declaration_diagnostic(target_iface.name())
		tc.record_error_at(.unknown_type, 'too many interface embedding levels: 101, for interface `${target_iface.name().all_after_last('.')}`', decl_id, decl_pos)
		return
	}
	if clean_actual is FnType {
		tc.record_error_at(.assignment_mismatch, 'function does not implement interface `${target_iface.name()}`; cannot implement interface `${target_iface.name()}` using function', child_id, tc.a.node(child_id).pos)
		return
	}
	if clean_actual is Interface
		&& tc.interface_metadata_name(clean_actual.source_type_id()) != tc.interface_metadata_name(target_iface.source_type_id())
		&& !tc.interface_embeds_interface(clean_actual.source_type_id(), target_iface.source_type_id(), 0) {
		tc.record_error_at(.assignment_mismatch, 'cannot implement interface `${target_iface.name()}` with a different interface `${clean_actual.name()}`', id, node.pos)
		return
	}
	// A pointer to an interface may be explicitly reconstructed from a raw pointer.
	// The pointee already has interface storage, so this is a pointer cast rather
	// than an interface implementation conversion.
	if target is Pointer && fn_param_is_voidptr_type(actual) {
		return
	}
	if tc.interface_field_list(target_iface.source_type_id()).any(it.is_mut) {
		child := tc.a.node(child_id)
		if (actual !is Pointer || tc.is_interface_value_smartcast_reference(child_id))
			&& child.kind == .ident && !tc.ident_is_mutable_lvalue(child.value)
			&& !tc.interface_cast_is_readonly_receiver(id, child_id) {
			tc.record_error_at(.assignment_mismatch, '`${child.value}` is immutable, declare it with `mut` to make it mutable', child_id, tc.node_value_diagnostic_pos(child_id))
			return
		}
	}
	if !tc.type_implements_interface(actual, target_iface) {
		actual_name := actual.name()
		tc.record_interface_implementation_error(.assignment_mismatch, actual, target_iface, id, node.pos)
		tc.record_error_at(.assignment_mismatch, '`${actual_name}` does not implement interface `${target_iface.name()}`, cannot cast `${actual_name}` to interface `${target_iface.name()}`', id, node.pos)
	}
	if tc.warn_about_allocs && ((clean_actual !is Pointer && clean_actual !is Interface)
		|| tc.interface_pointer_alias_cast_needs_heap_copy(child_id, actual)
		|| tc.interface_pointer_target_cast_needs_heap_copy(target, actual, target_iface)) {
		tc.warn_alloc('cast to interface', id, node.pos)
	}
}

// warn_implicit_interface_conversion reports the allocation an implicit
// conversion to an interface makes, as check_cast_expr does for a written
// one: an argument, an assignment, a return value, a struct field or an
// appended element whose type implements the interface it goes into. A
// concrete value is copied to the heap, and so is the interface itself when
// the target is `&Interface`. Nothing frees either under -gc none.
fn (mut tc TypeChecker) warn_implicit_interface_conversion(expr_id flat.NodeId, actual Type, target Type) {
	if !tc.warn_about_allocs || !tc.valid_node_id(expr_id) {
		return
	}
	target_iface := cast_target_interface(target) or { return }
	clean_actual := unalias_type(actual)
	if clean_actual is Interface || clean_actual is Unknown || clean_actual is Void
		|| fn_param_is_voidptr_type(actual) {
		return
	}
	expr := tc.a.node(expr_id)
	if expr.kind == .nil_literal {
		return
	}
	// A written cast to an interface leaves an interface here, which returned
	// above: check_cast_expr reports that allocation. A cast to a concrete
	// type or an alias still leaves a value to box.
	implementer := if clean_actual is Pointer { *clean_actual.base_type } else { actual }
	if !tc.type_implements_interface(implementer, target_iface)
		&& !tc.type_implements_interface(actual, target_iface) {
		return
	}
	if clean_actual !is Pointer
		|| tc.interface_pointer_target_cast_needs_heap_copy(target, actual, target_iface) {
		tc.warn_alloc('conversion to interface', expr_id, expr.pos)
	}
}

// is_interface_value_smartcast_reference reports an interface value narrowed to a reference
// of its concrete struct (`if l is Item`). The reference still aliases the object of the
// interface value, so it is as immutable as the variable that holds it.
fn (tc &TypeChecker) is_interface_value_smartcast_reference(child_id flat.NodeId) bool {
	_ := tc.smartcast_type(child_id) or { return false }
	declared := tc.declared_receiver_expr_type(child_id) or { return false }
	return unalias_type(declared) is Interface
}

fn (tc &TypeChecker) interface_cast_is_readonly_receiver(id flat.NodeId, child_id flat.NodeId) bool {
	_ := tc.smartcast_type(child_id) or { return false }
	declared := tc.declared_receiver_expr_type(child_id) or { return false }
	if unalias_and_unwrap_pointer_type(declared) !is Interface { return false }
	mut receiver_id := id
	mut selector_id := tc.direct_parent_id(receiver_id)
	for tc.valid_node_id(selector_id) {
		parent := tc.a.node(selector_id)
		if parent.kind != .paren || parent.children_count != 1
			|| tc.a.child(parent, 0) != receiver_id {
			break
		}
		receiver_id = selector_id
		selector_id = tc.direct_parent_id(receiver_id)
	}
	if !tc.valid_node_id(selector_id) { return false }
	selector := tc.a.node(selector_id)
	if selector.kind != .selector || selector.children_count == 0
		|| tc.a.child(selector, 0) != receiver_id {
		return false
	}
	call_id := tc.direct_parent_id(selector_id)
	if !tc.valid_node_id(call_id) { return false }
	call := tc.a.node(call_id)
	if call.kind != .call || call.children_count == 0 || tc.a.child(call, 0) != selector_id {
		return false
	}
	info := tc.resolve_call_info(call_id, *call) or { return false }
	if !info.has_receiver || tc.call_param_is_mut(info, 0)
		|| !readonly_interface_getter_scalar_type(info.return_type) {
		return false
	}
	decl_module := tc.fn_type_modules[info.name] or { tc.cur_module }
	decl := tc.visible_mutation_fn_decl(info.name, decl_module) or { return false }
	fn_node := tc.a.node(flat.NodeId(decl.idx))
	mut stack := []flat.NodeId{}
	for i in 0 .. fn_node.children_count {
		body_id := tc.a.child(fn_node, i)
		if tc.a.node(body_id).kind != .param {
			stack << body_id
		}
	}
	mut returns := 0
	for stack.len > 0 {
		stmt_id := stack.pop()
		stmt := tc.a.node(stmt_id)
		if stmt.kind !in [.block, .return_stmt, .expr_stmt, .selector, .ident, .int_literal,
			.float_literal, .char_literal] {
			return false
		}
		if stmt.kind == .return_stmt {
			returns++
		}
		for i in 0 .. stmt.children_count {
			stack << tc.a.child(stmt, i)
		}
	}
	return returns == 1
}

fn readonly_interface_getter_scalar_type(typ Type) bool {
	clean := unalias_type(typ)
	return clean is Primitive || clean is Char || clean is Rune || clean is ISize
		|| clean is USize || clean is Enum
}

fn (tc &TypeChecker) smartcast_wrapper_cast_payload_compatible(child_id flat.NodeId, actual Type, target Type) bool {
	_ := tc.smartcast_type(child_id) or { return false }
	declared := tc.declared_receiver_expr_type(child_id) or { return false }
	if unalias_type(unwrap_all_pointers(declared)) !is SumType {
		return false
	}
	wrapper := unalias_type(unwrap_all_pointers(actual))
	if wrapper !is Struct {
		return false
	}
	wrapper_struct := wrapper as Struct
	fields := tc.struct_fields_for_type(wrapper_struct.source_type_id())
	if fields.len != 1 || fields[0].is_embed {
		return false
	}
	payload := unalias_type(fields[0].typ)
	clean_target := unalias_type(target)
	return payload.source_type_id() == clean_target.source_type_id() || tc.type_compatible(payload, clean_target)
}

fn (tc &TypeChecker) option_cast_payload_compatible(actual Type, target Type) bool {
	if actual.source_type_id() == target.source_type_id() || tc.type_compatible(actual, target) {
		return true
	}
	clean_actual := unalias_type(actual)
	clean_target := unalias_type(target)
	if clean_actual.source_type_id() == clean_target.source_type_id() {
		return true
	}
	if clean_target is SumType {
		return tc.sum_type_contains_variant(clean_target, actual)
	}
	if clean_actual is SumType {
		return tc.sum_type_contains_variant(clean_actual, target)
	}
	if clean_actual is Primitive && clean_target is Primitive {
		return (clean_actual.props.has(.integer) || clean_actual.props.has(.float)
			|| clean_actual.props.has(.boolean))
			&& (clean_target.props.has(.integer) || clean_target.props.has(.float)
				|| clean_target.props.has(.boolean))
	}
	return false
}

// container_cast_reinterprets_elems reports whether casting the array or map `actual`
// to the array or map `target` (or an option of one) would read its elements as
// another type. Such a cast keeps the elements as they are, so they must already have
// the target layout, as for an assignment: `[]u64(u8s)` or `[]f64(ints)` would read
// the elements with the wrong size. Casts to arrays of interfaces or sum types convert
// each element instead, and untyped literals are built with the target type.
fn (tc &TypeChecker) container_cast_reinterprets_elems(child_id flat.NodeId, actual Type, target Type) bool {
	clean_actual := unalias_type(actual)
	mut clean_target := unalias_type(target)
	if clean_target is OptionType {
		clean_target = unalias_type(clean_target.base_type)
	}
	if !is_container_type(clean_actual) || !is_container_type(clean_target) {
		return false
	}
	mut child := tc.a.node(tc.unwrap_paren_expr_id(child_id))
	if child.kind == .postfix && child.op == .not && child.children_count == 1 {
		// `[1, 2, 3]!` is a fixed array literal.
		child = tc.a.node(tc.a.child(child, 0))
	}
	if (child.kind == .array_literal && child.typ == 0)
		|| (child.kind == .map_init && child.source_value_id() == 0) {
		return false
	}
	if clean_actual is Array && clean_target is ArrayFixed {
		// The elements are copied into the fixed array as they are.
		return !tc.container_elem_types_compatible(clean_actual.elem_type, clean_target.elem_type)
	}
	return !tc.type_compatible(clean_actual, clean_target)
}

fn (tc &TypeChecker) interface_embedding_exceeds(iface_name_id u32, depth int, mut path map[u32]bool) bool {
	if depth > 100 {
		return true
	}
	name_id := tc.interface_metadata_name(iface_name_id)
	if path[name_id] {
		return false
	}
	path[name_id] = true
	for embed_source_id in tc.interface_embeds.type_ids(name_id) or { []u32{} } {
		if tc.interface_embedding_exceeds(embed_source_id, depth + 1, mut path) {
			path.delete(name_id)
			return true
		}
	}
	path.delete(name_id)
	return false
}

// interface_embeds_interface reports whether interface `iface_name_id` embeds the
// interface `target_name_id`, directly or through another embedded interface. Like
// V1, a value of such an interface converts to the one it embeds.
fn (tc &TypeChecker) interface_embeds_interface(iface_name_id u32, target_name_id u32, depth int) bool {
	if depth > 100 {
		return false
	}
	target := tc.interface_metadata_name(target_name_id)
	name_id := tc.interface_metadata_name(iface_name_id)
	for embed_source_id in tc.interface_embeds.type_ids(name_id) or { []u32{} } {
		if tc.interface_metadata_name(embed_source_id) == target
			|| tc.interface_embeds_interface(embed_source_id, target_name_id, depth + 1) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) interface_declaration_diagnostic(iface_name string) (flat.NodeId, token.Pos) {
	short_name := iface_name.all_after_last('.')
	for idx in tc.top_level_idx {
		node := tc.a.nodes[idx]
		if node.kind == .interface_decl && node.value.all_after_last('.') == short_name {
			node_id := flat.NodeId(idx)
			return node_id, tc.source_line_declaration_pos(node_id)
		}
	}
	return flat.empty_node, token.Pos{}
}

// check_interface_embedding_limits rejects deep interface casts before requirement
// indexes recursively expand the embedding chain.
pub fn (mut tc TypeChecker) check_interface_embedding_limits() bool {
	if tc.valid_diagnostic_fast {
		return false
	}
	mut embedded := map[u32]bool{}
	for _, embeds_id in tc.interface_embeds.ids {
		for embed_id in embeds_id {
			embedded[tc.interface_metadata_name(embed_id)] = true
		}
	}
	for idx in tc.top_level_idx {
		node := tc.a.nodes[idx]
		if node.kind != .interface_decl {
			continue
		}
		iface_name_id := tc.interface_metadata_name(node.source_value_id())
		if embedded[iface_name_id] {
			continue
		}
		mut embedding_path := map[u32]bool{}
		if !tc.interface_embedding_exceeds(iface_name_id, 0, mut embedding_path) {
			continue
		}
		iface_name := flat.source_type_name(iface_name_id)
		decl_id, decl_pos := tc.interface_declaration_diagnostic(iface_name)
		tc.errors << tc.make_type_error_at(.unknown_type, 'too many interface embedding levels: 101, for interface `${iface_name.all_after_last('.')}`', decl_id, decl_pos)
		return true
	}
	return false
}

fn (tc &TypeChecker) interface_diagnostic_owner(signature_key string, fallback string, fallback_id u32) string {
	mut owner := signature_key.all_before_last('.')
	if owner.len == 0 {
		owner = fallback
	}
	if owner.contains('.') {
		return owner
	}
	mut mod_name := tc.fn_type_modules[signature_key] or { '' }
	if mod_name.len == 0 {
		mod_name = tc.struct_modules[fallback_id] or { tc.cur_module }
	}
	if mod_name.len == 0 {
		mod_name = 'main'
	}
	return '${mod_name}.${owner}'
}

fn interface_diagnostic_receiver_name(owner string, is_interface bool) string {
	if is_interface {
		return 'x'
	}
	short := owner.all_after_last('.')
	if short.len == 0 {
		return 'x'
	}
	return short[..1].to_lower()
}

fn (tc &TypeChecker) method_receiver_flags(signature_key string) (bool, bool) {
	shared_params := tc.fn_shared_params[signature_key] or {
		return tc.mut_receiver_methods[signature_key], false
	}
	is_shared := shared_params.len > 0 && shared_params[0]
	return tc.mut_receiver_methods[signature_key] || is_shared, is_shared
}

fn (tc &TypeChecker) interface_diagnostic_param_names(signature_key string, method string, is_interface bool) []string {
	owner := signature_key.all_before_last('.').all_after_last('.')
	if is_interface {
		for candidate in tc.a.nodes {
			if candidate.kind != .interface_decl || candidate.value.all_after_last('.') != owner {
				continue
			}
			for i in 0 .. candidate.children_count {
				field_id := tc.a.child(&candidate, i)
				field := tc.a.node(field_id)
				if field.kind != .interface_field || field.op != .dot || field.value != method {
					continue
				}
				pos := tc.source_line_declaration_pos(field_id)
				file := tc.a.source_files[pos.id] or { return ['x'] }
				source := tc.source_texts_by_file[file.name] or { return ['x'] }
				if pos.offset < 0 || pos.end > source.len || pos.offset >= pos.end {
					return ['x']
				}
				line := source[pos.offset..pos.end]
				open := line.index_u8(`(`)
				close := line.last_index_u8(`)`)
				if open < 0 || close <= open {
					return ['x']
				}
				params, _ := fn_diagnostic_type_parts_id(flat.source_type_id('fn (${line[open + 1..close]})'))
				mut names := ['x']
				for param in params {
					names << param.name
				}
				return names
			}
		}
		return ['x']
	}
	for candidate in tc.a.nodes {
		if candidate.kind != .fn_decl || candidate.value.all_after_last('.') != method
			|| candidate.value.all_before_last('.').all_after_last('.') != owner {
			continue
		}
		mut names := []string{}
		for i in 0 .. candidate.children_count {
			param := tc.a.child_node(&candidate, i)
			if param.kind == .param {
				names << param.value
			}
		}
		return names
	}
	return []string{}
}

fn (tc &TypeChecker) interface_diagnostic_method_signature(signature_key string, owner string, method string, is_interface bool) string {
	params := tc.fn_param_types[signature_key] or { []Type{} }
	param_names := tc.interface_diagnostic_param_names(signature_key, method, is_interface)
	alias_module := owner.all_before_last('.')
	mut rendered := []string{cap: params.len}
	if params.len > 0 {
		receiver_is_mut, receiver_is_shared := tc.method_receiver_flags(signature_key)
		receiver_name := if param_names.len > 0 && param_names[0].len > 0 {
			param_names[0]
		} else {
			interface_diagnostic_receiver_name(owner, is_interface)
		}
		receiver_param := if receiver_is_shared {
			'mut ${receiver_name} shared ${owner}'
		} else if receiver_is_mut {
			'mut ${receiver_name} ${owner}'
		} else {
			'${receiver_name} ${owner}'
		}
		rendered << receiver_param
	}
	for i in 1 .. params.len {
		param_name := if i < param_names.len {
			param_names[i]
		} else if i == 1 {
			's'
		} else {
			'p${i}'
		}
		param_type := tc.interface_diagnostic_type_name(params[i], alias_module)
		rendered << if param_name.len > 0 {
			'${param_name} ${param_type}'
		} else {
			' ${param_type}'
		}
	}
	ret := tc.fn_ret_types[signature_key] or { builtin_void_type }
	ret_suffix := if ret is Void {
		''
	} else {
		' ${tc.interface_diagnostic_type_name(ret, alias_module)}'
	}
	return 'fn ${method}(${rendered.join(', ')})${ret_suffix}'
}

fn (tc &TypeChecker) interface_diagnostic_type_name(typ Type, alias_module string) string {
	if !tc.checker_fixture_mode {
		return typ.name()
	}
	if typ is Alias {
		if fn_type_from_type(typ) != none {
			return tc.interface_diagnostic_type_name(typ.base_type, alias_module)
		}
		if alias_module != '' && !flat.source_type_shape(typ.source_type_id()).has(.dotted) {
			return '${alias_module}.${typ.name()}'
		}
		return typ.name()
	}
	if typ is FnType {
		mut params := []string{cap: typ.params.len}
		for parameter in typ.params {
			param := parameter.typ
			params << tc.interface_diagnostic_type_name(param, alias_module)
		}
		ret := if typ.return_type is Void {
			''
		} else {
			' ${tc.interface_diagnostic_type_name(typ.return_type, alias_module)}'
		}
		return 'fn (${params.join(', ')})${ret}'
	}
	if typ is OptionType {
		return '?${tc.interface_diagnostic_type_name(typ.base_type, alias_module)}'
	}
	if typ is ResultType {
		return '!${tc.interface_diagnostic_type_name(typ.base_type, alias_module)}'
	}
	if typ is Pointer {
		return '&${tc.interface_diagnostic_type_name(typ.base_type, alias_module)}'
	}
	return typ.name()
}

fn (tc &TypeChecker) interface_actual_field(concrete_name_id u32, field_name string) ?StructField {
	if field_name == 'len' && unalias_type(tc.parse_type(concrete_name_id)) is Map {
		return StructField{
			name:   'len'
			typ:    builtin_int_type
			is_mut: true
		}
	}
	mut candidates := [concrete_name_id]
	underlying_name_id := method_type_name(unalias_type(tc.parse_type(concrete_name_id)))
	if underlying_name_id != 0 && underlying_name_id !in candidates {
		candidates << underlying_name_id
	}
	if !flat.source_type_shape(concrete_name_id).has(.dotted) {
		qname_id := tc.qualify_type_name(concrete_name_id)
		if qname_id !in candidates {
			candidates << qname_id
		}
	}
	if underlying_name_id != 0 && !flat.source_type_shape(underlying_name_id).has(.dotted) {
		qname_id := tc.qualify_type_name(underlying_name_id)
		if qname_id !in candidates {
			candidates << qname_id
		}
	}
	mut seen := map[u32]bool{}
	for candidate in candidates {
		if field := tc.interface_actual_field_inner(candidate, field_name, mut seen) {
			return field
		}
	}
	return none
}

fn (tc &TypeChecker) interface_actual_field_inner(concrete_name_id u32, field_name string, mut seen map[u32]bool) ?StructField {
	if seen[concrete_name_id] {
		return none
	}
	seen[concrete_name_id] = true
	fields := tc.struct_fields_for_type(concrete_name_id)
	for field in fields {
		if field.name == field_name {
			return field
		}
	}
	for field in fields {
		embedded_type := embedded_field_type(field) or { continue }
		embedded_name_id := method_type_name(unwrap_pointer(embedded_type))
		if embedded_name_id == 0 {
			continue
		}
		if promoted := tc.interface_actual_field_inner(embedded_name_id, field_name, mut seen) {
			return promoted
		}
	}
	return none
}

fn (mut tc TypeChecker) record_interface_implementation_error(kind TypeErrorKind, actual Type, expected Interface, id flat.NodeId, pos token.Pos) bool {
	return tc.record_interface_implementation_error_with_mut_receiver(kind, actual, expected,
		id, pos, false)
}

fn (mut tc TypeChecker) record_interface_implementation_error_with_mut_receiver(kind TypeErrorKind, actual Type, expected Interface, id flat.NodeId, pos token.Pos, allow_mut_receiver bool) bool {
	if is_unresolved_name_type(unwrap_pointer(actual)) {
		// The value names something that did not resolve, which is reported already.
		return true
	}
	clean_actual := unalias_type(unwrap_pointer(actual))
	if clean_actual is Interface
		&& (tc.interface_metadata_name(clean_actual.source_type_id()) == tc.interface_metadata_name(expected.source_type_id())
			|| tc.interface_implements_interface(clean_actual.source_type_id(), expected.source_type_id())) {
		return false
	}
	actual_name_id := method_type_name(unwrap_pointer(actual))
	actual_name := flat.source_type_name(actual_name_id)
	actual_display := if unalias_type(actual) is Pointer {
		'&${actual_name.all_after_last('.')}'
	} else {
		actual_name.all_after_last('.')
	}
	expected_name_id := tc.interface_metadata_name(expected.source_type_id())
	expected_name := flat.source_type_name(expected_name_id)
	expected_display := expected_name.all_after_last('.')
	mut missing_methods := false
	for method in tc.interface_abstract_method_names(expected_name_id) {
		expected_key := tc.interface_method_signature_key(expected_name_id, method) or {
			'${expected_name}.${method}'
		}
		if actual_name_id == flat.source_type_char && method == 'str'
			&& tc.interface_method_is_str_requirement(expected_key) {
			tc.record_error_at(kind, "`${actual_display}` doesn't implement method `${method}` of interface `${expected_display}`", id, pos)
			missing_methods = true
			continue
		}
		mut actual_key := tc.concrete_method_signature_key(actual_name_id, method) or { '' }
		mut actual_params := []Type{}
		mut actual_ret := builtin_void_type
		if actual_key.len > 0 {
			actual_params = tc.fn_param_types[actual_key] or { []Type{} }
			actual_ret = tc.fn_ret_types[actual_key] or { builtin_void_type }
		} else if info := tc.resolve_generic_struct_method(actual_name_id, method) {
			actual_key = info.name
			actual_params = info.params
			actual_ret = info.return_type
		} else if info := tc.resolve_generic_sum_method(actual_name_id, method) {
			actual_key = info.name
			actual_params = info.params
			actual_ret = info.return_type
		} else if method == 'str' && tc.interface_method_is_str_requirement(expected_key)
			&& tc.type_has_implicit_str_method(actual_name_id) {
			continue
		} else {
			tc.record_error_at(kind, "`${actual_display}` doesn't implement method `${method}` of interface `${expected_display}`", id, pos)
			missing_methods = true
			continue
		}
		if tc.is_declared_unsafe_fn(actual_key) && !tc.is_declared_unsafe_fn(expected_key) {
			tc.record_error_at(kind, '`${actual_display}` cannot implement method `${method}` of interface `${expected_display}` with an `@[unsafe]` method', id, pos)
			return true
		}
		expected_params, expected_ret := tc.specialized_interface_method_signature(expected.source_type_id(),
			expected_key)
		mut message := ''
		expected_receiver_mut, expected_receiver_shared := tc.method_receiver_flags(expected_key)
		actual_receiver_mut, actual_receiver_shared := tc.method_receiver_flags(actual_key)
		if !expected_receiver_mut && actual_receiver_mut
			&& (!allow_mut_receiver || actual_receiver_shared) {
			actual_receiver := if actual_receiver_shared {
				'mut shared ${actual_display}'
			} else {
				'mut ${if actual_display.starts_with('&') {
					actual_display
				} else {
					'&${actual_display}'
				}}'
			}
			message = '`${actual_display}` incorrectly implements method `${method}` of interface `${expected_display}`: expected `${expected_display}` which is immutable, not `${actual_receiver}`'
		} else if expected_receiver_mut && actual_receiver_shared && !expected_receiver_shared {
			message = '`${actual_display}` incorrectly implements method `${method}` of interface `${expected_display}`: expected `mut ${expected_display}`, not `mut shared ${actual_display}` for parameter 0'
		} else if expected_params.len != actual_params.len {
			message = '`${actual_display}` incorrectly implements method `${method}` of interface `${expected_display}`: expected ${expected_params.len} parameter(s), not ${actual_params.len}'
		} else {
			for i in 1 .. expected_params.len {
				if !tc.method_param_signature_compatible(actual_params[i], expected_params[i]) {
					message = '`${actual_display}` incorrectly implements method `${method}` of interface `${expected_display}`: expected `${tc.interface_diagnostic_type_name(expected_params[i], '')}`, not `${tc.interface_diagnostic_type_name(actual_params[i], '')}` for parameter ${i}'
					break
				}
			}
			if message == '' {
				if !tc.method_return_signature_compatible(actual_ret, expected_ret) {
					message = '`${actual_display}` incorrectly implements method `${method}` of interface `${expected_display}`: expected return type `${tc.interface_diagnostic_type_name(expected_ret, '')}`'
				}
			}
		}
		if message != '' {
			expected_owner := tc.interface_diagnostic_owner('${expected_name}.${method}', expected_name,
				expected_name_id)
			actual_owner := tc.interface_diagnostic_owner(actual_key, actual_name, actual_name_id)
			tc.record_error_with_details_at(kind, message, id, pos, [
				'${expected_owner} has `${tc.interface_diagnostic_method_signature(expected_key, expected_owner, method, true)}`',
				'         ${actual_owner} has `${tc.interface_diagnostic_method_signature(actual_key, actual_owner, method, false)}`',
			])
			return true
		}
	}
	if missing_methods {
		return true
	}
	for field in tc.interface_field_list(expected_name_id) {
		actual_field := tc.interface_actual_field(actual_name_id, field.name) or {
			tc.record_error_at(kind, "`${actual_display}` doesn't implement field `${field.name}` of interface `${expected_display}`", id, pos)
			return true
		}
		if !tc.type_compatible(actual_field.typ, field.typ)
			|| !tc.type_compatible(field.typ, actual_field.typ) {
			tc.record_error_at(kind, '`${actual_display}` incorrectly implements field `${field.name}` of interface `${expected_display}`, expected `${field.typ.name()}`, got `${actual_field.typ.name()}`', id, pos)
			return true
		}
		if field.is_mut && !actual_field.is_mut {
			tc.record_error_at(kind, '`${actual_display}` incorrectly implements interface `${expected_display}`, field `${field.name}` must be mutable', id, pos)
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) named_type_implements_interface_method(concrete_name_id u32, iface_name_id u32, method string) bool {
	expected_key := tc.interface_method_signature_key(iface_name_id, method) or {
		'${flat.source_type_name(iface_name_id)}.${method}'
	}
	if concrete_name_id == flat.source_type_char && method == 'str'
		&& tc.interface_method_is_str_requirement(expected_key) {
		return false
	}
	if concrete_key := tc.concrete_method_signature_key(concrete_name_id, method) {
		return tc.method_signature_compatible(concrete_key, expected_key)
	}
	if info := tc.resolve_generic_struct_method(concrete_name_id, method) {
		return tc.method_call_info_signature_compatible(info, expected_key)
	}
	if info := tc.resolve_generic_sum_method(concrete_name_id, method) {
		return tc.method_call_info_signature_compatible(info, expected_key)
	}
	return method == 'str' && tc.interface_method_is_str_requirement(expected_key)
		&& tc.type_has_implicit_str_method(concrete_name_id)
}

fn (mut tc TypeChecker) check_function_cast(id flat.NodeId, node flat.Node, child_id flat.NodeId, actual Type, target Type) bool {
	mut is_option := false
	target_fn := fn_type_from_type(target) or {
		if target is OptionType {
			is_option = true
			fn_type_from_type(target.base_type) or { return false }
		} else {
			return false
		}
	}
	if tc.expr_tail_is_nil(child_id) {
		if tc.unsafe_depth > 0 || tc.expr_is_unsafe_nil(child_id) {
			return false
		}
		if !is_option {
			tc.record_warning_at(.assignment_mismatch, 'casting `nil` to function value should be done inside `unsafe{}` blocks', id, node.pos)
		}
		tc.record_error_at(.assignment_mismatch, '`nil` is only allowed in `unsafe` code', child_id, tc.a.node(child_id).pos)
		if is_option {
			tc.record_error_at(.assignment_mismatch, 'casting number to Option function is not allowed, only compatible function or `none`', id, tc.cast_expression_diagnostic_pos(node, node.value_text().trim_left('?')))
		}
		return true
	}
	if infix_power_type_is_numeric(actual) {
		if tc.unsafe_depth > 0 {
			return false
		}
		if is_option {
			tc.record_error_at(.assignment_mismatch, 'casting number to Option function is not allowed, only compatible function or `none`', id, tc.cast_expression_diagnostic_pos(node, node.value_text().trim_left('?')))
		} else {
			tc.record_warning_at(.assignment_mismatch, 'casting number to function value should be done inside `unsafe{}` blocks', id, node.pos)
		}
		return true
	}
	if unalias_type(actual) is String {
		tc.record_error_at(.assignment_mismatch, 'invalid casting value to function', id, node.pos)
		return true
	}
	if actual_fn := fn_type_from_type(actual) {
		if tc.unsafe_depth == 0
			&& !tc.fn_types_match_ignoring_module_qualification(target_fn, Type(actual_fn)) {
			tc.record_error_at(.assignment_mismatch, 'casting a function value from one function signature, to another function signature, should be done inside `unsafe{}` blocks', id, if is_option {
				tc.cast_expression_diagnostic_pos(node, node.value_text().trim_left('?'))
			} else {
				node.pos
			})
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) warn_invalid_enum_cast(id flat.NodeId, node flat.Node, child_id flat.NodeId, target Enum) {
	value := tc.const_int_expr(child_id, tc.cur_module, []string{}) or { return }
	cases := tc.comptime_static_enum_decl_value_cases(target.source_type_id())
	// C-derived members and successors have no numeric value until C compilation.
	if cases.len == 0 || cases.any(!it.has_value || it.value_from_c) {
		return
	}
	mut valid := false
	if target.is_flag {
		mut mask := 0
		for enum_case in cases {
			if enum_case.has_value {
				mask |= enum_case.value
			}
		}
		valid = value >= 0 && value & ~mask == 0
	} else {
		valid = cases.any(it.has_value && it.value == value)
	}
	if !valid {
		tc.record_warning_at(.assignment_mismatch, '${value} does not represent a value of enum ${target.name()}', id, node.pos)
	}
}

fn (tc &TypeChecker) cast_operand_is_zero(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .int_literal {
		return numeric_literal_is_zero(node.value)
	}
	if node.kind == .paren && node.children_count > 0 {
		return tc.cast_operand_is_zero(tc.a.child(node, 0))
	}
	if node.kind != .ident || node.value.len == 0 {
		return false
	}
	if value := tc.const_int_value(node.value, []string{}) {
		return value == 0
	}
	file := tc.a.source_files[node.pos.id] or { return false }
	source := tc.source_texts_by_file[file.name] or { return false }
	end := int_min(int_max(node.pos.offset, 0), source.len)
	for needle in ['${node.value} := 0', '${node.value} = 0'] {
		if source[..end].last_index(needle) != none {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) cast_expression_diagnostic_pos(node flat.Node, target_name string) token.Pos {
	if !node.pos.is_valid() || target_name == '' {
		return node.pos
	}
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	offset := int_min(int_max(node.pos.offset, 0), source.len)
	line_start := if relative := source[..offset].last_index('\n') {
		relative + 1
	} else {
		0
	}
	line_end := source.index_after('\n', offset) or { source.len }
	line := source[line_start..line_end]
	relative := line.index('${target_name}(') or { return node.pos }
	start := line_start + relative
	mut depth := 0
	for i in start + target_name.len .. line_end {
		if source[i] == `(` {
			depth++
		} else if source[i] == `)` {
			depth--
			if depth == 0 {
				return token.new_span(node.pos.id, start, i + 1)
			}
		}
	}
	return node.pos
}

fn (tc &TypeChecker) unknown_cast_type_diagnostic_pos(node flat.Node, target_name string) token.Pos {
	mut result := tc.cast_expression_diagnostic_pos(node, target_name)
	cast_start := result.offset
	short_name := target_name.all_after_last('.')
	if short_name.len != target_name.len && result.end > result.offset {
		result = token.new_span(result.id, result.offset + target_name.len - short_name.len,
			result.end)
	}
	if cast_start > 0 {
		if file := tc.a.source_files[result.id] {
			if source := tc.source_texts_by_file[file.name] {
				if cast_start <= source.len && source[cast_start - 1] == `&` {
					return token.new_span(result.id, cast_start - 1, result.end)
				}
			}
		}
	}
	return result
}

fn (tc &TypeChecker) source_enclosing_fn_has_generic_param(id flat.NodeId, name string) bool {
	if name == '' || !tc.valid_node_id(id) {
		return false
	}
	node_idx := int(id)
	if name.len == 1 && name[0] >= `A` && name[0] <= `Z` {
		mask := u32(1) << u32(name[0] - `A`)
		if node_idx < tc.enclosing_generic_param_masks.len {
			return tc.enclosing_generic_param_masks[node_idx] & mask != 0
		}
		if node_idx < tc.enclosing_generic_param_ranges.nodes {
			return tc.enclosing_generic_param_ranges.mask_at(node_idx) & mask != 0
		}
	}
	if tc.fn_context.node_id >= 0 && int(id) >= tc.check_range_lo && int(id) <= tc.check_range_hi {
		params := tc.enclosing_generic_params_by_node[tc.fn_context.node_id] or { return false }
		return generic_param_ids_contain_name(params, name)
	}
	if tc.node_indexes_trusted {
		mut current_idx := int(id)
		for current_idx >= 0 && current_idx < tc.a.nodes.len {
			node := tc.a.nodes[current_idx]
			if node.kind == .fn_decl {
				params := tc.enclosing_generic_params_by_node[current_idx] or { return false }
				return generic_param_ids_contain_name(params, name)
			}
			if current_idx >= tc.parsed_nodes_len {
				return false
			}
			parent_idx := int(tc.parsed_parent_id(flat.NodeId(current_idx)))
			if parent_idx == current_idx {
				return false
			}
			current_idx = parent_idx
		}
		return false
	}
	node := tc.a.nodes[int(id)]
	file := tc.a.source_files[node.pos.id] or { return false }
	source := tc.source_texts_by_file[file.name] or { return false }
	offset := int_min(int_max(node.pos.offset, 0), source.len)
	// Scan by index: substr copies of the file prefix/suffix here made every
	// call allocate whole-file-sized temporaries, which multiplied into
	// gigabytes on self-host builds.
	mut fn_start := -1
	for i := offset - 3; i >= 0; i-- {
		if source[i] == `f` && source[i + 1] == `n` && source[i + 2] == ` ` {
			fn_start = i
			break
		}
	}
	if fn_start < 0 {
		return false
	}
	mut header_end := -1
	for i := fn_start; i < source.len; i++ {
		if source[i] == `{` {
			header_end = i
			break
		}
	}
	if header_end < 0 {
		return false
	}
	header := source[fn_start..header_end]
	mut search_start := 0
	for search_start < header.len {
		open_relative := header[search_start..].index_u8(`[`)
		if open_relative < 0 {
			break
		}
		open := search_start + open_relative
		close_relative := header[open + 1..].index_u8(`]`)
		if close_relative < 0 {
			break
		}
		close := open + 1 + close_relative
		for param in header[open + 1..close].split(',') {
			if param.trim_space() == name {
				return true
			}
		}
		search_start = close + 1
	}
	return false
}

// check_cast_without_argument reports a type cast with empty parentheses, like `Struct()`
// or `int()`. The parser recovers from the missing value with an empty child, which
// code generation would otherwise lower to an invalid cast of `0`.
fn (mut tc TypeChecker) check_cast_without_argument(id flat.NodeId, node flat.Node, target Type) {
	type_name := if node.value_text().len > 0 { node.value_text() } else { target.name() }
	hint := if struct_type_from_type(target) != none {
		'use `${type_name}{}` to create a struct'
	} else {
		'use e.g. `${type_name}(x)`'
	}
	tc.record_error_at(.assignment_mismatch, 'type cast `${type_name}()` is missing its argument, ${hint}',
		id, node.pos)
}

fn (mut tc TypeChecker) check_cast_to_string(id flat.NodeId, node flat.Node, child_id flat.NodeId, actual Type, target Type) bool {
	if target !is String || actual is String {
		return false
	}
	expr := tc.source_text_for_node(child_id)
	clean_actual := unalias_type(actual)
	if clean_actual is Primitive {
		if clean_actual.props.has(.boolean) || clean_actual.props.has(.integer)
			|| clean_actual.props.has(.float) {
			actual_name := actual.name()
			message := if clean_actual.props.has(.boolean)
				|| (clean_actual.props.has(.integer) && clean_actual.props.has(.unsigned)
					&& clean_actual.size == 8) {
				'cannot cast type `${actual_name}` to string, use `${expr}.str()` instead.'
			} else {
				'cannot cast number to string, use `${expr}.str()` instead.'
			}
			tc.record_error_at(.assignment_mismatch, message, id, node.pos)
			return true
		}
	}
	if clean_actual is Enum {
		tc.record_error_at(.assignment_mismatch, 'cannot cast enum to string, use ${expr}.str() instead.', id, node.pos)
		return true
	}
	if clean_actual is SumType {
		tc.record_error_at(.assignment_mismatch, 'cannot cast sumtype `${actual.name()}` to string, use `${expr}.str()` instead.', id, node.pos)
		tc.record_error_at(.assignment_mismatch, 'cannot cast `${actual.name()}` sum type value to `string`, use `${expr} as string` instead', id, node.pos)
		return true
	}
	if clean_actual is Struct {
		tc.record_error_at(.assignment_mismatch, 'cannot cast struct `${actual.name()}` to `string`', id, node.pos)
		return true
	}
	if clean_actual is Map {
		tc.record_error_at(.assignment_mismatch, 'cannot cast map to string.', id, node.pos)
		return true
	}
	if clean_actual is Array && is_byte_type(clean_actual.elem_type) {
		tc.record_error_at(.assignment_mismatch, 'cannot cast []u8 to string, use `${expr}.bytestr()` or `${expr}.str()` instead.', id, node.pos)
		return true
	}
	if clean_actual is Pointer {
		if is_byte_type(unalias_type(clean_actual.base_type)) {
			tc.record_error_at(.assignment_mismatch, 'to convert a C string buffer pointer to a V string, use x.vstring() instead of string(x)', id, node.pos)
		}
		tc.record_error_at(.assignment_mismatch, 'cannot cast pointer type `${actual.name()}` to string, use `&u8(${expr}).vstring()` or `cstring_to_vstring(${expr})` instead.', id, node.pos)
		return true
	}
	if clean_actual is FnType {
		tc.record_error_at(.assignment_mismatch, 'cannot cast function `${expr}` to string', id, node.pos)
		return true
	}
	return false
}

fn (mut tc TypeChecker) check_cast_from_string(id flat.NodeId, node flat.Node, child_id flat.NodeId, actual Type, target Type) bool {
	if unalias_type(actual) !is String || target is String {
		return false
	}
	if tc.expr_is_synthetic_embed_file_value(id) {
		return false
	}
	expr := tc.source_text_for_node(child_id)
	clean_target := unalias_type(target)
	target_source_id := node.source_value_id()
	target_name_id := if target_source_id != 0 { target_source_id } else { target.source_type_id() }
	target_name := flat.source_type_name(target_name_id)
	if clean_target is USize {
		tc.record_error_at(.assignment_mismatch, 'cannot cast type `${actual.name()}` to `${target_name}`', id, node.pos)
		return true
	}
	if clean_target is Primitive
		&& (clean_target.props.has(.integer) || clean_target.props.has(.float)) {
		if clean_target.props.has(.integer) && clean_target.props.has(.unsigned)
			&& clean_target.size == 8 {
			tc.record_error_at(.assignment_mismatch, 'cannot cast type `${actual.name()}` to `${target_name}`', id, node.pos)
			return true
		}
		tc.record_error_at(.assignment_mismatch, 'cannot cast string to `${target_name}`, use `${expr}.${target_name}()` instead.', id, node.pos)
		return true
	}
	if clean_target is Char {
		tc.record_error_at(.assignment_mismatch, 'cannot cast string to `char`, use `${expr}[index]` instead.', id, node.pos)
		return true
	}
	if clean_target is Rune {
		tc.record_error_at(.assignment_mismatch, 'cannot cast `string` to rune, use `${expr}.runes()` instead.', id, node.pos)
		return true
	}
	if clean_target is Enum {
		enum_id := clean_target.source_type_id()
		enum_dotted := flat.source_type_shape(enum_id).has(.dotted)
		// Diagnostic text only: build it without interning a spelling.
		enum_text := flat.source_type_name(enum_id)
		enum_name := if enum_dotted && flat.source_type_syntax(enum_id).first_dot_prefix() == 0 {
			'main${enum_text}'
		} else if enum_dotted {
			enum_text
		} else {
			module_name := if tc.cur_module.len > 0 { tc.cur_module } else { 'main' }
			'${module_name}.${enum_text}'
		}
		tc.record_error_with_details_at(.assignment_mismatch, 'cannot cast `string` to `enum`', id, node.pos, [
			'use ${enum_name}.from_string(${expr}) instead',
		])
		return true
	}
	if clean_target is Pointer {
		if clean_target.base_type is Alias && unalias_type(clean_target.base_type) is String {
			return false
		}
		if target_name_id in [flat.source_type_voidptr, flat.source_type_byteptr,
			flat.source_type_charptr] {
			outside_unsafe := if target_name_id == flat.source_type_voidptr || tc.unsafe_depth > 0 {
				''
			} else {
				' outside `unsafe`'
			}
			tc.record_error_at(.assignment_mismatch, 'cannot cast string to `${target_name}`${outside_unsafe}, use ${target_name}(s.str) instead', id, node.pos)
		} else if struct_type_from_type(clean_target.base_type) != none {
			tc.record_error_at(.assignment_mismatch, 'cannot cast `${actual.name()}` to `${target_name}`', id, node.pos)
		} else {
			tc.record_error_at(.assignment_mismatch, 'cannot cast string to `${target_name}`, use `${expr}.str` instead.', id, node.pos)
		}
		return true
	}
	return false
}

fn (tc &TypeChecker) expr_is_synthetic_embed_file_value(id flat.NodeId) bool {
	mut current := id
	for _ in 0 .. 4 {
		parent_id := tc.direct_parent_id(current)
		if !tc.valid_node_id(parent_id) {
			return false
		}
		parent := tc.a.node(parent_id)
		if parent.kind == .struct_init {
			return parent.source_value_id() == checker_tail_source_embed_file_data
		}
		current = parent_id
	}
	return false
}

fn (mut tc TypeChecker) check_integer_literal_cast_overflow(id flat.NodeId, node flat.Node, child_id flat.NodeId, target Type) {
	clean_target := unalias_type(target)
	if clean_target !is Primitive || !clean_target.props.has(.integer) {
		return
	}
	mut literal := tc.integer_literal_source(child_id) or { return }
	literal = literal.replace('_', '')
	if literal.len == 0 {
		return
	}
	is_negative := literal[0] == `-`
	mut magnitude := literal
	if literal[0] == `-` || literal[0] == `+` {
		magnitude = literal[1..]
	}
	if magnitude.len == 0 {
		return
	}
	bit_size := if clean_target.size == 0 { platform_int_bits() } else { int(clean_target.size) }
	target_name := target.name()
	radix := integer_literal_radix(magnitude)
	if bit_size > 64 {
		// strconv stops at 64 bits, so the digits are compared against the largest
		// value the type holds. The limit is decimal while the literal may be
		// written in any base, so the magnitude is converted first: comparing the
		// source text by length let `0x100000000000000000000000000000000` (2^128)
		// through and rejected a valid 65-bit binary literal.
		// The negative limit is the magnitude of the minimum, because that is the
		// one value whose positive counterpart does not exist.
		limit := if clean_target.props.has(.unsigned) {
			'340282366920938463463374607431768211455'
		} else if is_negative {
			'170141183460469231731687303715884105728'
		} else {
			'170141183460469231731687303715884105727'
		}
		digits := decimal_magnitude_of_base(magnitude, radix) or {
			tc.record_error_at(.assignment_mismatch, 'value `${literal}` overflows `${target_name}`', id, node.pos)
			return
		}
		if decimal_magnitude_exceeds(digits, limit) {
			tc.record_error_at(.assignment_mismatch, 'value `${literal}` overflows `${target_name}`', id, node.pos)
		}
		return
	}
	value, parse_error := strconv.common_parse_uint2(magnitude, util.v_literal_parse_base(magnitude), bit_size)
	if parse_error == -3 {
		tc.record_error_at(.assignment_mismatch, 'value `${literal}` overflows `${target_name}`', id, node.pos)
		return
	}
	if parse_error != 0 || clean_target.props.has(.unsigned) {
		return
	}
	unsigned_max := if bit_size >= 64 {
		max_u64
	} else {
		(u64(1) << bit_size) - 1
	}
	signed_max := (u64(1) << (bit_size - 1)) - 1
	overflows_sign_bit := value == unsigned_max
		|| (is_negative && value == signed_max + 2)
		|| (!is_negative && value == signed_max + 1)
	if overflows_sign_bit {
		tc.record_warning_at(.assignment_mismatch, 'value `${literal}` overflows `${target_name}`, this will be considered hard error soon', id, node.pos)
	}
}

// integer_literal_radix returns the base a magnitude is written in. The sign has
// already been stripped by the caller.
fn integer_literal_radix(magnitude string) int {
	if magnitude.len >= 2 && magnitude[0] == `0` {
		match magnitude[1] {
			`x`, `X` { return 16 }
			`o`, `O` { return 8 }
			`b`, `B` { return 2 }
			else {}
		}
	}
	return 10
}

// decimal_magnitude_of_base renders a magnitude written in `radix` as decimal
// digits, so a decimal limit can be compared with it whatever base the source
// used. strconv parses 64 bits at most and this exists for the widths above
// that, so the conversion is a digit at a time and needs no wide arithmetic. A
// value with more digits than a 128-bit one has cannot fit the target either,
// and none comes back for it.
fn decimal_magnitude_of_base(magnitude string, radix int) ?string {
	start := if radix != 10 && magnitude.len >= 2 { 2 } else { 0 }
	digits := magnitude[start..]
	if digits.len == 0 {
		return none
	}
	// One byte per decimal digit, least significant first. 128 bits need 39
	// digits; the room above that is for a value too large to be a concern here.
	mut out := []u8{len: 48, init: 0}
	mut out_len := 0
	for ch in digits {
		digit := if ch >= `0` && ch <= `9` {
			int(ch - `0`)
		} else if ch >= `a` && ch <= `f` {
			int(ch - `a`) + 10
		} else if ch >= `A` && ch <= `F` {
			int(ch - `A`) + 10
		} else {
			return none
		}
		if digit >= radix {
			return none
		}
		mut carry := digit
		for i in 0 .. out_len {
			scaled := int(out[i]) * radix + carry
			out[i] = u8(scaled % 10)
			carry = scaled / 10
		}
		for carry > 0 {
			if out_len >= out.len {
				return none
			}
			out[out_len] = u8(carry % 10)
			carry /= 10
			out_len++
		}
	}
	if out_len == 0 {
		return '0'
	}
	mut text := []u8{len: out_len}
	for i in 0 .. out_len {
		text[out_len - 1 - i] = out[i] + `0`
	}
	return text.bytestr()
}

// Compares a literal's digits against a limit too large for u64. Leading zeros go
// first, then the shorter number is the smaller one, and equal lengths compare
// digit by digit through the string ordering.
fn decimal_magnitude_exceeds(magnitude string, limit string) bool {
	mut start := 0
	for start < magnitude.len && magnitude[start] == `0` {
		start++
	}
	digits := magnitude[start..]
	mut limit_start := 0
	for limit_start < limit.len && limit[limit_start] == `0` {
		limit_start++
	}
	trimmed := limit[limit_start..]
	if digits.len != trimmed.len {
		return digits.len > trimmed.len
	}
	return digits > trimmed
}

fn (tc &TypeChecker) integer_literal_source(id flat.NodeId) ?string {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .int_literal {
		text := tc.source_text_for_node(id)
		return if text.len > 0 { text } else { node.value }
	}
	if node.kind == .prefix && node.op in [.plus, .minus] && node.children_count == 1 {
		child_id := tc.a.child(&node, 0)
		if tc.a.nodes[int(child_id)].kind == .int_literal {
			return tc.source_text_for_node(id)
		}
	}
	if node.kind in [.expr_stmt, .paren] && node.children_count == 1 {
		return tc.integer_literal_source(tc.a.child(&node, 0))
	}
	if node.kind == .block {
		tail_id := tc.branch_tail_expr_id(id)
		if tc.valid_node_id(tail_id) && tail_id != id {
			return tc.integer_literal_source(tail_id)
		}
	}
	if node.kind == .comptime_if {
		take_then := tc.comptime_type_condition_value(node.value) or { return none }
		branch_index := if take_then { 0 } else { 1 }
		if branch_index >= node.children_count {
			return none
		}
		tail_id := tc.branch_tail_expr_id(tc.a.child(&node, branch_index))
		if tc.valid_node_id(tail_id) && tail_id != id {
			return tc.integer_literal_source(tail_id)
		}
	}
	return none
}

fn (mut tc TypeChecker) check_untyped_integer_literal_overflow(id flat.NodeId) {
	node := tc.a.node(id)
	// Even a hexadecimal literal this short fits a signed 64-bit integer.
	// Check both the token and its source span before skipping source queries:
	// generated literals can retain a different source expression's position.
	if node.kind == .int_literal && node.value.len > 0 && node.value.len <= 15
		&& node.pos.end > node.pos.offset && node.pos.end - node.pos.offset <= 15 {
		return
	}
	mut parent_id := tc.direct_parent_id(id)
	if tc.valid_node_id(parent_id) {
		parent := tc.a.node(parent_id)
		if parent.kind == .prefix && parent.op in [.plus, .minus] {
			parent_id = tc.direct_parent_id(parent_id)
		}
	}
	if tc.valid_node_id(parent_id) && tc.a.node(parent_id).kind == .cast_expr {
		return
	}
	if tc.valid_node_id(parent_id) && tc.a.node(parent_id).kind == .enum_field {
		enum_id := tc.direct_parent_id(parent_id)
		if tc.valid_node_id(enum_id) && tc.a.node(enum_id).kind == .enum_decl
			&& (tc.a.node(enum_id).enum_backing_type_id() != 0 || tc.a.node(enum_id).generic_params().len > 0) {
			return
		}
	}
	mut literal := tc.integer_literal_source(id) or { return }
	literal = literal.replace('_', '')
	if literal.len == 0 {
		return
	}
	is_negative := literal[0] == `-`
	mut magnitude := literal
	if literal[0] in [`-`, `+`] {
		magnitude = literal[1..]
	}
	if magnitude.len == 0 {
		return
	}
	value, parse_error := strconv.common_parse_uint2(magnitude, util.v_literal_parse_base(magnitude), 64)
	overflows := parse_error == -3 || (parse_error == 0 && is_negative && value > (u64(1) << 63))
	if overflows {
		tc.record_error_at(.assignment_mismatch, 'integer literal ${literal} overflows int', id, tc.a.node(id).pos)
	}
}

fn (tc &TypeChecker) implicit_int_literal_overflows(id flat.NodeId) bool {
	mut literal := tc.integer_literal_source(id) or { return false }
	literal = literal.replace('_', '')
	if literal.len == 0 {
		return false
	}
	is_negative := literal[0] == `-`
	mut magnitude := literal
	if literal[0] == `-` || literal[0] == `+` {
		magnitude = literal[1..]
	}
	if magnitude.len == 0 {
		return false
	}
	value, parse_error := strconv.common_parse_uint2(magnitude, util.v_literal_parse_base(magnitude), 32)
	if parse_error == -3 {
		return true
	}
	if parse_error != 0 {
		return false
	}
	if is_negative {
		return value > u64(2_147_483_648)
	}
	return value > u64(2_147_483_647)
}

struct IntegerTypeRange {
	bits        int
	is_unsigned bool
	name        u32
}

fn integer_type_range(typ Type) ?IntegerTypeRange {
	clean := unalias_type(typ)
	if clean is Primitive {
		if !clean.props.has(.integer) {
			return none
		}
		return IntegerTypeRange{
			bits:        if clean.size == 0 { platform_int_bits() } else { int(clean.size) }
			is_unsigned: clean.props.has(.unsigned)
			name:        typ.source_type_id()
		}
	}
	if clean is ISize {
		return IntegerTypeRange{
			bits: 64
			name: typ.source_type_id()
		}
	}
	if clean is USize {
		return IntegerTypeRange{
			bits:        64
			is_unsigned: true
			name:        typ.source_type_id()
		}
	}
	if clean is Rune {
		return IntegerTypeRange{
			bits: 32
			name: typ.source_type_id()
		}
	}
	return none
}

fn (mut tc TypeChecker) warn_if_integer_literal_outside_known_type_range(id flat.NodeId, expected Type, warning_pos token.Pos) {
	if expected is Alias {
		return
	}
	type_range := integer_type_range(expected) or { return }
	mut literal := tc.integer_literal_source(id) or { return }
	literal = literal.replace('_', '')
	if !integer_literal_outside_range(literal, type_range) {
		return
	}
	tc.record_warning_at(.call_arg_mismatch, 'value `${literal}` is outside the range of `${type_range.name_text()}` in argument, this will be considered hard error soon', id, warning_pos)
	if integer_literal_overflows_signed_64(literal) {
		tc.record_error_at(.assignment_mismatch, 'integer literal ${literal} overflows int', id, tc.a.nodes[int(id)].pos)
	}
}

fn integer_literal_outside_range(literal string, type_range IntegerTypeRange) bool {
	if literal == '' || type_range.bits <= 0 {
		return false
	}
	is_negative := literal[0] == `-`
	mut magnitude := literal
	if literal[0] == `-` || literal[0] == `+` {
		magnitude = literal[1..]
	}
	if magnitude.len == 0 {
		return false
	}
	value, parse_error := strconv.common_parse_uint2(magnitude, util.v_literal_parse_base(magnitude), 64)
	if parse_error == -3 {
		return true
	}
	if parse_error != 0 {
		return false
	}
	if type_range.is_unsigned {
		return is_negative || value > enum_backing_unsigned_max(type_range.bits)
	}
	minimum_magnitude := if type_range.bits >= 64 {
		u64(1) << 63
	} else {
		u64(1) << (type_range.bits - 1)
	}
	maximum := minimum_magnitude - 1
	if is_negative {
		return value > minimum_magnitude
	}
	return value > maximum
}

fn integer_literal_overflows_signed_64(literal string) bool {
	if literal.len < 2 || literal[0] != `-` {
		return false
	}
	value, parse_error := strconv.common_parse_uint2(literal[1..], util.v_literal_parse_base(literal[1..]), 64)
	return parse_error == -3 || (parse_error == 0 && value > (u64(1) << 63))
}

fn (tc &TypeChecker) call_has_postfix_propagation(call flat.Node) bool {
	file := tc.a.source_files[call.pos.id] or { return false }
	source := tc.source_texts_by_file[file.name] or { return false }
	mut after_call := int_min(int_max(call.pos.end, 0), source.len)
	for after_call < source.len && source[after_call].is_space() {
		after_call++
	}
	if after_call + 3 <= source.len && source[after_call..after_call + 3] == '!in' {
		return false
	}
	return after_call < source.len && source[after_call] in [`!`, `?`]
}

fn (tc &TypeChecker) result_call_is_deferred_to_or_expr(call_id flat.NodeId) bool {
	mut value_id := call_id
	mut parent_id := tc.direct_parent_id(value_id)
	for tc.valid_node_id(parent_id) {
		parent := tc.a.node(parent_id)
		if parent.kind == .decl_assign {
			mut binding_name := ''
			mut binding_pos := token.Pos{}
			for i := 0; i + 1 < parent.children_count; i += 2 {
				if tc.a.child(parent, i + 1) != value_id {
					continue
				}
				lhs := tc.a.child_node(parent, i)
				if lhs.kind == .ident && lhs.value != '_' {
					binding_name = lhs.value
					binding_pos = lhs.pos
				}
				break
			}
			if binding_name.len == 0 || tc.fn_context.node_id < 0
				|| tc.fn_context.node_id >= tc.a.nodes.len {
				return false
			}
			fn_id := flat.NodeId(tc.fn_context.node_id)
			mut stack := []flat.NodeId{}
			stack << fn_id
			for stack.len > 0 {
				candidate_id := stack.pop()
				candidate := tc.a.node(candidate_id)
				if candidate.kind == .fn_literal && candidate_id != fn_id {
					continue
				}
				if candidate.kind == .ident && candidate.value == binding_name
					&& candidate.pos.id == binding_pos.id
					&& candidate.pos.offset > binding_pos.offset {
					mut current_id := candidate_id
					for {
						current_parent_id := tc.direct_parent_id(current_id)
						if !tc.valid_node_id(current_parent_id) {
							break
						}
						current_parent := tc.a.node(current_parent_id)
						if current_parent.kind == .or_expr {
							return current_parent.children_count > 0
								&& tc.a.child(current_parent, 0) == current_id
						}
						if current_parent.kind == .fn_decl {
							break
						}
						current_id = current_parent_id
					}
				}
				for i in 0 .. candidate.children_count {
					stack << tc.a.child(candidate, i)
				}
			}
			return false
		}
		if parent.kind !in [.paren, .expr_stmt] || parent.children_count == 0
			|| tc.a.child(parent, 0) != value_id {
			return false
		}
		value_id = parent_id
		parent_id = tc.direct_parent_id(value_id)
	}
	return false
}

fn (mut tc TypeChecker) record_unhandled_result_call(call_id flat.NodeId, result_type ResultType) {
	if !tc.valid_node_id(call_id) {
		return
	}
	call := tc.a.nodes[int(call_id)]
	if call.kind != .call {
		return
	}
	parent_id := tc.direct_parent_id(call_id)
	if tc.valid_node_id(parent_id) {
		parent := tc.a.node(parent_id)
		if parent.kind == .or_expr && parent.value in ['!', '?'] && parent.children_count > 0
			&& tc.a.child(parent, 0) == call_id {
			return
		}
	}
	if tc.call_has_postfix_propagation(call) {
		return
	}
	if tc.result_call_is_deferred_to_or_expr(call_id) {
		return
	}
	name := tc.call_display_name(call)
	tc.record_error_at(.call_arg_mismatch, '${name}() returns `${Type(result_type).name()}`, so it should have either an `or {}` block, or `!` at the end', call_id, tc.wrapped_operand_diagnostic_pos(call_id))
}

fn type_id_contains_any(type_id u32) bool {
	return checker_tail_source_any in flat.source_type_syntax(type_id).words()
}

fn (mut tc TypeChecker) check_as_expr(id flat.NodeId, node flat.Node) {
	if node.children_count == 0 {
		return
	}
	child_id := tc.a.child(&node, 0)
	tc.check_node(child_id)
	if tc.expr_has_explicit_mut_marker(child_id) {
		tc.check_lvalue_mutability(child_id)
	}
	child_type := tc.resolve_type(child_id)
	if child_type is ResultType && tc.a.node(child_id).kind == .call {
		tc.record_unhandled_result_call(child_id, child_type)
		return
	}
	target_type_name_id := comptime_static_unwrap_type_id(node.source_value_id())
	if flat.source_type_shape(target_type_name_id).has(.dotted)
		&& !interface_pattern_is_collapsed_container_id(node.source_value_id())
		&& !tc.type_name_known(target_type_name_id) {
		target_syntax := flat.source_type_syntax(target_type_name_id)
		if target_syntax.qualifier() != 0 && target_syntax.unqualified() != 0 {
			resolved_target_id := tc.unique_qualified_type_name(target_syntax.qualifier()) or { target_syntax.qualifier() }
			qualified_target := if flat.source_type_shape(resolved_target_id).has(.dotted) {
				flat.source_type_name(resolved_target_id)
			} else {
				'${if tc.cur_module.len > 0 { tc.cur_module } else { 'main' }}.${flat.source_type_name(resolved_target_id)}'
			}
			tc.record_error_with_details_at(.condition_mismatch, 'indeterminate `as` cast, use parenthesis to clarity', id, tc.as_operator_pos(id, node, child_id), [
				'for example `(${tc.source_text_for_node(child_id)} as ${qualified_target}).${flat.source_type_name(target_syntax.unqualified())}`',
			])
			return
		}
	}
	if node.value_text().len > 0 && !interface_pattern_is_collapsed_container_id(node.source_value_id())
		&& flat.source_type_syntax(node.source_value_id()).named_type() && !tc.type_name_known(node.source_value_id()) {
		pos := tc.as_operator_pos(id, node, child_id)
		tc.record_error_at(.unknown_type, tc.unknown_type_message(node.value_text(), id), id, pos)
		tc.record_error_at(.assignment_mismatch, 'cannot cast `${tc.diagnostic_type_name(child_type)}` to `${node.value_text()}`', id, pos)
		return
	}
	if child_type is OptionType {
		target_type := tc.parse_type(node.source_value_id())
		if target_type is OptionType && tc.type_compatible(child_type, target_type)
			&& tc.type_compatible(target_type, child_type) {
			return
		}
		child := tc.a.node(child_id)
		if child.kind == .ident {
			declared := tc.cur_scope.lookup_id(child.name_id()) or { Type(Unknown{}) }
			clean_declared := unalias_type(unwrap_pointer(declared))
			// A sum type can itself contain an optional variant. After an `is ?T`
			// smartcast, the expression type is `?T`, but the `as ?T` operation still
			// applies to the declared sum value rather than to an outer Option.
			if clean_declared !is SumType && clean_declared !is Interface {
				tc.record_error_at(.assignment_mismatch, 'variable `${child.value}` is an Option, it must be unwrapped first', child_id, tc.node_value_diagnostic_pos(child_id))
				return
			}
		}
	}
	if is_unresolved_name_type(child_type) {
		return
	}
	as_child_type := if child_type is OptionType { *child_type.base_type } else { child_type }
	mut clean_child := *unalias_type(unwrap_pointer(as_child_type))
	if clean_child !is SumType && clean_child !is Interface {
		child := tc.a.node(child_id)
		mut declared_type := Type(Unknown{})
		if child.kind == .ident {
			declared_type = tc.cur_scope.lookup_id(child.name_id()) or { Type(Unknown{}) }
		} else if child.kind == .selector {
			declared_type = tc.selector_declared_value_type(*child) or { Type(Unknown{}) }
		}
		declared_type = unalias_type(unwrap_pointer(declared_type))
		if declared_type is SumType || declared_type is Interface {
			clean_child = declared_type
		}
	}
	if clean_child !is SumType && clean_child !is Interface {
		target := unalias_type(tc.parse_type(node.source_value_id()))
		if clean_child.source_type_id() == target.source_type_id() {
			return
		}
		suffix := if target is SumType {
			' - use e.g. `${node.value_text()}(some_expr)` instead.'
		} else {
			''
		}
		tc.record_error_at(.assignment_mismatch, 'cannot cast non-sum type `${clean_child.name()}` using `as`${suffix}', id, tc.as_operator_pos(id, node, child_id))
		return
	}
	if clean_child is SumType {
		target := tc.parse_type(node.source_value_id())
		target_is_generic_param := tc.active_generic_param(node.value_text())
			|| tc.node_has_enclosing_generic_param(id, node.value_text())
			|| tc.source_enclosing_fn_has_generic_param(id, node.value_text())
		if target is Unknown && target_is_generic_param {
			return
		}
		clean_target := unalias_type(target)
		if clean_target is SumType && clean_target.source_type_id() == clean_child.source_type_id() {
			return
		}
		if !tc.sum_type_contains_variant(clean_child, target) {
			tc.record_error_at(.assignment_mismatch, 'cannot cast `${clean_child.name()}` to `${target.name()}`', id, tc.as_operator_pos(id, node, child_id))
			return
		}
	}

	if clean_child is Interface && !is_ierror_type(clean_child) && node.value_text().len > 0
		&& !interface_pattern_is_collapsed_container_id(node.source_value_id())
		&& !tc.active_generic_param(node.value_text())
		&& !tc.node_has_enclosing_generic_param(id, node.value_text())
		&& !tc.source_enclosing_fn_has_generic_param(id, node.value_text()) {
		// A concrete type that can never be in the interface is refused, as `is`
		// refuses it; `iface as OtherIface` stays a run-time test.
		if _ := tc.resolve_interface_pattern_interface(node.source_value_id()) {
		} else if concrete_source_id := tc.resolve_interface_match_pattern(node.source_value_id()) {
			concrete_type := unwrap_pointer(tc.parse_type(concrete_source_id))
			if concrete_type !is Interface
				&& !tc.named_type_implements_interface(method_type_name(concrete_type), clean_child.source_type_id())
				&& tc.should_diagnose(id) {
				pos := tc.as_operator_pos(id, node, child_id)
				tc.record_interface_implementation_error(.assignment_mismatch, concrete_type,
					clean_child, id, pos)
				tc.record_error_at(.assignment_mismatch, "`${node.value_text()}` doesn't implement interface `${clean_child.name()}`", id, pos)
				return
			}
		}
	}
	if node.value_text().len == 0 || !interface_pattern_is_collapsed_container_id(node.source_value_id()) {
		return
	}

	if node.value_text().len == 0 || !interface_pattern_is_collapsed_container_id(node.source_value_id()) {
		return
	}
	expr_type := unalias_type(unwrap_pointer(tc.resolve_type(child_id)))
	if expr_type is Interface && !tc.interface_has_no_requirements(expr_type.source_type_id())
		&& tc.should_diagnose(id) {
		tc.record_error(.condition_mismatch, '`${node.value_text()}` is not compatible with interface `${expr_type.name()}`', id)
	}
}

fn (tc &TypeChecker) as_operator_pos(id flat.NodeId, node flat.Node, child_id flat.NodeId) token.Pos {
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	child := tc.a.node(child_id)
	start := int_max(0, child.pos.end)
	end := int_min(node.pos.end, source.len)
	if start < end {
		if relative := source[start..end].index(' as ') {
			op_start := start + relative + 1
			return token.new_span(node.pos.id, op_start, op_start + 2)
		}
	}
	return tc.node_value_diagnostic_pos(id)
}

fn (tc &TypeChecker) sizeof_type_diagnostic_pos(id flat.NodeId, name string) token.Pos {
	if !tc.valid_node_id(id) {
		return token.Pos{}
	}
	node := tc.a.node(id)
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	anchor := int_max(0, int_min(node.pos.offset, source.len))
	if span := closest_text_span(source, name, anchor, node.pos.id) {
		end := if span.end < source.len && source[span.end] == `]` {
			span.end + 1
		} else {
			span.end
		}
		return token.new_span(span.id, span.offset, end)
	}
	return node.pos
}

// sizeof_arg_is_type resolves the type candidate of an ambiguous sizeof argument.
pub fn (tc &TypeChecker) sizeof_arg_is_type(node flat.Node) bool {
	return node.source_value_id() != 0 && tc.type_name_known(node.source_value_id())
}

// sizeof_value_declaration finds a qualified constant's initializer or value declaration.
pub fn (tc &TypeChecker) sizeof_value_declaration(name string) ?flat.NodeId {
	if initializer := tc.const_exprs[name] {
		return initializer
	}
	if name !in tc.const_types && !tc.global_names[name] {
		return none
	}
	mut module_name := ''
	for idx in tc.top_level_idx {
		node := tc.a.nodes[idx]
		if node.kind == .file {
			module_name = ''
		} else if node.kind == .module_decl {
			module_name = node.value
		} else if node.kind in [.global_decl, .const_decl] {
			for i in 0 .. node.children_count {
				field_id := tc.a.child(&node, i)
				field := tc.a.node(field_id)
				qualified := if module_name in ['', 'main', 'builtin'] {
					field.value
				} else {
					'${module_name}.${field.value}'
				}
				if qualified == name {
					return field_id
				}
			}
		}
	}
	return none
}

// sizeof_value_conditions returns the original branch guards for a value declaration.
pub fn (tc &TypeChecker) sizeof_value_conditions(declaration flat.NodeId) []string {
	mut child := declaration
	mut conditions := []string{}
	for int(child) >= 0 && int(child) < tc.parsed_nodes_len {
		parent_id := tc.parsed_parent_id(child)
		if int(parent_id) < 0 || int(parent_id) >= tc.a.nodes.len || parent_id == child {
			break
		}
		parent := tc.a.nodes[int(parent_id)]
		if parent.kind == .comptime_if {
			if parent.children_count > 0 && tc.a.child(&parent, 0) == child {
				conditions << parent.value
			} else if parent.children_count > 1 && tc.a.child(&parent, 1) == child {
				conditions << '!(${parent.value})'
			}
		}
		child = parent_id
	}
	return conditions
}

fn (tc &TypeChecker) sizeof_value_selector_known(value string) bool {
	base := if value.contains('.') { value.all_before('.') } else { value }
	if base.len == 0 {
		return false
	}
	if _ := tc.cur_scope.lookup_id(flat.source_type_id(base)) {
		return true
	}
	return tc.global_names[tc.qualify_name(base)]
}

fn (tc &TypeChecker) generic_type_arg_diagnostic_pos(id flat.NodeId) token.Pos {
	if !tc.valid_node_id(id) {
		return token.Pos{}
	}
	node := tc.a.node(id)
	if !node.pos.is_valid() {
		return node.pos
	}
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	return token.new_span(node.pos.id, int_max(0, node.pos.offset - 1), int_min(node.pos.end + 1, source.len))
}

fn (mut tc TypeChecker) check_in_expr(id flat.NodeId, node flat.Node) {
	if node.children_count < 2 {
		return
	}
	value_id := tc.a.child(&node, 0)
	container_id := tc.a.child(&node, 1)
	tc.check_node(value_id)
	mut value_type_raw := tc.resolve_type(value_id)
	mut value_type := unalias_type(value_type_raw)
	container := tc.a.node(container_id)
	if value_sum_type := in_expr_sum_subject_type(value_type) {
		if container.kind == .array_literal {
			mut all_type_patterns := container.children_count > 0
			for i in 0 .. container.children_count {
				variant_id := tc.a.child(container, i)
				variant := tc.a.node(variant_id)
				pattern_source_id := tc.match_type_pattern(variant) or {
					all_type_patterns = false
					continue
				}
				if tc.sum_variant_type_for_pattern(value_sum_type.source_type_id(), pattern_source_id) != none {
					continue
				}
				pattern := flat.source_type_name(pattern_source_id)
				if flat.source_type_syntax(pattern_source_id).named_type() && !tc.type_name_known(pattern_source_id) {
					tc.record_error_at(.unknown_type, tc.unknown_type_message(pattern, variant_id), variant_id, tc.node_value_diagnostic_pos(variant_id))
				} else {
					tc.record_error_at(.condition_mismatch, '`${value_sum_type.name()}` has no variant `${tc.sum_variant_diagnostic_name(pattern)}`', variant_id, tc.node_value_diagnostic_pos(variant_id))
				}
			}
			if all_type_patterns {
				tc.register_synth_type(container_id, Type(Array{
					elem_type: tc.intern_type_reference(Type(value_sum_type))
				}))
				tc.register_synth_type(id, builtin_bool_type)
				return
			}
		}
	}
	mut literal_id := container_id
	mut fixed_literal := false
	if container.kind == .postfix && container.op == .not && container.children_count == 1 {
		candidate_id := tc.a.child(container, 0)
		if tc.a.node(candidate_id).kind == .array_literal {
			literal_id = candidate_id
			fixed_literal = true
		}
	}
	literal := tc.a.node(literal_id)
	if literal.kind == .array_literal {
		mut expected_elem_type := value_type_raw
		if literal.children_count > 0 {
			first_type := unalias_type(tc.resolve_type(tc.a.child(literal, 0)))
			if first_type is SumType
				&& tc.direct_sum_assignment_variant_matches(value_type_raw, first_type) {
				expected_elem_type = first_type
			} else if tc.a.node(value_id).kind == .enum_val && first_type is Enum {
				// Like `==`, an enum shorthand on the left takes its type from
				// the literal's element type: `.a in [Kind.a]`.
				expected_elem_type = first_type
			}
		}
		expected_container := if fixed_literal {
			Type(ArrayFixed{
				elem_type: tc.intern_type_reference(expected_elem_type)
				len:       literal.children_count
			})
		} else {
			Type(Array{
				elem_type: tc.intern_type_reference(expected_elem_type)
			})
		}
		_ = tc.resolve_expr(container_id, expected_container)
		tc.check_node_with_expected_context(container_id, expected_container)
	} else {
		tc.check_node(container_id)
	}
	container_type_raw := tc.resolve_type(container_id)
	mut container_type := unalias_type(tc.mut_param_expr_base(container_id, container_type_raw) or {
		container_type_raw
	})
	// Like V1, `key in m` also works when `m` is a reference to a map or an array.
	if container_type is Pointer {
		pointed := unalias_type(container_type.base_type)
		if pointed is Map || pointed is Array || pointed is ArrayFixed {
			container_type = pointed
		}
	}
	// Like `==` (see `check_infix`), an enum shorthand on the left takes its
	// type from the right operand. Without this the shorthand keeps the `int`
	// it synthesizes to without context and always mismatches an enum element.
	if tc.a.node(value_id).kind == .enum_val {
		if container_type is Array || container_type is ArrayFixed {
			element_type := if container_type is Array {
				container_type.elem_type
			} else {
				(container_type as ArrayFixed).elem_type
			}
			if unalias_type(element_type) is Enum {
				value_type_raw = tc.resolve_expr(value_id, element_type)
				value_type = unalias_type(value_type_raw)
			}
		} else if container_type is Map {
			if unalias_type(container_type.key_type) is Enum {
				value_type_raw = tc.resolve_expr(value_id, container_type.key_type)
				value_type = unalias_type(value_type_raw)
			}
		}
	}
	op := tc.in_operator_name(value_id, container_id)
	if value_type is MultiReturn || container_type is MultiReturn {
		tc.record_error_at(.condition_mismatch, 'invalid number of operand for `${op}`. Only one allowed on each side.', id, node.pos)
	}
	if tc.a.node(value_id).kind == .none_expr && container.kind == .none_expr {
		tc.record_error_at(.condition_mismatch, 'invalid operator `${op}` to `none` and `none`', id, node.pos)
		tc.record_error_at(.condition_mismatch, '`${op}` can only be used with arrays and maps', id, tc.in_operator_pos(value_id, container_id))
		return
	}
	if value_type is OptionType || value_type is ResultType {
		kind := if value_type is OptionType { 'Option' } else { 'Result' }
		tc.record_error_at(.condition_mismatch, 'unwrapped ${kind} cannot be used with `${op}`', value_id, tc.wrapped_operand_diagnostic_pos(value_id))
		if value_type is ResultType {
			tc.record_unhandled_result_call(value_id, value_type)
		}
		return
	}
	if container_type is Array || container_type is ArrayFixed {
		if container.kind == .array_literal {
			tc.check_in_array_duplicate_items(container)
		}
		element_type := if container_type is Array {
			container_type.elem_type
		} else {
			(container_type as ArrayFixed).elem_type
		}
		// Like `==`, an enum shorthand on the left takes its type from the
		// element type of the right operand: `.a in kinds`.
		if tc.a.node(value_id).kind == .enum_val && unalias_type(element_type) is Enum {
			value_type_raw = tc.resolve_expr(value_id, element_type)
			value_type = unalias_type(value_type_raw)
		}
		pointer_element_compatible := value_type is Pointer
			&& tc.type_compatible(value_type.base_type, element_type)
		if !pointer_element_compatible && !tc.expr_compatible(value_id, value_type, element_type) {
			tc.record_error_at(.condition_mismatch, 'left operand to `${op}` does not match the array element type: expected `${element_type.name()}`, not `${tc.diagnostic_expr_type_name(value_id, value_type_raw)}`', id, node.pos)
		}
		return
	}
	if container_type is Map {
		if !tc.expr_compatible(value_id, value_type, container_type.key_type) {
			tc.record_error_at(.condition_mismatch, 'left operand to `${op}` does not match the map key type: expected `${container_type.key_type.name()}`, not `${tc.diagnostic_expr_type_name(value_id, value_type_raw)}`', id, node.pos)
		}
		return
	}
	if container.kind != .range {
		if container_type !is Unknown {
			tc.record_error_at(.condition_mismatch, '`${op}` can only be used with arrays and maps', id, tc.in_operator_pos(value_id, container_id))
		}
		return
	}
	if value_type is Unknown || value_type.is_integer() || value_type.is_float() {
		return
	}
	tc.record_error_at(.condition_mismatch, '`${tc.diagnostic_expr_type_name(value_id, value_type)}` is an invalid type for range expression', id, tc.in_operator_pos(value_id, container_id))
}

fn in_expr_sum_subject_type(typ Type) ?SumType {
	clean := unalias_type(typ)
	if clean is SumType {
		return clean
	}
	if clean is Pointer {
		return in_expr_sum_subject_type(clean.base_type)
	}
	return none
}

fn (mut tc TypeChecker) check_in_array_duplicate_items(array flat.Node) {
	mut seen := map[string]bool{}
	mut reported := map[string]bool{}
	for i in 0 .. array.children_count {
		item_id := tc.a.child(&array, i)
		item := tc.a.node(item_id)
		if item.kind !in [.ident, .int_literal, .float_literal, .string_literal, .char_literal,
			.bool_literal] {
			continue
		}
		key := '${int(item.kind)}:${item.value}'
		if seen[key] && !reported[key] {
			display := tc.source_text_for_node(item_id).trim_space()
			tc.record_notice_at(.duplicate_decl, 'item `${display}` is duplicated in the list', item_id, item.pos)
			reported[key] = true
		}
		seen[key] = true
	}
}

fn (tc &TypeChecker) in_operator_name(value_id flat.NodeId, container_id flat.NodeId) string {
	value := tc.a.node(value_id)
	container := tc.a.node(container_id)
	if value.pos.id != container.pos.id || !value.pos.is_valid() || !container.pos.is_valid() {
		return 'in'
	}
	file := tc.a.source_files[value.pos.id] or { return 'in' }
	source := tc.source_texts_by_file[file.name] or { return 'in' }
	start := int_min(int_max(0, value.pos.end), source.len)
	end := int_min(int_max(start, container.pos.offset), source.len)
	if start < end && source[start..end].contains('!in') {
		return '!in'
	}
	return 'in'
}

fn (tc &TypeChecker) in_operator_pos(value_id flat.NodeId, container_id flat.NodeId) token.Pos {
	value := tc.a.node(value_id)
	container := tc.a.node(container_id)
	if value.pos.id != container.pos.id || !value.pos.is_valid() || !container.pos.is_valid() {
		return value.pos
	}
	file := tc.a.source_files[value.pos.id] or { return value.pos }
	source := tc.source_texts_by_file[file.name] or { return value.pos }
	start := int_max(0, value.pos.end)
	end := int_min(container.pos.offset, source.len)
	if start < end {
		operator := tc.in_operator_name(value_id, container_id)
		if relative := source[start..end].index(operator) {
			pos := start + relative
			return token.new_span(value.pos.id, pos, pos + operator.len)
		}
	}
	return value.pos
}

fn cast_target_interface(target Type) ?Interface {
	mut current := target
	for _ in 0 .. 8 {
		if current is Interface {
			return current
		}
		if current is Alias {
			current = current.base_type
			continue
		}
		if current is Pointer {
			current = current.base_type
			continue
		}
		return none
	}
	return none
}

fn (tc &TypeChecker) interface_pointer_alias_cast_needs_heap_copy(id flat.NodeId, actual Type) bool {
	if unalias_type(actual) !is Pointer || !tc.valid_node_id(id) {
		return false
	}
	cast := tc.a.node(id)
	if cast.kind != .cast_expr || cast.children_count == 0 {
		return false
	}
	alias_target_source_id := tc.alias_target_type_text(cast.source_value_id()) or { return false }

	if unalias_type(tc.parse_type(alias_target_source_id)) !is Pointer {
		return false
	}
	arg_id := tc.first_parsed_child(id)
	if !tc.valid_node_id(arg_id) {
		return false
	}
	arg := tc.a.node(arg_id)
	if arg.kind != .prefix || arg.op != .amp || arg.children_count == 0 {
		return false
	}
	return tc.interface_pointer_source_root_is_local(tc.first_parsed_child(arg_id))
}

fn (tc &TypeChecker) interface_pointer_target_cast_needs_heap_copy(target Type, actual Type, target_iface Interface) bool {
	if unalias_type(target) !is Pointer {
		return false
	}
	clean_actual := unalias_type(actual)
	if clean_actual is Interface {
		return true
	}
	if clean_actual !is Pointer {
		return false
	}
	actual_iface := cast_target_interface(clean_actual) or { return true }
	return tc.interface_metadata_name(actual_iface.source_type_id()) != tc.interface_metadata_name(target_iface.source_type_id())
}

fn (tc &TypeChecker) first_parsed_child(id flat.NodeId) flat.NodeId {
	if !tc.valid_node_id(id) {
		return flat.empty_node
	}
	node := tc.a.node(id)
	child_id := tc.a.child(node, 0)
	if tc.valid_node_id(child_id) {
		return child_id
	}
	// Semantic checking may detach a consumed child edge; the immutable parent index
	// still records the original parsed relationship.
	for index in 0 .. tc.parsed_nodes_len {
		if tc.parsed_parent_id(flat.NodeId(index)) == id {
			return flat.NodeId(index)
		}
	}
	return flat.empty_node
}

fn (tc &TypeChecker) interface_pointer_source_root_is_local(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	match node.kind {
		.ident {
			return node.value.len > 0 && tc.cur_scope.lookup_id(node.name_id()) != none
		}
		.selector {
			if node.children_count == 0 {
				return false
			}
			base_id := tc.first_parsed_child(id)
			base_type := unalias_type(tc.resolve_type(base_id))
			if base_type is Pointer || base_type is Array || base_type is Map {
				return false
			}
			return tc.interface_pointer_source_root_is_local(base_id)
		}
		.index {
			if node.children_count == 0 {
				return false
			}
			base_id := tc.first_parsed_child(id)
			if unalias_type(tc.resolve_type(base_id)) !is ArrayFixed {
				return false
			}
			return tc.interface_pointer_source_root_is_local(base_id)
		}
		.paren {
			if node.children_count == 0 {
				return false
			}
			return tc.interface_pointer_source_root_is_local(tc.first_parsed_child(id))
		}
		else {
			return false
		}
	}
}

fn (mut tc TypeChecker) check_comptime_if(id flat.NodeId, node flat.Node) {
	if tc.meta_enabled {
		// A later check may invalidate an earlier choice. Keep an unresolved
		// entry too, so parallel workers propagate that change to the master.
		tc.meta_comptime_branches[int(id)] = -1
	}
	metadata := node.generic_params()
	if metadata.len > 0 && metadata[0] == '__v3_comptime_match' {
		if tc.check_comptime_match_diagnostics(id, node) {
			return
		}
	} else {
		if tc.check_comptime_condition_diagnostics(id, node) {
			return
		}
	}
	take_then := tc.comptime_type_condition_value(node.value) or {
		// Keep the existing all-branches check when a preserved platform
		// condition cannot be resolved (for example, without target preferences).
		if comptime_cond_has_target_flag(node.value) {
			tc.comptime_static_depth++
			for i in 0 .. node.children_count {
				tc.check_branch_node(tc.a.child(&node, i), false)
			}
			tc.comptime_static_depth--
		}
		return
	}
	branch_index := if take_then { 0 } else { 1 }
	if tc.meta_enabled {
		// Capture the choice while the surrounding scope, generic bindings,
		// and smartcasts are still available. Deferred evaluation reuses it.
		tc.meta_comptime_branches[int(id)] = branch_index
	}
	if tc.cross_target_prefs != unsafe { nil } && comptime_cond_has_target_flag(node.value) {
		for i in 0 .. node.children_count {
			if i != branch_index {
				tc.resolve_cross_comptime_branch(tc.a.child(&node, i))
			}
		}
	}
	if branch_index >= node.children_count {
		return
	}
	// A deferred `$if` can itself be the value-producing tail of an outer
	// `if`/`match` branch. Preserve that context when checking the selected
	// branch so its last expression is not diagnosed as an unused statement.
	tc.comptime_static_depth++
	tc.check_branch_node(tc.a.child(&node, branch_index), !tc.is_statement_node(id)
		&& tc.expression_node_used_as_value(id))
	tc.comptime_static_depth--
}

// resolve_cross_comptime_branch retains the types and method-value dependencies
// needed to emit a preserved branch, without validating it against this target.
fn (mut tc TypeChecker) resolve_cross_comptime_branch(id flat.NodeId) {
	saved_context := clone_function_check_context(tc.fn_context)
	saved_smartcasts := clone_smartcasts(tc.smartcasts)
	saved_diagnostic_fast := tc.valid_diagnostic_fast
	saved_resolution_fast := tc.valid_resolution_fast
	saved_suppress_dump := tc.suppress_dump_output
	error_count := tc.errors.len
	notice_count := tc.notices.len
	pending_count := tc.pending_ierror_errors.len
	tc.valid_diagnostic_fast = true
	tc.valid_resolution_fast = true
	tc.suppress_dump_output = true
	tc.comptime_static_depth++
	$if ownership ? {
		tc.ownership_begin_suppressed_checks()
	}
	tc.check_branch_node(id, false)
	$if ownership ? {
		tc.ownership_end_suppressed_checks()
	}
	tc.comptime_static_depth--
	tc.fn_context = saved_context
	tc.smartcasts = saved_smartcasts
	tc.valid_diagnostic_fast = saved_diagnostic_fast
	tc.valid_resolution_fast = saved_resolution_fast
	tc.suppress_dump_output = saved_suppress_dump
	// Some declaration and compile-time errors bypass should_diagnose.
	tc.errors.trim(error_count)
	tc.notices.trim(notice_count)
	tc.pending_ierror_errors.trim(pending_count)
}

fn (tc &TypeChecker) node_in_inactive_cross_comptime_branch(id flat.NodeId) bool {
	mut child_id := id
	mut parent_id := tc.direct_parent_id(child_id)
	for tc.valid_node_id(parent_id) && parent_id != child_id {
		parent := tc.a.node(parent_id)
		if parent.kind == .comptime_if && comptime_cond_has_target_flag(parent.value) {
			if take_then := tc.comptime_type_condition_value(parent.value) {
				branch_index := if take_then { 0 } else { 1 }
				if branch_index >= parent.children_count
					|| tc.a.child(parent, branch_index) != child_id {
					return true
				}
			}
		}
		child_id = parent_id
		parent_id = tc.direct_parent_id(child_id)
	}
	return false
}

// comptime_cond_has_target_flag reports whether a condition names a flag decided
// by the target platform, which is what the parser keeps for `-os cross`.
fn comptime_cond_has_target_flag(cond string) bool {
	mut i := 0
	for i < cond.len {
		c := cond[i]
		if !(c.is_letter() || c == `_`) {
			i++
			continue
		}
		start := i
		for i < cond.len && (cond[i].is_letter() || cond[i].is_digit() || cond[i] == `_`) {
			i++
		}
		if pref.comptime_flag_is_target_dependent(cond[start..i]) {
			return true
		}
	}
	return false
}

fn comptime_cond_has_type_test(cond string) bool {
	return cond.contains(' is ') || cond.contains(' !is ') || cond.contains(' in[')
		|| cond.contains(' in [') || cond.contains(' !in[') || cond.contains(' !in [')
}

fn comptime_cond_has_type_metadata(cond string) bool {
	if cond.contains('sizeof(') || cond.contains('sizeof (') {
		return true
	}
	if (cond.contains('typeof[') || cond.contains('typeof(')
		|| cond.contains('typeof (')) && cond.contains('.idx') {
		return true
	}
	for member in ['.indirections', '.typ', '.unaliased_typ', '.key_type', '.value_type',
		'.element_type', '.pointee_type', '.payload_type', '.variant_types'] {
		if cond.contains(member) {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) check_comptime_match_diagnostics(id flat.NodeId, node flat.Node) bool {
	metadata := node.generic_params()
	if metadata.len < 7 || metadata[0] != '__v3_comptime_match' {
		return false
	}
	subject := metadata[1]
	subject_start := metadata[2].int()
	subject_end := metadata[3].int()
	explicit_mut := metadata[4] == 'true'
	match_kind := metadata[5]
	subject_is_unresolved_local := metadata[6] == 'true'
	subject_pos := token.new_span(node.pos.id, subject_start, subject_end)
	mut has_error := false
	if explicit_mut {
		tc.record_error_at(.condition_mismatch, '`\$match` condition `${subject}` can not be mutable', id, subject_pos)
		has_error = true
	} else if tc.ident_is_mutable_lvalue(subject) {
		tc.record_error_at(.condition_mismatch, '`${subject}` is mut and may have changed since its definition', id, subject_pos)
		has_error = true
	} else if subject_is_unresolved_local && match_kind == 'value' {
		tc.record_error_at(.condition_mismatch, 'definition of `${subject}` is unknown at compile time', id, subject_pos)
		has_error = true
	}
	subject_type_id := if subject.starts_with('$') {
		match subject {
			'$float' { flat.source_type_f64 }
			'$string' { flat.source_type_string }
			else { flat.source_type_int }
		}
	} else if typ := tc.cur_scope.lookup_id(flat.source_type_id(subject)) {
		unalias_type(typ).source_type_id()
	} else {
		flat.source_type_unknown
	}
	for offset := 7; offset + 3 < metadata.len; offset += 4 {
		pattern := metadata[offset]
		pattern_start := metadata[offset + 1].int()
		pattern_end := metadata[offset + 2].int()
		pattern_kind := metadata[offset + 3]
		pattern_pos := token.new_span(node.pos.id, pattern_start, pattern_end)
		if pattern_kind != match_kind {
			message := if match_kind == 'value' {
				'can not matching a type in a value `$match`'
			} else {
				'can not matching a value in a type `$match`'
			}
			tc.record_error_at(.condition_mismatch, message, id, pattern_pos)
			has_error = true
			continue
		}
		if match_kind == 'value' && pattern.len >= 2 && pattern[0] in [`'`, `"`]
			&& subject_type_id != flat.source_type_string {
			subject_type := flat.source_type_name(subject_type_id)
			tc.record_error_at(.condition_mismatch, 'can not matching a string value(`${pattern}`) in a non string type `\$match`, `${subject}` type is `${subject_type}`', id, pattern_pos)
			has_error = true
		}
	}
	return has_error
}

fn (mut tc TypeChecker) check_comptime_condition_diagnostics(id flat.NodeId, node flat.Node) bool {
	condition := comptime_condition_strip_outer_parens(trimmed_space(node.value))
	call_root := condition.trim_left('! ').all_before('.').trim_space()
	if condition.contains('.') && tc.lvalue_ident_is_known(call_root)
		&& tc.ident_is_mutable_lvalue(call_root) {
		tc.record_error_at(.condition_mismatch, '`${call_root}` is mut and may have changed since its definition', id, tc.comptime_condition_part_pos(node, call_root))
		return true
	}
	for op in [' == ', ' != ', ' <= ', ' >= ', ' < ', ' > '] {
		op_idx := comptime_condition_top_level_index(condition, op)
		if op_idx < 0 {
			continue
		}
		left_expr := trimmed_space(condition[..op_idx])
		left := left_expr.all_before('.').trim_space()
		if left.len == 0 || left[0] in [`\'`, `"`] {
			return false
		}
		if tc.lvalue_ident_is_known(left) {
			if tc.ident_is_mutable_lvalue(left) {
				tc.record_error_at(.condition_mismatch, '`${left}` is mut and may have changed since its definition', id, tc.comptime_condition_part_pos(node, left))
				return true
			}
			if initializer_id := tc.comptime_local_initializer(left, id) {
				if !tc.comptime_initializer_is_static(initializer_id) {
					tc.record_error_at(.condition_mismatch, 'definition of `${left}` is unknown at compile time', id, tc.comptime_condition_part_pos(node, left))
					return true
				}
			}
		}
		return false
	}
	for op in [' !is ', ' is '] {
		op_idx := comptime_condition_top_level_index(condition, op)
		if op_idx < 0 {
			continue
		}
		left := trimmed_space(condition[..op_idx])
		right := trimmed_space(condition[op_idx + op.len..])
		if left.starts_with('$') && !right.starts_with('$') {
			if !tc.lvalue_ident_is_known(right) {
				tc.record_error_at(.unknown_ident, 'undefined ident: `${right}`', id, tc.comptime_condition_part_pos(node, right))
				return true
			}
			return false
		}
		root := left.all_before('.')
		mut has_error := false
		root_is_generic_type := tc.active_generic_param(root)
			|| generic_param_bound_named(tc.type_param_texts, root)
		left_type_name := if left.starts_with('shared ') {
			trimmed_space(left[7..])
		} else {
			left
		}
		left_is_type := tc.type_name_known(comptime_static_unwrap_type_id(flat.source_type_id(left_type_name)))
		if root.len > 0 && !root_is_generic_type && !left_is_type && !tc.lvalue_ident_is_known(root) {
			tc.record_ordered_error_at(.unknown_ident, 'undefined ident: `${root}`', id, tc.comptime_condition_part_pos(node, root), 1)
			has_error = true
			if left.contains('.') {
				member := left.all_after_last('.')
				tc.record_ordered_error_at(.condition_mismatch, '`${root}` does not return a value', id, tc.comptime_condition_part_pos(node, member), 2)
			}
		}
		if right.len == 0 || right[0].is_digit() || right[0] in [`'`, `"`] {
			if has_error {
				tc.record_ordered_error_at(.unknown_type, 'invalid $if right expr: expected a type', id, tc.comptime_condition_part_pos(node, right), 3)
			} else {
				tc.record_error_at(.unknown_type, 'invalid $if right expr: expected a type', id, tc.comptime_condition_part_pos(node, right))
			}
			return true
		}
		right_base_id := comptime_static_unwrap_type_id(flat.source_type_id(right))
		if !right.starts_with('$') && flat.source_type_syntax(right_base_id).named_type()
			&& !tc.type_name_known(right_base_id) {
			if has_error {
				tc.record_ordered_error_at(.unknown_type, 'unknown type `${right}`', id, tc.comptime_condition_part_pos(node, right), 3)
			} else {
				tc.record_error_at(.unknown_type, 'unknown type `${right}`', id, tc.comptime_condition_part_pos(node, right))
			}
			return true
		}
		return has_error
	}
	return false
}

// comptime_condition_root_is_loop_metadata reports whether `root`, the identifier
// before the first `.` of a `root.name` operand, is a variable declared by an
// enclosing `$for` loop.
fn (tc &TypeChecker) comptime_condition_root_is_loop_metadata(id flat.NodeId, root string) bool {
	mut parent_id := tc.direct_parent_id(id)
	for tc.valid_node_id(parent_id) {
		parent := tc.a.node(parent_id)
		if parent.kind == .comptime_for && comptime_for_declares_var_in_value(parent.value, root) {
			return true
		}
		next_parent := tc.direct_parent_id(parent_id)
		if next_parent == parent_id {
			break
		}
		parent_id = next_parent
	}
	return false
}

fn (tc &TypeChecker) comptime_local_initializer(name string, condition_id flat.NodeId) ?flat.NodeId {
	condition := tc.a.node(condition_id)
	mut found := flat.empty_node
	mut found_offset := -1
	for index, node in tc.a.nodes {
		if node.kind != .decl_assign || node.children_count < 2 {
			continue
		}
		lhs := tc.a.child_node(&node, 0)
		if lhs.kind != .ident || lhs.value != name || lhs.pos.id != condition.pos.id
			|| lhs.pos.offset >= condition.pos.offset || lhs.pos.offset <= found_offset {
			continue
		}
		parent_id := tc.direct_parent_id(flat.NodeId(index))
		if tc.valid_node_id(parent_id) {
			// Source spans can be empty on function blocks; lexical ancestry is authoritative.
			mut scope := tc.direct_parent_id(condition_id)
			mut contains_condition := false
			for tc.valid_node_id(scope) {
				if scope == parent_id {
					contains_condition = true
					break
				}
				next := tc.direct_parent_id(scope)
				if next == scope { break }
				scope = next
			}
			if !contains_condition { continue }
		}
		if lhs.is_mut || node.is_mut {
			return none
		}
		found = tc.a.child(&node, 1)
		found_offset = lhs.pos.offset
	}
	if int(found) >= 0 {
		return found
	}
	return none
}

fn (tc &TypeChecker) comptime_initializer_is_static(id flat.NodeId) bool {
	return tc.comptime_initializer_is_static_depth(id, 0, tc.cur_module, tc.cur_file, true)
}

fn (tc &TypeChecker) comptime_initializer_is_static_depth(id flat.NodeId, depth int, module_name string, file string, allow_locals bool) bool {
	if depth > 64 || !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind in [.int_literal, .float_literal, .string_literal, .char_literal, .bool_literal,
		.enum_val, .nil_literal, .none_expr] {
		return true
	}
	if node.kind == .ident {
		key := if '${module_name}.${node.value}' in tc.const_exprs {
			'${module_name}.${node.value}'
		} else {
			node.value
		}
		if allow_locals && tc.ident_is_mutable_lvalue(node.value) {
			owner := tc.const_modules[key] or { '' }
			same_owner := owner == module_name || (owner in ['', 'main'] && module_name in ['',
				'main'])
			binding := tc.cur_scope.lookup_owner_id(node.name_id()) or { return false }
			// A foreign global's bare cache entry does not override an owner constant.
			if key !in tc.const_exprs || !same_owner || !tc.binding_owner_is_file_scope(binding) {
				return false
			}
		}
		if allow_locals && tc.comptime_condition_root_is_loop_metadata(id, node.value.all_before('.')) {
			return true
		}
		if allow_locals {
			if init := tc.comptime_local_initializer(node.value, id) {
				return tc.comptime_initializer_is_static_depth(init, depth + 1, module_name, file, true)
			}
		}
		if init := tc.const_exprs[key] {
			owner := tc.const_modules[key] or { module_name }
			owner_file := tc.const_files[key] or { file }
			return tc.comptime_initializer_is_static_depth(init, depth + 1, owner, owner_file, false)
		}
		return false
	}
	if node.kind == .paren && node.children_count == 1 {
		return tc.comptime_initializer_is_static_depth(tc.a.child(node, 0), depth + 1, module_name, file, allow_locals)
	}
	if node.kind == .selector && node.children_count == 1 {
		base_id := tc.a.child(node, 0)
		base := tc.a.node(base_id)
		if base.kind == .ident && node.value in ['name', 'arg']
			&& tc.comptime_condition_root_is_loop_metadata(id, base.value.all_before('.')) {
			return true
		}
		if node.value == 'len' {
			return tc.comptime_initializer_is_static_depth(base_id, depth + 1, module_name, file, allow_locals)
		}
		imported_module := tc.file_imports[file_import_key(file, base.value)] or { base.value }
		key := '${imported_module}.${node.value}'
		if init := tc.const_exprs[key] {
			owner := tc.const_modules[key] or { module_name }
			owner_file := tc.const_files[key] or { file }
			return tc.comptime_initializer_is_static_depth(init, depth + 1, owner, owner_file, false)
		}
		return false
	}
	if node.kind == .call && node.children_count > 0 {
		callee := tc.a.child_node(node, 0)
		if callee.kind != .selector || callee.children_count != 1
			|| callee.value !in ['starts_with', 'ends_with', 'contains', 'count', 'all_before',
				'all_after', 'all_before_last', 'all_after_last', 'trim', 'trim_left', 'trim_right',
				'trim_space', 'trim_string_left', 'trim_string_right', 'replace', 'to_lower', 'to_upper',
				'split', 'split_any', 'fields'] {
			return false
		}
		if !tc.comptime_initializer_is_static_depth(tc.a.child(callee, 0), depth + 1, module_name, file, allow_locals) {
			return false
		}
		for i in 1 .. node.children_count {
			if !tc.comptime_initializer_is_static_depth(tc.a.child(node, i), depth + 1, module_name, file, allow_locals) {
				return false
			}
		}
		return true
	}
	if (node.kind == .infix && node.op in [.plus, .eq, .ne, .logical_and, .logical_or])
		|| (node.kind == .prefix && node.op == .not) || node.kind == .in_expr {
		for child in tc.a.children_of(node) {
			part := tc.a.node(child)
			if node.kind == .in_expr && part.kind == .array_literal {
				for item in tc.a.children_of(part) {
					if !tc.comptime_initializer_is_static_depth(item, depth + 1, module_name, file, allow_locals) {
						return false
					}
				}
			} else if !tc.comptime_initializer_is_static_depth(child, depth + 1, module_name, file, allow_locals) {
				return false
			}
		}
		return true
	}
	if node.kind == .index && node.value == 'range' {
		for i in 0 .. node.children_count {
			if !tc.comptime_initializer_is_static_depth(tc.a.child(node, i), depth + 1, module_name, file, allow_locals) {
				return false
			}
		}
		return true
	}
	return false
}

fn (tc &TypeChecker) comptime_condition_part_pos(node flat.Node, part string) token.Pos {
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	start := int_max(0, int_min(node.pos.offset, source.len))
	end := int_max(start, int_min(node.pos.end, source.len))
	if part != '' {
		if relative := source[start..end].index(part) {
			part_start := start + relative
			return token.new_span(node.pos.id, part_start, part_start + part.len)
		}
	}
	return node.pos
}

fn (tc &TypeChecker) mark_inactive_comptime_subtree(id flat.NodeId, mut inactive []bool) {
	if !tc.valid_node_id(id) {
		return
	}
	if inactive.len == 0 {
		inactive = []bool{len: tc.a.nodes.len}
	}
	inactive[int(id)] = true
	node := tc.a.nodes[int(id)]
	for i in 0 .. node.children_count {
		tc.mark_inactive_comptime_subtree(tc.a.child(&node, i), mut inactive)
	}
}

fn (tc &TypeChecker) mark_inactive_top_level_comptime(id flat.NodeId, mut inactive []bool) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .comptime_if {
		take_then := tc.comptime_threads_condition_value(node.value) or { return }
		active_branch := if take_then { 0 } else { 1 }
		for i in 0 .. node.children_count {
			child_id := tc.a.child(&node, i)
			if i == active_branch {
				tc.mark_inactive_top_level_comptime(child_id, mut inactive)
			} else {
				tc.mark_inactive_comptime_subtree(child_id, mut inactive)
			}
		}
		return
	}
	if node.kind != .block {
		return
	}
	for i in 0 .. node.children_count {
		tc.mark_inactive_top_level_comptime(tc.a.child(&node, i), mut inactive)
	}
}

fn (tc &TypeChecker) inactive_top_level_comptime_nodes() []bool {
	mut inactive := []bool{}
	if file_index_usable(tc.a) {
		// Only trailing .file nodes have children; the recorded list visits
		// them in node order, matching the full scan.
		for fid in tc.a.file_node_ids {
			node := tc.a.nodes[fid]
			if node.kind != .file || node.children_count == 0 {
				continue
			}
			for i in 0 .. node.children_count {
				tc.mark_inactive_top_level_comptime(tc.a.child(&node, i), mut inactive)
			}
		}
		return inactive
	}
	for node in tc.a.nodes {
		if node.kind != .file || node.children_count == 0 {
			continue
		}
		for i in 0 .. node.children_count {
			tc.mark_inactive_top_level_comptime(tc.a.child(&node, i), mut inactive)
		}
	}
	return inactive
}

// prune_inactive_top_level_comptime removes declarations and expressions from inactive
// top-level compile-time branches after semantic checking and before later compiler stages.
pub fn (tc &TypeChecker) prune_inactive_top_level_comptime(mut a flat.FlatAst) {
	for i in tc.inactive_top_level_node_ids {
		if i < a.nodes.len {
			a.set_node(flat.NodeId(i), flat.Node{})
		}
	}
}

fn (tc &TypeChecker) subtree_has_spawn_expr(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .comptime_if && comptime_condition_is_builtin_threads_guarded(node.value) {
		return false
	}
	if node_kind_id(node) == int(flat.NodeKind.spawn_expr) {
		return true
	}
	for i in 0 .. node.children_count {
		if tc.subtree_has_spawn_expr(tc.a.child(&node, i)) {
			return true
		}
	}
	return false
}

fn comptime_condition_is_builtin_threads_guarded(cond string) bool {
	return comptime_condition_is_builtin_threads_guarded_with_negation(cond, false)
}

// A conjunction is guarded when either side is guarded; every alternative of a
// disjunction must be guarded. `negated` applies De Morgan's operator swap.
fn comptime_condition_is_builtin_threads_guarded_with_negation(cond string, negated bool) bool {
	clean := comptime_condition_strip_outer_parens(cond)
	or_idx := comptime_condition_top_level_index(clean, '||')
	if or_idx >= 0 {
		left := comptime_condition_is_builtin_threads_guarded_with_negation(clean[..or_idx], negated)
		right := comptime_condition_is_builtin_threads_guarded_with_negation(clean[or_idx + 2..], negated)
		return if negated { left || right } else { left && right }
	}
	and_idx := comptime_condition_top_level_index(clean, '&&')
	if and_idx >= 0 {
		left := comptime_condition_is_builtin_threads_guarded_with_negation(clean[..and_idx], negated)
		right := comptime_condition_is_builtin_threads_guarded_with_negation(clean[and_idx + 2..], negated)
		return if negated { left && right } else { left || right }
	}
	if clean.starts_with('!') {
		return comptime_condition_is_builtin_threads_guarded_with_negation(clean[1..], !negated)
	}
	return clean == 'threads'
}

fn module_file_matches_import_path(file string, imported_module string) bool {
	if !imported_module.contains('.') {
		return false
	}
	normalized_file := file.replace('\\', '/')
	module_dir := imported_module.replace('.', '/')
	file_dir := normalized_file.all_before_last('/')
	return file_dir == module_dir || file_dir.ends_with('/${module_dir}')
}

fn (tc &TypeChecker) scan_has_spawn_expr() bool {
	if tc.diagnostic_files.len == 0 {
		start := if tc.a.user_code_start > 0 { tc.a.user_code_start } else { 0 }
		mut ignored := []bool{}
		for node in tc.a.nodes[start..] {
			if node.kind == .comptime_if
				&& comptime_condition_is_builtin_threads_guarded(node.value) {
				for i in 0 .. node.children_count {
					tc.mark_inactive_comptime_subtree(tc.a.child(&node, i), mut ignored)
				}
			}
		}
		for idx, node in tc.a.nodes[start..] {
			absolute_idx := start + idx
			if (ignored.len == 0 || !ignored[absolute_idx])
				&& node_kind_id(node) == int(flat.NodeKind.spawn_expr) {
				return true
			}
		}
		return false
	}
	mut file_nodes := map[string]flat.NodeId{}
	mut file_imports := map[string][]string{}
	mut module_files := map[string][]string{}
	// Parser file pairs already identify the file roots. Hand-built or rewritten
	// trees keep the full-scan fallback when that index is incomplete.
	mut file_ids := []i32{}
	if file_index_usable(tc.a) {
		file_ids = tc.a.file_node_ids.clone()
	} else {
		for idx, node in tc.a.nodes {
			if node.kind == .file {
				file_ids << idx
			}
		}
	}
	for idx in file_ids {
		node := tc.a.nodes[idx]
		if node.kind != .file || node.children_count == 0 || node.value.len == 0 {
			continue
		}
		file_nodes[node.value] = flat.NodeId(idx)
		mut imports := []string{}
		mut module_name := ''
		for i in 0 .. node.children_count {
			child := tc.a.child_node(&node, i)
			if child.kind == .module_decl {
				module_name = child.value
			} else if child.kind == .import_decl && child.value.len > 0 {
				imports << child.value
			}
		}
		file_imports[node.value] = imports
		if module_name.len > 0 {
			mut files := module_files[module_name] or { []string{} }
			files << node.value
			module_files[module_name] = files
		}
	}
	mut reachable_files := []string{}
	mut seen_files := map[string]bool{}
	for file, selected in tc.diagnostic_files {
		if selected && !file.starts_with('generic:') {
			reachable_files << file
			seen_files[file] = true
		}
	}
	mut pos := 0
	for pos < reachable_files.len {
		file := reachable_files[pos]
		pos++
		if file_id := file_nodes[file] {
			if tc.subtree_has_spawn_expr(file_id) {
				return true
			}
		}
		for imported_module in file_imports[file] or { []string{} } {
			mut imported_files := module_files[imported_module] or { []string{} }
			if imported_files.len == 0 && imported_module.contains('.') {
				short_name := imported_module.all_after_last('.')
				for candidate in module_files[short_name] or { []string{} } {
					if module_file_matches_import_path(candidate, imported_module) {
						imported_files << candidate
					}
				}
			}
			for imported_file in imported_files {
				if !seen_files[imported_file] {
					seen_files[imported_file] = true
					reachable_files << imported_file
				}
			}
		}
	}
	return false
}

// prepare_threads_condition caches whether selected inputs or their reachable imports use spawn.
pub fn (mut tc TypeChecker) prepare_threads_condition() {
	if tc.has_spawn_expr < 0 {
		tc.has_spawn_expr = if tc.scan_has_spawn_expr() { 1 } else { 0 }
	}
}

// threads_condition_value reports the cached `$if threads` condition, scanning lazily for
// direct TypeChecker users that do not run the regular compiler setup.
pub fn (tc &TypeChecker) threads_condition_value() bool {
	if tc.has_spawn_expr >= 0 {
		return tc.has_spawn_expr == 1
	}
	return tc.scan_has_spawn_expr()
}

fn (tc &TypeChecker) comptime_threads_condition_value(cond string) ?bool {
	clean := comptime_condition_strip_outer_parens(cond)
	if clean == 'threads' {
		return tc.threads_condition_value()
	}
	if clean == 'true' {
		return true
	}
	if clean == 'false' {
		return false
	}
	or_idx := comptime_condition_top_level_index(clean, '||')
	if or_idx >= 0 {
		left := tc.comptime_threads_condition_value(clean[..or_idx]) or { return none }
		if left {
			return true
		}
		return tc.comptime_threads_condition_value(clean[or_idx + 2..])
	}
	and_idx := comptime_condition_top_level_index(clean, '&&')
	if and_idx >= 0 {
		left := tc.comptime_threads_condition_value(clean[..and_idx]) or { return none }
		if !left {
			return false
		}
		return tc.comptime_threads_condition_value(clean[and_idx + 2..])
	}
	if clean.starts_with('!') {
		value := tc.comptime_threads_condition_value(clean[1..]) or { return none }
		return !value
	}
	return none
}

fn (tc &TypeChecker) sizeof_is_comptime_reflection_var(id flat.NodeId, name string) bool {
	mut parent_id := tc.direct_parent_id(id)
	for tc.valid_node_id(parent_id) {
		parent := tc.a.node(parent_id)
		if parent.kind == .comptime_for && comptime_for_declares_var_in_value(parent.value, name) {
			return true
		}
		next_parent := tc.direct_parent_id(parent_id)
		if next_parent == parent_id {
			break
		}
		parent_id = next_parent
	}
	return false
}

fn (tc &TypeChecker) comptime_type_condition_value(cond string) ?bool {
	clean := comptime_condition_strip_outer_parens(cond)
	if clean == 'threads' {
		return tc.threads_condition_value()
	}
	if clean == 'true' {
		return true
	}
	if clean == 'false' {
		return false
	}
	// Portable C retains platform branches, but the parser loads declarations
	// for one target. Validate that target's branch without discarding the
	// other branches from the AST that the C preprocessor will select later.
	if tc.cross_target_prefs != unsafe { nil } && pref.comptime_flag_is_target_dependent(clean) {
		return pref.comptime_flag_value(tc.cross_target_prefs, clean)
	}
	or_idx := comptime_condition_top_level_index(clean, '||')
	if or_idx >= 0 {
		left := tc.comptime_type_condition_value(clean[..or_idx]) or { return none }
		if left {
			return true
		}
		return tc.comptime_type_condition_value(clean[or_idx + 2..])
	}
	and_idx := comptime_condition_top_level_index(clean, '&&')
	if and_idx >= 0 {
		left := tc.comptime_type_condition_value(clean[..and_idx]) or { return none }
		if !left {
			return false
		}
		return tc.comptime_type_condition_value(clean[and_idx + 2..])
	}
	if tc.type_param_texts.len > 0 {
		if term := comptime_in_term(clean) {
			return tc.instance_comptime_in_value(term)
		}
	}
	for op in [' !is ', ' is '] {
		op_idx := comptime_condition_top_level_index(clean, op)
		if op_idx >= 0 {
			left := trimmed_space(clean[..op_idx])
			right := trimmed_space(clean[op_idx + op.len..])
			// The condition text is source input; both sides enter as spellings.
			left_id := flat.source_type_id(left)
			right_id := flat.source_type_id(right)
			matches := if left.starts_with('$') && !right.starts_with('$') {
				tc.comptime_type_matches(right_id, left_id) or { return none }
			} else {
				tc.comptime_type_matches(left_id, right_id) or { return none }
			}
			return if op == ' is ' { matches } else { !matches }
		}
	}
	for op in [' != ', ' == ', ' <= ', ' >= ', ' < ', ' > '] {
		op_idx := comptime_condition_top_level_index(clean, op)
		if op_idx < 0 {
			continue
		}
		left := clean[..op_idx].trim_space()
		right := clean[op_idx + op.len..].trim_space()
		if op in [' != ', ' == '] {
			if l := comptime_condition_scalar_value(left) {
				if r := comptime_condition_scalar_value(right) {
					return if op == ' == ' { l == r } else { l != r }
				}
			}
		}
		if comptime_static_is_int(left) && comptime_static_is_int(right) {
			l := left.int()
			r := right.int()
			return match op {
				' != ' { l != r }
				' == ' { l == r }
				' <= ' { l <= r }
				' >= ' { l >= r }
				' < ' { l < r }
				else { l > r }
			}
		}
	}
	if clean.starts_with('!') {
		value := tc.comptime_type_condition_value(clean[1..]) or { return none }
		return !value
	}
	return none
}

fn comptime_condition_scalar_value(raw string) ?string {
	clean := comptime_condition_strip_outer_parens(raw.trim_space())
	if clean in ['true', 'false'] {
		return 'bool:${clean}'
	}
	if clean.len >= 2 && clean[clean.len - 1] == clean[0] {
		if clean[0] in [`'`, `"`] {
			return 'string:${comptime_static_unescape(clean[1..clean.len - 1])}'
		}
		if clean[0] == `\`` {
			return 'char:${comptime_static_unescape(clean[1..clean.len - 1])}'
		}
	}
	return none
}

// comptime_type_matches decides `actual is expected` in a `$if` for the spellings
// of its two sides; `expected` can be a type group such as `$int`.
fn (tc &TypeChecker) comptime_type_matches(actual_source_id u32, expected_source_id u32) ?bool {
	mut actual_id := tc.instance_type_text(trimmed_source_type_id(actual_source_id))
	// The left side can also name a value: smartcasts and scopes are keyed by text.
	actual_symbol := flat.source_type_name(actual_id)
	if smartcast := tc.smartcasts[actual_symbol] {
		actual_id = smartcast.source_type_id()
	} else if local_type := tc.non_file_scope_type(actual_symbol) {
		semantic_type := tc.mut_param_base_for_current_ident(actual_symbol, local_type) or {
			local_type
		}
		actual_id = semantic_type.source_type_id()
	}
	clean_expected := trimmed_source_type_id(expected_source_id)
	if actual_id == 0 || clean_expected == 0
		|| (flat.source_type_syntax(actual_id).bare_generic() && !tc.type_name_known(actual_id)) {
		return none
	}
	actual_type := tc.comptime_type_match_type(actual_id)
	normalized_id := actual_type.source_type_id()
	match clean_expected {
		checker_source_dollar_array {
			return actual_type is Array || actual_type is ArrayFixed
		}
		checker_source_dollar_array_dynamic {
			return actual_type is Array
		}
		checker_source_dollar_array_fixed {
			return actual_type is ArrayFixed
		}
		checker_source_dollar_map {
			return actual_type is Map
		}
		checker_source_dollar_function {
			return actual_type is FnType
		}
		checker_source_dollar_option {
			return actual_type is OptionType
		}
		checker_source_dollar_shared {
			return tc.comptime_type_is_shared(actual_id)
		}
		checker_source_dollar_pointer {
			return actual_type is Pointer
		}
		checker_source_dollar_voidptr {
			return fn_param_is_voidptr_type(actual_type)
		}
		checker_source_dollar_int {
			// Comptime `$int` follows v1's type group, which deliberately excludes
			// the distinct `rune` type even though it has integer operations.
			return actual_type.is_integer() && actual_type !is Rune
		}
		checker_source_dollar_float {
			return actual_type.is_float()
		}
		checker_source_dollar_string {
			return actual_type is String
		}
		checker_source_dollar_struct {
			return actual_type is Struct && normalized_id in tc.structs
		}
		checker_source_dollar_enum {
			return normalized_id in tc.enum_names
		}
		checker_source_dollar_alias {
			return tc.type_aliases.contains(actual_id)
				|| tc.qualify_type_name(actual_id) in tc.type_aliases.ids
		}
		checker_source_dollar_sumtype {
			return tc.sum_types.contains(normalized_id)
		}
		checker_source_dollar_interface {
			return normalized_id in tc.interface_names
		}
		else {}
	}

	expected_type := tc.comptime_type_match_type(clean_expected)
	if expected_type is Interface {
		return tc.type_implements_interface(actual_type, expected_type)
	}
	expected_id := expected_type.source_type_id()
	if expected_id in tc.interface_names {
		return tc.type_implements_interface(actual_type, Interface{
			name_id: expected_id
		})
	}
	return normalized_id == expected_id
}

fn (tc &TypeChecker) comptime_type_is_shared(type_id u32) bool {
	mut cur := trimmed_source_type_id(type_id)
	for _ in 0 .. 16 {
		if flat.source_type_shape(cur).has(.shared_type) {
			return true
		}
		target := tc.alias_target_type_text(cur) or { return false }
		if target == cur {
			return false
		}
		cur = trimmed_source_type_id(target)
	}
	return false
}

fn (tc &TypeChecker) comptime_type_match_type(type_id u32) Type {
	typ := tc.parse_type(type_id)
	if typ is Alias {
		return *typ.base_type
	}
	return *typ
}

// type_text_implements_interface reports whether a concrete type expression
// satisfies an interface type expression in the current checker module context.
pub fn (mut tc TypeChecker) type_text_implements_interface(actual_id u32, iface_id u32) bool {
	actual := tc.parse_type(actual_id)
	expected := tc.comptime_type_match_type(iface_id)
	if expected is Interface {
		return tc.type_implements_interface(actual, expected)
	}
	expected_name := expected.source_type_id()
	if expected_name in tc.interface_names {
		return tc.type_implements_interface(actual, Interface{
			name_id: expected_name
		})
	}
	return false
}

fn comptime_condition_matching_paren(s string, start int) int {
	mut paren_depth := 0
	mut bracket_depth := 0
	for i := start; i < s.len; i++ {
		match s[i] {
			`'`, `"`, `\`` {
				// A bracket inside a literal (`'a)b'`) is text, not structure.
				i = comptime_cond_skip_string(s, i) - 1
			}
			`(` {
				paren_depth++
			}
			`)` {
				paren_depth--
				if paren_depth == 0 && bracket_depth == 0 {
					return i
				}
			}
			`[` {
				bracket_depth++
			}
			`]` {
				bracket_depth--
			}
			else {}
		}
	}
	return s.len
}

fn comptime_condition_strip_outer_parens(cond string) string {
	mut clean := trimmed_space(cond)
	for clean.len >= 2 && clean.starts_with('(') {
		end := comptime_condition_matching_paren(clean, 0)
		if end != clean.len - 1 {
			break
		}
		clean = trimmed_space(clean[1..clean.len - 1])
	}
	return clean
}

fn comptime_condition_top_level_index(s string, needle string) int {
	if needle == '' || s.len < needle.len {
		return -1
	}
	mut paren_depth := 0
	mut bracket_depth := 0
	for i := 0; i <= s.len - needle.len; i++ {
		match s[i] {
			`'`, `"`, `\`` {
				// Brackets and operators inside a literal (`'a)b'`, `'x || y'`) are
				// text, not structure.
				i = comptime_cond_skip_string(s, i) - 1
				continue
			}
			`(` {
				paren_depth++
			}
			`)` {
				if paren_depth > 0 {
					paren_depth--
				}
			}
			`[` {
				bracket_depth++
			}
			`]` {
				if bracket_depth > 0 {
					bracket_depth--
				}
			}
			else {}
		}

		// The loop bounds leave room for every byte of the needle.
		if paren_depth == 0 && bracket_depth == 0
			&& unsafe { vmemcmp(s.str + i, needle.str, needle.len) } == 0 {
			if needle in ['&&', '||']
				&& (s[..i].trim_space().len == 0 || s[i + needle.len..].trim_space().len == 0) {
				continue
			}
			if needle == '&&' && (s[..i].trim_space().trim('&').len == 0
				|| comptime_condition_and_is_type_prefix(s, i)) {
				continue
			}
			return i
		}
	}
	return -1
}

// comptime_condition_and_is_type_prefix reports whether the `&&` at `i` belongs to a
// pointer type written after another type prefix (`?&&int`, `[]&&int`, `&&&string`),
// which substituted generic conditions such as `?&&int is $enum` contain, rather
// than being a logical AND.
fn comptime_condition_and_is_type_prefix(s string, i int) bool {
	if i == 0 || i + 2 >= s.len || s[i + 2] == ` ` {
		return false
	}
	return s[i - 1] in [`?`, `!`, `&`, `]`]
}

// check_infix validates type-sensitive infix operations that would otherwise reach CGen
// as raw helper calls with incompatible arguments.
fn (mut tc TypeChecker) check_infix(id flat.NodeId, node flat.Node) {
	if node.children_count < 2 || !tc.should_diagnose(id) {
		return
	}
	lhs_id := tc.a.child(&node, 0)
	rhs_id := tc.a.child(&node, 1)
	lhs_node := tc.a.node(lhs_id)
	rhs_node := tc.a.node(rhs_id)
	lhs_is_none := lhs_node.kind == .none_expr
		|| (lhs_node.kind == .paren && tc.branch_tail_is_none_literal(lhs_id))
	rhs_is_none := rhs_node.kind == .none_expr
		|| (rhs_node.kind == .paren && tc.branch_tail_is_none_literal(rhs_id))
	mut lhs_type := tc.infix_read_type(lhs_id)
	mut rhs_type := tc.infix_read_type(rhs_id)
	if node.op in [.eq, .ne] {
		lhs_type = enum_comparison_read_type(lhs_type, rhs_node, rhs_type)
		rhs_type = enum_comparison_read_type(rhs_type, lhs_node, lhs_type)
		lhs_type = tc.option_compare_operand_type(lhs_id, lhs_type, rhs_type)
		rhs_type = tc.option_compare_operand_type(rhs_id, rhs_type, lhs_type)
	}
	if node.op in [.pipe, .amp, .xor] {
		if expected := tc.expected_context_for_expr(id) {
			clean_expected := unalias_type(expected)
			if clean_expected is Enum && clean_expected.is_flag {
				lhs_type = tc.resolve_expr(lhs_id, expected)
				rhs_type = tc.resolve_expr(rhs_id, expected)
				tc.register_synth_type(id, expected)
			}
		}
	}
	nested_optional_or_source := tc.infix_is_or_expr_source(id)
	unwrap_nested_optional := nested_optional_or_source
		&& (node.op != .left_shift || array_type_from_receiver(lhs_type) == none)
	if unwrap_nested_optional {
		lhs_wrapped := unalias_type(lhs_type)
		if lhs_wrapped is OptionType {
			lhs_type = lhs_wrapped.base_type
		} else if lhs_wrapped is ResultType {
			lhs_type = lhs_wrapped.base_type
		}
		rhs_wrapped := unalias_type(rhs_type)
		if rhs_wrapped is OptionType {
			rhs_type = rhs_wrapped.base_type
		} else if rhs_wrapped is ResultType {
			rhs_type = rhs_wrapped.base_type
		}
	}
	if info := tc.c_struct_infix_operator_call_info(node.op, lhs_type) {
		tc.remember_resolved_call(id, info.name)
	}
	if (lhs_type is Void && tc.expr_subtree_has_undefined_variable_error(lhs_id))
		|| (rhs_type is Void && tc.expr_subtree_has_undefined_variable_error(rhs_id)) {
		tc.register_synth_type(id, builtin_void_type)
		return
	}
	if tc.expr_has_multi_match_member_error(lhs_id) || tc.expr_has_multi_match_member_error(rhs_id)
		|| tc.expr_contains_multi_pattern_subject_member(lhs_id)
		|| tc.expr_contains_multi_pattern_subject_member(rhs_id) {
		return
	}
	mut rhs_enum_expected := lhs_type
	if node.op == .left_shift {
		if lhs_array := array_type_from_receiver(lhs_type) {
			rhs_enum_expected = lhs_array.elem_type
		}
	} else if node.op == .arrow {
		lhs_clean := unalias_and_unwrap_pointer_type(lhs_type)
		if lhs_clean is Channel {
			rhs_enum_expected = lhs_clean.elem_type
		}
	}
	if rhs_node.kind == .enum_val && lhs_node.kind != .enum_val {
		if unalias_type(rhs_enum_expected) is Enum {
			rhs_type = tc.resolve_expr(rhs_id, rhs_enum_expected)
		} else if rhs_enum_expected !is Unknown && rhs_enum_expected !is Void
			&& tc.enum_field_value_depth == 0 {
			tc.record_error_at(.assignment_mismatch, 'expected type is not an enum (`${tc.diagnostic_expr_type_name(lhs_id, rhs_enum_expected)}`)', id, rhs_node.pos)
			tc.register_synth_type(id, builtin_void_type)
			return
		}
	}
	if lhs_node.kind == .enum_val && rhs_node.kind != .enum_val && unalias_type(rhs_type) !is Enum
		&& rhs_type !is Unknown && rhs_type !is Void && tc.enum_field_value_depth == 0 {
		tc.record_error_at(.assignment_mismatch, 'expected type is not an enum (`${tc.diagnostic_expr_type_name(rhs_id, rhs_type)}`)', id, lhs_node.pos)
		tc.register_synth_type(id, builtin_void_type)
		return
	}
	if lhs_node.kind == .enum_val && unalias_type(rhs_type) is Enum {
		lhs_type = tc.resolve_expr(lhs_id, rhs_type)
	}
	if node.op in [.eq, .ne] {
		if rhs_node.kind == .map_init && unalias_type(lhs_type) is Map {
			rhs_type = tc.resolve_expr(rhs_id, lhs_type)
		} else if lhs_node.kind == .map_init && unalias_type(rhs_type) is Map {
			lhs_type = tc.resolve_expr(lhs_id, rhs_type)
		}
	}
	if lhs_is_none && rhs_is_none {
		op := infix_operator_name(node.op) or { '' }
		tc.record_error_at(.condition_mismatch, 'invalid operator `${op}` to `none` and `none`', id, node.pos)
		if node.op in [.left_shift, .right_shift, .right_shift_unsigned] {
			tc.record_error_at(.condition_mismatch, 'invalid operation: shift on type `none`', lhs_id, lhs_node.pos)
			tc.register_synth_type(id, builtin_void_type)
			return
		}
		if node.op in [.logical_and, .logical_or] {
			tc.record_error_at(.condition_mismatch, 'left operand for `${op}` is not a boolean', lhs_id, lhs_node.pos)
			tc.record_error_at(.condition_mismatch, 'right operand for `${op}` is not a boolean', rhs_id, rhs_node.pos)
			tc.register_synth_type(id, builtin_bool_type)
			return
		}
		if node.op == .arrow {
			tc.record_error_at(.assignment_mismatch, 'cannot push on non-channel `none`', lhs_id, lhs_node.pos)
			tc.register_synth_type(id, builtin_void_type)
			return
		}
		return
	}
	if (lhs_node.kind == .as_expr && flat.source_type_shape(lhs_node.source_value_id()).has(.dotted))
		|| (rhs_node.kind == .as_expr && flat.source_type_shape(rhs_node.source_value_id()).has(.dotted)) {
		return
	}
	lhs_is_nil := lhs_node.kind == .nil_literal || tc.expr_is_unsafe_nil(lhs_id)
	rhs_is_nil := rhs_node.kind == .nil_literal || tc.expr_is_unsafe_nil(rhs_id)
	if lhs_is_nil || rhs_is_nil {
		op := infix_operator_name(node.op) or { '' }
		other_id := if lhs_is_nil { rhs_id } else { lhs_id }
		other_node := tc.a.node(other_id)
		other_type := if lhs_is_nil { rhs_type } else { lhs_type }
		clean_other := unalias_type(other_type)
		if node.op in [.eq, .ne] {
			mut_receiver := (other_node.kind == .ident
				&& tc.current_fn_param_is_mut_receiver(other_node.value))
				|| tc.expr_is_mut_struct_param(other_id)
			optional_pointer := clean_other is OptionType
				&& unalias_type(clean_other.base_type) is Pointer
			if clean_other !is Pointer && clean_other !is FnType && !mut_receiver
				&& !optional_pointer {
				tc.record_error_at(.condition_mismatch, 'cannot compare with `nil` because `${other_type.name()}` is not a pointer', id, tc.infix_operator_pos(node, op))
				return
			}
		} else {
			tc.record_error_at(.condition_mismatch, 'cannot use `${op}` with `nil`', id, tc.infix_operator_pos(node, op))
			return
		}
	}
	if lhs_node.kind == .index && lhs_node.children_count > 0
		&& unalias_type(tc.resolve_type(tc.a.child(lhs_node, 0))) is OptionType {
		return
	}
	if node.op in [.eq, .ne] {
		raw_lhs_type := tc.resolve_type(lhs_id)
		raw_rhs_type := tc.resolve_type(rhs_id)
		if raw_lhs_type is Pointer && rhs_type is Pointer
			&& tc.type_compatible(raw_lhs_type, rhs_type) {
			lhs_type = raw_lhs_type
		}
		if raw_rhs_type is Pointer && lhs_type is Pointer
			&& tc.type_compatible(raw_rhs_type, lhs_type) {
			rhs_type = raw_rhs_type
		}
	}
	lhs_clean := unalias_type(lhs_type)
	rhs_clean := unalias_type(rhs_type)
	if lhs_clean is MultiReturn || rhs_clean is MultiReturn {
		op := infix_operator_name(node.op) or { '' }
		tc.record_error_at(.assignment_mismatch, 'invalid number of operand for `${op}`. Only one allowed on each side.', id, node.pos)
		if node.op !in [.left_shift, .right_shift, .right_shift_unsigned, .logical_and, .logical_or,
			.arrow] {
			return
		}
	}
	// A declared operator method takes precedence over the builtin restrictions
	// of the aliased storage type. This is especially important for aliases of
	// maps, arrays, pointers, and primitives: validating their unaliased type
	// first would reject the expression before its operator method can be used.
	// `>`, `<=` and `>=` are generated from the alias's own `<`.
	operator_method_op := if node.op in [.gt, .le, .ge] { flat.Op.lt } else { node.op }
	if lhs_type is Alias && tc.type_has_infix_operator_method(lhs_type, operator_method_op)
		&& tc.infix_operator_return_type(operator_method_op, lhs_type, rhs_type) != none {
		return
	}
	if node.op == .plus && is_string_concat_pair(lhs_type, rhs_type) {
		tc.warn_alloc('string concatenation', id, node.pos)
	}
	if _ := tc.infix_operator_return_type(node.op, lhs_type, rhs_type) {
		return
	}
	if node.op == .plus && lhs_clean is Map && rhs_clean is Map {
		tc.record_error_at(.assignment_mismatch, 'undefined operation `${lhs_type.name()}` + `${rhs_type.name()}`', id, node.pos)
		tc.register_synth_type(id, builtin_void_type)
		return
	}
	if node.op == .left_shift && lhs_clean is OptionType
		&& unalias_type(lhs_clean.base_type) is Array {
		tc.record_error_at(.assignment_mismatch, 'cannot push to Option array that was not unwrapped first', lhs_id, tc.wrapped_operand_diagnostic_pos(lhs_id))
		if tc.a.node(lhs_id).kind != .selector {
			tc.record_wrapped_infix_operand_error(lhs_id, lhs_type, lhs_clean.base_type.name())
		}
		tc.register_synth_type(id, builtin_void_type)
		return
	}
	if node.op == .left_shift {
		if lhs_array := array_type_from_receiver(lhs_type) {
			if unalias_type(rhs_type) is OptionType
				&& unalias_type(lhs_array.elem_type) !is OptionType {
				tc.record_error_at(.assignment_mismatch, 'unwrapped Option cannot be used in an infix expression', rhs_id, tc.infix_operator_pos(node, '<<'))
				return
			}
		}
	}
	if node.op == .plus && lhs_clean is OptionType && rhs_clean !is OptionType
		&& rhs_clean !is ResultType {
		payload := *lhs_clean.base_type
		compatible := tc.type_compatible(rhs_type, payload)
		if !compatible || type_is_string_like(payload) || type_is_string_like(rhs_type) {
			tc.record_error(.assignment_mismatch, 'mismatched types `${lhs_type.name()}` and `${tc.diagnostic_expr_type_name(rhs_id, rhs_type)}`', id)
		}
		tc.record_wrapped_infix_operand_error(lhs_id, lhs_type, tc.diagnostic_expr_type_name(rhs_id, rhs_type))
		if !compatible {
			tc.record_error(.assignment_mismatch, 'infix expr: cannot use `${tc.diagnostic_expr_type_name(rhs_id, rhs_type)}` (right expression) as `${payload.name()}`', id)
			tc.register_synth_type(id, builtin_void_type)
		}
		return
	}
	if node.op == .plus && rhs_clean is OptionType && lhs_clean !is OptionType
		&& lhs_clean !is ResultType {
		payload := *rhs_clean.base_type
		compatible := tc.type_compatible(lhs_type, payload)
		if !compatible || type_is_string_like(payload) || type_is_string_like(lhs_type) {
			tc.record_error(.assignment_mismatch, 'mismatched types `${tc.diagnostic_expr_type_name(lhs_id, lhs_type)}` and `${rhs_type.name()}`', id)
		}
		tc.record_wrapped_infix_operand_error(rhs_id, rhs_type, tc.diagnostic_expr_type_name(lhs_id, lhs_type))
		if !compatible {
			tc.register_synth_type(id, builtin_void_type)
		}
		return
	}
	if node.op in [.eq, .ne] && (lhs_is_none || rhs_is_none) {
		other_type := if lhs_is_none { rhs_type } else { lhs_type }
		clean_other := unalias_type(other_type)
		// A wrapped Result compares with `none` by its success, as before. A variable,
		// field or element may read as its smartcast payload type (`if v[0] is Foo {
		// assert v[0] != none }` with `v []?Sum`), so only reject other expressions.
		mut other_id := if lhs_is_none { rhs_id } else { lhs_id }
		for tc.valid_node_id(other_id) && tc.a.node(other_id).kind == .paren
			&& tc.a.node(other_id).children_count > 0 {
			other_id = tc.a.child(tc.a.node(other_id), 0)
		}
		other_kind := if tc.valid_node_id(other_id) {
			tc.a.node(other_id).kind
		} else {
			flat.NodeKind.empty
		}
		if clean_other !is OptionType && clean_other !is ResultType && clean_other !is Unknown
			&& other_kind !in [.ident, .selector, .index] {
			op := infix_operator_name(node.op) or { '' }
			tc.record_error_at(.condition_mismatch, 'cannot compare with `none` because `${other_type.name()}` is not an Option', id, tc.infix_operator_pos(node, op))
		}
		return
	}
	if node.op in [.eq, .ne] && (lhs_is_nil || rhs_is_nil) {
		return
	}
	lhs_pointer_arithmetic := lhs_clean is Pointer && lhs_type.source_type_id() != flat.source_type_voidptr
	rhs_pointer_arithmetic := rhs_clean is Pointer && rhs_type.source_type_id() != flat.source_type_voidptr
	lhs_pointer_offset := lhs_clean.is_integer()
		|| (tc.node_is_in_translated_file(id) && translated_integer_type(lhs_type))
	rhs_pointer_offset := rhs_clean.is_integer()
		|| (tc.node_is_in_translated_file(id) && translated_integer_type(rhs_type))
	pointer_arithmetic := if node.op == .plus {
		(lhs_pointer_arithmetic && rhs_pointer_offset)
			|| (rhs_pointer_arithmetic && lhs_pointer_offset)
	} else if node.op == .minus {
		lhs_pointer_arithmetic && (rhs_pointer_offset || rhs_pointer_arithmetic)
	} else {
		false
	}
	if pointer_arithmetic {
		if tc.unsafe_depth == 0 && !tc.translated_files[tc.cur_file] {
			tc.record_warning_at(.assignment_mismatch, 'pointer arithmetic is only allowed in `unsafe` blocks', id, node.pos)
		}
		return
	}
	array_append_accepts_option := node.op == .left_shift && lhs_clean is Array
		&& unalias_type(lhs_clean.elem_type) is OptionType && rhs_clean is OptionType
	channel_send_accepts_wrapped := node.op == .arrow && lhs_clean is Channel
		&& tc.type_compatible(rhs_type, lhs_clean.elem_type)
	wrapped_equality := node.op in [.eq, .ne]
		&& ((lhs_clean is OptionType && rhs_clean is OptionType)
			|| (lhs_clean is ResultType && rhs_clean is ResultType))
	if !array_append_accepts_option && !channel_send_accepts_wrapped && !wrapped_equality
		&& tc.check_wrapped_infix_operand(lhs_id, lhs_type, rhs_id, rhs_type) {
		return
	}
	enum_operands := lhs_clean is Enum && rhs_clean is Enum
	flag_enum_bit_op := enum_operands && lhs_clean.is_flag && rhs_clean.is_flag
		&& node.op in [.pipe, .amp, .xor]
	if flag_enum_bit_op {
		return
	}
	invalid_enum_op := enum_operands && node.op !in [.eq, .ne]
	if invalid_enum_op && node.op !in [.logical_and, .logical_or]
		&& !tc.translated_numeric_expr_compatible(id, lhs_type, rhs_type) {
		tc.record_invalid_enum_infix(id, node, lhs_clean)
		return
	}
	if node.op in [.eq, .ne, .lt, .gt, .le, .ge]
		&& tc.check_signed_unsigned_comparison(node.op, lhs_id, lhs_type, rhs_id, rhs_type) {
		return
	}
	if node.op in [.eq, .ne, .lt, .gt, .le, .ge] && (lhs_type is Void || rhs_type is Void) {
		tc.register_synth_type(id, builtin_void_type)
		return
	}
	if node.op in [.logical_and, .logical_or] {
		bool_type := builtin_bool_type
		lhs_is_bool := (tc.type_compatible(lhs_type, bool_type)
			|| tc.translated_condition_compatible(lhs_id, lhs_type))
			&& !tc.expr_has_unresolved_generic_name_ident(lhs_id)
		rhs_is_bool := (tc.type_compatible(rhs_type, bool_type)
			|| tc.translated_condition_compatible(rhs_id, rhs_type))
			&& !tc.expr_has_unresolved_generic_name_ident(rhs_id)
		op := if node.op == .logical_and { '&&' } else { '||' }
		if !lhs_is_bool {
			tc.record_error_at(.condition_mismatch, 'left operand for `${op}` is not a boolean', lhs_id, lhs_node.pos)
		}
		if !rhs_is_bool {
			tc.record_error_at(.condition_mismatch, 'right operand for `${op}` is not a boolean', rhs_id, tc.a.node(rhs_id).pos)
			if node.op == .logical_or && rhs_clean !is MultiReturn {
				tc.record_error(.condition_mismatch, 'infix expr: cannot use `${tc.diagnostic_expr_type_name(rhs_id, rhs_type)}` (right expression) as `bool`', id)
			}
		}
		if node.op == .logical_or && lhs_node.kind == .infix && lhs_node.op == .logical_and {
			tc.record_error_at(.condition_mismatch, 'ambiguous boolean expression. use `()` to ensure correct order of operations', id, tc.infix_operator_pos(node, '||'))
		}
		if invalid_enum_op && !tc.node_is_in_translated_file(id) {
			tc.record_invalid_enum_infix(id, node, lhs_clean)
		}
		if !lhs_is_bool || !rhs_is_bool {
			tc.register_synth_type(id, builtin_void_type)
		}
		return
	}
	if node.op == .plus && (lhs_clean is SumType || rhs_clean is SumType) {
		sum_name := if lhs_clean is SumType {
			lhs_clean.name()
		} else {
			(rhs_clean as SumType).name()
		}
		tc.record_error_at(.assignment_mismatch, 'cannot use operator `+` with `${sum_name}`', id, tc.infix_operator_pos(node, '+'))
		if lhs_clean !is SumType {
			tc.record_error(.assignment_mismatch, 'infix expr: cannot use `${tc.diagnostic_expr_type_name(rhs_id, rhs_type)}` (right expression) as `${tc.diagnostic_expr_type_name(lhs_id, lhs_type)}`', id)
		}
		return
	}
	if node.op in [.eq, .ne] {
		lhs_is_sum := lhs_clean is SumType
		rhs_is_sum := rhs_clean is SumType
		c_literal_scalar_comparison :=
			(rhs_node.kind == .char_literal && rhs_node.value.starts_with('c:')
				&& lhs_clean.is_integer())
				|| (lhs_node.kind == .char_literal && lhs_node.value.starts_with('c:')
					&& rhs_clean.is_integer())
		pointer_value_comparison :=
			(rhs_clean is Pointer && tc.type_compatible(rhs_clean.base_type, lhs_clean))
				|| (lhs_clean is Pointer && tc.type_compatible(lhs_clean.base_type, rhs_clean))
		pointer_struct_value_comparison :=
			(rhs_clean is Pointer && unalias_type(rhs_clean.base_type) is Struct
				&& lhs_clean is Struct)
				|| (lhs_clean is Pointer && unalias_type(lhs_clean.base_type) is Struct
					&& rhs_clean is Struct)
		pointer_value_comparison_allowed := pointer_value_comparison
			&& (pointer_struct_value_comparison || tc.unsafe_depth > 0
				|| tc.expr_is_inside_unsafe_block(id))
		pointer_integer_zero_comparison :=
			(lhs_clean is Pointer && rhs_clean.is_integer()
				&& tc.zero_literal_expr_id(rhs_id) != none)
				|| (rhs_clean is Pointer && lhs_clean.is_integer()
					&& tc.zero_literal_expr_id(lhs_id) != none)
		translated_callback_comparison := tc.node_is_in_translated_file(id)
			&& ((fn_type_from_type(lhs_type) != none && rhs_clean.is_integer())
				|| (fn_type_from_type(rhs_type) != none && lhs_clean.is_integer()))
		compatible := if lhs_is_sum != rhs_is_sum {
			false
		} else {
			tc.infix_operands_compatible(lhs_id, lhs_type, rhs_id, rhs_type)
				|| pointer_value_comparison_allowed || pointer_integer_zero_comparison
				|| translated_callback_comparison
				|| c_literal_scalar_comparison
		}
		// Only a struct reached through a pointer, such as a `mut` parameter,
		// compares with zero: `unsafe` does not turn a struct value into one.
		lhs_is_struct_reference := lhs_clean is Struct && tc.infix_operand_is_auto_deref(lhs_id)
		rhs_is_struct_reference := rhs_clean is Struct && tc.infix_operand_is_auto_deref(rhs_id)
		unsafe_zero_struct_comparison :=
			((lhs_is_struct_reference && tc.zero_literal_expr_id(rhs_id) != none)
				|| (rhs_is_struct_reference && tc.zero_literal_expr_id(lhs_id) != none))
				&& (tc.unsafe_depth > 0 || tc.expr_is_inside_unsafe_block(id))
		if !compatible && !unsafe_zero_struct_comparison
			&& lhs_node.kind !in [.none_expr, .nil_literal]
			&& tc.a.node(rhs_id).kind !in [.none_expr, .nil_literal] {
			lhs_name := if lhs_clean is Pointer && unalias_type(lhs_clean.base_type) is Struct
				&& rhs_clean !is Pointer {
				tc.diagnostic_type_name(lhs_clean.base_type)
			} else {
				tc.diagnostic_expr_type_name(lhs_id, lhs_type)
			}
			rhs_name := tc.diagnostic_expr_type_name(rhs_id, rhs_type)
			suffix := if tc.unsafe_depth == 0 && lhs_is_struct_reference
				&& tc.zero_literal_expr_id(rhs_id) != none {
				'  (you can use it inside an `unsafe` block)'
			} else if tc.unsafe_depth == 0 && pointer_value_comparison {
				' (you can use it inside an `unsafe` block)'
			} else {
				''
			}
			diagnostic_pos := if rhs_node.kind == .prefix && rhs_node.op == .amp
				&& node.pos.is_valid() && node.pos.end > node.pos.offset {
				token.new_span(node.pos.id, node.pos.offset, node.pos.end - 1)
			} else {
				node.pos
			}
			tc.record_error_at(.assignment_mismatch, 'infix expr: cannot use `${rhs_name}` (right expression) as `${lhs_name}`${suffix}', id, diagnostic_pos)
		}
		return
	}
	if node.op in [.div, .mod] {
		if zero_id := tc.zero_literal_expr_id(rhs_id) {
			message := if node.op == .div { 'division by zero' } else { 'modulo by zero' }
			tc.record_error(.assignment_mismatch, message, zero_id)
			return
		}
	}
	if node.op in [.lt, .gt, .le, .ge] && array_type_from_receiver(lhs_type) != none
		&& array_type_from_receiver(rhs_type) != none {
		op := infix_operator_name(node.op) or { '' }
		tc.record_error_at(.assignment_mismatch, 'only `==` and `!=` are defined on arrays', id, tc.infix_operator_pos(node, op))
		return
	}
	lhs_is_fn_pointer := fn_type_from_type(lhs_clean) != none
		|| (lhs_clean is Pointer && fn_type_from_type(lhs_clean.base_type) != none)
	rhs_is_fn_pointer := fn_type_from_type(rhs_clean) != none
		|| (rhs_clean is Pointer && fn_type_from_type(rhs_clean.base_type) != none)
	if node.op in [.lt, .gt, .le, .ge] && lhs_is_fn_pointer && rhs_is_fn_pointer {
		op := infix_operator_name(node.op) or { '' }
		lhs_name := if lhs_clean is FnType {
			'&${lhs_type.name().replace_once('fn(', 'fn (')}'
		} else {
			lhs_type.name()
		}
		rhs_name := if rhs_clean is FnType {
			'&${rhs_type.name().replace_once('fn(', 'fn (')}'
		} else {
			rhs_type.name()
		}
		tc.record_error_at(.condition_mismatch, 'undefined operation `${lhs_name}` ${op} `${rhs_name}`', id, node.pos)
		return
	}
	lhs_order_type := unalias_and_unwrap_pointer_type(lhs_type)
	rhs_order_type := unalias_and_unwrap_pointer_type(rhs_type)
	if node.op in [.lt, .gt, .le, .ge] && lhs_order_type is Struct && rhs_order_type is Struct {
		required_op := match node.op {
			.gt, .ge, .le, .lt { flat.Op.lt }
			else { node.op }
		}
		if !tc.type_has_infix_operator_method(lhs_order_type, required_op) {
			op := infix_operator_name(node.op) or { '' }
			diagnostic_pos := if lhs_node.kind == .index && lhs_node.children_count > 1 {
				index_id := tc.a.child(lhs_node, 1)
				index_node := tc.a.node(index_id)
				token.new_span(node.pos.id, int_max(node.pos.offset, index_node.pos.offset - 1), node.pos.end)
			} else {
				node.pos
			}
			lhs_name_id := tc.diagnostic_expr_type_id(lhs_id, lhs_type)
			rhs_name_id := tc.diagnostic_expr_type_id(rhs_id, rhs_type)
			lhs_name := flat.source_type_name(lhs_name_id)
			rhs_name := flat.source_type_name(rhs_name_id)
			if lhs_name_id == rhs_name_id {
				tc.record_error_at(.condition_mismatch, 'undefined operation `${lhs_name}` ${op} `${rhs_name}`', id, diagnostic_pos)
			} else {
				tc.record_error_at(.condition_mismatch, 'mismatched types `${lhs_name}` and `${rhs_name}`', id, diagnostic_pos)
				tc.record_error_at(.condition_mismatch, 'infix expr: cannot use `${rhs_name}` (right expression) as `${lhs_name}`', id, diagnostic_pos)
			}
			return
		}
		// The `<` of the left struct takes an operand of its own type. V1 also
		// names the pair for `<` when the right struct has no `<` of its own.
		if tc.type_name(lhs_order_type) != tc.type_name(rhs_order_type)
			&& !tc.translated_files[tc.cur_file] {
			if node.op == .lt && !tc.type_has_infix_operator_method(rhs_order_type, required_op)
				&& tc.thread_wait_return_type(rhs_type) == none {
				tc.record_error_at(.condition_mismatch, 'mismatched types `${tc.diagnostic_expr_type_name(lhs_id, lhs_type)}` and `${tc.diagnostic_expr_type_name(rhs_id, rhs_type)}`', id, node.pos)
			}
			tc.record_ordered_operands_mismatch(id, node, lhs_id, lhs_type, rhs_id, rhs_type)
		}
		return
	}
	if node.op in [.lt, .gt, .le, .ge] {
		tc.check_ordered_comparison(id, node, lhs_id, lhs_type, rhs_id, rhs_type)
		return
	}
	if node.op == .arrow {
		channel_type := unalias_and_unwrap_pointer_type(lhs_type)
		if channel_type !is Channel {
			tc.record_error_at(.assignment_mismatch, 'cannot push on non-channel `${lhs_type.name()}`', lhs_id, lhs_node.pos)
			tc.register_synth_type(id, builtin_void_type)
			return
		}
		channel := channel_type as Channel
		if channel.is_mut {
			tc.check_lvalue_mutability(rhs_id)
		}
		if !tc.expr_compatible(rhs_id, rhs_type, channel.elem_type) {
			message := if unalias_type(channel.elem_type) is Pointer
				&& unalias_type(rhs_type) !is Pointer {
				'cannot push non-reference `${rhs_type.name()}` on `${Type(channel).name()}`'
			} else {
				'cannot push `${rhs_type.name()}` on `${Type(channel).name()}`'
			}
			rhs_pos := if rhs_node.kind == .prefix && rhs_node.op == .amp {
				tc.prefix_operator_pos(rhs_id, '&')
			} else {
				tc.array_element_diagnostic_pos(rhs_id)
			}
			tc.record_error_at(.assignment_mismatch, message, rhs_id, rhs_pos)
		}
		tc.register_synth_type(id, builtin_void_type)
		return
	}
	if node.op in [.amp, .pipe, .xor] {
		op := infix_operator_name(node.op) or { '' }
		translated := tc.node_is_in_translated_file(id)
		if !unalias_type(lhs_type).is_integer()
			&& !(translated && translated_integer_type(lhs_type)) {
			tc.record_error_at(.assignment_mismatch, 'left type of `${op}` cannot be non-integer type `${tc.diagnostic_expr_type_name(lhs_id, lhs_type)}`', lhs_id, lhs_node.pos)
			return
		}
		if !unalias_type(rhs_type).is_integer()
			&& !(translated && translated_integer_type(rhs_type)) {
			tc.record_error_at(.assignment_mismatch, 'right type of `${op}` cannot be non-integer type `${tc.diagnostic_expr_type_name(rhs_id, rhs_type)}`', rhs_id, tc.a.node(rhs_id).pos)
			return
		}
	}
	if node.op == .left_shift {
		if lhs_array := array_type_from_receiver(lhs_type) {
			lhs_root_id := tc.lvalue_root_ident(lhs_id) or { flat.empty_node }
			lhs_is_shared := tc.valid_node_id(lhs_root_id)
				&& tc.current_binding_is_shared(tc.a.node(lhs_root_id).value)
			if !lhs_is_shared {
				tc.check_lvalue_mutability(lhs_id)
			}
			if const_id := tc.addressed_const_ident(rhs_id) {
				const_node := tc.a.node(const_id)
				tc.record_error_at(.assignment_mismatch, 'cannot have mutable reference to const `${const_node.value}`', const_id, tc.node_value_diagnostic_pos(const_id))
			}
			append_rhs_type := if rhs_node.kind == .enum_val
				&& unalias_type(lhs_array.elem_type) is Enum {
				tc.resolve_expr(rhs_id, lhs_array.elem_type)
			} else {
				tc.array_append_diagnostic_rhs_type(rhs_id, rhs_type)
			}
			if tc.warn_about_allocs {
				tc.warn_implicit_interface_conversion(rhs_id, append_rhs_type, lhs_array.elem_type)
			}
			if !tc.array_append_rhs_compatible(rhs_id, append_rhs_type, lhs_array.elem_type)
				|| (unalias_type(append_rhs_type) is ArrayFixed
					&& unalias_type(lhs_array.elem_type) is Interface) {
				rhs_name := tc.array_append_rhs_diagnostic_name(rhs_id, append_rhs_type)
				diagnostic_id := tc.array_append_rhs_diagnostic_id(rhs_id)
				elem_type := unalias_type(lhs_array.elem_type)
				if elem_type is Interface {
					if !tc.record_interface_implementation_error(.assignment_mismatch, append_rhs_type, elem_type, diagnostic_id, tc.a.node(diagnostic_id).pos) {
						tc.record_error(.assignment_mismatch, 'cannot append `${rhs_name}` to `${lhs_type.name()}`', diagnostic_id)
					}
				} else {
					tc.record_error(.assignment_mismatch, 'cannot append `${rhs_name}` to `${lhs_type.name()}`', diagnostic_id)
				}
			}
			if !tc.array_append_is_standalone_statement(id) {
				tc.record_error_at(.assignment_mismatch, 'array append cannot be used in an expression', id, tc.infix_operator_pos(node, '<<'))
			}
			if tc.a.nodes[int(lhs_id)].kind == .array_literal {
				tc.record_error(.assignment_mismatch, 'array literal can not be modified', lhs_id)
			}
			return
		}
	}
	if node.op in [.left_shift, .right_shift, .right_shift_unsigned] {
		translated := tc.node_is_in_translated_file(id)
		if !unalias_type(lhs_type).is_integer()
			&& !(translated && translated_integer_type(lhs_type)) {
			tc.record_error_at(.assignment_mismatch, 'invalid operation: shift on type `${tc.diagnostic_expr_type_name(lhs_id, lhs_type)}`', lhs_id, lhs_node.pos)
			tc.register_synth_type(id, builtin_void_type)
			return
		}
		if !unalias_type(rhs_type).is_integer()
			&& !(translated && translated_integer_type(rhs_type)) {
			tc.record_error_at(.assignment_mismatch, 'cannot shift non-integer type `${tc.diagnostic_expr_type_name(rhs_id, rhs_type)}` into type `${tc.diagnostic_expr_type_name(lhs_id, lhs_type)}`', rhs_id, tc.a.node(rhs_id).pos)
			tc.register_synth_type(id, builtin_void_type)
			return
		}
		skip_inactive_compact_else := tc.shift_is_in_inactive_compact_else(id)
		bit_size := if tc.node_is_in_translated_file(id) {
			int_max(32, tc.integer_shift_bit_size(tc.translated_promoted_shift_type(lhs_type)))
		} else {
			tc.integer_shift_bit_size(lhs_type)
		}
		// Direct integer-literal operands use at most 64 bits. Write an explicit i128 or u128
		// left operand when a wider shift is intended; typed operands use their own width.
		lhs_is_literal := lhs_node.kind == .int_literal
		checked_bit_size := if lhs_is_literal { 64 } else { bit_size }
		if !skip_inactive_compact_else && node.op != .right_shift_unsigned && bit_size > 0
			&& rhs_node.kind == .int_literal {
			if shift_count := v_int_literal_value(rhs_node.value) {
				if shift_count >= checked_bit_size {
					lhs_name := if lhs_is_literal { 'int literal' } else { lhs_type.name() }
					tc.record_error_at(.assignment_mismatch, 'shift count for type `${lhs_name}` too large (maximum: ${checked_bit_size - 1} bits)', rhs_id, rhs_node.pos)
				}
			}
		}
		if !skip_inactive_compact_else && node.op == .left_shift && lhs_node.kind == .ident
			&& tc.ident_is_mutable_lvalue(lhs_node.value) && !type_is_unsigned_integer(lhs_type) {
			tc.record_notice_at(.assignment_mismatch, 'shifting a value from a signed type `${lhs_type.name()}` can change the sign', lhs_id, tc.node_value_diagnostic_pos(lhs_id))
		}
		if node.op == .left_shift && tc.array_append_is_standalone_statement(id)
			&& !nested_optional_or_source && rhs_node.kind != .or_expr {
			tc.record_error_at(.assignment_mismatch, 'unused expression', id, node.pos)
		}
	}
	if node.op in [.minus, .mul, .div, .mod] && (lhs_type is Void || rhs_type is Void) {
		lhs_name := tc.diagnostic_expr_type_name(lhs_id, lhs_type)
		rhs_name := tc.diagnostic_expr_type_name(rhs_id, rhs_type)
		tc.record_error(.assignment_mismatch, 'mismatched types `${lhs_name}` and `${rhs_name}`', id)
		tc.register_synth_type(id, builtin_void_type)
		return
	}
	if node.op in [.plus, .minus] && lhs_type.source_type_id() == flat.source_type_voidptr {
		op := infix_operator_name(node.op) or { '' }
		tc.record_error_at(.assignment_mismatch, '`${op}` cannot be used with `voidptr`', lhs_id, lhs_node.pos)
		return
	}
	if node.op == .mod && (unalias_type(lhs_type).is_float() || unalias_type(rhs_type).is_float()) {
		float_id := if unalias_type(lhs_type).is_float() { lhs_id } else { rhs_id }
		tc.record_error_at(.assignment_mismatch, 'float modulo not allowed, use math.fmod() instead', float_id, tc.a.node(float_id).pos)
		return
	}
	if node.op in [.mul, .div, .mod] {
		lhs_pointer := lhs_clean is Pointer && lhs_type.source_type_id() != flat.source_type_voidptr
		rhs_pointer := rhs_clean is Pointer && rhs_type.source_type_id() != flat.source_type_voidptr
		if lhs_pointer || rhs_pointer {
			op := infix_operator_name(node.op) or { '' }
			if lhs_pointer {
				tc.record_error(.assignment_mismatch, 'invalid operator `${op}` to `${lhs_type.name()}` and `${tc.diagnostic_expr_type_name(rhs_id, rhs_type)}`', id)
			}
			tc.record_error(.assignment_mismatch, 'infix `${op}` is not defined for pointer values', id)
			return
		}
	}
	if node.op in [.minus, .mul, .div, .mod] {
		if lhs_type is Unknown || rhs_type is Unknown {
			return
		}
		if node.op == .minus && lhs_type is Alias && rhs_type is Alias
			&& lhs_type.source_type_id() == rhs_type.source_type_id()
			&& (unalias_type(lhs_type) is Array || unalias_type(lhs_type) is Map) {
			tc.record_error(.assignment_mismatch, 'undefined operation `${lhs_type.name()}` - `${rhs_type.name()}`', id)
			return
		}
		if (infix_power_type_is_numeric(lhs_type) && infix_power_type_is_numeric(rhs_type))
			|| tc.translated_numeric_expr_compatible(id, lhs_type, rhs_type)
			|| tc.infix_operator_return_type(node.op, lhs_type, rhs_type) != none {
			return
		}
		lhs_name_id := tc.diagnostic_expr_type_id(lhs_id, lhs_type)
		rhs_name_id := tc.diagnostic_expr_type_id(rhs_id, rhs_type)
		lhs_name := flat.source_type_name(lhs_name_id)
		rhs_name := flat.source_type_name(rhs_name_id)
		if lhs_clean is Struct && rhs_clean is Struct && lhs_name_id == rhs_name_id
			&& !tc.type_has_infix_operator_method(lhs_type, node.op)
			&& !tc.type_has_infix_operator_method(rhs_type, node.op) {
			op := infix_operator_name(node.op) or { '' }
			tc.record_error(.assignment_mismatch, 'undefined operation `${lhs_name}` ${op} `${rhs_name}`', id)
			return
		}
		if !tc.type_has_infix_operator_method(lhs_type, node.op)
			&& !tc.type_has_infix_operator_method(rhs_type, node.op) {
			tc.record_error(.assignment_mismatch, 'mismatched types `${lhs_name}` and `${rhs_name}`', id)
		}
		tc.record_error(.assignment_mismatch, 'infix expr: cannot use `${rhs_name}` (right expression) as `${lhs_name}`', id)
		return
	}
	if node.op == .power {
		if lhs_type is Unknown || rhs_type is Unknown {
			return
		}
		if _ := tc.infix_operator_return_type(node.op, lhs_type, rhs_type) {
			return
		}
		if !infix_power_type_is_numeric(lhs_type) || !infix_power_type_is_numeric(rhs_type) {
			tc.record_error(.assignment_mismatch, 'operator `**` requires numeric operands; got `${lhs_type.name()}` and `${rhs_type.name()}`', id)
		}
		return
	}
	if node.op != .plus {
		return
	}
	lhs_pointer := unalias_type(lhs_type) is Pointer && lhs_type.source_type_id() != flat.source_type_voidptr
	rhs_pointer := unalias_type(rhs_type) is Pointer && rhs_type.source_type_id() != flat.source_type_voidptr
	if lhs_pointer && rhs_pointer {
		tc.record_error(.assignment_mismatch, 'invalid operator `+` to `${lhs_type.name()}` and `${rhs_type.name()}`', id)
		return
	}
	if (lhs_pointer && !rhs_pointer_offset) || (rhs_pointer && !lhs_pointer_offset) {
		tc.record_error_at(.assignment_mismatch, 'mismatched types `${lhs_type.name()}` and `${rhs_type.name()}`', id, token.new_span(node.pos.id, node.pos.offset, int_max(node.pos.offset + 1, node.pos.end - 1)))
		tc.register_synth_type(id, builtin_void_type)
		return
	}
	if signature := tc.infix_operator_signature(.plus, lhs_type) {
		if signature.param_count >= 2
			&& tc.infix_operator_operand_compatible(rhs_type, lhs_type) {
			return
		}
		lhs_name := tc.diagnostic_expr_type_name(lhs_id, lhs_type)
		rhs_name := tc.diagnostic_expr_type_name(rhs_id, rhs_type)
		tc.record_error(.assignment_mismatch, 'infix expr: cannot use `${rhs_name}` (right expression) as `${lhs_name}`', id)
		return
	}
	lhs_is_string := type_is_string_like(lhs_type)
	rhs_is_string := type_is_string_like(rhs_type)
	if lhs_is_string || rhs_is_string {
		string_char_concat := (lhs_is_string && rhs_type.source_type_id() in [
			flat.source_type_char,
			flat.source_type_rune,
		])
			|| (rhs_is_string && lhs_type.source_type_id() in [flat.source_type_char,
				flat.source_type_rune])
		if lhs_is_string != rhs_is_string && !string_char_concat && lhs_type !is Unknown
			&& rhs_type !is Unknown {
			tc.record_error(.assignment_mismatch, 'operator `+` cannot concatenate `${lhs_type.name()}` and `${rhs_type.name()}`', id)
		}
		return
	}
	if lhs_type is Unknown || rhs_type is Unknown {
		return
	}
	if (infix_power_type_is_numeric(lhs_type) && infix_power_type_is_numeric(rhs_type))
		|| tc.translated_numeric_expr_compatible(id, lhs_type, rhs_type)
		|| tc.infix_operator_return_type(node.op, lhs_type, rhs_type) != none
		|| (lhs_type is Pointer && rhs_pointer_offset)
		|| (rhs_type is Pointer && lhs_pointer_offset) {
		return
	}
	lhs_name := tc.diagnostic_expr_type_name(lhs_id, lhs_type)
	rhs_name := tc.diagnostic_expr_type_name(rhs_id, rhs_type)
	tc.record_error(.assignment_mismatch, 'mismatched types `${lhs_name}` and `${rhs_name}`', id)
	if lhs_type is Void || rhs_type is Void {
		return
	}
	tc.record_error(.assignment_mismatch, 'infix expr: cannot use `${rhs_name}` (right expression) as `${lhs_name}`', id)
}

// infix_operands_compatible reports whether either operand of a comparison
// accepts the type of the other one.
fn (tc &TypeChecker) infix_operands_compatible(lhs_id flat.NodeId, lhs_type Type, rhs_id flat.NodeId, rhs_type Type) bool {
	return tc.type_compatible(lhs_type, rhs_type) || tc.type_compatible(rhs_type, lhs_type)
		|| tc.translated_fixed_array_pointer_compatible(lhs_id, lhs_type, rhs_type)
		|| tc.translated_fixed_array_pointer_compatible(rhs_id, rhs_type, lhs_type)
		|| tc.expr_compatible(lhs_id, lhs_type, rhs_type)
		|| tc.expr_compatible(rhs_id, rhs_type, lhs_type)
}

// enum_comparison_read_type reads an enum reference as a value when compared to an enum.
fn enum_comparison_read_type(typ Type, other flat.Node, other_type Type) Type {
	clean := unalias_type(typ)
	if clean is Pointer && unalias_type(clean.base_type) is Enum
		&& ((other.kind == flat.NodeKind.enum_val) || (unalias_type(other_type) is Enum)) {
		return *clean.base_type
	}
	return typ
}

// infix_operand_is_auto_deref reports whether the operand `id` is a `mut`
// parameter, or another binding that the generated C reaches through a
// pointer: comparing it compares that pointer.
fn (tc &TypeChecker) infix_operand_is_auto_deref(id flat.NodeId) bool {
	node := tc.a.node(id)
	return node.kind == .ident
		&& tc.mut_param_base_for_current_ident(node.value, tc.resolve_type(id)) != none
}

// ordered_operand_name names an operand of `<`, `>`, `<=` or `>=` as V1 does:
// an alias without an ordering of its own is named after the type it stands for.
fn (tc &TypeChecker) ordered_operand_name(id flat.NodeId, typ Type) string {
	if typ is Alias && !tc.type_has_infix_operator_method(typ, .lt) {
		return tc.diagnostic_expr_type_name(id, unalias_type(typ))
	}
	return tc.diagnostic_expr_type_name(id, typ)
}

// check_ordered_comparison reports `<`, `>`, `<=` and `>=` between operands
// without an order in common. The C backend compares them as they are, so a
// struct, map or sum type would only fail in the C compiler, and a bool, enum,
// channel or fn value would compile into a comparison that means nothing.
fn (mut tc TypeChecker) check_ordered_comparison(id flat.NodeId, node flat.Node, lhs_id flat.NodeId, lhs_type Type, rhs_id flat.NodeId, rhs_type Type) {
	if lhs_type is Unknown || rhs_type is Unknown || tc.translated_files[tc.cur_file] {
		return
	}
	// A type that declares `<` gets `>`, `<=` and `>=` from it, as a struct
	// does in check_infix: an alias of a fixed array, `type Addr =
	// [4]u8`, compared with another `Addr`.
	if tc.type_has_infix_operator_method(lhs_type, .lt)
		&& tc.type_name(unwrap_pointer(lhs_type)) == tc.type_name(unwrap_pointer(rhs_type)) {
		return
	}
	lhs_clean := unalias_type(lhs_type)
	rhs_clean := unalias_type(rhs_type)
	// Numbers compare across their types, as V1 has it: most comparisons end here.
	if ordered_number(lhs_clean) && ordered_number(rhs_clean) {
		return
	}
	// `.sort()` reports a thread handle on the left of its comparison itself.
	if tc.sort_comparator_depth > 0 && tc.thread_wait_return_type(lhs_type) != none {
		return
	}
	op := infix_operator_name(node.op) or { return }
	lhs_is_none := tc.a.node(lhs_id).kind == .none_expr
	rhs_is_none := tc.a.node(rhs_id).kind == .none_expr
	if lhs_is_none || rhs_is_none {
		lhs_name := if lhs_is_none { 'none' } else { tc.ordered_operand_name(lhs_id, lhs_type) }
		rhs_name := if rhs_is_none { 'none' } else { tc.ordered_operand_name(rhs_id, rhs_type) }
		tc.record_error_at(.condition_mismatch, 'invalid operator `${op}` to `${lhs_name}` and `${rhs_name}`', id, node.pos)
		return
	}
	lhs_is_array := array_type_from_receiver(lhs_type) != none || lhs_clean is ArrayFixed
	rhs_is_array := array_type_from_receiver(rhs_type) != none || rhs_clean is ArrayFixed
	if lhs_is_array && rhs_is_array {
		tc.record_error_at(.assignment_mismatch, 'only `==` and `!=` are defined on arrays', id, tc.infix_operator_pos(node, op))
		if tc.type_name(lhs_clean) != tc.type_name(rhs_clean) {
			tc.record_ordered_operands_mismatch(id, node, lhs_id, lhs_type, rhs_id, rhs_type)
		}
		return
	} else if lhs_clean is Map && rhs_clean is Map {
		tc.record_error_at(.assignment_mismatch, 'only `==` and `!=` are defined on maps', id, tc.infix_operator_pos(node, op))
	}
	if (fn_type_from_type(lhs_clean) != none) != (fn_type_from_type(rhs_clean) != none) {
		tc.record_error_at(.condition_mismatch, 'mismatched types `${tc.diagnostic_expr_type_name(lhs_id, lhs_type)}` and `${tc.diagnostic_expr_type_name(rhs_id, rhs_type)}`', id, node.pos)
	}
	if lhs_clean is Primitive && lhs_clean.props.has(.boolean) {
		tc.record_error_at(.condition_mismatch, 'bool types only have the following operators defined: `==`, `!=`, `||`, and `&&`', id, tc.infix_operator_pos(node, op))
	}
	if lhs_clean is SumType {
		tc.record_error_at(.condition_mismatch, 'cannot use operator `${op}` with `${tc.ordered_operand_name(lhs_id, lhs_type)}`', id, tc.infix_operator_pos(node, op))
	} else if rhs_clean is SumType {
		tc.record_error_at(.condition_mismatch, 'cannot use operator `${op}` with `${tc.ordered_operand_name(rhs_id, rhs_type)}`', id, tc.infix_operator_pos(node, op))
	}
	// A `voidptr` compares with whatever the C compiler can order it with. An
	// enum compares only with an enum, which the enum check before this one handles.
	compatible := if (is_voidptr_type(lhs_clean) && voidptr_orders_with(rhs_clean))
		|| (is_voidptr_type(rhs_clean) && voidptr_orders_with(lhs_clean)) {
		true
	} else if (lhs_clean is Enum) != (rhs_clean is Enum) || (lhs_clean is SumType) != (rhs_clean is SumType) {
		false
	} else {
		tc.infix_operands_compatible(lhs_id, lhs_type, rhs_id, rhs_type)
	}
	// A pointer against an integer is pointer arithmetic, as V1 has it.
	pointer_and_integer := (lhs_clean is Pointer && ordered_integer(rhs_clean))
		|| (rhs_clean is Pointer && ordered_integer(lhs_clean))
	if !compatible && !pointer_and_integer {
		tc.record_ordered_operands_mismatch(id, node, lhs_id, lhs_type, rhs_id, rhs_type)
	} else if compatible && (lhs_clean is Interface || rhs_clean is Interface) {
		tc.record_error_at(.condition_mismatch, 'undefined operation `${tc.ordered_operand_name(lhs_id, lhs_type)}` ${op} `${tc.ordered_operand_name(rhs_id, rhs_type)}`', id, node.pos)
	}
}

// record_ordered_operands_mismatch reports the operands of `<`, `>`, `<=` or
// `>=` that do not accept each other, in the words of V1.
fn (mut tc TypeChecker) record_ordered_operands_mismatch(id flat.NodeId, node flat.Node, lhs_id flat.NodeId, lhs_type Type, rhs_id flat.NodeId, rhs_type Type) {
	tc.record_error_at(.assignment_mismatch, 'infix expr: cannot use `${tc.ordered_operand_name(rhs_id, rhs_type)}` (right expression) as `${tc.ordered_operand_name(lhs_id, lhs_type)}`', id, node.pos)
}

// ordered_integer reports whether the unaliased type `t` is an integer in the
// generated C, `char` included.
fn ordered_integer(t Type) bool {
	return t.is_integer() || t is Char
}

// ordered_number reports whether the unaliased type `t` is a number that `<`
// compares with any other number.
fn ordered_number(t Type) bool {
	return ordered_integer(t) || t.is_float()
}

fn is_voidptr_type(t Type) bool {
	return t is Pointer && t.base_type is Void
}

// voidptr_orders_with reports whether the C compiler orders a `voidptr` against
// the unaliased type `t`: a pointer, channel, integer, bool or enum, and not an
// aggregate or a float.
fn voidptr_orders_with(t Type) bool {
	return t is Pointer || t is Channel || t is Enum || ordered_integer(t)
		|| (t is Primitive && t.props.has(.boolean))
}

fn (tc &TypeChecker) integer_shift_bit_size(typ Type) int {
	clean := unalias_type(typ)
	if clean is Rune {
		return 32
	}
	if clean is Enum {
		return tc.integer_shift_bit_size(tc.inline_asm_enum_backing_type(clean.source_type_id()))
	}
	if clean is Primitive {
		if clean.source_type_id() == flat.source_type_int || clean.size == 0 {
			return platform_int_bits()
		}
		return int(clean.size)
	}
	if clean is ISize || clean is USize {
		return platform_int_bits()
	}
	return 0
}

fn (tc &TypeChecker) enclosing_numeric_cast_context(id flat.NodeId) ?Type {
	mut current := id
	for _ in 0 .. 8 {
		parent_id := tc.direct_parent_id(current)
		if !tc.valid_node_id(parent_id) {
			return none
		}
		parent := tc.a.node(parent_id)
		if parent.kind == .cast_expr {
			target := tc.parse_type(parent.source_value_id())
			if unalias_type(target).is_integer() {
				return *target
			}
			return none
		}
		if parent.kind !in [.paren, .infix] {
			return none
		}
		current = parent_id
	}
	return none
}

fn (tc &TypeChecker) shift_is_in_inactive_compact_else(id flat.NodeId) bool {
	mut current_id := id
	for _ in 0 .. 8 {
		parent_id := tc.direct_parent_id(current_id)
		if !tc.valid_node_id(parent_id) {
			return false
		}
		parent := tc.a.node(parent_id)
		if parent.kind == .if_expr && parent.children_count >= 3 {
			condition_id := tc.a.child(parent, 0)
			condition_value := tc.constant_bool_value(condition_id) or { return false }
			if !condition_value {
				return false
			}
			else_id := tc.a.child(parent, 2)
			if current_id != else_id {
				return false
			}
			else_node := tc.a.node(else_id)
			return else_node.kind == .block && else_node.children_count == 1
		}
		current_id = parent_id
	}
	return false
}

// source_text_is_bare_generic is SourceTypeSyntax.bare_generic for raw text: one
// ASCII uppercase letter after trimming. Checking the text first keeps plain
// identifiers from being interned as type spellings.
@[direct_array_access]
fn source_text_is_bare_generic(text string) bool {
	mut start := 0
	mut end := text.len
	for start < end && text[start] in [` `, `\n`, `\t`, `\v`, `\f`, `\r`] {
		start++
	}
	for end > start && text[end - 1] in [` `, `\n`, `\t`, `\v`, `\f`, `\r`] {
		end--
	}
	return end - start == 1 && text[start] >= `A` && text[start] <= `Z`
}

fn (tc &TypeChecker) expr_has_unresolved_generic_name_ident(id flat.NodeId) bool {
	// Only a bare generic identifier in the subtree makes this true, and the
	// subtree is in the function's node range.
	if tc.fn_range_lacks_bare_generic_ident(int(id)) {
		return false
	}
	return tc.expr_has_unresolved_generic_name_ident_walk(id)
}

fn (tc &TypeChecker) expr_has_unresolved_generic_name_ident_walk(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .ident {
		name := node.value_text()
		if name !in ['C', 'JS'] && source_text_is_bare_generic(name)
			&& !tc.type_name_known(node.source_value_id()) && !tc.active_generic_param(name)
			&& !tc.node_has_enclosing_generic_param(id, name)
			&& !tc.source_enclosing_fn_has_generic_param(id, name) {
			return true
		}
	}
	for i in 0 .. node.children_count {
		if tc.expr_has_unresolved_generic_name_ident_walk(tc.a.child(node, i)) {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) check_wrapped_infix_operand(lhs_id flat.NodeId, lhs_type Type, rhs_id flat.NodeId, rhs_type Type) bool {
	lhs_clean := unalias_type(lhs_type)
	rhs_clean := unalias_type(rhs_type)
	if lhs_clean is ResultType {
		parent_id := tc.direct_parent_id(lhs_id)
		if tc.valid_node_id(parent_id) {
			parent := tc.a.node(parent_id)
			if parent.kind == .infix && parent.op == .plus
				&& type_is_string_like(lhs_clean.base_type) && type_is_string_like(rhs_type) {
				tc.record_error(.assignment_mismatch, 'operator `+` cannot concatenate `${lhs_type.name()}` and `${rhs_type.name()}`', parent_id)
			}
		}
		tc.record_unwrapped_result_infix_error(lhs_id, lhs_clean)
		return true
	}
	if rhs_clean is ResultType {
		parent_id := tc.direct_parent_id(rhs_id)
		if tc.valid_node_id(parent_id) {
			parent := tc.a.node(parent_id)
			if parent.kind == .infix && parent.op == .plus && type_is_string_like(lhs_type)
				&& type_is_string_like(rhs_clean.base_type) {
				tc.record_error(.assignment_mismatch, 'operator `+` cannot concatenate `${lhs_type.name()}` and `${rhs_type.name()}`', parent_id)
			}
		}
		tc.record_unwrapped_result_infix_error(rhs_id, rhs_clean)
		return true
	}
	if lhs_clean is OptionType {
		if tc.a.node(rhs_id).kind in [.none_expr, .nil_literal] || tc.expr_is_unsafe_nil(rhs_id) {
			return false
		}
		expected_name := if rhs_clean is OptionType {
			lhs_clean.base_type.name()
		} else {
			tc.diagnostic_expr_type_name(rhs_id, rhs_type)
		}
		tc.record_wrapped_infix_operand_error(lhs_id, lhs_type, expected_name)
		return true
	}
	if rhs_clean is OptionType {
		if tc.a.node(lhs_id).kind in [.none_expr, .nil_literal] || tc.expr_is_unsafe_nil(lhs_id) {
			return false
		}
		tc.record_wrapped_infix_operand_error(rhs_id, rhs_type, tc.diagnostic_expr_type_name(lhs_id, lhs_type))
		option_base := unalias_type(rhs_clean.base_type)
		interface_base := if option_base is Pointer {
			unalias_type(option_base.base_type)
		} else {
			option_base
		}
		if unalias_and_unwrap_pointer_type(lhs_type) is Struct && interface_base is Interface {
			parent_id := tc.direct_parent_id(rhs_id)
			if tc.valid_node_id(parent_id) && tc.a.node(parent_id).kind == .infix {
				tc.record_error(.assignment_mismatch, 'infix expr: cannot use `${interface_base.name()}` (right expression) as `${tc.diagnostic_expr_type_name(lhs_id, lhs_type)}`', parent_id)
			}
		}
		return true
	}
	return false
}

fn (mut tc TypeChecker) record_invalid_enum_infix(id flat.NodeId, node flat.Node, typ Type) {
	clean := unalias_type(typ)
	is_flag := clean is Enum && clean.is_flag
	message := if is_flag {
		'only `==`, `!=`, `|`, `&`, `^` and `~` are defined on `@[flag]` tagged `enum`, use an explicit cast to `int` if needed'
	} else {
		'only `==` and `!=` are defined on `enum`, use an explicit cast to `int` if needed'
	}
	op := infix_operator_name(node.op) or { '' }
	tc.record_error_at(.assignment_mismatch, message, id, tc.infix_operator_pos(node, op))
}

fn (tc &TypeChecker) expr_is_inside_unsafe_block(id flat.NodeId) bool {
	// The walk below stops at the function declaration, so a node of a function
	// without any `unsafe` block is outside of one.
	if tc.node_outside_unsafe_blocks(int(id)) {
		return false
	}
	mut current := id
	// A valid parent path can contain arbitrarily many nested blocks. The arena
	// length still bounds the walk if malformed parent links form a cycle.
	for _ in 0 .. tc.a.nodes.len {
		// No block holds a function declaration. The parent of a specialized
		// one, which nothing holds, is a scan of the whole node arena.
		if tc.valid_node_id(current) && tc.a.node(current).kind == .fn_decl {
			return false
		}
		parent_id := tc.direct_parent_id(current)
		if !tc.valid_node_id(parent_id) {
			return false
		}
		parent := tc.a.node(parent_id)
		if parent.kind == .block && parent.value == 'unsafe' {
			return true
		}
		current = parent_id
	}
	return false
}

fn (mut tc TypeChecker) check_signed_unsigned_comparison(op flat.Op, lhs_id flat.NodeId, lhs_type Type, rhs_id flat.NodeId, rhs_type Type) bool {
	if tc.translated_numeric_expr_compatible(lhs_id, lhs_type, rhs_type) {
		return false
	}
	lhs_unsigned := type_is_unsigned_integer(lhs_type)
	rhs_unsigned := type_is_unsigned_integer(rhs_type)
	lhs_node := tc.a.node(lhs_id)
	rhs_node := tc.a.node(rhs_id)
	lhs_negative := tc.expr_is_negative_integer_literal(lhs_id) && !(lhs_node.kind == .infix
		&& lhs_node.op == .right_shift_unsigned)
	rhs_negative := tc.expr_is_negative_integer_literal(rhs_id) && !(rhs_node.kind == .infix
		&& rhs_node.op == .right_shift_unsigned)
	is_equality := op in [.eq, .ne]
	if lhs_unsigned && rhs_negative {
		message := if is_equality {
			'`${lhs_type.name()}` cannot be compared with negative value'
		} else {
			'unsigned integer cannot be compared with negative value'
		}
		tc.record_error_at(.condition_mismatch, message, rhs_id, tc.a.node(rhs_id).pos)
		return true
	}
	if lhs_negative && rhs_unsigned {
		message := if is_equality {
			'negative value cannot be compared with `${rhs_type.name()}`'
		} else {
			'unsigned integer cannot be compared with negative value'
		}
		tc.record_error_at(.condition_mismatch, message, lhs_id, tc.a.node(lhs_id).pos)
		return true
	}
	lhs_clean := unalias_type(lhs_type)
	rhs_clean := unalias_type(rhs_type)
	if !lhs_clean.is_integer() || !rhs_clean.is_integer() || lhs_unsigned == rhs_unsigned {
		return false
	}
	if (!lhs_unsigned && (tc.integer_literal_source(lhs_id) != none
		|| tc.is_nonnegative_untyped_integer_constant_expr(lhs_id)))
		|| (!rhs_unsigned && (tc.integer_literal_source(rhs_id) != none
			|| tc.is_nonnegative_untyped_integer_constant_expr(rhs_id))) {
		return false
	}
	if (lhs_unsigned && tc.is_fixed_array_len_const_comparison(rhs_id, lhs_id))
		|| (rhs_unsigned && tc.is_fixed_array_len_const_comparison(lhs_id, rhs_id)) {
		return false
	}
	// These compile-time values are nonnegative, so unsigned promotion preserves equality.
	if lhs_node.kind in [.sizeof_expr, .offsetof_expr]
		|| rhs_node.kind in [.sizeof_expr, .offsetof_expr] {
		return false
	}
	// Ordered comparisons are lowered with an explicit sign guard, so every
	// non-literal mixed-width pair preserves mathematical ordering. Equality
	// remains restricted when the unsigned side is wider than the signed side.
	if !is_equality {
		return false
	}
	lhs_bits := comparison_integer_bits(lhs_clean)
	rhs_bits := comparison_integer_bits(rhs_clean)
	if lhs_bits == 0 || rhs_bits == 0 {
		return false
	}
	unsigned_bits := if lhs_unsigned { lhs_bits } else { rhs_bits }
	signed_bits := if lhs_unsigned { rhs_bits } else { lhs_bits }
	if unsigned_bits <= signed_bits {
		return false
	}
	mut pos := tc.a.node(rhs_id).pos
	parent_id := tc.direct_parent_id(rhs_id)
	if tc.valid_node_id(parent_id) {
		parent := tc.a.node(parent_id)
		if parent.kind == .infix {
			operator := infix_operator_name(op) or { '' }
			pos = tc.infix_operator_pos(parent, operator)
		}
	}
	tc.record_error_at(.condition_mismatch, '`${lhs_type.name()}` cannot be compared with `${rhs_type.name()}`',
		rhs_id, pos)
	return true
}

fn (tc &TypeChecker) is_nonnegative_untyped_integer_constant_expr(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	match node.kind {
		.int_literal {}
		.paren, .prefix {
			if node.children_count != 1
				|| !tc.is_nonnegative_untyped_integer_constant_expr(tc.a.child(node, 0)) {
				return false
			}
		}
		.infix {
			if node.children_count != 2
				|| !tc.is_nonnegative_untyped_integer_constant_expr(tc.a.child(node, 0))
				|| !tc.is_nonnegative_untyped_integer_constant_expr(tc.a.child(node, 1)) {
				return false
			}
		}
		else {
			return false
		}
	}
	value := tc.const_int_expr(id, tc.cur_module, []string{}) or { return false }
	return value >= 0
}

fn (tc &TypeChecker) is_fixed_array_len_const_comparison(len_id flat.NodeId, const_id flat.NodeId) bool {
	len_node := tc.a.node(len_id)
	const_node := tc.a.node(const_id)
	if len_node.kind != .selector || len_node.value != 'len' || len_node.children_count == 0
		|| const_node.kind != .ident {
		return false
	}
	arr := tc.fixed_array_type_from_receiver(tc.resolve_type(tc.a.child(len_node, 0))) or {
		return false
	}
	if arr.len_expr.len == 0 {
		return false
	}
	const_key := tc.const_key_for_name(const_node.value) or { return false }
	len_key := tc.const_key_for_name(arr.len_expr) or { return false }
	return const_key == len_key
}

fn comparison_integer_bits(typ Type) int {
	clean := unalias_type(typ)
	if clean is Primitive {
		return if clean.size == 0 { platform_int_bits() } else { int(clean.size) }
	}
	if clean is ISize || clean is USize {
		return 64
	}
	return 0
}

fn (mut tc TypeChecker) record_unwrapped_result_infix_error(id flat.NodeId, result_type ResultType) {
	tc.record_error_at(.assignment_mismatch, 'unwrapped Result cannot be used in an infix expression', id, tc.wrapped_operand_diagnostic_pos(id))
	tc.record_unhandled_result_call(id, result_type)
}

fn (mut tc TypeChecker) record_wrapped_infix_operand_error(id flat.NodeId, wrapped Type, expected_name string) {
	clean := unalias_type(wrapped)
	display_name := if clean is OptionType {
		base := unalias_type(clean.base_type)
		if base is Pointer && unalias_type(base.base_type) is Interface {
			'?${base.base_type.name()}'
		} else {
			wrapped.name()
		}
	} else {
		wrapped.name()
	}
	tc.record_error_at(.assignment_mismatch, '`${display_name}` cannot be used as `${expected_name}`, unwrap the option first', id, tc.wrapped_operand_diagnostic_pos(id))
}

fn (tc &TypeChecker) array_append_rhs_diagnostic_name(id flat.NodeId, typ Type) string {
	name := tc.diagnostic_expr_type_name(id, typ)
	if tc.a.node(id).kind == .spawn_expr && name.ends_with('!void') {
		return name[..name.len - 4]
	}
	return name
}

fn (tc &TypeChecker) array_append_rhs_diagnostic_id(id flat.NodeId) flat.NodeId {
	node := tc.a.node(id)
	if node.kind == .spawn_expr && node.children_count > 0 {
		return tc.a.child(node, 0)
	}
	return id
}

fn (tc &TypeChecker) wrapped_operand_diagnostic_pos(id flat.NodeId) token.Pos {
	node := tc.a.node(id)
	if node.kind == .prefix && node.op == .mul {
		return token.new_span(node.pos.id, node.pos.offset, node.pos.offset + 1)
	}
	if node.kind == .selector {
		return tc.node_value_diagnostic_pos(id)
	}
	if node.kind == .call && node.children_count > 0 {
		callee := tc.a.child_node(node, 0)
		if callee.kind == .selector && callee.children_count > 0 {
			base := tc.a.child_node(callee, 0)
			if base.kind == .ident && !tc.ident_resolves_to_value(base.value)
				&& tc.resolve_import_alias(base.value) != none {
				return tc.method_call_name_pos(*node, *callee)
			}
		}
	}
	return node.pos
}

fn (tc &TypeChecker) array_append_diagnostic_rhs_type(rhs_id flat.NodeId, fallback Type) Type {
	if !tc.valid_node_id(rhs_id) {
		return fallback
	}
	rhs := tc.a.nodes[int(rhs_id)]
	if rhs.kind != .array_literal || rhs.children_count == 0 {
		return fallback
	}
	return Type(Array{
		elem_type: tc.intern_type_reference(tc.array_literal_elem_type(rhs))
	})
}

fn (mut tc TypeChecker) array_append_rhs_compatible(rhs_id flat.NodeId, rhs_type Type, elem_type Type) bool {
	if tc.expr_compatible(rhs_id, rhs_type, elem_type)
		|| tc.pointer_value_compatible(rhs_type, elem_type) {
		return true
	}
	rhs := tc.a.node(rhs_id)
	if rhs.kind == .struct_init && tc.is_contextual_anonymous_struct_literal(rhs.source_value_id())
		&& tc.anonymous_struct_literal_compatible(rhs, elem_type) {
		tc.register_synth_type(rhs_id, elem_type)
		return true
	}
	clean_rhs := unalias_type(rhs_type)
	clean_elem := unalias_type(elem_type)
	if tc.a.node(rhs_id).kind == .none_expr && clean_elem is OptionType {
		return true
	}
	if clean_elem is Pointer {
		pointer_base := unalias_type(clean_elem.base_type)
		if pointer_base is Interface && tc.type_compatible(clean_rhs, clean_elem.base_type) {
			return true
		}
	}
	if rhs_array := array_type_from_receiver(clean_rhs) {
		clean_rhs_elem := unalias_type(rhs_array.elem_type)
		if clean_rhs_elem.is_integer() && clean_elem.is_integer() {
			return clean_rhs_elem.source_type_id() == clean_elem.source_type_id()
		}
		return tc.type_compatible(rhs_array.elem_type, elem_type)
	}
	if clean_rhs is Pointer && tc.type_compatible(clean_rhs.base_type, elem_type) {
		return true
	}
	return tc.expr_compatible(rhs_id, rhs_type, elem_type)
}

fn (tc &TypeChecker) expr_is_standalone_statement(id flat.NodeId) bool {
	if tc.is_statement_node(id) {
		return true
	}
	// A statement of its own is the only child of an expr_stmt, through parentheses.
	mut current := id
	for _ in 0 .. 64 {
		parent_id := tc.direct_parent_id(current)
		if !tc.valid_node_id(parent_id) {
			return false
		}
		parent := tc.a.node(parent_id)
		if parent.children_count != 1 || tc.a.child(parent, 0) != current {
			return false
		}
		if parent.kind == .expr_stmt {
			return true
		}
		if parent.kind != .paren {
			return false
		}
		current = parent_id
	}
	return false
}

fn (tc &TypeChecker) array_append_is_standalone_statement(id flat.NodeId) bool {
	return tc.expr_is_standalone_statement(id) && !tc.expr_is_nested_value_tail(id)
}

fn (tc &TypeChecker) zero_literal_expr_id(id flat.NodeId) ?flat.NodeId {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.nodes[int(id)]
	if node.kind in [.int_literal, .float_literal] && numeric_literal_is_zero(node.value) {
		return id
	}
	if node.kind in [.cast_expr, .paren, .expr_stmt] && node.children_count > 0 {
		return tc.zero_literal_expr_id(tc.a.child(&node, 0))
	}
	return none
}

fn numeric_literal_is_zero(value string) bool {
	mut clean := value.to_lower().replace('_', '')
	for suffix in ['f32', 'f64', 'u8', 'u16', 'u32', 'u64', 'i8', 'i16', 'i32', 'i64'] {
		if clean.ends_with(suffix) {
			clean = clean[..clean.len - suffix.len]
			break
		}
	}
	if clean.starts_with('0x') || clean.starts_with('0b') || clean.starts_with('0o') {
		clean = clean[2..]
	}
	if clean.len == 0 {
		return false
	}
	for c in clean {
		if c !in [`0`, `.`] {
			return false
		}
	}
	return true
}

fn (tc &TypeChecker) infix_operator_pos(node flat.Node, op string) token.Pos {
	if node.children_count < 2 {
		return node.pos
	}
	lhs := tc.a.child_node(&node, 0)
	rhs := tc.a.child_node(&node, 1)
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	start := int_max(lhs.pos.end, node.pos.offset)
	end := int_min(rhs.pos.offset, node.pos.end)
	// Template code can carry offsets past the end of the V file it is
	// attributed to.
	if start >= 0 && start < end && end <= source.len {
		if relative := source[start..end].index(op) {
			op_start := start + relative
			return token.new_span(node.pos.id, op_start, op_start + op.len)
		}
	}
	if node.pos.offset >= 0 && node.pos.end <= source.len && node.pos.offset < node.pos.end {
		if relative := source[node.pos.offset..node.pos.end].index(op) {
			op_start := node.pos.offset + relative
			return token.new_span(node.pos.id, op_start, op_start + op.len)
		}
	}
	return node.pos
}

fn infix_power_type_is_numeric(typ Type) bool {
	clean := unalias_type(typ)
	return clean.is_integer() || clean.is_float()
}

fn optional_payload_is_string(typ Type) bool {
	if typ is OptionType {
		return type_is_string_like(typ.base_type)
	}
	if typ is ResultType {
		return type_is_string_like(typ.base_type)
	}
	return false
}

// option_compare_operand_type returns the declared option type of an `==`/`!=`
// operand that is narrowed to its payload (`x` after `x != none`) when the other
// operand is an option. Like V1, `doc != x` then compares the two options rather
// than rejecting the unwrapped `x`; the transform compares the option wrappers.
fn (tc &TypeChecker) option_compare_operand_type(id flat.NodeId, typ Type, other Type) Type {
	if unalias_type(typ) is OptionType || unalias_type(other) !is OptionType
		|| !tc.valid_node_id(id) {
		return typ
	}
	node := tc.a.node(id)
	declared := match node.kind {
		.ident { tc.cur_scope.lookup_id(node.name_id()) or { return typ } }
		.selector { tc.selector_declared_value_type(*node) or { return typ } }
		else { return typ }
	}
	if unalias_type(declared) is OptionType && tc.smartcast_type(id) != none {
		return declared
	}
	return typ
}

fn (tc &TypeChecker) infix_read_type(id flat.NodeId) Type {
	typ := tc.resolve_type(id)
	if int(id) < 0 {
		return typ
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .ident {
		if base := tc.mut_param_base_for_current_ident(node.value, typ) {
			return base
		}
	}
	return typ
}

fn (tc &TypeChecker) mut_param_base_for_current_ident(name string, typ Type) ?Type {
	if tc.fn_context.mut_param_base_types.len == 0 {
		// Most functions have no mut params; skip the string-keyed probe that
		// otherwise runs for every infix operand.
		return none
	}
	if isnil(tc.cur_scope) || voidptr(tc.cur_scope) == voidptr(tc.file_scope)
		|| tc.fn_context.node_id < 0 {
		return none
	}
	base := tc.fn_context.mut_param_base_types[name] or { return none }
	if !tc.lvalue_matches_mut_param(typ, base) {
		return none
	}
	if !tc.mut_param_binding_matches_lvalue(name) {
		return none
	}
	return base
}

fn type_is_string_like(typ Type) bool {
	if typ is String {
		return true
	}
	if typ is Alias {
		return type_is_string_like(typ.base_type)
	}
	return false
}

fn is_string_concat_pair(left Type, right Type) bool {
	left_base := unalias_type(left)
	right_base := unalias_type(right)
	left_is_string := left_base is String
	right_is_string := right_base is String
	left_is_concat := left_is_string || left_base is Char || left_base is Rune
	right_is_concat := right_is_string || right_base is Char || right_base is Rune
	return left_is_concat && right_is_concat && (left_is_string || right_is_string)
}

fn (tc &TypeChecker) select_branch_is_timeout(branch flat.Node) bool {
	if branch.kind != .select_branch || branch.value == 'else' || branch.children_count == 0
		|| branch.value in ['recv', 'recv_assign'] || branch.value.starts_with('recv_compound:') {
		return false
	}
	first := tc.a.child_node(&branch, 0)
	return !((first.kind == .infix && first.op == .arrow)
		|| (first.kind == .prefix && first.op == .arrow))
}

// check_select_stmt validates a `select { ... }` statement. A receive declaration
// binds the channel element type in the branch scope, while a receive assignment
// is checked against its existing lvalue type before the branch body.
fn (mut tc TypeChecker) check_select_stmt(node flat.Node) {
	mut has_else := false
	mut has_timeout := false
	mut conflict_id := flat.empty_node
	mut duplicate_timeout_id := flat.empty_node
	for i in 0 .. node.children_count {
		branch_id := tc.a.child(&node, i)
		if !tc.valid_node_id(branch_id) {
			continue
		}
		branch := tc.a.nodes[int(branch_id)]
		if branch.kind != .select_branch {
			continue
		}
		if branch.value == 'else' {
			if has_timeout && int(conflict_id) < 0 {
				conflict_id = branch_id
			}
			has_else = true
		} else if tc.select_branch_is_timeout(branch) {
			if has_else && int(conflict_id) < 0 {
				conflict_id = branch_id
			}
			if has_timeout && int(duplicate_timeout_id) < 0 {
				duplicate_timeout_id = branch_id
			}
			has_timeout = true
		}
	}
	if tc.valid_node_id(conflict_id) {
		tc.record_error(.condition_mismatch, '`else` and timeout value are mutually exclusive `select` keys', conflict_id)
	}
	if tc.valid_node_id(duplicate_timeout_id) {
		tc.record_error(.condition_mismatch, 'at most one timeout branch allowed in `select` block', duplicate_timeout_id)
	}
	$if ownership ? {
		tc.ownership_begin_branch_group()
	}
	base_smartcasts := clone_smartcasts(tc.smartcasts)
	mut invalidated_smartcasts := map[string]bool{}
	unsafe_alias_base := tc.fn_context.unsafe_reference_alias_owners.clone()
	mut unsafe_alias_paths := []map[string]bool{}
	pointer_alias_base := snapshot_pointer_binding_value_keys(tc.fn_context.pointer_binding_value_keys)
	mut pointer_alias_paths := []map[string][]string{}
	for i in 0 .. node.children_count {
		tc.fn_context.unsafe_reference_alias_owners = unsafe_alias_base.clone()
		tc.fn_context.pointer_binding_value_keys =
			snapshot_pointer_binding_value_keys(pointer_alias_base)
		if base_smartcasts.len > 0 {
			tc.smartcasts = clone_smartcasts(base_smartcasts)
		}
		branch_id := tc.a.child(&node, i)
		if !tc.valid_node_id(branch_id) {
			continue
		}
		branch := tc.a.nodes[int(branch_id)]
		if branch.kind != .select_branch {
			tc.check_node(branch_id)
			for key, _ in base_smartcasts {
				if key !in tc.smartcasts {
					invalidated_smartcasts[key] = true
				}
			}
			continue
		}
		$if ownership ? {
			tc.ownership_begin_branch()
			if branch.value == 'else' {
				tc.ownership_note_branch_group_else()
			}
		}
		tc.push_scope()
		$if ownership ? {
			tc.ownership_mark_scope_node(branch_id)
		}
		mut body_start := 0
		is_assignment_case := branch.value in ['recv', 'recv_assign']
			|| branch.value.starts_with('recv_compound:')
		if tc.select_branch_is_timeout(branch) {
			timeout_id := tc.a.child(&branch, 0)
			tc.check_node(timeout_id)
			timeout_type := tc.resolve_type(timeout_id)
			if timeout_type !is Unknown && !unalias_type(timeout_type).is_integer() {
				tc.record_error(.condition_mismatch, 'invalid type `${timeout_type.name()}` for timeout - expected integer number of nanoseconds aka `time.Duration`',
					timeout_id)
			}
			body_start = 1
		}
		mut has_receive_rhs := false
		if is_assignment_case && branch.children_count >= 2 {
			second := tc.a.child_node(&branch, 1)
			has_receive_rhs = second.kind == .prefix && second.op == .arrow
		}
		if is_assignment_case && !has_receive_rhs {
			tc.record_error(.assignment_mismatch, 'select assignment case requires a channel receive on the right side', branch_id)
			body_start = if branch.children_count >= 2 { 2 } else { int(branch.children_count) }
		}
		if branch.value.starts_with('recv_compound:') && has_receive_rhs {
			recv_id := tc.a.child(&branch, 1)
			tc.check_node(recv_id)
			op := branch.value.all_after('recv_compound:')
			tc.record_error(.assignment_mismatch, 'compound receive assignment `${op}` is not supported in `select`; use `=` or `:=`', branch_id)
			body_start = 2
		}
		receive_assignment := branch.value in ['recv', 'recv_assign'] && has_receive_rhs
		if receive_assignment {
			// children[0] = bound/assigned lvalue, children[1] = `<-ch` receive expr.
			var_id := tc.a.child(&branch, 0)
			recv_id := tc.a.child(&branch, 1)
			if branch.value == 'recv' {
				tc.check_node(recv_id)
				elem_type := tc.resolve_type(recv_id)
				if tc.valid_node_id(var_id) {
					var_node := tc.a.nodes[int(var_id)]
					if var_node.kind == .ident && var_node.value.len > 0 {
						tc.check_local_binding_global_shadowing(var_id)
						owner := tc.cur_scope.insert_with_owner_id(var_node.name_id(), var_node.value, elem_type)
						tc.initialize_unknown_pointer_binding(owner, elem_type)
						tc.remember_expr_type(var_id, elem_type)
						$if ownership ? {
							tc.ownership_note_binding(var_node.value, elem_type, var_id)
						}
					} else {
						tc.record_error(.assignment_mismatch, 'select receive declaration requires a plain identifier on the left side', var_id)
					}
				}
			} else {
				var_node := tc.a.node(var_id)
				if var_node.kind == .ident && var_node.value == '_' {
					tc.record_error_at(.assignment_mismatch, 'cannot send on `_`, use `_ := <- quit` instead', var_id, tc.node_value_diagnostic_pos(var_id))
					tc.check_node(recv_id)
				} else {
					lhs_type := tc.resolve_lvalue_type(var_id)
					tc.remember_expr_type(var_id, lhs_type)
					expected_type := tc.assignment_expected_type(var_id, lhs_type)
					tc.annotate_expected_expr(recv_id, expected_type)
					tc.check_node(recv_id)
					rhs_type := tc.resolve_expr(recv_id, expected_type)
					if !tc.assignment_types_compatible(recv_id, rhs_type, expected_type, .assign) {
						tc.type_mismatch(.assignment_mismatch, 'cannot assign `${rhs_type.name()}` to `${expected_type.name()}`', branch_id)
					}
					lhs_key := tc.expr_key(var_id)
					if lhs_key.len > 0 {
						tc.smartcasts.delete(lhs_key)
					}
					tc.update_pointer_binding_alias_assignment(var_id, recv_id, lhs_type, .assign, tc.fn_context.pointer_binding_value_keys)
				}
			}
			body_start = 2
		}
		tc.check_statement_sequence(branch, body_start, false)
		tc.pop_scope()
		$if ownership ? {
			tc.ownership_end_branch(branch_id)
		}
		if !tc.stmt_sequence_definitely_returns(&branch, body_start) {
			unsafe_alias_paths << tc.fn_context.unsafe_reference_alias_owners.clone()
			pointer_alias_paths << snapshot_pointer_binding_value_keys(tc.fn_context.pointer_binding_value_keys)
		}
		for key, _ in base_smartcasts {
			if key !in tc.smartcasts {
				invalidated_smartcasts[key] = true
			}
		}
	}
	tc.smartcasts = clone_smartcasts(base_smartcasts)
	for key, _ in invalidated_smartcasts {
		tc.smartcasts.delete(key)
	}
	tc.fn_context.unsafe_reference_alias_owners = intersect_unsafe_reference_alias_states(unsafe_alias_paths, unsafe_alias_base)
	tc.fn_context.pointer_binding_value_keys = merge_pointer_binding_snapshots(pointer_alias_paths, pointer_alias_base)
	$if ownership ? {
		tc.ownership_end_branch_group()
	}
}

// check_array_init validates an `[]T{len: ..., init: ...}` initializer. The `init:`
// expression may reference the magic `index` variable (the current element index),
// or its deprecated `it` alias, so both are bound while it is checked.
fn (mut tc TypeChecker) check_array_init(id flat.NodeId, node flat.Node) {
	if tc.fn_context.generic_params.len == 0
		&& tc.type_text_has_generic_struct_placeholder_application(node.typ) {
		tc.discard_unknown_type_errors_inside_node(node)
		tc.record_error_at(.unsupported_generic, 'generic struct cannot be used in non-generic function', id, tc.array_init_head_pos(node))
		tc.register_synth_type(id, unknown_type('generic struct in non-generic function'))
		for i in 0 .. node.children_count {
			tc.check_node(tc.a.child(&node, i))
		}
		tc.discard_unknown_type_errors_inside_node(node)
		return
	}
	if generic_name_id := tc.bare_generic_decl_type_name_id(node.typ) {
		qualified := tc.qualify_type_name(generic_name_id)
		if generic_name_id in tc.struct_generic_params || qualified in tc.struct_generic_params {
			generic_name := flat.source_type_name(generic_name_id)
			tc.record_error_at(.unknown_type, 'generic struct `${generic_name}` must specify type parameter, e.g. ${generic_name}[int]', id, tc.type_diagnostic_pos(id, generic_name))
		}
	}
	mut invalid_nested_bound := false
	if nested_bound_id := nested_fixed_array_bound_id(node.typ) {
		nested_bound := flat.source_type_name(nested_bound_id)
		if tc.fixed_array_bound_type_diagnostic(nested_bound, nested_bound_id) == none
			&& tc.const_int_value(nested_bound, []string{}) == none
			&& !fixed_array_bound_is_sizeof(nested_bound) {
			tc.record_error_at(.assignment_mismatch, 'fixed array size cannot use non-constant value',
				id, tc.nested_fixed_array_bound_pos(node, nested_bound))
			invalid_nested_bound = true
		}
	}
	if !invalid_nested_bound {
		if bound_id := fixed_array_bound_id(node.typ) {
			bound := flat.source_type_name(bound_id)
			bound_pos := tc.fixed_array_bound_pos(node, bound)
			if message := tc.fixed_array_bound_type_diagnostic(bound, bound_id) {
				tc.record_error_at(.assignment_mismatch, message, id, bound_pos)
				if message.ends_with('has to be casted to integer to be used as size')
					&& flat.source_type_shape(bound_id).has(.dotted) {
					tc.record_error_at(.assignment_mismatch, 'fixed size cannot be zero or negative (fixed_size: 0)', id, bound_pos)
				}
			} else if fixed_size := tc.const_int_value(bound, []string{}) {
				if fixed_size <= 0 {
					tc.record_error_at(.assignment_mismatch, 'fixed size cannot be zero or negative (fixed_size: ${fixed_size})', id, bound_pos)
				}
			} else if !fixed_array_bound_is_sizeof(bound) {
				tc.record_error_at(.assignment_mismatch, 'non-constant array bound `${bound}`', id, bound_pos)
				tc.record_error_at(.assignment_mismatch, 'fixed size cannot be zero or negative (fixed_size: 0)', id, bound_pos)
			}
		}
	}
	if type_id_contains_any(node.typ) {
		end := int_max(node.pos.offset + 1, node.pos.end - 1)
		tc.record_error_at(.unknown_type, 'cannot use type `any` here', id, token.new_span(node.pos.id, node.pos.offset, end))
	}
	tc.check_array_elements_initialized(id, node)
	tc.check_array_element_reference_fields(id, node)
	declared_array_type := unalias_type(tc.parse_type(node.typ))
	if array_type_has_void_element(declared_array_type) {
		tc.record_error_at(.assignment_mismatch, 'invalid void array element type', id,
			tc.array_init_head_pos(node))
	}
	init_elem_type := array_like_elem_type(declared_array_type)
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		child := tc.a.node(child_id)
		if child.kind == .field_init && child.value !in ['init', 'len', 'cap'] {
			tc.record_error_at(.unknown_field, 'wrong field `${child.value}`, expecting `len`, `cap`, or `init`', child_id, tc.node_value_diagnostic_pos(child_id))
		}
	}
	for field_name in ['init', 'len', 'cap'] {
		for i in 0 .. node.children_count {
			child_id := tc.a.child(&node, i)
			child := tc.a.nodes[int(child_id)]
			if child.kind != .field_init || child.value != field_name {
				continue
			}
			if child.children_count == 0 {
				tc.check_node(child_id)
				continue
			}
			expr_id := tc.a.child(&child, 0)
			if field_name == 'init' {
				tc.reject_stored_method_value(expr_id)
				tc.reject_stored_capturing_fn_literal(expr_id)
				if expected := init_elem_type {
					tc.annotate_expected_expr(expr_id, expected)
				}
				tc.push_scope()
				tc.cur_scope.insert_id(flat.source_type_id('index'), 'index', builtin_int_type)
				tc.cur_scope.insert_id(flat.source_type_id('it'), 'it', builtin_int_type)
				tc.check_node(child_id)
				tc.pop_scope()
				if tc.find_ident_in_node(expr_id, 'it') != none {
					message := 'variable `it` in array initialization will soon be replaced with `index`'
					pos := token.new_span(node.pos.id, node.pos.end - 1, node.pos.end)
					if !tc.has_type_notice(.assignment_mismatch, message, id) {
						base := tc.make_type_error_at(.assignment_mismatch, message, id, pos)
						tc.notices << TypeError{
							...base
							severity: 'warning:'
						}
					}
				}
			} else {
				tc.check_node(child_id)
			}
			if field_name == 'init' {
				if expected := init_elem_type {
					actual := tc.resolve_expr(expr_id, expected)
					clean_actual := unalias_type(actual)
					if actual !is Unknown && clean_actual !is OptionType
						&& clean_actual !is ResultType
						&& !tc.expr_subtree_has_undefined_variable_error(expr_id)
						&& !tc.expr_compatible(expr_id, actual, expected) {
						tc.record_error_at(.assignment_mismatch, 'expected `${expected.name()}`, not `${tc.diagnostic_expr_type_name(expr_id, actual)}`', expr_id, tc.a.node(expr_id).pos)
					}
				}
			}
			if field_name in ['len', 'cap'] {
				if value := tc.index_literal_value(expr_id) {
					if value < 0 {
						tc.record_error(.assignment_mismatch, 'array ${field_name} can not be negative', expr_id)
					}
				}
			}
			if tc.expr_has_option_result_handler(expr_id) {
				continue
			}
			expr_type := unalias_type(tc.resolve_type(expr_id))
			if field_name == 'init' {
				if expected := init_elem_type {
					clean_expected := unalias_type(expected)
					if (expr_type is OptionType && clean_expected is OptionType)
						|| (expr_type is ResultType && clean_expected is ResultType) {
						continue
					}
				}
			}
			wrapper := if expr_type is OptionType {
				'Option'
			} else if expr_type is ResultType {
				'Result'
			} else {
				continue
			}
			use_name := match field_name {
				'init' { 'initializer' }
				'len' { 'length' }
				else { 'capacity' }
			}
			tc.record_error_at(.assignment_mismatch, 'cannot use unwrapped ${wrapper} as ${use_name}',
				id, tc.a.node(expr_id).pos)
		}
	}
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		if tc.a.nodes[int(child_id)].kind != .field_init {
			tc.check_node(child_id)
		}
	}
}

fn array_type_has_void_element(typ Type) bool {
	if elem := array_like_elem_type(typ) {
		elem_type := unalias_type(elem)
		return elem_type is Void || array_type_has_void_element(elem_type)
	}
	return false
}

fn (tc &TypeChecker) array_init_may_allocate(node flat.Node) bool {
	for i in 0 .. node.children_count {
		field_id := tc.a.child(&node, i)
		field := tc.a.node(field_id)
		if field.kind != .field_init || field.value !in ['len', 'cap'] {
			continue
		}
		if field.children_count == 0 {
			return true
		}
		value_id := tc.first_parsed_child(field_id)
		if !tc.valid_node_id(value_id) {
			return true
		}
		value := tc.const_int_expr(value_id, tc.cur_module, []string{}) or { return true }
		if value != 0 {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) array_literal_is_inferred_fixed(id flat.NodeId) bool {
	parent_id := tc.direct_parent_id(id)
	if !tc.valid_node_id(parent_id) {
		return false
	}
	parent := tc.a.node(parent_id)
	return parent.kind == .postfix && parent.op == .not && parent.children_count > 0
		&& tc.first_parsed_child(parent_id) == id
}

fn (mut tc TypeChecker) discard_unknown_type_errors_inside_node(node flat.Node) {
	mut i := tc.errors.len
	for i > 0 {
		i--
		diagnostic := tc.errors[i]
		if diagnostic.kind == .unknown_type && diagnostic.msg.starts_with('unknown type `')
			&& diagnostic.pos.id == node.pos.id && diagnostic.pos.offset >= node.pos.offset
			&& diagnostic.pos.end <= node.pos.end {
			tc.errors.delete(i)
		}
	}
}

fn (tc &TypeChecker) array_init_head_pos(node flat.Node) token.Pos {
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	start := int_max(0, int_min(node.pos.offset, source.len))
	end := int_max(start, int_min(node.pos.end, source.len))
	if start < end {
		if relative := source[start..end].index('{') {
			return token.new_span(node.pos.id, start, start + relative + 1)
		}
	}
	return node.pos
}

// fixed_array_bound_type_diagnostic explains why the bound `bound` (spelling `bound_id`)
// cannot size a fixed array.
fn (tc &TypeChecker) fixed_array_bound_type_diagnostic(bound string, bound_id u32) ?string {
	if fixed_array_bound_is_sizeof(bound) {
		return none
	}
	if key := tc.const_key_for_name(bound) {
		typ := unalias_type(tc.const_type_for_name(bound) or { Type(Unknown{}) })
		if typ is Enum {
			expr_id := tc.const_exprs[key] or {
				return '${typ.name()}.${bound} has to be casted to integer to be used as size'
			}
			expr := tc.source_text_for_node(expr_id)
			return '${expr} has to be casted to integer to be used as size'
		}
		if typ !is Unknown && !typ.is_integer() {
			return 'only integer types are allowed'
		}
	}
	if flat.source_type_shape(bound_id).has(.dotted) {
		// The first-dot prefix is the enum written before `.field`.
		if tc.resolve_enum_name(flat.source_type_syntax(bound_id).first_dot_prefix()) != none {
			return '${bound} has to be casted to integer to be used as size'
		}
	}
	if open := bound.index('(') {
		cast_name := trimmed_space(bound[..open])
		if cast_name.len > 0 && cast_name.bytes().all(it.is_alnum() || it in [`_`, `.`]) {
			cast_type := unalias_type(tc.parse_type(flat.source_type_id(cast_name)))
			if cast_type !is Unknown && !cast_type.is_integer() {
				return 'only integer types are allowed'
			}
		}
	}
	return none
}

fn fixed_array_bound_is_sizeof(bound string) bool {
	clean := trimmed_space(bound)
	return clean.starts_with('sizeof(') && clean.ends_with(')')
}

fn fixed_array_bound_id(type_id u32) ?u32 {
	clean_id := trimmed_source_type_id(type_id)
	if !flat.source_type_shape(clean_id).has(.leading_bracket) { return none }
	syntax := flat.source_type_syntax(clean_id)
	if !syntax.bracket_closed() { return none }
	bound_id := trimmed_source_type_id(syntax.bracket_raw_inner())
	if bound_id == 0 { return none }
	return bound_id
}

fn nested_fixed_array_bound_id(type_id u32) ?u32 {
	clean_id := trimmed_source_type_id(type_id)
	if !flat.source_type_shape(clean_id).has(.leading_bracket) { return none }
	syntax := flat.source_type_syntax(clean_id)
	if !syntax.bracket_closed() || syntax.bracket_suffix() == 0 { return none }
	return fixed_array_bound_id(syntax.bracket_suffix())
}

fn (tc &TypeChecker) nested_fixed_array_bound_pos(node flat.Node, bound string) token.Pos {
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	start := int_max(0, node.pos.offset)
	end := int_min(node.pos.end, source.len)
	if start >= end {
		return node.pos
	}
	text := source[start..end]
	outer_close := find_matching_bracket(text, 0)
	if outer_close < 0 || outer_close + 1 >= text.len || text[outer_close + 1] != `[` {
		return node.pos
	}
	highlight := bound.all_after_last('.')
	highlight_relative := bound.last_index(highlight) or { 0 }
	bound_start := start + outer_close + 2 + highlight_relative
	return token.new_span(node.pos.id, bound_start, bound_start + highlight.len)
}

fn (tc &TypeChecker) fixed_array_bound_pos(node flat.Node, bound string) token.Pos {
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	start := int_max(0, node.pos.offset)
	end := int_min(node.pos.end, source.len)
	if start < end {
		if bracket := source[start..end].index('[') {
			bound_start := start + bracket + 1
			return token.new_span(node.pos.id, bound_start, bound_start + bound.len)
		}
	}
	return node.pos
}

fn (mut tc TypeChecker) check_array_elements_initialized(id flat.NodeId, node flat.Node) {
	if tc.unsafe_depth > 0 || tc.translated_files[tc.cur_file] {
		return
	}
	container_type := unalias_type(tc.resolve_type(id))
	mut elem_type := Type(Unknown{
		reason: 'not an array'
	})
	mut is_fixed := false
	match container_type {
		Array {
			elem_type = container_type.elem_type
		}
		ArrayFixed {
			elem_type = container_type.elem_type
			is_fixed = true
		}
		else {
			return
		}
	}
	mut has_len := false
	mut has_init := false
	for i in 0 .. node.children_count {
		child := tc.a.child_node(&node, i)
		if child.kind != .field_init {
			continue
		}
		if child.value == 'len' {
			has_len = true
		} else if child.value == 'init' {
			has_init = true
		}
	}
	if has_init || (!is_fixed && !has_len) {
		return
	}
	mut seen := map[u32]bool{}
	mut category := tc.array_uninitialized_element_category(elem_type, mut seen)
	if category.len == 0 && flat.source_type_syntax(node.typ).shared_fragment() {
		category = 'references'
	}
	if category == '' {
		return
	}
	pos := if is_fixed {
		node.pos
	} else {
		tc.array_init_type_prefix_pos(node)
	}
	message := if is_fixed {
		'fixed arrays of ${category} need to be initialized right away (unless inside `unsafe`)'
	} else {
		'arrays of ${category} need to be initialized right away, therefore `len:` cannot be used (unless inside `unsafe`, or if you also use `init:`)'
	}
	tc.record_warning_at(.assignment_mismatch, message, id, pos)
}

fn (tc &TypeChecker) node_is_from_translated_file(node flat.Node) bool {
	if tc.translated_files.len == 0 {
		return false
	}
	file := tc.a.source_files[node.pos.id] or { return false }
	return tc.translated_files[file.name]
}

fn (tc &TypeChecker) node_is_in_translated_file(id flat.NodeId) bool {
	if tc.translated_files.len == 0 || !tc.valid_node_id(id) {
		return false
	}
	return tc.node_is_from_translated_file(tc.a.node(id))
}

fn (tc &TypeChecker) array_uninitialized_element_category(typ Type, mut seen map[u32]bool) string {
	type_name := typ.source_type_id()
	if type_name in seen {
		return ''
	}
	seen[type_name] = true
	return match typ {
		Alias {
			tc.array_uninitialized_element_category(typ.base_type, mut seen)
		}
		Pointer {
			'references'
		}
		Interface {
			'interfaces'
		}
		SumType {
			'sumtypes'
		}
		Array {
			tc.array_uninitialized_element_category(typ.elem_type, mut seen)
		}
		ArrayFixed {
			tc.array_uninitialized_element_category(typ.elem_type, mut seen)
		}
		Map {
			key_category := tc.array_uninitialized_element_category(typ.key_type, mut seen)
			if key_category.len > 0 {
				key_category
			} else {
				tc.array_uninitialized_element_category(typ.value_type, mut seen)
			}
		}
		else {
			''
		}
	}
}

fn (mut tc TypeChecker) check_array_element_reference_fields(id flat.NodeId, node flat.Node) {
	container_type := unalias_type(tc.resolve_type(id))
	mut elem_type := Type(Unknown{
		reason: 'not an array'
	})
	mut is_fixed := false
	match container_type {
		Array {
			elem_type = container_type.elem_type
		}
		ArrayFixed {
			elem_type = container_type.elem_type
			is_fixed = true
		}
		else {
			return
		}
	}
	if !is_fixed {
		mut has_len := false
		for i in 0 .. node.children_count {
			child := tc.a.child_node(&node, i)
			if child.kind == .field_init && child.value == 'len' {
				has_len = true
				break
			}
		}
		if !has_len {
			return
		}
	}
	clean_elem := unalias_type(elem_type)
	if clean_elem !is Struct {
		return
	}
	struct_elem := clean_elem as Struct
	pos := if is_fixed {
		node.pos
	} else {
		tc.array_init_type_prefix_pos(node)
	}
	mut checked := map[u32]bool{}
	tc.record_uninitialized_reference_field_notices(struct_elem, struct_elem.name(), id, pos, mut checked)
}

fn (tc &TypeChecker) array_init_type_prefix_pos(node flat.Node) token.Pos {
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	start := int_max(0, node.pos.offset)
	end := int_min(source.len, node.pos.end)
	if start < end {
		if brace := source[start..end].index('{') {
			return token.new_span(node.pos.id, start, start + brace + 1)
		}
	}
	return node.pos
}

fn (mut tc TypeChecker) record_uninitialized_reference_field_notices(struct_type Struct, linked_name string,
	node_id flat.NodeId, pos token.Pos, mut checked map[u32]bool) {
	if struct_type.source_type_id() in checked {
		return
	}
	checked[struct_type.source_type_id()] = true
	for field in tc.struct_fields_for_init(struct_type.source_type_id()) {
		if field.has_default {
			continue
		}
		if field.typ is OptionType {
			continue
		}
		field_type := unalias_type(field.typ)
		if field_type is Pointer {
			tc.record_notice_at(.assignment_mismatch, 'reference field `${linked_name}.${field.name}` must be initialized (part of struct `${struct_type.name()}`)', node_id, pos)
			continue
		}
		if field_type is Struct && !field.is_embed {
			tc.record_uninitialized_reference_field_notices(field_type, '${linked_name}.${field.name}', node_id, pos, mut checked)
		}
	}
}

// check_or_expr validates check or expr state for types.
fn (mut tc TypeChecker) check_or_expr(id flat.NodeId, node flat.Node) {
	if node.children_count == 0 {
		return
	}
	inner_id := tc.a.child(&node, 0)
	tc.check_node(inner_id)
	if tc.errors.len > 0 && is_unresolved_name_type(tc.resolve_type(inner_id)) {
		// Whether `missing.get() or {}` or `missing?` can fail, and what it holds, are
		// unknown: the name it is built on did not resolve.
		tc.register_synth_type(id, unresolved_name_type())
		return
	}
	if node.children_count >= 2 {
		inner := tc.a.node(inner_id)
		if inner.kind == .call && inner.children_count > 0 {
			callee := tc.a.child_node(inner, 0)
			if callee.kind == .selector && callee.children_count > 0
				&& unalias_type(tc.resolve_type(tc.a.child(callee, 0))) is ResultType {
				fallback_id := tc.a.child(&node, 1)
				tc.record_error_at(.assignment_mismatch, 'unexpected `or` block, the function `${callee.value}` does not return an Option or a Result', id, tc.or_block_operator_pos(inner_id, fallback_id))
				return
			}
		}
	}
	if node.children_count >= 2 && node.value !in ['!', '?']
		&& int(id) != tc.channel_send_or_expr_id && !tc.or_expr_source_can_fail(inner_id) {
		mut source_type := *unalias_type(tc.resolve_type(inner_id))
		if tc.a.node(inner_id).kind == .none_expr {
			if enclosing_type := tc.enclosing_infix_type_for_or_expr(id) {
				source_type = unalias_type(enclosing_type)
			}
		}
		inner := tc.a.node(inner_id)
		unresolved_method_call := inner.kind == .call && inner.children_count > 0
			&& tc.a.child_node(inner, 0).kind == .selector
		if (source_type !is Unknown || unresolved_method_call) && tc.should_diagnose(inner_id) {
			if inner.kind == .call {
				fallback_id := tc.a.child(&node, 1)
				name := tc.or_block_call_display_name(inner)
				tc.record_error_at(.assignment_mismatch, 'unexpected `or` block, the function `${name}` does not return an Option or a Result', id, tc.or_block_operator_pos(inner_id, fallback_id))
				return
			} else if inner.kind == .ident {
				if smart_type := tc.smartcast_type(inner_id) {
					if tc.is_legacy_redundant_option_unwrap(inner_id, *inner) {
						tc.record_error(.assignment_mismatch, 'cannot use `or {}` block on non-option variable `${inner.value}` (it was already unwrapped to `${smart_type.name()}` by an earlier none check; use `${inner.value}` directly)', inner_id)
					}
				} else {
					tc.record_error(.assignment_mismatch, 'cannot use `or {}` block on non-option variable', inner_id)
				}
			} else {
				tc.record_error(.assignment_mismatch, 'unexpected `or` block, expression of type `${source_type.name()}` is not an Option or a Result', inner_id)
			}
		}
	}
	$if ownership ? {
		if node.value in ['!', '?'] {
			tc.ownership_record_propagation_drops()
		}
	}
	if node.value == '?' {
		tc.check_option_propagation(id, inner_id)
		return
	}
	if node.value == '!' {
		tc.check_result_propagation(id, inner_id)
		return
	}
	if node.children_count < 2 || node.value in ['!', '?'] {
		return
	}
	unsafe_alias_success := tc.fn_context.unsafe_reference_alias_owners.clone()
	pointer_alias_success :=
		snapshot_pointer_binding_value_keys(tc.fn_context.pointer_binding_value_keys)
	$if ownership ? {
		tc.ownership_begin_value_branch_group()
		tc.ownership_begin_branch()
	}
	fallback_id := tc.a.child(&node, 1)
	outer_expected := tc.expected_context_for_expr(id) or { builtin_void_type }
	tc.push_scope()
	if tc.has_ierror_interface() && (tc.failure_has_error(inner_id)
		|| int(id) == tc.channel_send_or_expr_id) {
		tc.cur_scope.insert_id(flat.source_type_id('err'), 'err', tc.parse_type(ierror_source_interface_name))
	}
	saved_expected_expr_id := tc.expected_expr_id
	saved_expected_expr_type := tc.expected_expr_type
	if payload := tc.or_expr_payload_type(inner_id) {
		tc.expected_expr_id = int(fallback_id)
		tc.expected_expr_type = payload
	}
	payload := tc.or_expr_payload_type(inner_id) or { builtin_void_type }
	require_fallback_value := !tc.expr_is_standalone_statement(id) && payload !is Void
		&& !tc.call_has_argument_count_error(inner_id)
	check_fallback_value_tail := payload !is Void && !tc.call_has_argument_count_error(inner_id)
	tc.check_or_fallback_branch_node(fallback_id, check_fallback_value_tail)
	tc.check_or_fallback_type(id, inner_id, fallback_id, outer_expected)
	tc.expected_expr_id = saved_expected_expr_id
	tc.expected_expr_type = saved_expected_expr_type
	tc.pop_scope()
	mut unsafe_alias_paths := [unsafe_alias_success]
	mut pointer_alias_paths := [
		snapshot_pointer_binding_value_keys(pointer_alias_success),
	]
	if !tc.stmt_definitely_returns(fallback_id) {
		unsafe_alias_paths << tc.fn_context.unsafe_reference_alias_owners.clone()
		pointer_alias_paths << snapshot_pointer_binding_value_keys(tc.fn_context.pointer_binding_value_keys)
	}
	tc.fn_context.unsafe_reference_alias_owners = intersect_unsafe_reference_alias_states(unsafe_alias_paths, unsafe_alias_success)
	tc.fn_context.pointer_binding_value_keys = merge_pointer_binding_snapshots(pointer_alias_paths, pointer_alias_success)
	if require_fallback_value {
		tail_id := tc.branch_tail_expr_id(fallback_id)
		if tc.valid_node_id(tail_id) {
			tail := tc.a.node(tail_id)
			if tail.kind in [.assign, .selector_assign, .index_assign] && tail.children_count >= 2 {
				value_id := tc.a.child(tail, 0)
				rhs_id := tc.a.child(tail, tail.children_count - 1)
				tc.record_error_at(.assignment_mismatch, 'last statement in the `or {}` block should be an expression of type `${payload.name()}` or exit parent scope', value_id, tc.assignment_operator_pos(*tail, value_id, rhs_id))
				return
			}
		}
	}
	$if ownership ? {
		tc.ownership_end_branch(fallback_id)
		tc.ownership_add_branch_group_base()
		tc.ownership_end_branch_group()
	}
}

// is_legacy_redundant_option_unwrap reports whether `x or {}` or `x?` on the narrowed
// option variable `x` is rejected, as V 0.5.2 did. 0.5.2 unwrapped an option variable
// only in the then-branch of `if x != none` (alone or in an `&&` chain), in the else
// branch of a two-branch `if x == none {} else {}`, and after an `if x == none { return }`
// guard. V3 also narrows in `for x != none` loops, in the right operand of `&&`/`||`,
// and after compound guards, where code written for 0.5.2 still had to use `x or {}`.
// There the unwrap is accepted; its fallback is unreachable.
fn (tc &TypeChecker) is_legacy_redundant_option_unwrap(id flat.NodeId, node flat.Node) bool {
	declared := tc.cur_scope.lookup_id(node.name_id()) or { return true }
	if unalias_type(declared) !is OptionType {
		return true
	}
	name := node.value
	mut current := id
	mut parent_id := tc.direct_parent_id(current)
	for tc.valid_node_id(parent_id) {
		parent := tc.a.node(parent_id)
		if parent.kind == .if_expr && parent.children_count >= 2 {
			cond_id := tc.a.child(parent, 0)
			if current == tc.a.child(parent, 1) {
				if tc.legacy_if_cond_unwraps(cond_id, name) {
					return true
				}
			} else if parent.children_count >= 3 && current == tc.a.child(parent, 2)
				&& tc.a.node(current).kind == .block && !tc.is_else_if_branch(parent_id)
				&& tc.is_none_eq_check_of(cond_id, name) {
				return true
			}
		} else {
			for i in 0 .. parent.children_count {
				sibling_id := tc.a.child(parent, i)
				if sibling_id == current {
					break
				}
				sibling := tc.a.node(sibling_id)
				if sibling.kind == .if_expr && sibling.children_count >= 2
					&& tc.is_none_eq_check_of(tc.a.child(sibling, 0), name)
					&& tc.stmt_definitely_returns(tc.a.child(sibling, 1)) {
					return true
				}
			}
		}
		if parent.kind == .fn_decl {
			break
		}
		current = parent_id
		parent_id = tc.direct_parent_id(current)
	}
	return false
}

// legacy_if_cond_unwraps reports whether V 0.5.2 unwrapped `name` in the then-branch
// of an `if` with the condition `cond_id`: `name != none`, possibly inside an `&&` chain.
fn (tc &TypeChecker) legacy_if_cond_unwraps(cond_id flat.NodeId, name string) bool {
	if !tc.valid_node_id(cond_id) {
		return false
	}
	cond := tc.a.node(cond_id)
	if cond.kind != .infix || cond.children_count < 2 {
		return false
	}
	lhs := tc.a.child_node(cond, 0)
	if cond.op == .logical_and {
		return tc.legacy_if_cond_unwraps(tc.a.child(cond, 0), name)
			|| tc.legacy_if_cond_unwraps(tc.a.child(cond, 1), name)
	}
	return cond.op == .ne && lhs.kind == .ident && lhs.value == name
		&& tc.a.child_node(cond, 1).kind == .none_expr
}

// is_none_eq_check_of reports whether `cond_id` is `name == none`, possibly parenthesized.
fn (tc &TypeChecker) is_none_eq_check_of(cond_id flat.NodeId, name string) bool {
	mut id := cond_id
	for tc.valid_node_id(id) && tc.a.node(id).kind == .paren && tc.a.node(id).children_count > 0 {
		id = tc.a.child(tc.a.node(id), 0)
	}
	if !tc.valid_node_id(id) {
		return false
	}
	cond := tc.a.node(id)
	if cond.kind != .infix || cond.op != .eq || cond.children_count < 2 {
		return false
	}
	lhs := tc.a.child_node(cond, 0)
	return lhs.kind == .ident && lhs.value == name && tc.a.child_node(cond, 1).kind == .none_expr
}

// is_else_if_branch reports whether the `if` at `id` is the `else if` of an outer `if`.
fn (tc &TypeChecker) is_else_if_branch(id flat.NodeId) bool {
	parent_id := tc.direct_parent_id(id)
	if !tc.valid_node_id(parent_id) {
		return false
	}
	parent := tc.a.node(parent_id)
	return parent.kind == .if_expr && parent.children_count >= 3 && tc.a.child(parent, 2) == id
}

fn (tc &TypeChecker) or_block_call_display_name(call &flat.Node) string {
	if call.children_count > 0 {
		callee := tc.a.child_node(call, 0)
		if callee.kind == .selector && callee.children_count > 0 {
			base := tc.a.child_node(callee, 0)
			if base.kind == .ident {
				base_name := base.value_text()
				if base_name.len > 0 && base_name[0].is_capital()
					&& tc.resolve_enum_name(base.source_value_id()) == none
					&& !tc.ident_resolves_to_value(base_name) {
					return '${base_name}__static__${callee.value}'
				}
			}
		}
	}
	return tc.call_display_name(*call).all_after_last('.')
}

fn (mut tc TypeChecker) check_option_propagation(id flat.NodeId, source_id flat.NodeId) {
	source := tc.a.node(source_id)
	mut source_type := tc.resolve_type(source_id)
	// A preceding `field != none` guard smartcasts a selector to its payload,
	// but `&field?` still needs the declared Option type so it can address the
	// payload storage itself. Preserve the declared type for propagation while
	// retaining the smartcast for ordinary selector use.
	if source.kind == .selector {
		if declared := tc.selector_declared_value_type(*source) {
			if declared is OptionType {
				source_type = declared
			}
		}
	}
	clean_source_type := unalias_type(source_type)
	clean_return_type := unalias_type(tc.fn_context.return_type)
	is_channel_send := int(id) == tc.channel_send_or_expr_id
	propagation_parent_id := tc.direct_parent_id(id)
	is_channel_receive := (source.kind == .prefix && source.op == .arrow
		&& source.children_count > 0
		&& unalias_type(unwrap_pointer(tc.resolve_type(tc.a.child(source, 0)))) is Channel)
		|| (clean_source_type is Channel && tc.valid_node_id(propagation_parent_id)
			&& tc.a.node(propagation_parent_id).kind == .prefix
			&& tc.a.node(propagation_parent_id).op == .arrow)
	if is_channel_send || is_channel_receive {
		if clean_return_type !is OptionType && !tc.current_fn_is_main() && !tc.current_fn_is_test() {
			tc.record_nested_propagation_return_errors(id, source_id, 'Option', '?')
		}
		return
	}
	if clean_source_type is ResultType {
		source_text := tc.source_text_for_node(source_id)
		tc.record_error_at(.return_mismatch, 'propagating a Result like an Option is deprecated, use `${source_text}!` instead of `${source_text}?`', id, tc.propagation_operator_pos(source_id, id, '?'))
		return
	}
	main_allows_propagation := tc.current_fn_is_main() || tc.current_fn_is_test()
	if source.kind == .call && clean_source_type is OptionType {
		if tc.valid_node_id(propagation_parent_id)
			&& tc.a.node(propagation_parent_id).kind == .return_stmt
			&& clean_return_type is OptionType
			&& tc.return_type_compatible(source_id, source_type, tc.fn_context.return_type) {
			tc.record_error_at(.return_mismatch, '`?` is not needed, use `return ${tc.call_display_name(*source)}()`', source_id, source.pos)
			return
		}
		if clean_return_type !is OptionType && !main_allows_propagation {
			tc.record_nested_propagation_return_errors(id, source_id, 'Option', '?')
		}
		return
	}
	if source.kind == .call && clean_source_type !is OptionType && clean_source_type !is Unknown {
		name := tc.call_display_name(*source).all_after_last('.')
		tc.record_error_at(.assignment_mismatch, 'unexpected `?`, the function `${name}` does not return an Option', id, tc.propagation_operator_pos(source_id, id, '?'))
		return
	}
	if source.kind == .ident {
		// A narrowing that V 0.5.2 did not have keeps the declared Option rules.
		mut is_v3_only_unwrap := false
		if smart_type := tc.smartcast_type(source_id) {
			is_v3_only_unwrap = !tc.is_legacy_redundant_option_unwrap(source_id, *source)
			if !is_v3_only_unwrap {
				parent_id := tc.direct_parent_id(id)
				if tc.valid_node_id(parent_id) && tc.a.node(parent_id).kind == .return_stmt
					&& clean_return_type is OptionType {
					parent := tc.a.node(parent_id)
					operator_pos := tc.propagation_operator_pos(source_id, id, '?')
					return_line := tc.previous_source_line_matching(parent.pos, 'return')
					tc.record_warning_at(.return_mismatch, 'unwrapping option is redundant as the function returns option', parent_id, token.new_span(return_line.id, return_line.offset, operator_pos.offset))
				}
				tc.record_error_at(.assignment_mismatch, 'cannot use `?` on non-option variable `${source.value}` (it was already unwrapped to `${smart_type.name()}` by an earlier none check; use `${source.value}` directly)', source_id, tc.node_value_diagnostic_pos(source_id))
				return
			}
		}
		if clean_source_type is OptionType || is_v3_only_unwrap {
			parent_id := tc.direct_parent_id(id)
			if tc.valid_node_id(parent_id) && tc.a.node(parent_id).kind == .return_stmt
				&& clean_return_type !is OptionType && !main_allows_propagation {
				fn_id := flat.NodeId(tc.fn_context.node_id)
				if tc.valid_node_id(fn_id) {
					fn_node := tc.a.node(fn_id)
					fn_name := fn_node.value.all_after_last('.')
					return_pos := tc.fn_return_type_diagnostic_pos(*fn_node)
					detail := compiler_errors.formatted_source_error('details:', 'prepend ? before the declaration of the return type of `${fn_name}`', tc.a.source_files[return_pos.id] or {
						return
					}, return_pos)
					tc.record_error_with_details_at(.return_mismatch, 'to propagate the Option, `${fn_name}` must return an Option type', id, tc.node_value_diagnostic_pos(source_id), [
						detail,
					])
				}
			}
			return
		}
		if clean_source_type !is ResultType {
			tc.record_error_at(.assignment_mismatch, 'cannot use `?` on non-option variable', source_id, tc.wrapped_operand_diagnostic_pos(source_id))
			return
		}
	}
	if source.kind == .selector && source_type !is OptionType {
		if declared := tc.selector_declared_value_type(*source) {
			if unalias_type(declared) is OptionType {
				return
			}
		}
		// Selectors expanded from `$for field in T.fields` are synthetic. Cgen reports
		// the propagation error for their concrete field after comptime substitution.
		if !source.pos.is_valid() {
			return
		}
		tc.record_error_at(.assignment_mismatch, 'unexpected `?`, the field `${source.value}` is not an Option', id, tc.propagation_operator_pos(source_id, id, '?'))
		return
	}
	if source.kind != .selector || clean_source_type !is OptionType
		|| clean_return_type is OptionType || main_allows_propagation {
		return
	}
	fn_id := flat.NodeId(tc.fn_context.node_id)
	if !tc.valid_node_id(fn_id) {
		return
	}
	fn_node := tc.a.node(fn_id)
	fn_name := fn_node.value.all_after_last('.')
	return_pos := tc.fn_return_type_diagnostic_pos(*fn_node)
	detail := compiler_errors.formatted_source_error('details:', 'prepend ? before the declaration of the return type of `${fn_name}`', tc.a.source_files[return_pos.id] or {
		return
	}, return_pos)
	tc.record_error_with_details_at(.return_mismatch, 'to propagate the call, `${fn_name}` must return an Option type', id, tc.propagation_operator_pos(source_id, id, '?'), [
		detail,
	])
}

fn (mut tc TypeChecker) check_result_propagation(id flat.NodeId, source_id flat.NodeId) {
	source := tc.a.node(source_id)
	source_type := tc.resolve_type(source_id)
	clean_source_type := unalias_type(source_type)
	clean_return_type := unalias_type(tc.fn_context.return_type)
	// `array[index]!` handles both a failed bounds check and an optional
	// element. The index expression is therefore a Result propagation site
	// even when its resolved element type is an Option.
	if clean_source_type is OptionType && source.kind != .index {
		tc.record_error_at(.return_mismatch, 'to propagate a Result, the call must also return a Result type', id, tc.propagation_operator_pos(source_id, id, '!'))
		return
	}
	if source.kind == .call && clean_source_type !is ResultType && clean_source_type !is Unknown {
		if clean_return_type !is ResultType && !tc.current_fn_is_main() && !tc.current_fn_is_test() {
			tc.record_specific_propagation_return_error(id, source_id, 'Result', '!')
		}
		tc.record_error_at(.return_mismatch, 'unexpected `!`, the function `${tc.call_display_name(*source)}` does not return a Result', id, tc.propagation_operator_pos(source_id, id, '!'))
		return
	}
	if tc.a.node(tc.unwrap_paren_expr_id(source_id)).kind == .map_init {
		tc.record_error_at(.return_mismatch, 'unexpected `!`, expression of type `${source_type.name()}` does not return a Result', id, tc.propagation_operator_pos(source_id, id, '!'))
		return
	}
	if source.kind == .call && clean_source_type is ResultType && clean_return_type !is ResultType
		&& !tc.current_fn_is_main() && !tc.current_fn_is_test() {
		tc.record_nested_propagation_return_errors(id, source_id, 'Result', '!')
	}
}

fn (tc &TypeChecker) current_fn_is_main() bool {
	fn_id := flat.NodeId(tc.fn_context.node_id)
	if !tc.valid_node_id(fn_id) {
		// Top-level statements are emitted as the program's generated main.
		return true
	}
	node := tc.a.node(fn_id)
	return node.kind == .fn_decl && node.value.all_after_last('.') == 'main'
}

fn (tc &TypeChecker) current_fn_is_test() bool {
	fn_id := flat.NodeId(tc.fn_context.node_id)
	if !tc.valid_node_id(fn_id) {
		return false
	}
	node := tc.a.node(fn_id)
	if node.kind != .fn_decl || !is_v_test_fn_name(node.value.all_after_last('.')) {
		return false
	}
	source_file := tc.a.source_files[node.pos.id] or { return false }
	return is_c_backend_test_file(source_file.name)
}

fn (mut tc TypeChecker) record_nested_propagation_return_errors(id flat.NodeId, source_id flat.NodeId, wrapper string, marker string) {
	tc.record_specific_propagation_return_error(id, source_id, wrapper, marker)
	fn_id := flat.NodeId(tc.fn_context.node_id)
	if !tc.valid_node_id(fn_id) {
		return
	}
	fn_node := tc.a.node(fn_id)
	fn_name := fn_node.value.all_after_last('.')
	return_pos := tc.fn_return_type_diagnostic_pos(*fn_node)
	detail := compiler_errors.formatted_source_error('details:', 'prepend ${marker} before the declaration of the return type of `${fn_name}`', tc.a.source_files[return_pos.id] or {
		return
	}, return_pos)
	operator_pos := tc.propagation_operator_pos(source_id, id, marker)
	article := if wrapper == 'Option' { 'an' } else { 'a' }
	tc.record_error_with_details_at(.return_mismatch, 'to propagate the call, `${fn_name}` must return ${article} ${wrapper} type', id, operator_pos, [
		detail,
	])
}

fn (mut tc TypeChecker) record_specific_propagation_return_error(id flat.NodeId, source_id flat.NodeId, wrapper string, marker string) {
	fn_id := flat.NodeId(tc.fn_context.node_id)
	if !tc.valid_node_id(fn_id) {
		return
	}
	fn_node := tc.a.node(fn_id)
	fn_name := fn_node.value.all_after_last('.')
	return_pos := tc.fn_return_type_diagnostic_pos(*fn_node)
	detail := compiler_errors.formatted_source_error('details:', 'prepend ${marker} before the declaration of the return type of `${fn_name}`', tc.a.source_files[return_pos.id] or {
		return
	}, return_pos)
	operator_pos := tc.propagation_operator_pos(source_id, id, marker)
	article := if wrapper == 'Option' { 'an' } else { 'a' }
	tc.record_error_with_details_at(.return_mismatch, 'to propagate the ${wrapper} call, `${fn_name}` must return ${article} ${wrapper}', id, operator_pos, [
		detail,
	])
}

fn (tc &TypeChecker) fn_return_type_diagnostic_pos(node flat.Node) token.Pos {
	header_pos := tc.fn_declaration_diagnostic_pos(node)
	file := tc.a.source_files[header_pos.id] or { return header_pos }
	source := tc.source_texts_by_file[file.name] or { return header_pos }
	if header_pos.offset < 0 || header_pos.end > source.len || header_pos.end <= header_pos.offset {
		return header_pos
	}
	header := source[header_pos.offset..header_pos.end]
	if node.typ == flat.source_type_void {
		line_start := file.line_start(file.position(header_pos).line)
		line_end := source.index_after('\n', line_start) or { source.len }
		if relative := source[line_start..line_end].last_index('{') {
			start := line_start + relative
			return token.new_span(header_pos.id, start, start + 1)
		}
	}
	if relative := header.last_index(node.typ_text()) {
		start := header_pos.offset + relative
		return token.new_span(header_pos.id, start, start + node.typ_text().len)
	}
	return header_pos
}

fn (tc &TypeChecker) option_void_payload_diagnostic_pos(node flat.Node) token.Pos {
	return_type := tc.fn_return_type_diagnostic_pos(node)
	if return_type.end - return_type.offset > 1 {
		return token.new_span(return_type.id, return_type.offset + 1, return_type.end)
	}
	return return_type
}

fn (tc &TypeChecker) suffix_option_return_type_diagnostic_pos(node flat.Node) token.Pos {
	return_type := tc.fn_return_type_diagnostic_pos(node)
	if return_type.end - return_type.offset > 1 {
		return token.new_span(return_type.id, return_type.offset, return_type.end - 1)
	}
	return return_type
}

fn (tc &TypeChecker) nested_option_result_marker_pos(node flat.Node) token.Pos {
	return_type := tc.fn_return_type_diagnostic_pos(node)
	if return_type.end - return_type.offset >= 2 {
		return token.new_span(return_type.id, return_type.offset + 1, return_type.offset + 2)
	}
	return return_type
}

fn (tc &TypeChecker) propagation_operator_pos(source_id flat.NodeId, expr_id flat.NodeId, op string) token.Pos {
	source_node := tc.a.node(source_id)
	expr := tc.a.node(expr_id)
	file := tc.a.source_files[source_node.pos.id] or { return expr.pos }
	text := tc.source_texts_by_file[file.name] or { return expr.pos }
	start := int_min(int_max(source_node.pos.end, 0), text.len)
	end := int_min(text.len, int_max(expr.pos.end, start + op.len))
	if start < end {
		if relative := text[start..end].index(op) {
			op_start := start + relative
			return token.new_span(source_node.pos.id, op_start, op_start + op.len)
		}
	}
	return expr.pos
}

fn (mut tc TypeChecker) check_or_fallback_type(or_id flat.NodeId, source_id flat.NodeId, fallback_id flat.NodeId, outer_expected Type) {
	if !tc.should_diagnose(or_id) {
		return
	}
	expected := tc.or_expr_payload_type(source_id) or { return }
	fallback := tc.a.node(fallback_id)
	if expected !is Void && expected !is MultiReturn {
		if pos := tc.empty_nested_or_block_pos(fallback) {
			tc.record_error_at(.assignment_mismatch, 'last statement in the `or {}` block should be an expression of type `${expected.name()}` or exit parent scope', fallback_id, pos)
			return
		}
	}
	if fallback.kind == .block && fallback.children_count == 0 {
		if expected is Void && tc.expr_is_standalone_statement(or_id)
			&& !tc.or_expr_is_branch_tail(or_id) {
			return
		}
		parent_id := tc.direct_parent_id(or_id)
		if tc.valid_node_id(parent_id) && tc.a.node(parent_id).kind == .expr_stmt
			&& tc.is_statement_node(parent_id) {
			return
		}
		tc.record_error_at(.assignment_mismatch, 'expression requires a non empty `or {}` block', or_id, tc.or_block_operator_pos(source_id, fallback_id))
		return
	}
	mut tail_id := tc.branch_tail_expr_id(fallback_id)
	// Portable output keeps every branch of a target-dependent `$if` for the C
	// preprocessor, but checks only the branch selected for its target (see
	// check_comptime_if). That branch provides the value or leaves the block.
	for tc.valid_node_id(tail_id) && tc.a.node(tail_id).kind == .comptime_if {
		comptime_if := tc.a.node(tail_id)
		take_then := tc.comptime_type_condition_value(comptime_if.value) or { break }
		branch_index := if take_then { 0 } else { 1 }
		if branch_index >= comptime_if.children_count {
			break
		}
		tail_id = tc.branch_tail_expr_id(tc.a.child(comptime_if, branch_index))
	}
	if !tc.valid_node_id(tail_id) {
		return
	}
	tail := tc.a.node(tail_id)
	if tail.kind in [.return_stmt, .break_stmt, .continue_stmt]
		|| tc.stmt_definitely_returns(tail_id) || tc.expr_never_returns(tail_id) {
		return
	}
	if tail.kind == .assert_stmt && tc.assert_stmt_never_returns(tail) {
		return
	}
	if tail.kind == .assert_stmt && tc.direct_parent_kind(or_id) != .expr_stmt {
		cond_id := if tail.children_count > 0 { tc.a.child(tail, 0) } else { tail_id }
		tc.record_error_at(.assignment_mismatch, 'last statement in the `or {}` block should be an expression of type `${expected.name()}` or exit parent scope', cond_id, token.new_span(tc.a.node(cond_id).pos.id, tc.a.node(cond_id).pos.offset, fallback.pos.end))
		return
	}
	if tail.kind == .block && tail.value == 'unsafe' && expected is Pointer
		&& tc.node_contains_nil_literal(tail_id) {
		return
	}
	if expected is Void {
		return
	}
	if tail.kind == .block && expected !is MultiReturn {
		tc.record_error_at(.assignment_mismatch, 'last statement in the `or {}` block should be an expression of type `${expected.name()}` or exit parent scope', tail_id, token.new_span(tail.pos.id, tail.pos.offset, tail.pos.offset + 1))
		return
	}
	if expected is MultiReturn {
		if groups := tc.tuple_tail_value_groups(fallback_id, expected.types.len, false) {
			if groups.len > 0 {
				values := groups[0]
				mut actual_types := []Type{cap: values.len}
				mut compatible := values.len == expected.types.len
				for i, value_id in values {
					actual_type := tc.resolve_type(value_id)
					actual_types << actual_type
					if i >= expected.types.len
						|| !tc.type_compatible(actual_type, expected.types[i]) {
						compatible = false
					}
				}
				if !compatible {
					actual_multi := Type(MultiReturn{
						types: actual_types
					})
					tc.record_error_at(.assignment_mismatch, 'wrong return type `${actual_multi.name()}` in the `or {}` block, expected `${Type(expected).name()}`', values[0], tc.a.node(values[0]).pos)
					return
				}
				return
			}
		}
	}
	mut actual := if tail.kind == .struct_init {
		*tc.parse_type(tail.source_value_id())
	} else {
		tc.resolve_type(tail_id)
	}
	if tail.kind == .infix && tail.op == .plus && tail.children_count >= 2 {
		lhs_type := unalias_type(tc.resolve_type(tc.a.child(tail, 0)))
		rhs_type := unalias_type(tc.resolve_type(tc.a.child(tail, 1)))
		if lhs_type is OptionType && !tc.type_compatible(rhs_type, lhs_type.base_type) {
			actual = builtin_void_type
		} else if rhs_type is OptionType && !tc.type_compatible(lhs_type, rhs_type.base_type) {
			actual = builtin_void_type
		}
	}
	if tc.expr_is_empty_bare_array_literal(tail_id) && array_like_elem_type(expected) != none {
		return
	}
	if tail.kind == .none_expr {
		mut context := outer_expected
		if context is Void && tc.direct_parent_kind(or_id) == .return_stmt {
			context = tc.fn_context.return_type
		}
		clean_context := unalias_type(context)
		if clean_context is OptionType && tc.type_compatible(expected, clean_context.base_type) {
			return
		}
	}
	clean_outer_expected := unalias_type(outer_expected)
	clean_actual := unalias_type(actual)
	if tc.direct_parent_kind(or_id) != .return_stmt && !tc.or_expr_is_struct_field_value(or_id)
		&& clean_outer_expected is OptionType
		&& clean_actual is OptionType
		&& tc.type_compatible(expected, clean_outer_expected.base_type)
		&& tc.type_compatible(clean_actual.base_type, clean_outer_expected.base_type) {
		return
	}
	if tc.or_expr_payload_is_shared(source_id) && !tc.expr_is_shared_arg(tail_id)
		&& !tc.or_fallback_tail_is_shared_decl(fallback_id, tail_id) {
		actual_name := tc.diagnostic_expr_type_name(tail_id, actual)
		tc.record_error_at(.assignment_mismatch, 'wrong return type `${actual_name}` in the `or {}` block, expected `shared ${expected.name()}`', tail_id, tc.or_fallback_value_pos(tail_id, tail))
		return
	}
	if is_ierror_type(actual) && tc.branch_tail_is_error_literal(tail_id) {
		fn_return := unalias_type(tc.fn_context.return_type)
		if fn_return is ResultType && tc.type_compatible(expected, fn_return.base_type) {
			return
		}
	}
	parent_kind := tc.direct_parent_kind(or_id)
	// An untyped integer constant such as `-1` adopts the float type like a bare literal.
	is_strict_numeric_mismatch := actual.is_integer() && expected.is_float()
		&& tail.kind != .int_literal && !tc.is_untyped_integer_constant_expr(tail_id)
	if tc.expr_compatible(tail_id, actual, expected) && !is_strict_numeric_mismatch {
		return
	}
	if tc.direct_parent_kind(or_id) == .return_stmt && tc.fn_context.return_type is ResultType
		&& (is_ierror_type(actual) || tc.type_compatible_with_ierror_payload(actual)) {
		return
	}
	// `return a() or { b() }` in a `!T` function returns the `!T` of `b()` as it is.
	if tc.or_fallback_result_is_returned(or_id, actual, expected) {
		return
	}
	actual_name := if tail.kind == .none_expr {
		'none'
	} else {
		tc.diagnostic_expr_type_name(tail_id, actual)
	}
	expected_name := expected.name()
	source := tc.a.node(source_id)
	if actual is Void && parent_kind == .expr_stmt {
		return
	}
	message := if actual is Void {
		'`or` block must provide a default value of type `${expected_name}`, or return/continue/break or call a @[noreturn] function like panic(err) or exit(1)'
	} else if tail.kind == .none_expr || actual is OptionType || source.kind == .index
		|| parent_kind == .return_stmt {
		'`or` block must provide a value of type `${expected_name}`, not `${actual_name}`'
	} else if parent_kind == .expr_stmt {
		'the default expression type in the `or` block should be `${expected_name}`, instead you gave a value of type `${actual_name}`'
	} else {
		'wrong return type `${actual_name}` in the `or {}` block, expected `${expected_name}`'
	}
	pos := tc.or_fallback_value_pos(tail_id, tail)
	tc.record_error_at(.assignment_mismatch, message, tail_id, pos)
}

// sum_array_variant_accepts_elements reports whether `actual` is an array whose
// elements are variants of the element sum of an array variant of `sum`, as
// `[]u8` for the `[]Any` variant of `json2.Any`. Like V 0.5.2, `json2.Any(bytes)`
// converts each element.
fn (tc &TypeChecker) sum_array_variant_accepts_elements(sum SumType, actual Type) bool {
	clean_actual := unalias_type(actual)
	if clean_actual !is Array {
		return false
	}
	actual_array := clean_actual as Array
	base := tc.sum_base_name(sum.source_type_id())
	for variant_source_id in tc.sum_types.type_ids(base) or { []u32{} } {
		variant := unalias_type(tc.parse_type(tc.concrete_sum_variant_name(sum.source_type_id(),
			variant_source_id)))
		if variant is Array {
			elem := unalias_type(variant.elem_type)
			if elem is SumType && tc.sum_type_contains_variant(elem, actual_array.elem_type) {
				return true
			}
		}
	}
	return false
}

// or_fallback_result_is_returned reports whether the `or {}` block of a returned
// expression ends in a `!T` value of the enclosing `!T` function's payload type.
fn (tc &TypeChecker) or_fallback_result_is_returned(or_id flat.NodeId, actual Type, expected Type) bool {
	if tc.direct_parent_kind(or_id) != .return_stmt {
		return false
	}
	fn_return := unalias_type(tc.fn_context.return_type)
	clean_actual := unalias_type(actual)
	return fn_return is ResultType && clean_actual is ResultType
		&& tc.type_compatible(clean_actual.base_type, expected)
		&& tc.type_compatible(clean_actual.base_type, fn_return.base_type)
}

fn (tc &TypeChecker) or_expr_is_struct_field_value(id flat.NodeId) bool {
	mut child_id := id
	for _ in 0 .. 64 {
		parent_id := tc.direct_parent_id(child_id)
		if !tc.valid_node_id(parent_id) || parent_id == child_id {
			return false
		}
		parent := tc.a.node(parent_id)
		if parent.kind == .field_init {
			return parent.children_count > 0
				&& tc.expr_is_value_tail_of(tc.a.child(parent, 0), id)
		}
		if parent.kind !in [.paren, .expr_stmt, .block, .match_branch, .lock_expr, .if_expr,
			.match_stmt, .comptime_if, .or_expr] {
			return false
		}
		child_id = parent_id
	}
	return false
}

fn (tc &TypeChecker) or_expr_is_branch_tail(id flat.NodeId) bool {
	mut parent_id := tc.direct_parent_id(id)
	if !tc.valid_node_id(parent_id) {
		return false
	}
	if tc.a.node(parent_id).kind == .expr_stmt {
		parent_id = tc.direct_parent_id(parent_id)
	}
	if !tc.valid_node_id(parent_id) || tc.a.node(parent_id).kind !in [.block, .match_branch] {
		return false
	}
	return tc.branch_tail_expr_id(parent_id) == id
}

fn (tc &TypeChecker) empty_nested_or_block_pos(fallback flat.Node) ?token.Pos {
	if fallback.kind != .block {
		return none
	}
	file := tc.a.source_files[fallback.pos.id] or { return none }
	source := tc.source_texts_by_file[file.name] or { return none }
	start := int_max(0, fallback.pos.offset + 1)
	end := int_min(source.len, fallback.pos.end - 1)
	if start >= end {
		return none
	}
	mut nested_start := -1
	mut saw_close := false
	for i in start .. end {
		ch := source[i]
		if ch in [` `, `\t`, `\n`, `\r`] {
			continue
		}
		if nested_start < 0 && ch == `{` {
			nested_start = i
			continue
		}
		if nested_start >= 0 && !saw_close && ch == `}` {
			saw_close = true
			continue
		}
		return none
	}
	if nested_start >= 0 && saw_close {
		return token.new_span(fallback.pos.id, nested_start, nested_start + 1)
	}
	return none
}

fn (tc &TypeChecker) or_fallback_tail_is_shared_decl(fallback_id flat.NodeId, tail_id flat.NodeId) bool {
	if !tc.valid_node_id(fallback_id) || !tc.valid_node_id(tail_id) {
		return false
	}
	tail := tc.a.node(tail_id)
	if tail.kind != .ident || tail.value.len == 0 {
		return false
	}
	fallback := tc.a.node(fallback_id)
	if fallback.kind != .block {
		return false
	}
	for i in 0 .. fallback.children_count {
		stmt := tc.a.child_node(fallback, i)
		if stmt.kind != .decl_assign || !decl_assign_is_shared_marker(stmt.value) {
			continue
		}
		for lhs_id in tc.multi_assign_lhs_ids(*stmt) {
			lhs := tc.a.node(lhs_id)
			if lhs.kind == .ident && lhs.value == tail.value {
				return true
			}
		}
	}
	return false
}

fn (tc &TypeChecker) or_expr_payload_is_shared(source_id flat.NodeId) bool {
	source := tc.a.node(source_id)
	if source.kind != .call {
		return false
	}
	name := tc.resolved_call_name(source_id) or { return false }
	raw_id := trimmed_source_type_id(tc.fn_ret_type_texts.type_id(name) or { return false })
	payload_id := if flat.source_type_shape(raw_id).has(.optional) {
		trimmed_source_type_id(flat.source_type_syntax(raw_id).raw_base())
	} else {
		raw_id
	}
	return flat.source_type_shape(payload_id).has(.shared_type)
}

fn (tc &TypeChecker) or_block_operator_pos(source_id flat.NodeId, fallback_id flat.NodeId) token.Pos {
	source_node := tc.a.node(source_id)
	fallback := tc.a.node(fallback_id)
	file := tc.a.source_files[source_node.pos.id] or { return fallback.pos }
	source := tc.source_texts_by_file[file.name] or { return fallback.pos }
	if source_node.kind == .sql_expr {
		anchor := int_min(int_max(fallback.pos.offset, 0), source.len)
		line_start := if relative := source[..anchor].last_index('\n') {
			relative + 1
		} else {
			0
		}
		line_end := source.index_after('\n', anchor) or { source.len }
		if relative := source[line_start..line_end].index('or {') {
			start := line_start + relative
			return token.new_span(source_node.pos.id, start, start + 4)
		}
	}
	start := int_min(int_max(source_node.pos.end, 0), source.len)
	end := int_min(source.len, int_max(fallback.pos.end, start))
	if start < end {
		if relative := source[start..end].index('or') {
			op_start := start + relative
			if open_relative := source[op_start..end].index('{') {
				mut depth := 0
				for cursor in op_start + open_relative .. end {
					if source[cursor] == `{` {
						depth++
					} else if source[cursor] == `}` {
						depth--
						if depth == 0 {
							return token.new_span(source_node.pos.id, op_start, cursor + 1)
						}
					}
				}
			}
		}
	}
	return fallback.pos
}

fn (tc &TypeChecker) or_fallback_value_pos(id flat.NodeId, node flat.Node) token.Pos {
	if node.kind == .selector {
		return tc.node_value_diagnostic_pos(id)
	}
	if node.kind == .call && node.children_count > 0 {
		callee := tc.a.child_node(&node, 0)
		if callee.kind == .selector {
			name_pos := tc.method_call_name_pos(node, callee)
			return token.new_span(name_pos.id, name_pos.offset, node.pos.end)
		}
	}
	if node.kind == .cast_expr && node.children_count > 0 {
		child := tc.a.child_node(&node, 0)
		file := tc.a.source_files[node.pos.id] or { return node.pos }
		source := tc.source_texts_by_file[file.name] or { return node.pos }
		child_start := int_min(int_max(child.pos.offset, 0), source.len)
		search_start := int_max(0, child_start - node.value_text().len - 2)
		if relative := source[search_start..child_start].last_index('${node.value_text()}(') {
			mut start := search_start + relative
			if node.value_text().starts_with('?') || node.value_text().starts_with('!') {
				start++
			}
			mut end := int_min(source.len, int_max(child.pos.end, child_start))
			for end < source.len && source[end] in [` `, `\t`] {
				end++
			}
			if end < source.len && source[end] == `)` {
				end++
			}
			return token.new_span(node.pos.id, start, end)
		}
	}
	return node.pos
}

fn (tc &TypeChecker) or_expr_payload_type(source_id flat.NodeId) ?Type {
	source := tc.a.node(source_id)
	if source.kind == .prefix && source.op == .arrow && source.children_count > 0 {
		channel_type := unalias_and_unwrap_pointer_type(tc.resolve_type(tc.a.child(source, 0)))
		if channel_type is Channel {
			return *channel_type.elem_type
		}
	}
	if source.kind == .match_stmt && source.children_count > 0 {
		subject_type := unalias_type(tc.resolve_type(tc.a.child(source, 0)))
		if subject_type is OptionType {
			return *subject_type.base_type
		}
		if subject_type is ResultType {
			return *subject_type.base_type
		}
	}
	if source.kind == .prefix && source.op == .amp && source.children_count > 0 {
		index := tc.a.child_node(source, 0)
		if index.kind == .index && index.children_count > 0 {
			base_type := unalias_and_unwrap_pointer_type(tc.resolve_type(tc.a.child(index, 0)))
			if base_type is Map {
				return Type(Pointer{
					base_type: base_type.value_type
				})
			}
		}
	}
	// A map lookup adds its own failure state. For a map whose stored value is
	// already optional, the `or` fallback supplies that stored Option, not its
	// unwrapped payload.
	if source.kind == .index && source.children_count > 0 && source.value != 'range' {
		base_type := unalias_and_unwrap_pointer_type(tc.resolve_type(tc.a.child(source, 0)))
		if base_type is Map {
			parent_id := tc.direct_parent_id(source_id)
			if tc.valid_node_id(parent_id) {
				parent := tc.a.node(parent_id)
				grandparent_id := tc.direct_parent_id(parent_id)
				if parent.kind == .or_expr && tc.valid_node_id(grandparent_id) {
					grandparent := tc.a.node(grandparent_id)
					if grandparent.kind == .prefix && grandparent.op == .amp {
						return Type(Pointer{
							base_type: base_type.value_type
						})
					}
				}
				if parent.kind == .or_expr && base_type.value_type is OptionType
					&& parent.children_count > 1 {
					fallback_id := tc.a.child(parent, 1)
					tail_id := tc.branch_tail_expr_id(fallback_id)
					if tc.valid_node_id(tail_id) && tc.a.node(tail_id).kind != .none_expr {
						return *base_type.value_type.base_type
					}
				}
			}
			return *base_type.value_type
		}
	}
	source_type := unalias_type(tc.resolve_type(source_id))
	if source_type is OptionType {
		return *source_type.base_type
	}
	if source_type is ResultType {
		return *source_type.base_type
	}
	if source.kind == .selector {
		if declared := tc.selector_declared_value_type(*source) {
			clean_declared := unalias_type(declared)
			if clean_declared is OptionType {
				return *clean_declared.base_type
			}
			if clean_declared is ResultType {
				return *clean_declared.base_type
			}
		}
	}
	if source.kind == .prefix && source.op == .amp && source.children_count > 0 {
		index := tc.a.child_node(source, 0)
		if index.kind == .index && index.children_count > 0 {
			base_type := unalias_and_unwrap_pointer_type(tc.resolve_type(tc.a.child(index, 0)))
			if base_type is Map {
				return Type(Pointer{
					base_type: base_type.value_type
				})
			}
		}
	}
	if source.kind == .index && source.children_count > 0 {
		base_type := unalias_and_unwrap_pointer_type(tc.resolve_type(tc.a.child(source, 0)))
		parent_id := tc.direct_parent_id(source_id)
		if base_type is Map && tc.valid_node_id(parent_id) {
			parent := tc.a.node(parent_id)
			mut prefix_id := flat.empty_node
			if parent.kind == .prefix && parent.op == .amp {
				prefix_id = parent_id
			} else if parent.kind == .or_expr {
				or_parent_id := tc.direct_parent_id(parent_id)
				if tc.valid_node_id(or_parent_id) {
					or_parent := tc.a.node(or_parent_id)
					if or_parent.kind == .prefix && or_parent.op == .amp {
						prefix_id = or_parent_id
					}
				}
			}
			if prefix_id != flat.empty_node {
				return Type(Pointer{
					base_type: base_type.value_type
				})
			}
		}
		if source.value == 'range' {
			// A gated range index yields a slice of the container, not an element.
			if base_type is ArrayFixed {
				return Type(Array{
					elem_type: base_type.elem_type
				})
			}
			if base_type is Array || base_type is String {
				return base_type
			}
			return none
		}
		if base_type is Map {
			return *base_type.value_type
		}
		if base_type is Array {
			return *base_type.elem_type
		}
		if base_type is ArrayFixed {
			return *base_type.elem_type
		}
		if base_type is String {
			return builtin_u8_type
		}
	}
	return none
}

fn (tc &TypeChecker) match_trailing_or_value_type(source_id flat.NodeId) ?Type {
	source := tc.a.node(source_id)
	if source.kind != .match_stmt || source.children_count == 0 {
		return none
	}
	subject_type := unalias_type(tc.resolve_type(tc.a.child(source, 0)))
	if subject_type !is OptionType && subject_type !is ResultType {
		return none
	}
	return tc.match_expr_tail_type(source_id)
}

fn (tc &TypeChecker) direct_parent_kind(id flat.NodeId) flat.NodeKind {
	parent_id := tc.direct_parent_id(id)
	if tc.valid_node_id(parent_id) {
		return tc.a.node(parent_id).kind
	}
	return .empty
}

// direct_parent_id is the node that lists `id` among its children (see
// flat.FlatAst.parents).
@[inline]
fn (tc &TypeChecker) direct_parent_id(id flat.NodeId) flat.NodeId {
	return tc.a.parent(id)
}

// parsed_parent_id is the parent of a node of the checked tree (see
// parsed_parents), as it was when the tree was checked.
@[direct_array_access; inline]
fn (tc &TypeChecker) parsed_parent_id(id flat.NodeId) flat.NodeId {
	if int(id) < 0 || int(id) >= tc.parsed_parents.len {
		return flat.empty_node
	}
	return tc.parsed_parents[int(id)]
}

fn (tc &TypeChecker) enclosing_infix_type_for_or_expr(id flat.NodeId) ?Type {
	parent_id := tc.direct_parent_id(id)
	if tc.valid_node_id(parent_id) && tc.a.node(parent_id).kind == .infix {
		return tc.resolve_type(parent_id)
	}
	return none
}

fn (tc &TypeChecker) or_expr_source_can_fail(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .match_stmt && node.children_count > 0 {
		return tc.or_expr_source_can_fail(tc.a.child(node, 0))
	}
	if node.kind in [.paren, .expr_stmt, .or_expr] && node.children_count > 0 {
		return tc.or_expr_source_can_fail(tc.a.child(node, 0))
	}
	if node.kind == .prefix && node.op == .amp && node.children_count > 0 {
		return tc.or_expr_source_can_fail(tc.a.child(node, 0))
	}
	if node.kind == .or_expr && node.value in ['!', '?'] && node.children_count > 0 {
		return tc.or_expr_source_can_fail(tc.a.child(node, 0))
	}
	// `none` can adopt an optional context, but it is a value, not an
	// expression whose evaluation can fail.
	if node.kind == .none_expr {
		return false
	}
	if node.kind == .ident {
		if declared := tc.cur_scope.lookup_id(node.name_id()) {
			if type_is_option_or_result(declared) && tc.smartcast_type(id) == none {
				return true
			}
		}
	}
	if node.kind == .selector {
		if declared := tc.selector_declared_value_type(*node) {
			if type_is_option_or_result(declared) {
				return true
			}
		}
	}
	if node.kind == .infix {
		for i in 0 .. node.children_count {
			if tc.or_expr_source_can_fail(tc.a.child(node, i)) {
				return true
			}
		}
	}
	if node.kind == .index && node.children_count > 0 {
		if node.op == .gated_index {
			return true
		}
		index_type := tc.resolve_type(id)
		if type_is_option_or_result(index_type)
			|| flat.source_type_shape(index_type.source_type_id()).has(.optional) {
			return true
		}
		base_type := unalias_and_unwrap_pointer_type(tc.resolve_type(tc.a.child(node, 0)))
		return base_type is Map || base_type is Array || base_type is ArrayFixed
			|| base_type is String
	}
	if node.kind == .prefix && node.op == .arrow && node.children_count > 0 {
		source_type := unalias_and_unwrap_pointer_type(tc.resolve_type(tc.a.child(node, 0)))
		return source_type is Channel
	}
	if node.kind == .prefix && node.op == .amp && node.children_count > 0 {
		index := tc.a.child_node(node, 0)
		if index.kind == .index && index.children_count > 0 {
			base_type := unalias_and_unwrap_pointer_type(tc.resolve_type(tc.a.child(index, 0)))
			return base_type is Map
		}
	}
	typ := tc.resolve_type(id)
	if type_is_option_or_result(typ) {
		return true
	}
	// Thread payloads are retained in the synthetic `thread T` handle name.
	// When T is optional/result, indexing the joined array can still carry that
	// wrapper spelling even if its semantic type has not been reconstructed yet.
	return flat.source_type_shape(typ.source_type_id()).has(.optional)
}

fn type_is_option_or_result(typ Type) bool {
	clean := unalias_type(typ)
	return clean is OptionType || clean is ResultType
}

fn (mut tc TypeChecker) check_sql_expr(id flat.NodeId, node flat.Node) {
	if flat.source_type_shape(node.typ).has(.result_type) && !tc.sql_expr_has_error_handler(id) {
		message := if tc.sql_expr_is_in_defer(id) {
			'ORM returns a result, so it should have an `or {}` block at the end'
		} else {
			'ORM returns a result, so it should have either an `or {}` block, or `!` at the end'
		}
		tc.record_error(.assignment_mismatch, message, id)
	}
	if node.children_count > 0 {
		db_id := tc.a.child(&node, 0)
		tc.check_node(db_id)
		db_type := unalias_type(unwrap_pointer(tc.resolve_type(db_id)))
		if db_type is OptionType {
			tc.record_error_at(.call_arg_mismatch, 'expected `${db_type.base_type.name()}`, not `?${db_type.base_type.name()}`', db_id, tc.a.node(db_id).pos)
		} else if db_type is ResultType {
			tc.record_error_at(.call_arg_mismatch, 'expected `${db_type.base_type.name()}`, not `!${db_type.base_type.name()}`', db_id, tc.a.node(db_id).pos)
		} else {
			db_name_id := db_type.source_type_id()
			if db_name_id != 0 && db_type !is Unknown
				&& !tc.named_type_implements_interface(db_name_id, checker_source_orm_connection) {
				db_name := flat.source_type_name(db_name_id)
				for method in tc.interface_abstract_method_names(checker_source_orm_connection) {
					tc.record_error_at(.call_arg_mismatch, "`${db_name}` doesn't implement method `${method}` of interface `orm.Connection`", db_id, tc.a.node(db_id).pos)
				}
			}
		}
	}
	tokens := node.value.split(' ')
	tc.check_sql_orm_constraints(id, node, tokens)
	if tokens.len > 0 && tokens[0] == 'dynamic'
		&& tc.check_dynamic_sql_query_data_fields(id, tokens) {
		return
	}
	tc.check_sql_anonymous_struct_fields(tokens)
	tc.check_sql_like_operands(id, node, tokens)
	for i in 0 .. tokens.len {
		op := tokens[i]
		if op !in ['==', '!=', '<', '>', '<=', '>='] || i + 1 >= tokens.len {
			continue
		}
		rhs := tokens[i + 1]
		if rhs == 'none' {
			tc.record_warning_at(.condition_mismatch, 'comparison with none probably isn\'t intended; use "is none" and "!is none" to select by NULL', id, tc.sql_expr_text_pos(node, ' ${op} ', 1, op.len))
			continue
		}
		if rhs_type := tc.cur_scope.lookup_id(flat.source_type_id(rhs)) {
			if unalias_type(rhs_type) is OptionType {
				tc.record_warning_at(.condition_mismatch, 'comparison with Option value probably isn\'t intended; use "is none" and "!is none" to select by NULL', id, tc.sql_expr_text_pos(node, ' ${op} ', 1, op.len))
			}
		}
	}
	for i := 0; i + 3 < tokens.len; i++ {
		if tokens[i + 1] != '.' || tokens[i + 3] !in ['==', '!=', '<', '>', '<=', '>='] {
			continue
		}
		base_name := tokens[i]
		field_name := tokens[i + 2]
		base_type := tc.cur_scope.lookup_id(flat.source_type_id(base_name)) or { continue }
		field_type := tc.sql_struct_field_type(base_type, field_name) or { continue }
		clean_field := unalias_type(field_type)
		if clean_field is OptionType {
			tc.record_error_at(.assignment_mismatch, '`?${clean_field.base_type.name()}` cannot be used as `${clean_field.base_type.name()}`, unwrap the option first', id, tc.sql_expr_text_pos(node, '${base_name}.${field_name}', base_name.len + 1, field_name.len))
		}
	}
}

fn (tc &TypeChecker) sql_expr_has_error_handler(id flat.NodeId) bool {
	mut child_id := id
	mut parent_id := tc.direct_parent_id(id)
	for tc.valid_node_id(parent_id) {
		parent := tc.a.node(parent_id)
		if parent.kind == .or_expr && parent.children_count > 0
			&& tc.a.child(parent, 0) == child_id {
			return true
		}
		if parent.kind !in [.paren, .expr_stmt] || parent.children_count == 0
			|| tc.a.child(parent, 0) != child_id {
			return false
		}
		child_id = parent_id
		parent_id = tc.direct_parent_id(parent_id)
	}
	return false
}

fn (tc &TypeChecker) sql_expr_is_in_defer(id flat.NodeId) bool {
	mut parent_id := tc.direct_parent_id(id)
	for tc.valid_node_id(parent_id) {
		parent := tc.a.node(parent_id)
		if parent.kind == .defer_stmt {
			return true
		}
		if parent.kind == .fn_decl || parent.kind == .fn_literal {
			return false
		}
		parent_id = tc.direct_parent_id(parent_id)
	}
	return false
}

fn (mut tc TypeChecker) check_sql_orm_constraints(id flat.NodeId, node flat.Node, tokens []string) {
	tc.check_sql_alias_method_privacy(id, node, tokens)
	tc.check_sql_aggregate_constraints(id, node, tokens)
	tc.check_sql_bulk_pointer_arrays(id, node, tokens)
	tc.check_sql_statement_constraints(id, node, tokens)
	for table_name in sql_orm_table_names(tokens) {
		tc.check_sql_orm_table_kind(id, node, table_name)
		tc.check_sql_orm_struct_constraints(id, table_name)
	}
	for i := 0; i + 2 < tokens.len; i++ {
		if tokens[i] != 'select' || tokens[i + 1] != 'from' {
			continue
		}
		table_name, _ := sql_checker_table_type_token_from(tokens, i + 2) or { continue }
		decl := tc.source_struct_decl_for_name(flat.source_type_id(table_name)) or { continue }
		mut field_count := 0
		for j in 0 .. decl.children_count {
			if tc.a.child_node(&decl, j).kind == .field_decl {
				field_count++
			}
		}
		if field_count == 0 {
			tc.record_error_at(.assignment_mismatch, 'ORM: select: empty fields in `${table_name}`', id, tc.sql_expr_text_pos(node, ' ${table_name}', 1, table_name.len))
		}
	}
}

fn (mut tc TypeChecker) check_sql_alias_method_privacy(id flat.NodeId, node flat.Node, tokens []string) {
	for i := 2; i + 1 < tokens.len; i++ {
		if tokens[i - 1] != '.' || tokens[i + 1] != '(' {
			continue
		}
		if converted := tc.sql_orm_alias_conversion_type(tokens, i) {
			if tc.private_type_declaration(converted.source_type_id()) != none {
				tc.record_sql_error_at(.unknown_type, 'type `${converted.name()}` is private', id,
					tc.sql_expr_text_pos(node, '${tokens[i]}(', 0, tokens[i].len))
			}
			continue
		}
		receiver := tc.sql_orm_call_receiver_type(tokens, i) or { continue }
		method := tc.concrete_method_signature_key(unwrap_all_pointers(receiver).source_type_id(), tokens[i]) or {
			continue
		}
		// A receiver spelling that was never interned names no collected alias.
		receiver_id := flat.source_type_existing_id(method.all_before_last('.')) or { continue }
		if receiver_id !in tc.type_aliases.ids {
			continue
		}
		if tc.private_declaration(method) != none {
			name := '${receiver.name()}.${tokens[i]}'
			tc.record_sql_error_at(.unknown_fn, 'method `${name}` is private', id,
				tc.sql_expr_text_pos(node, '.${tokens[i]}(', 1, tokens[i].len))
			continue
		}
		mutating_receiver := tc.mut_receiver_methods[method]
		end := i - 1
		start := sql_value_receiver_start(tokens, end - 1) or { continue }
		shared_params := tc.fn_shared_params[method] or { []bool{} }
		if shared_params.len > 0 && shared_params[0] {
			if tc.lock_depth > 0 {
				tc.record_sql_error_at(.call_arg_mismatch,
					'method with `shared` receiver cannot be called inside `lock`/`rlock` block',
					id, tc.sql_expr_text_pos(node, '.${tokens[i]}(', 1, tokens[i].len))
			}
			if !tc.sql_orm_receiver_is_shared(tokens, start, end) {
				tc.record_sql_error_at(.call_arg_mismatch,
					'cannot use shared method `${tokens[i]}` as `${tokens[start..end].join('')}` is not a shared var',
					id, tc.sql_expr_text_pos(node, '.${tokens[i]}(', 1, tokens[i].len))
			}
			continue
		}
		if shared_name := tc.sql_orm_shared_receiver_name(tokens, start, end) {
			lock_mode := tc.sql_orm_current_shared_lock_mode(shared_name)
			if (mutating_receiver && lock_mode != `w`) || (!mutating_receiver && lock_mode == 0) {
				message := if !mutating_receiver {
					'`${shared_name}` is `shared` and must be `rlock`ed or `lock`ed to be used as non-mut receiver'
				} else if lock_mode == `r` {
					'${shared_name} has an `rlock` but needs a `lock`'
				} else {
					'${shared_name} is `shared` and must be `lock`ed to be passed as `mut`'
				}
				tc.record_sql_error_at(.call_arg_mismatch, message, id,
					tc.sql_expr_text_pos(node, '.${tokens[i]}(', 1, tokens[i].len))
			}
			continue
		}
		if !mutating_receiver || tc.unsafe_depth > 0
			|| tc.expr_is_inside_unsafe_block(id) {
			continue
		}
		if tc.sql_orm_mut_receiver_is_mutable(tokens, start, end, receiver) {
			continue
		}
		message := if end == start + 1 && sql_like_identifier(tokens[start]) {
			'`${tokens[start]}` is immutable, declare it with `mut` to make it mutable'
		} else {
			'cannot pass expression as `mut`'
		}
		tc.record_sql_error_at(.call_arg_mismatch, message, id,
			tc.sql_expr_text_pos(node, '.${tokens[i]}(', 1, tokens[i].len))
	}
}

fn (tc &TypeChecker) sql_orm_call_receiver_type(tokens []string, name_idx int) ?Type {
	end := name_idx - 1
	start := sql_value_receiver_start(tokens, end - 1) or { return none }
	return tc.sql_orm_receiver_type(tokens, start, end)
}

fn (tc &TypeChecker) sql_orm_receiver_type(tokens []string, start int, end int) ?Type {
	if receiver := tc.sql_orm_value_type(tokens, start, end) {
		return receiver
	}
	// Call-free chains are handled above. For returned receivers, use the first
	// call's declared type and follow its members only up to the selected method.
	for i := start; i + 1 < end; i++ {
		if tokens[i + 1] == '(' && should_check_named_type(tokens[i]) {
			ret_type := tc.sql_orm_source_call_return_type(tokens, i) or { return none }
			return tc.sql_orm_receiver_result_type(tokens[..end], i + 1, ret_type)
		}
	}
	return none
}

// SQL receiver tokens have no expression AST. Follow the supported call/member/index
// chain using the same pointer-storage and binding rules as ordinary mut receivers.
fn (tc &TypeChecker) sql_orm_mut_receiver_is_mutable(tokens []string, start int, end int, typ Type) bool {
	if start >= end {
		return false
	}
	if tokens[start] == '(' {
		close_idx := sql_value_close_idx(tokens, start, '(', ')') or { return false }
		if close_idx == end - 1 {
			return tc.sql_orm_mut_receiver_is_mutable(tokens, start + 1, close_idx, typ)
		}
	}
	if tokens[end - 1] == '}' {
		open_idx := sql_value_open_idx(tokens, end - 1, '{', '}') or { return false }
		if open_idx > start && tokens[open_idx - 1] == 'or' {
			source_type := tc.sql_orm_receiver_type(tokens, start, open_idx - 1) or {
				return false
			}
			return tc.sql_orm_mut_receiver_is_mutable(tokens, start, open_idx - 1,
				source_type)
		}
	}
	if tokens[end - 1] == ')' {
		open_idx := sql_value_open_idx(tokens, end - 1, '(', ')') or { return false }
		if open_idx > start && tc.sql_orm_alias_conversion_type(tokens, open_idx - 1) != none {
			return false
		}
		return tc.type_is_pointer_receiver(typ)
	}
	if tc.type_is_pointer_receiver(typ) {
		return true
	}
	if end == start + 1 && sql_like_identifier(tokens[start]) {
		return tc.ident_is_global_binding(tokens[start])
			|| tc.ident_is_mutable_lvalue(tokens[start])
	}
	base_end := if tokens[end - 1] == ']' {
		sql_value_open_idx(tokens, end - 1, '[', ']') or { return false }
	} else if end >= start + 3 && tokens[end - 2] == '.' {
		end - 2
	} else {
		return false
	}
	base_type := tc.sql_orm_receiver_type(tokens, start, base_end) or { return false }
	return tc.sql_orm_mut_receiver_is_mutable(tokens, start, base_end, base_type)
}

// Shared storage needs its own write-lock check before pointer or module exceptions.
// Calls produce separate storage; grouping and fallbacks retain the original receiver.
fn (tc &TypeChecker) sql_orm_shared_receiver_name(tokens []string, start int, end int) ?string {
	if start >= end {
		return none
	}
	if tokens[start] == '(' {
		close_idx := sql_value_close_idx(tokens, start, '(', ')') or { return none }
		if close_idx == end - 1 {
			return tc.sql_orm_shared_receiver_name(tokens, start + 1, close_idx)
		}
	}
	if tokens[end - 1] == '}' {
		open_idx := sql_value_open_idx(tokens, end - 1, '{', '}') or { return none }
		if open_idx > start && tokens[open_idx - 1] == 'or' {
			return tc.sql_orm_shared_receiver_name(tokens, start, open_idx - 1)
		}
	}
	if end == start + 1 && tc.current_binding_is_shared(tokens[start]) {
		return tokens[start]
	}
	base_end := if tokens[end - 1] == ']' {
		sql_value_open_idx(tokens, end - 1, '[', ']') or { return none }
	} else if end >= start + 3 && tokens[end - 2] == '.' {
		end - 2
	} else {
		return none
	}
	if tokens[end - 1] == ']'
		&& tc.sql_orm_receiver_has_shared_elements(tokens, start, base_end) {
		return sql_orm_receiver_storage_key(tokens, start, end) or {
			tokens[start..end].join('')
		}
	}
	if tokens[end - 2] == '.' {
		base_type := tc.sql_orm_receiver_type(tokens, start, base_end) or { return none }
		clean := unalias_and_unwrap_pointer_type(base_type)
		if clean is Struct && tc.struct_field_is_shared(clean.source_type_id(), tokens[end - 1]) {
			return sql_orm_receiver_storage_key(tokens, start, end) or {
				tokens[start..end].join('')
			}
		}
	}
	return tc.sql_orm_shared_receiver_name(tokens, start, base_end)
}

// Direct shared receivers differ from fields merely contained in a shared root.
fn (tc &TypeChecker) sql_orm_receiver_is_shared(tokens []string, start int, end int) bool {
	if start >= end {
		return false
	}
	if tokens[start] == '(' {
		close_idx := sql_value_close_idx(tokens, start, '(', ')') or { return false }
		if close_idx == end - 1 {
			return tc.sql_orm_receiver_is_shared(tokens, start + 1, close_idx)
		}
	}
	if end == start + 1 {
		return tc.current_binding_is_shared(tokens[start])
	}
	if tokens[end - 1] == ']' {
		open_idx := sql_value_open_idx(tokens, end - 1, '[', ']') or { return false }
		return tc.sql_orm_receiver_has_shared_elements(tokens, start, open_idx)
	}
	if end >= start + 3 && tokens[end - 2] == '.' {
		base_type := tc.sql_orm_receiver_type(tokens, start, end - 2) or { return false }
		clean := unalias_and_unwrap_pointer_type(base_type)
		return clean is Struct && tc.struct_field_is_shared(clean.source_type_id(), tokens[end - 1])
	}
	return false
}

fn (tc &TypeChecker) sql_orm_receiver_has_shared_elements(tokens []string, start int, end int) bool {
	if start >= end {
		return false
	}
	if tokens[start] == '(' {
		close_idx := sql_value_close_idx(tokens, start, '(', ')') or { return false }
		if close_idx == end - 1 {
			return tc.sql_orm_receiver_has_shared_elements(tokens, start + 1, close_idx)
		}
	}
	if end == start + 1 {
		return tc.current_binding_has_shared_elements(tokens[start])
			&& !tc.current_binding_is_shared(tokens[start])
	}
	if end >= start + 3 && tokens[end - 2] == '.' {
		base_type := tc.sql_orm_receiver_type(tokens, start, end - 2) or { return false }
		clean := unalias_and_unwrap_pointer_type(base_type)
		return clean is Struct
			&& tc.struct_field_has_shared_elements(clean.source_type_id(), tokens[end - 1])
	}
	return false
}

fn (tc &TypeChecker) sql_orm_current_shared_lock_mode(name string) u8 {
	mode := tc.current_shared_lock_mode(name)
	if mode != 0 {
		return mode
	}
	// Index lock keys keep source whitespace; SQL values are stored as tokens.
	for lock_name, modes in tc.fn_context.locked_shared_modes {
		if modes.len > 0 && sql_orm_compact_storage_key(lock_name) == name {
			return modes.last()
		}
	}
	return 0
}

fn sql_orm_compact_storage_key(source string) string {
	mut s := scanner.new_scanner(&pref.Preferences{}, .skip_interpolation)
	s.init(unsafe { nil }, source)
	mut parts := []string{}
	for _ in 0 .. 2 * source.len + 2 {
		tok := s.scan()
		if tok == .eof {
			break
		}
		if tok !in [.comment, .semicolon] && s.pos >= 0 && s.offset > s.pos {
			parts << source[s.pos..s.offset]
		}
	}
	return parts.join('')
}

fn sql_orm_receiver_storage_key(tokens []string, start int, end int) ?string {
	if start >= end {
		return none
	}
	if end == start + 1 {
		return tokens[start]
	}
	if tokens[start] == '(' {
		close_idx := sql_value_close_idx(tokens, start, '(', ')') or { return none }
		if close_idx == end - 1 {
			return sql_orm_receiver_storage_key(tokens, start + 1, close_idx)
		}
	}
	if tokens[end - 1] == ']' {
		// shared_lock_key uses source spelling for the entire index subtree.
		return tokens[start..end].join('')
	}
	if end >= start + 3 && tokens[end - 2] == '.' {
		base := sql_orm_receiver_storage_key(tokens, start, end - 2) or { return none }
		return '${base}.${tokens[end - 1]}'
	}
	return none
}

// sql_orm_method_is_private applies ordinary declaration visibility in the SQL source context.
pub fn (tc &TypeChecker) sql_orm_method_is_private(name string, file string, module_name string) bool {
	view := if tc.cur_file == file && tc.cur_module == module_name {
		tc
	} else {
		tc.fork_type_parse_view(file, module_name)
	}
	return view.private_declaration(name) != none
}

fn (mut tc TypeChecker) check_sql_orm_table_kind(id flat.NodeId, node flat.Node, table_name string) {
	table_name_id := flat.source_type_id(table_name)
	if tc.source_struct_decl_for_name(table_name_id) != none {
		return
	}
	table_type := unalias_type(tc.parse_type(table_name_id))
	if table_type is Unknown || table_type is Struct {
		return
	}
	tc.record_sql_error_at(.assignment_mismatch, 'ORM: the table symbol `${table_name}` has to be a struct', id, tc.sql_expr_text_pos(node, ' ${table_name}', 1, table_name.len))
}

fn sql_checker_table_type_token_from(tokens []string, start int) ?(string, int) {
	if start < 0 || start >= tokens.len {
		return none
	}
	mut table_name := tokens[start]
	mut next_idx := start + 1
	if next_idx + 1 < tokens.len && tokens[next_idx] == '.' {
		table_name += '.' + tokens[next_idx + 1]
		next_idx += 2
	}
	if next_idx >= tokens.len || tokens[next_idx] != '[' {
		return table_name, next_idx
	}
	mut depth := 0
	mut suffix := ''
	for i in next_idx .. tokens.len {
		suffix += tokens[i]
		if tokens[i] == '[' {
			depth++
		} else if tokens[i] == ']' {
			depth--
			if depth == 0 {
				return table_name + suffix, i + 1
			}
		}
	}
	return none
}

fn sql_orm_table_names(tokens []string) []string {
	mut names := []string{}
	for i := 0; i + 1 < tokens.len; i++ {
		if tokens[i] !in ['from', 'into', 'update', 'table'] {
			continue
		}
		name, _ := sql_checker_table_type_token_from(tokens, i + 1) or { continue }
		if should_check_named_type(name) && name !in names {
			names << name
		}
	}
	return names
}

fn (mut tc TypeChecker) check_sql_orm_struct_constraints(id flat.NodeId, table_name string) {
	table_name_id := flat.source_type_id(table_name)
	decl_id := tc.source_struct_decl_id_for_name(table_name_id) or { return }
	decl := tc.a.node(decl_id)
	if pos := tc.declaration_attribute_without_value_pos(decl_id, 'table') {
		tc.record_sql_error_at(.assignment_mismatch, 'ORM: table attribute must have an argument', id, pos)
		return
	}
	mut fields := []flat.Node{}
	mut has_primary := false
	for i in 0 .. decl.children_count {
		field := tc.a.child_node(decl, i)
		if field.kind != .field_decl || orm_field_is_skipped(field) {
			continue
		}
		fields << field
		if struct_field_has_attr(field, 'primary') {
			if has_primary {
				tc.record_sql_error_at(.assignment_mismatch, 'ORM: a struct can only have one primary key', id, tc.sql_orm_field_declaration_pos(field))
				return
			}
			has_primary = true
		}
	}
	for field in fields {
		info := sql_orm_field_type_info(field.typ)
		if info.is_multidim {
			tc.record_sql_error_at(.assignment_mismatch, 'ORM: multi-dimension array fields are not supported', id, tc.sql_orm_field_declaration_pos(field))
			return
		}
		if info.base_name != 0 && tc.sql_orm_field_is_sub_struct(info.base_name)
			&& tc.sql_orm_struct_reaches(info.base_name, table_name_id, []u32{}) {
			tc.record_sql_error_at(.assignment_mismatch, 'ORM: invalid recursive struct `${info.base_name_text().all_after_last('.')}`', id, tc.sql_orm_field_declaration_pos(field))
			return
		}
	}
	for field in fields {
		info := sql_orm_field_type_info(field.typ)
		if info.is_array && !struct_field_has_attr(field, 'fkey') {
			tc.record_sql_error_at(.assignment_mismatch, 'ORM: array fields must have an fkey attribute', id, tc.sql_orm_field_declaration_pos(field))
			return
		}
		if info.is_array && !has_primary {
			tc.record_sql_error_at(.assignment_mismatch, 'ORM: a struct that has a field that holds an array must have a primary key', id, tc.sql_orm_field_declaration_pos(field))
			return
		}
		meta := field.generic_params()
		if meta.len > 1 {
			for raw_attr in meta[1..] {
				if raw_attr.trim_space() == 'fkey' {
					tc.record_sql_error_at(.assignment_mismatch, 'ORM: the `fkey` attribute must have an argument', id, tc.sql_orm_field_attribute_pos(field, 'fkey'))
					return
				}
			}
		}
		if !info.is_array && !sql_orm_field_is_embedded(field)
			&& tc.sql_orm_field_is_sub_struct(info.base_name) {
			foreign_decl := tc.source_struct_decl_for_name(info.base_name) or { continue }
			mut foreign_has_primary := false
			for i in 0 .. foreign_decl.children_count {
				foreign_field := tc.a.child_node(&foreign_decl, i)
				if foreign_field.kind == .field_decl
					&& struct_field_has_attr(*foreign_field, 'primary') {
					foreign_has_primary = true
					break
				}
			}
			if !foreign_has_primary {
				tc.record_sql_error_at(.assignment_mismatch, "ORM: struct `${info.base_name_text().all_after_last('.')}` used as ORM sub-struct field `${field.value}` must have a `@[primary]` field, or use `@[sql: '-']` to skip this field", id, tc.sql_orm_field_declaration_pos(field))
				return
			}
		}
	}
}

fn sql_orm_field_is_embedded(field flat.Node) bool {
	info := sql_orm_field_type_info(field.typ)
	syntax := flat.source_type_syntax(info.base_name)
	type_id := if syntax.application_valid() { syntax.application_base() } else { info.base_name }
	return embedded_type_name_matches(field.source_value_id(), type_id)
}

fn sql_orm_field_type_info(raw_type u32) SqlOrmFieldTypeInfo {
	mut clean_id := trimmed_source_type_id(raw_type)
	for flat.source_type_shape(clean_id).has(.optional) || flat.source_type_shape(clean_id).has(.pointer) {
		clean_id = trimmed_source_type_id(flat.source_type_syntax(clean_id).raw_base())
	}
	mut dimensions := 0
	for flat.source_type_shape(clean_id).has(.array_type) {
		dimensions++
		clean_id = trimmed_source_type_id(flat.source_type_syntax(clean_id).raw_base())
	}
	return SqlOrmFieldTypeInfo{
		base_name:   clean_id
		is_array:    dimensions > 0
		is_multidim: dimensions > 1
	}
}

fn sql_orm_type_names_match(a u32, b u32) bool {
	return a == b || flat.source_type_syntax(a).unqualified() == flat.source_type_syntax(b).unqualified()
}

fn (tc &TypeChecker) sql_orm_field_is_sub_struct(name_id u32) bool {
	if name_id == comptime_source_type_time {
		return false
	}
	return unalias_type(tc.parse_type(name_id)) is Struct
		&& tc.source_struct_decl_for_name(name_id) != none
}

fn (tc &TypeChecker) sql_orm_struct_reaches(current_id u32, target_id u32, seen_ids []u32) bool {
	if sql_orm_type_names_match(current_id, target_id) {
		return true
	}
	if current_id in seen_ids {
		return false
	}
	decl := tc.source_struct_decl_for_name(current_id) or { return false }
	mut next_seen := seen_ids.clone()
	next_seen << current_id
	for i in 0 .. decl.children_count {
		field := tc.a.child_node(&decl, i)
		if field.kind != .field_decl || orm_field_is_skipped(field) {
			continue
		}
		info := sql_orm_field_type_info(field.typ)
		if info.base_name == 0 || !tc.sql_orm_field_is_sub_struct(info.base_name) {
			continue
		}
		if tc.sql_orm_struct_reaches(info.base_name, target_id, next_seen) {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) check_sql_statement_constraints(id flat.NodeId, node flat.Node, tokens []string) {
	tc.check_sql_insert_type(id, node, tokens)
	tc.check_sql_update_fields(id, node, tokens)
	tc.check_sql_where_constraints(id, node, tokens)
	tc.check_sql_limit_constraint(id, node, tokens)
	tc.check_sql_order_by_constraint(id, node, tokens)
}

fn (mut tc TypeChecker) check_sql_insert_type(id flat.NodeId, node flat.Node, tokens []string) {
	for i := 0; i + 3 < tokens.len; i++ {
		if tokens[i] != 'insert' {
			continue
		}
		if tokens[i + 2] != 'into' {
			for j := i + 1; j < tokens.len; j++ {
				// A module named `into` is part of a qualified type, not the SQL delimiter.
				if tokens[j] == 'into' && (j == 0 || tokens[j - 1] != '.')
					&& (j + 1 >= tokens.len || tokens[j + 1] != '.') {
					break
				}
				if tokens[j] == '{' {
					tc.record_sql_error_at(.assignment_mismatch, 'ORM insert requires a variable; assign the struct literal to a variable first', id, tc.sql_expr_text_pos(node, 'insert ${tokens[i + 1]}', 'insert '.len, tokens[i + 1].len))
					break
				}
			}
			continue
		}
		value_name := tokens[i + 1]
		table_name, _ := sql_checker_table_type_token_from(tokens, i + 3) or { continue }
		mut actual := tc.smartcasts[value_name] or {
			tc.cur_scope.lookup_id(flat.source_type_id(value_name)) or {
				tc.record_sql_error_at(.unknown_ident, 'undefined ident: `${value_name}`', id, tc.sql_expr_text_pos(node, 'insert ${value_name}', 'insert '.len, value_name.len))
				continue
			}
		}
		clean_actual := unalias_type(actual)
		if clean_actual is Array {
			elem_type := unalias_type(clean_actual.elem_type)
			if elem_type is Pointer {
				continue
			}
			actual = elem_type
		}
		table_name_id := flat.source_type_id(table_name)
		expected := tc.parse_type(table_name_id)
		if tc.type_compatible(actual, expected) && tc.type_compatible(expected, actual) {
			continue
		}
		actual_syntax := flat.source_type_syntax(actual.source_type_id())
		if actual_syntax.application_valid()
			&& sql_orm_type_names_match(actual_syntax.application_base(), table_name_id) {
			continue
		}
		tc.record_sql_error_at(.assignment_mismatch, 'cannot use `${actual.name()}` as `${expected.name()}`', id, tc.sql_expr_text_pos(node, 'insert ${value_name}', 'insert '.len, value_name.len))
	}
}

fn (mut tc TypeChecker) check_sql_update_fields(id flat.NodeId, node flat.Node, tokens []string) {
	for update_idx := 0; update_idx + 3 < tokens.len; update_idx++ {
		if tokens[update_idx] != 'update' {
			continue
		}
		table_name, table_end := sql_checker_table_type_token_from(tokens, update_idx + 1) or {
			continue
		}
		if table_end >= tokens.len || tokens[table_end] != 'set' {
			continue
		}
		mut end := table_end + 1
		mut depth := 0
		for end < tokens.len {
			if depth == 0 && tokens[end] in ['where', ';'] {
				break
			}
			if tokens[end] in ['{', '(', '['] {
				depth++
			} else if tokens[end] in ['}', ')', ']'] {
				depth--
			}
			end++
		}
		mut assignments := tokens[table_end + 1..end]
		mut source_node := node
		if update_idx > 0 && tokens[update_idx - 1] == 'dynamic' && assignments.len == 1 {
			if query_id := tc.dynamic_sql_query_data_node(assignments[0], id) {
				source_node = *tc.a.node(query_id)
				assignments = source_node.value.split(' ')[1..]
			}
		}
		for name in sql_update_assignment_fields(assignments) {
			field := tc.sql_orm_update_source_field(table_name, name) or { continue }
			if struct_field_has_attr(field, 'immutable')
				|| struct_field_has_attr(field, 'sql_insert_only') {
				tc.record_sql_error_at(.assignment_mismatch, 'ORM: cannot update insert-only field `${table_name}.${field.value}` (@[immutable])', id,
					tc.sql_expr_text_pos(source_node, name, 0, name.len))
			} else if struct_field_has_attr(field, 'fkey') {
				tc.record_sql_error_at(.assignment_mismatch, "ORM: `${field.value}` is a foreign column of `${table_name}`, it can't update here", id, tc.sql_expr_text_pos(node, 'update ${table_name}', 'update '.len, table_name.len))
				return
			}
		}
	}
}

// Extract only assignment targets; conditional guards and right-hand sides are reads.
fn sql_update_assignment_fields(tokens []string) []string {
	if tokens.len == 0 {
		return []string{}
	}
	if tokens[0] in ['{', '('] {
		mut depth := 0
		for i, tok in tokens {
			if tok in ['{', '(', '['] {
				depth++
			} else if tok in ['}', ')', ']'] {
				depth--
				if depth == 0 {
					if i == tokens.len - 1 {
						return sql_update_assignment_fields(tokens[1..i])
					}
					break
				}
			}
		}
	}
	mut fields := []string{}
	mut start := 0
	mut depth := 0
	for i, tok in tokens {
		if tok in ['{', '(', '['] {
			depth++
		} else if tok in ['}', ')', ']'] {
			depth--
		} else if depth == 0 && (tok == ',' || (tokens[0] != 'if'
			&& tok in ['&&', '||', 'and', 'or'])) {
			fields << sql_update_assignment_fields(tokens[start..i])
			start = i + 1
		}
	}
	if start > 0 {
		fields << sql_update_assignment_fields(tokens[start..])
		return fields
	}
	if tokens[0] == 'if' {
		open := tokens.index('{')
		if open >= 0 && tokens.last() == '}' {
			return sql_update_assignment_fields(tokens[open + 1..tokens.len - 1])
		}
		return fields
	}
	for i, tok in tokens {
		if tok in ['=', '=='] && i > 0 {
			fields << tokens[..i].join('')
			break
		}
	}
	return fields
}

fn (tc &TypeChecker) sql_orm_update_source_field(table_name string, name string) ?flat.Node {
	decl := tc.source_struct_decl_for_name(flat.source_type_id(table_name)) or { return none }
	for i in 0 .. decl.children_count {
		field := tc.a.child_node(&decl, i)
		if field.kind != .field_decl || orm_field_is_skipped(*field) {
			continue
		}
		if field.value == name {
			return *field
		}
		meta := field.generic_params()
		if meta.len > 1 {
			for attr in meta[1..] {
				if attribute_name_is(attr, 'sql') && attr.contains(':')
					&& attr.all_after(':').trim_space().trim('\'"') == name {
					return *field
				}
			}
		}
		if sql_orm_field_is_embedded(*field) {
			inner_name := if name.starts_with('${field.value}.') {
				name.all_after('.')
			} else {
				name
			}
			if embedded := tc.sql_orm_update_source_field(field.typ_text(), inner_name) {
				return embedded
			}
		}
	}
	return none
}

fn (mut tc TypeChecker) check_sql_where_constraints(id flat.NodeId, node flat.Node, tokens []string) {
	from_idx := tokens.index('from')
	where_idx := tokens.index('where')
	if from_idx < 0 || where_idx < 0 || from_idx + 1 >= tokens.len || where_idx + 1 >= tokens.len {
		return
	}
	table_name, _ := sql_checker_table_type_token_from(tokens, from_idx + 1) or { return }
	table_name_id := flat.source_type_id(table_name)
	mut field_names := []string{}
	if decl := tc.source_struct_decl_for_name(table_name_id) {
		for i in 0 .. decl.children_count {
			field := tc.a.child_node(&decl, i)
			if field.kind == .field_decl && !orm_field_is_skipped(field) {
				field_names << field.value
			}
		}
	}
	field_names.sort()
	mut has_comparison := false
	for i := where_idx + 1; i + 1 < tokens.len; i++ {
		if tokens[i + 1] !in ['==', '!=', '<', '>', '<=', '>=', 'in', '!in', 'is', '!is', 'like',
			'ilike'] {
			continue
		}
		has_comparison = true
		if !sql_like_identifier(tokens[i]) || tokens[i] in field_names
			|| tc.sql_orm_update_source_field(table_name, tokens[i]) != none {
			continue
		}
		if i > where_idx + 1 && tokens[i - 1] !in ['&&', '||', '('] {
			continue
		}
		base := "ORM: left side of the `${tokens[i + 1]}` expression must be one of the `${table_name}`'s fields"
		message := util.new_suggestion(tokens[i], field_names).say(base)
		tc.record_sql_error_at(.unknown_field, message, id, tc.sql_expr_text_pos(node, ' ${tokens[i]} ', 1, tokens[i].len))
		break
	}
	for i := where_idx + 1; i + 2 < tokens.len; i++ {
		op := tokens[i + 1]
		if op !in ['==', '!=', '<', '>', '<=', '>=', 'in', '!in', 'is', '!is'] {
			continue
		}
		rhs := tokens[i + 2]
		if !sql_like_identifier(rhs) {
			continue
		}
		if rhs in ['none', 'nil', 'true', 'false']
			|| (i + 3 < tokens.len && tokens[i + 3] in ['(', '.']) {
			continue
		}
		if _ := tc.cur_scope.lookup_id(flat.source_type_id(rhs)) {
			continue
		}
		if rhs in field_names && rhs != tokens[i] {
			tc.record_sql_error_at(.unknown_field, 'ORM: right side of the `${op}` expression cannot reference another `${table_name}` field; field-to-field comparisons are not supported', id, tc.sql_expr_text_pos(node, ' ${rhs}', 1, rhs.len))
		} else {
			tc.record_sql_error_at(.unknown_ident, 'undefined variable: `${rhs}`', id, tc.sql_expr_text_last_pos(node, rhs, rhs.len))
		}
		break
	}
	if !has_comparison && (tokens.len == 0 || tokens[0] != 'dynamic') {
		value := tokens[where_idx + 1]
		tc.record_sql_error_at(.condition_mismatch, 'ORM: `where` expression must have at least one comparison for filtering rows', id, tc.sql_expr_text_pos(node, 'where ${value}', 'where '.len, value.len))
	}
	for i := where_idx + 1; i + 1 < tokens.len; i++ {
		fn_name := tokens[i]
		if tokens[i + 1] != '(' || !should_check_named_type(fn_name) {
			continue
		}
		// Only the final value is bound, so a call that is merely the receiver of
		// `f(x).method()` / `(f(x))[0]`, or an argument of `g(f(x))`, can return any type.
		if sql_call_is_call_arg(tokens, i + 1, where_idx) {
			continue
		}
		ret_type := tc.sql_orm_source_call_return_type(tokens, i) or { continue }
		if sql_call_result_is_receiver(tokens, i + 1) {
			final_type := tc.sql_orm_receiver_result_type(tokens, i + 1, ret_type) or {
				continue
			}
			if !sql_orm_fn_return_type_is_allowed(final_type) {
				call_length := tc.sql_source_call_length(node, fn_name)
				tc.record_sql_error_at(.assignment_mismatch, 'ORM: value expressions must produce only primitive types and time.Time, but this expression has type `${final_type.name()}`', id, tc.sql_expr_text_pos(node, '${fn_name}(', 0, call_length))
			}
			continue
		}
		if sql_orm_fn_return_type_is_allowed(ret_type) {
			continue
		}
		clean_ret_type := unalias_type(ret_type)
		if sql_call_has_or_fallback(tokens, i + 1) && ((clean_ret_type is OptionType
			&& sql_orm_fn_return_type_is_allowed(clean_ret_type.base_type))
			|| (clean_ret_type is ResultType
				&& sql_orm_fn_return_type_is_allowed(clean_ret_type.base_type))) {
			continue
		}
		call_length := tc.sql_source_call_length(node, fn_name)
		tc.record_sql_error_at(.assignment_mismatch, 'ORM: function calls must return only primitive types and time.Time, but `${fn_name}` returns `${ret_type.name()}`', id, tc.sql_expr_text_pos(node, '${fn_name}(', 0, call_length))
	}
	tc.check_sql_where_value_types(id, node, tokens, where_idx, table_name_id)
}

// check_sql_where_value_types reports call-free values such as `boxes[0].holder` or a
// local struct that a comparison would bind as an ORM primitive. Values containing calls
// are covered by the call checks above; a relation field is compared by its primary key.
fn (mut tc TypeChecker) check_sql_where_value_types(id flat.NodeId, node flat.Node, tokens []string, where_idx int, table_name_id u32) {
	for i := where_idx + 1; i + 2 < tokens.len; i++ {
		op := tokens[i + 1]
		if op !in ['==', '!=', '<', '>', '<=', '>=', 'like', 'ilike']
			|| !sql_like_identifier(tokens[i]) {
			continue
		}
		if field_type := tc.sql_table_field_type(table_name_id, tokens[i]) {
			if sql_orm_value_type_is_aggregate(field_type) {
				continue
			}
		}
		start := i + 2
		end := sql_where_value_end(tokens, start)
		typ := tc.sql_orm_value_type(tokens, start, end) or { continue }
		if !sql_orm_value_type_is_aggregate(typ) {
			continue
		}
		text := tokens[start..end].join('')
		mut pos := tc.sql_expr_text_pos(node, '${op} ${text}', op.len + 1, text.len)
		if pos == node.pos {
			pos = tc.sql_expr_text_pos(node, text, 0, text.len)
		}
		tc.record_sql_error_at(.assignment_mismatch, 'ORM: value expressions must produce only primitive types and time.Time, but this expression has type `${typ.name()}`', id, pos)
	}
}

// sql_where_value_end returns where the comparison value starting at `start` ends.
fn sql_where_value_end(tokens []string, start int) int {
	mut depth := 0
	for j in start .. tokens.len {
		tok := tokens[j]
		if tok in ['(', '[', '{'] {
			depth++
		} else if tok in [')', ']', '}'] {
			if depth == 0 {
				return j
			}
			depth--
		} else if depth == 0 && (tok in ['&&', '||', 'and', 'order', 'limit', 'offset']
			|| (tok == 'or' && (j + 1 >= tokens.len || tokens[j + 1] != '{'))) {
			return j
		}
	}
	return tokens.len
}

// sql_orm_value_type_is_aggregate reports types that can never be bound as an ORM
// primitive: structs other than `time.Time`, collections, sum types and interfaces.
fn sql_orm_value_type_is_aggregate(typ Type) bool {
	mut clean := unalias_type(typ)
	if clean is OptionType {
		clean = unalias_type(clean.base_type)
	}
	if clean is Struct {
		return clean.source_type_id() != comptime_source_type_time
	}
	return clean is Array || clean is ArrayFixed || clean is Map || clean is SumType
		|| clean is Interface
}

// sql_call_has_or_fallback reports whether the call whose `(` is at `open_idx` has an
// `or` fallback, also through grouping parentheses: `f() or { x }`, `(f()) or { x }`.
fn sql_call_has_or_fallback(tokens []string, open_idx int) bool {
	mut i := (sql_call_close_idx(tokens, open_idx) or { return false }) + 1
	for i < tokens.len && tokens[i] == ')' {
		i++
	}
	return i < tokens.len && tokens[i] == 'or'
}

// sql_call_is_call_arg reports whether the call whose `(` is at `open_idx` is nested in
// the arguments of another call, e.g. `make_holder('x')` in `holder_name(make_holder('x'))`.
// Grouping parentheses such as `where (a == f(x))` are skipped over.
fn sql_call_is_call_arg(tokens []string, open_idx int, start int) bool {
	mut depth := 0
	for j := open_idx - 2; j > start; j-- {
		if tokens[j] == ')' {
			depth++
		} else if tokens[j] == '(' {
			if depth > 0 {
				depth--
			} else if sql_token_is_call_name(tokens[j - 1]) {
				return true
			}
		}
	}
	return false
}

// sql_token_is_call_name reports whether a `(` after `tok` starts a call, not a group.
fn sql_token_is_call_name(tok string) bool {
	return should_check_named_type(tok)
		&& tok !in ['where', 'and', 'or', 'in', 'is', 'like', 'ilike', 'not']
}

// sql_call_result_is_receiver reports whether the result of the call whose `(` is at
// `open_idx` is used by a member or index access, also through grouping parentheses and
// `or` fallbacks: `f(x).m()`, `f(x)[0]`, `(f(x)).m()`, `(opt() or { f(x) }).m()`.
// A `)` after the call closes either such a group or an enclosing call (whose arguments
// are skipped anyway), and a `}` closes the fallback block that the call is the value of.
fn sql_call_result_is_receiver(tokens []string, open_idx int) bool {
	close_idx := sql_call_close_idx(tokens, open_idx) or { return false }
	mut i := close_idx + 1
	for i < tokens.len {
		if tokens[i] in [')', '}'] {
			i++
		} else if tokens[i] == 'or' && i + 1 < tokens.len && tokens[i + 1] == '{' {
			i = (sql_value_close_idx(tokens, i + 1, '{', '}') or { return false }) + 1
		} else {
			break
		}
	}
	return i < tokens.len && tokens[i] in ['.', '[']
}

fn sql_call_close_idx(tokens []string, open_idx int) ?int {
	return sql_value_close_idx(tokens, open_idx, '(', ')')
}

fn sql_value_close_idx(tokens []string, open_idx int, open string, close string) ?int {
	if open_idx < 0 || open_idx >= tokens.len || tokens[open_idx] != open {
		return none
	}
	mut depth := 0
	for i in open_idx .. tokens.len {
		if tokens[i] == open {
			depth++
		} else if tokens[i] == close {
			depth--
			if depth == 0 {
				return i
			}
		}
	}
	return none
}

// sql_value_open_idx returns the index of the `open` token matching the `close` at `close_idx`.
fn sql_value_open_idx(tokens []string, close_idx int, open string, close string) ?int {
	if close_idx < 0 || close_idx >= tokens.len || tokens[close_idx] != close {
		return none
	}
	mut depth := 0
	for i := close_idx; i >= 0; i-- {
		if tokens[i] == close {
			depth++
		} else if tokens[i] == open {
			depth--
			if depth == 0 {
				return i
			}
		}
	}
	return none
}

// sql_orm_receiver_result_type follows the value bound to SQL, rather than rejecting
// nonprimitive intermediate receivers in `make_holders()[0].name` or `f().method()`.
fn (tc &TypeChecker) sql_orm_receiver_result_type(tokens []string, open_idx int, ret_type Type) ?Type {
	mut typ := ret_type
	mut i := (sql_call_close_idx(tokens, open_idx) or { return none }) + 1
	for i < tokens.len {
		if tokens[i] in [')', '}'] {
			i++
		} else if tokens[i] == 'or' && i + 1 < tokens.len && tokens[i + 1] == '{' {
			i = (sql_value_close_idx(tokens, i + 1, '{', '}') or { return none }) + 1
			clean := unalias_type(typ)
			if clean is OptionType {
				typ = clean.base_type
			} else if clean is ResultType {
				typ = clean.base_type
			}
		} else if tokens[i] == '[' {
			close_idx := sql_value_close_idx(tokens, i, '[', ']') or { return none }
			typ = tc.sql_orm_index_value_type(typ) or { return none }
			i = close_idx + 1
		} else if tokens[i] == '.' && i + 1 < tokens.len {
			member := tokens[i + 1]
			if i + 2 < tokens.len && tokens[i + 2] == '(' {
				typ = tc.sql_orm_method_call_type(typ, member) or { return none }
				i = (sql_call_close_idx(tokens, i + 2) or { return none }) + 1
			} else {
				typ = tc.sql_orm_member_value_type(typ, member) or { return none }
				i += 2
			}
		} else {
			break
		}
	}
	return typ
}

fn (tc &TypeChecker) sql_orm_index_value_type(typ Type) ?Type {
	clean := unalias_and_unwrap_pointer_type(typ)
	return match clean {
		Array { *clean.elem_type }
		ArrayFixed { *clean.elem_type }
		Map { *clean.value_type }
		String { builtin_u8_type }
		else { (tc.index_overload_call_info(typ, false) or { return none }).return_type }
	}
}

fn (tc &TypeChecker) sql_orm_member_value_type(typ Type, member string) ?Type {
	clean := unalias_and_unwrap_pointer_type(typ)
	if member in ['len', 'cap'] && (clean is Array || clean is ArrayFixed || clean is Map
		|| clean is String) {
		return builtin_int_type
	}
	return tc.struct_field_type(clean.source_type_id(), member)
}

// sql_orm_method_call_type returns the result type of calling `member` on `receiver`.
// The builtin array element accessors are declared with `voidptr` results; their value
// is the receiver's element (`make_holders().last()` is `Holder`). Other `voidptr`/generic
// results stay as they are: rejected as the final value, unresolvable as a receiver.
fn (tc &TypeChecker) sql_orm_method_call_type(receiver Type, member string) ?Type {
	// Alias methods, including methods inherited through another alias, win over
	// builtin collection methods with the same name.
	mut alias_receiver := unwrap_all_pointers(receiver)
	for alias_receiver is Alias {
		if method := tc.method_value_type(alias_receiver.source_type_id(), member) {
			if method is FnType {
				return *method.return_type
			}
		}
		alias_receiver = unwrap_all_pointers(alias_receiver.base_type)
	}
	// Builtin collection methods are declared on the raw `array`/`map`; like the ordinary
	// call checker, specialize their results for the concrete receiver.
	clean := unalias_and_unwrap_pointer_type(receiver)
	if clean is Array {
		match member {
			'first', 'last', 'pop', 'pop_left' { return *clean.elem_type }
			'clone', 'reverse', 'sorted', 'filter' { return Type(clean) }
			else {}
		}
	} else if clean is ArrayFixed {
		if member in ['first', 'last'] {
			return *clean.elem_type
		}
	} else if clean is Map {
		match member {
			'clone' {
				return Type(clean)
			}
			'keys' {
				return Type(Array{
					elem_type: clean.key_type
				})
			}
			'values' {
				return Type(Array{
					elem_type: clean.value_type
				})
			}
			else {}
		}
	}
	return tc.sql_orm_method_return_type(receiver, member)
}

fn (tc &TypeChecker) sql_orm_method_return_type(receiver Type, member string) ?Type {
	receiver_name_id := unwrap_all_pointers(receiver).source_type_id()
	if method := tc.method_value_type(receiver_name_id, member) {
		if method is FnType {
			return *method.return_type
		}
	}
	if method := tc.builtin_method_value_type(receiver, member) {
		if method is FnType {
			return *method.return_type
		}
	}
	clean := unalias_and_unwrap_pointer_type(receiver)
	if key := tc.concrete_method_signature_key(receiver_name_id, member) {
		if method := tc.method_value_type(flat.source_type_id(key.all_before_last('.')), member) {
			if method is FnType {
				return *method.return_type
			}
		}
	}
	if field := tc.struct_field_type(clean.source_type_id(), member) {
		if field is FnType {
			return *field.return_type
		}
	}
	return none
}

// sql_orm_source_call_return_type returns the result type of the call named at `name_idx`:
// a function (`f(`, `time.now(`), an alias conversion, or a method on a receiver at a local
// variable, string literal or parenthesised value (`h.get(`, `boxes[0].get(`, `(h).get(`).
// A receiver containing another call returns none; that call's own receiver chain check
// already covers the final value.
fn (tc &TypeChecker) sql_orm_source_call_return_type(tokens []string, name_idx int) ?Type {
	mut start := name_idx
	for start >= 2 && tokens[start - 1] == '.' && sql_like_identifier(tokens[start - 2]) {
		start -= 2
	}
	if start == 0 || tokens[start - 1] != '.' {
		callee := tokens[start..name_idx + 1].join('')
		if typ := tc.sql_orm_fn_return_type(callee) {
			return typ
		}
		if converted := tc.sql_orm_alias_conversion_type(tokens, name_idx) {
			return converted
		}
	}
	if name_idx < 2 || tokens[name_idx - 1] != '.' {
		return none
	}
	receiver_start := sql_value_receiver_start(tokens, name_idx - 2) or { return none }
	receiver := tc.sql_orm_value_type(tokens, receiver_start, name_idx - 1) or { return none }
	return tc.sql_orm_method_call_type(receiver, tokens[name_idx])
}

// Alias conversions have no function declaration, but their named result can
// still be the receiver of a declared or inherited alias method.
fn (tc &TypeChecker) sql_orm_alias_conversion_type(tokens []string, name_idx int) ?Type {
	mut start := name_idx
	for start >= 2 && tokens[start - 1] == '.' && sql_like_identifier(tokens[start - 2]) {
		start -= 2
	}
	if start > 0 && tokens[start - 1] == '.' {
		return none
	}
	callee := tokens[start..name_idx + 1].join('')
	converted := tc.parse_type(flat.source_type_id(callee))
	if converted is Alias {
		return converted
	}
	return none
}

// sql_value_receiver_start returns where the member/index/call chain that ends at `end_idx`
// begins, e.g. the `boxes` of `boxes[0].inner` or the `(` of `(h)`.
fn sql_value_receiver_start(tokens []string, end_idx int) ?int {
	mut j := end_idx
	for j >= 0 {
		tok := tokens[j]
		if tok == ']' {
			j = (sql_value_open_idx(tokens, j, '[', ']') or { return none }) - 1
			continue
		}
		if tok == ')' {
			open_idx := sql_value_open_idx(tokens, j, '(', ')') or { return none }
			if open_idx == 0 || !sql_token_is_call_name(tokens[open_idx - 1]) {
				return open_idx
			}
			j = open_idx - 1
		} else if !sql_like_identifier(tok) && !(tok.len >= 2 && tok[0] in [`'`, `"`]) {
			return none
		}
		if j >= 2 && tokens[j - 1] == '.' {
			j -= 2
			continue
		}
		return j
	}
	return none
}

// sql_orm_value_type types a call-free value chain in `tokens[start..end]` that starts at a
// local variable, string literal or parenthesised value, followed by fallback, field and index steps.
fn (tc &TypeChecker) sql_orm_value_type(tokens []string, start int, end int) ?Type {
	if start >= end {
		return none
	}
	first := tokens[start]
	mut i := start + 1
	mut typ := builtin_void_type
	if first == '(' {
		close_idx := sql_value_close_idx(tokens, start, '(', ')') or { return none }
		if close_idx >= end {
			return none
		}
		typ = tc.sql_orm_value_type(tokens, start + 1, close_idx) or { return none }
		i = close_idx + 1
	} else if first.len >= 2 && first[0] in [`'`, `"`] {
		typ = builtin_string_type
	} else if sql_like_identifier(first) && (i >= end || tokens[i] != '(') {
		typ = tc.cur_scope.lookup_id(flat.source_type_id(first)) or { return none }
	} else {
		return none
	}
	for i < end {
		if tokens[i] == 'or' && i + 1 < end && tokens[i + 1] == '{' {
			close_idx := sql_value_close_idx(tokens, i + 1, '{', '}') or { return none }
			if close_idx >= end {
				return none
			}
			clean := unalias_type(typ)
			if clean is OptionType {
				typ = clean.base_type
			} else if clean is ResultType {
				typ = clean.base_type
			} else {
				return none
			}
			i = close_idx + 1
		} else if tokens[i] == '[' {
			close_idx := sql_value_close_idx(tokens, i, '[', ']') or { return none }
			if close_idx >= end {
				return none
			}
			typ = tc.sql_orm_index_value_type(typ) or { return none }
			i = close_idx + 1
		} else if tokens[i] == '.' && i + 1 < end && (i + 2 >= end || tokens[i + 2] != '(') {
			typ = tc.sql_orm_member_value_type(typ, tokens[i + 1]) or { return none }
			i += 2
		} else {
			return none
		}
	}
	return typ
}

fn (mut tc TypeChecker) check_sql_order_by_constraint(id flat.NodeId, node flat.Node, tokens []string) {
	from_idx := tokens.index('from')
	if from_idx < 0 || from_idx + 1 >= tokens.len {
		return
	}
	table_name, table_end := sql_checker_table_type_token_from(tokens, from_idx + 1) or { return }
	mut field_names := []string{}
	if decl := tc.source_struct_decl_for_name(flat.source_type_id(table_name)) {
		for i in 0 .. decl.children_count {
			field := tc.a.child_node(&decl, i)
			if field.kind == .field_decl && !orm_field_is_skipped(field) {
				field_names << field.value
			}
		}
	}
	field_names.sort()
	for i := table_end; i + 2 < tokens.len; i++ {
		if tokens[i] != 'order' || tokens[i + 1] != 'by' {
			continue
		}
		field_name := tokens[i + 2]
		if i + 4 < tokens.len && tokens[i + 3] == '.' {
			qualified_field := tokens[i + 4]
			mut qualifier_is_query_table := false
			for j := 0; j + 1 < tokens.len; j++ {
				if tokens[j] in ['from', 'join'] && tokens[j + 1] == field_name {
					qualifier_is_query_table = true
					break
				}
			}
			if qualifier_is_query_table
				&& tc.sql_orm_source_field(field_name, qualified_field) != none {
				continue
			}
		}
		if field_name in field_names {
			continue
		}
		message :=
			util.new_suggestion(field_name, field_names).say('ORM: `${table_name}` structure has no field with name `${field_name}`')
		tc.record_sql_error_at(.unknown_field, message, id, tc.sql_expr_text_pos(node, 'by ${field_name}', 'by '.len, field_name.len))
		tc.mark_invalid_sql_result_void(id)
		return
	}
}

fn (mut tc TypeChecker) mark_invalid_sql_result_void(id flat.NodeId) {
	tc.register_synth_type(id, builtin_void_type)
	mut result_id := id
	parent_id := tc.direct_parent_id(result_id)
	if tc.valid_node_id(parent_id) && tc.a.node(parent_id).kind == .or_expr {
		tc.register_synth_type(parent_id, builtin_void_type)
		result_id = parent_id
	}
	assign_id := tc.direct_parent_id(result_id)
	if !tc.valid_node_id(assign_id) {
		return
	}
	assign := tc.a.node(assign_id)
	if assign.kind != .decl_assign {
		return
	}
	for i := 0; i + 1 < assign.children_count; i += 2 {
		lhs := tc.a.child_node(assign, i)
		if tc.a.child(assign, i + 1) == result_id && lhs.kind == .ident && lhs.value != '_' {
			tc.cur_scope.insert_id(lhs.name_id(), lhs.value, builtin_void_type)
			return
		}
	}
}

fn (tc &TypeChecker) sql_orm_fn_return_type(name string) ?Type {
	for candidate in [name, tc.qualify_name(name)] {
		if typ := tc.fn_ret_types[candidate] {
			return typ
		}
	}
	return none
}

fn sql_orm_fn_return_type_is_allowed(typ Type) bool {
	clean := unalias_type(typ)
	if clean is OptionType || clean is ResultType || clean is Pointer {
		return false
	}
	return clean is Primitive || clean is String || clean is Char || clean is Rune || clean is ISize
		|| clean is USize || clean is Enum || clean.source_type_id() == comptime_source_type_time
}

fn (mut tc TypeChecker) check_sql_limit_constraint(id flat.NodeId, node flat.Node, tokens []string) {
	for i := 0; i + 1 < tokens.len; i++ {
		if tokens[i] != 'limit' {
			continue
		}
		value := tokens[i + 1]
		limit := tc.const_int_value(value, []string{}) or { continue }
		if limit < 0 {
			tc.record_sql_error_at(.assignment_mismatch, 'ORM: `limit` must be greater than or equal to zero', id, tc.sql_expr_text_pos(node, 'limit ${value}', 'limit '.len, value.len))
		}
	}
}

fn (tc &TypeChecker) sql_orm_source_field(table_name string, field_name string) ?flat.Node {
	decl := tc.source_struct_decl_for_name(flat.source_type_id(table_name)) or { return none }
	for i in 0 .. decl.children_count {
		field := tc.a.child_node(&decl, i)
		if field.kind == .field_decl && field.value == field_name {
			return *field
		}
	}
	return none
}

fn (mut tc TypeChecker) record_sql_error_at(kind TypeErrorKind, msg string, node flat.NodeId, pos token.Pos) {
	if tc.errors.any(it.msg == msg && it.pos == pos) {
		return
	}
	tc.record_error_at(kind, msg, node, pos)
}

fn (mut tc TypeChecker) check_sql_aggregate_constraints(id flat.NodeId, node flat.Node, tokens []string) {
	for select_idx, token in tokens {
		if token != 'select' {
			continue
		}
		mut aggregate_idx := select_idx + 1
		if aggregate_idx < tokens.len && tokens[aggregate_idx] == 'distinct' {
			aggregate_idx++
		}
		if aggregate_idx >= tokens.len || tokens[aggregate_idx] !in ['sum', 'avg'] {
			continue
		}
		aggregate := tokens[aggregate_idx]
		if aggregate_idx + 1 >= tokens.len || tokens[aggregate_idx + 1] != '(' {
			continue
		}
		mut close_idx := -1
		mut depth := 0
		for i in aggregate_idx + 1 .. tokens.len {
			if tokens[i] == '(' {
				depth++
			} else if tokens[i] == ')' {
				depth--
				if depth == 0 {
					close_idx = i
					break
				}
			}
		}
		if close_idx < 0 {
			continue
		}
		if close_idx != aggregate_idx + 3 || !should_check_named_type(tokens[aggregate_idx + 2]) {
			mut operator := '+'
			for i in aggregate_idx + 2 .. close_idx {
				if tokens[i] in ['+', '-', '*', '/', '%'] {
					operator = tokens[i]
					break
				}
			}
			tc.record_error_at(.assignment_mismatch, 'ORM aggregate functions only support a single field name argument', id, tc.sql_expr_text_pos(node, ' ${operator} ', 1, operator.len))
			continue
		}
		field_name := tokens[aggregate_idx + 2]
		mut table_name := ''
		for i in close_idx + 1 .. tokens.len - 1 {
			if tokens[i] == 'from' {
				table_name, _ = sql_checker_table_type_token_from(tokens, i + 1) or { continue }
				break
			}
		}
		if table_name.len == 0 {
			continue
		}
		field_type := tc.sql_aggregate_field_type(table_name, field_name) or { continue }
		clean_field := sql_aggregate_base_type(field_type)
		if !clean_field.is_integer() && !clean_field.is_float() {
			tc.record_error_at(.assignment_mismatch, 'ORM: `${aggregate}` aggregate requires a numeric field', id, tc.sql_expr_head_pos(node))
		}
	}
}

fn sql_aggregate_base_type(typ Type) Type {
	if typ is Alias {
		return sql_aggregate_base_type(typ.base_type)
	}
	if typ is OptionType {
		return sql_aggregate_base_type(typ.base_type)
	}
	return typ
}

fn (mut tc TypeChecker) check_sql_bulk_pointer_arrays(id flat.NodeId, node flat.Node, tokens []string) {
	for i := 0; i + 3 < tokens.len; i++ {
		if tokens[i] == 'insert' {
			value_name := tokens[i + 1]
			if tokens[i + 2] != 'into' || !tc.sql_ident_is_pointer_array(value_name) {
				continue
			}
			table_name, _ := sql_checker_table_type_token_from(tokens, i + 3) or { continue }
			tc.record_error_at(.assignment_mismatch, 'ORM: bulk insert currently supports only arrays of `${table_name}` values', id, tc.sql_expr_text_pos(node, ' ${value_name} ', 1, value_name.len))
		}
		if tokens[i] == 'update' {
			table_name, table_end := sql_checker_table_type_token_from(tokens, i + 1) or {
				continue
			}
			mut value_name := ''
			for j in table_end .. tokens.len - 1 {
				if tokens[j + 1] == '.' && tc.sql_ident_is_pointer_array(tokens[j]) {
					value_name = tokens[j]
				}
			}
			if value_name.len > 0 {
				tc.record_error_at(.assignment_mismatch, 'ORM: bulk update currently supports only arrays of `${table_name}` values', id, tc.sql_expr_text_last_pos(node, value_name, value_name.len))
			}
		}
	}
}

fn (tc &TypeChecker) sql_ident_is_pointer_array(name string) bool {
	typ := tc.cur_scope.lookup_id(flat.source_type_id(name)) or { return false }
	clean := unalias_type(typ)
	if clean is Array {
		return unalias_type(clean.elem_type) is Pointer
	}
	return false
}

fn (mut tc TypeChecker) check_sql_like_operands(id flat.NodeId, node flat.Node, tokens []string) {
	mut table_name := ''
	for i in 0 .. tokens.len - 1 {
		if tokens[i] in ['from', 'into', 'update'] {
			table_name, _ = sql_checker_table_type_token_from(tokens, i + 1) or { continue }
			break
		}
	}
	table_type := tc.parse_type(flat.source_type_id(table_name))
	for i := 1; i + 1 < tokens.len; i++ {
		if tokens[i] !in ['like', 'ilike'] {
			continue
		}
		lhs := tokens[i - 1]
		rhs := tokens[i + 1]
		lhs_type := tc.sql_like_token_type(lhs, table_type)
		lhs_is_string_field := sql_like_identifier(lhs) && unalias_type(lhs_type) is String
		if !lhs_is_string_field {
			tc.record_error_at(.condition_mismatch, 'the left operand of the `${tokens[i]}` operator must be an identifier with a string type', id, tc.sql_expr_text_pos(node, ' ${lhs} ', 1, lhs.len))
		}
		rhs_type := tc.sql_like_token_type(rhs, table_type)
		if !((rhs.len >= 2 && rhs[0] in [`'`, `"`] && rhs[rhs.len - 1] == rhs[0])
			|| unalias_type(rhs_type) is String) {
			tc.record_error_at(.condition_mismatch, 'the right operand of the `${tokens[i]}` operator must be a string type', id, tc.sql_expr_text_pos(node, ' ${rhs}', 1, rhs.len))
		}
		if table_name.len > 0 && !tc.sql_table_has_field(table_type, lhs) {
			tc.record_error_at(.unknown_field, "ORM: left side of the `${tokens[i]}` expression must be one of the `${table_name}`'s fields", id, tc.sql_expr_text_pos(node, ' ${lhs} ', 1, lhs.len))
		}
	}
}

fn (tc &TypeChecker) sql_like_token_type(value string, table_type Type) Type {
	if value == 'true' || value == 'false' {
		return builtin_bool_type
	}
	if value != '' && value[0].is_digit() {
		return builtin_int_type
	}
	if typ := tc.cur_scope.lookup_id(flat.source_type_id(value)) {
		return typ
	}
	return tc.sql_struct_field_type(table_type, value) or { unknown_type('unknown SQL operand') }
}

fn (tc &TypeChecker) sql_table_has_field(table_type Type, name string) bool {
	return tc.sql_struct_field_type(table_type, name) != none
}

fn sql_like_identifier(value string) bool {
	if value == '' || value[0].is_digit() {
		return false
	}
	for ch in value.bytes() {
		if !((ch >= `a` && ch <= `z`) || (ch >= `A` && ch <= `Z`)
			|| (ch >= `0` && ch <= `9`) || ch == `_`) {
			return false
		}
	}
	return true
}

fn (mut tc TypeChecker) check_sql_anonymous_struct_fields(tokens []string) {
	if tokens.len < 2 {
		return
	}
	mut table_name := ''
	for i in 0 .. tokens.len - 1 {
		if tokens[i] in ['table', 'from', 'into', 'update'] {
			table_name, _ = sql_checker_table_type_token_from(tokens, i + 1) or { continue }
			break
		}
	}
	if table_name.len == 0 {
		return
	}
	decl := tc.source_struct_decl_for_name(flat.source_type_id(table_name)) or { return }
	for i in 0 .. decl.children_count {
		field_id := tc.a.child(&decl, i)
		field := tc.a.node(field_id)
		if field.kind != .field_decl || !is_anonymous_struct_id(field.typ)
			|| orm_field_is_skipped(field) {
			continue
		}
		tc.record_error_at(.assignment_mismatch, "ORM: field `${field.value}` uses an anonymous struct type, which ORM does not support; use a named struct, or skip it with `@[skip]` or `@[sql: '-']`", field_id, tc.struct_field_declaration_pos(field))
	}
}

fn orm_field_is_skipped(field flat.Node) bool {
	meta := field.generic_params()
	if meta.len < 2 {
		return false
	}
	for attr in meta[1..] {
		name := attr.all_before(':').trim_space()
		if name == 'skip' {
			return true
		}
		if name == 'sql' && attr.contains(':') {
			value := attr.all_after(':').trim_space().trim('\'"')
			if value == '-' {
				return true
			}
		}
	}
	return false
}

fn (mut tc TypeChecker) check_dynamic_sql_query_data_fields(id flat.NodeId, tokens []string) bool {
	from_idx := tokens.index('from')
	where_idx := tokens.index('where')
	if from_idx < 0 || where_idx < 0 || from_idx + 1 >= tokens.len || where_idx + 1 >= tokens.len {
		return false
	}
	table_name, _ := sql_checker_table_type_token_from(tokens, from_idx + 1) or { return false }
	alias_name := tokens[where_idx + 1]
	mut fields := []StructField{}
	table_name_id := flat.source_type_id(table_name)
	for candidate in [table_name_id, tc.qualify_type_name(table_name_id)] {
		if known := tc.structs[candidate] {
			fields = known.clone()
			break
		}
	}
	if fields.len == 0 {
		return false
	}
	query_id := tc.dynamic_sql_query_data_node(alias_name, id) or { return false }
	query := tc.a.node(query_id)
	query_tokens := query.value.split(' ')
	mut field_names := fields.map(it.name)
	field_names.sort()
	for i := 0; i + 1 < query_tokens.len; i++ {
		field_name := query_tokens[i]
		if query_tokens[i + 1] !in ['==', '!=', '<', '>', '<=', '>=', 'in', '!in', 'like', 'ilike',
			'is', '!is', '=']
			|| !should_check_named_type(field_name) || field_name.contains('.')
			|| field_name in field_names {
			continue
		}
		message :=
			util.new_suggestion(field_name, field_names).say('ORM: `${table_name}` structure has no field with name `${field_name}`')
		tc.record_error_at(.unknown_field, message, id, tc.dynamic_sql_field_pos(query_id, field_name))
		return true
	}
	return false
}

fn (tc &TypeChecker) dynamic_sql_query_data_node(alias_name string, use_id flat.NodeId) ?flat.NodeId {
	use_node := tc.a.node(use_id)
	mut found := flat.NodeId(-1)
	mut found_offset := -1
	for i, node in tc.a.nodes {
		if node.kind !in [.decl_assign, .assign] || node.children_count < 2 {
			continue
		}
		lhs := tc.a.child_node(&node, 0)
		if lhs.kind != .ident || lhs.value != alias_name || lhs.pos.id != use_node.pos.id
			|| lhs.pos.offset >= use_node.pos.offset {
			continue
		}
		parent_id := tc.direct_parent_id(flat.NodeId(i))
		if !tc.valid_node_id(parent_id) {
			continue
		}
		mut ancestor := tc.direct_parent_id(use_id)
		for tc.valid_node_id(ancestor) && ancestor != parent_id {
			ancestor = tc.direct_parent_id(ancestor)
		}
		if ancestor != parent_id || lhs.pos.offset <= found_offset {
			continue
		}
		rhs_id := tc.a.child(&node, 1)
		rhs := tc.a.node(rhs_id)
		found_offset = lhs.pos.offset
		if rhs.kind == .sql_expr && rhs.value.starts_with('querydata ') {
			found = rhs_id
		} else {
			found = flat.NodeId(-1)
		}
	}
	if int(found) < 0 {
		return none
	}
	return found
}

fn (tc &TypeChecker) dynamic_sql_field_pos(query_id flat.NodeId, field_name string) token.Pos {
	if !tc.valid_node_id(query_id) {
		return token.Pos{}
	}
	node := tc.a.node(query_id)
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	if span := closest_identifier_span(source, field_name, node.pos.offset, node.pos.id) {
		return span
	}
	return node.pos
}

fn (tc &TypeChecker) sql_struct_field_type(owner Type, field_name string) ?Type {
	return tc.sql_table_field_type(unalias_type(unwrap_pointer(owner)).source_type_id(), field_name)
}

fn (tc &TypeChecker) sql_table_field_type(struct_name_id u32, field_name string) ?Type {
	for candidate in [struct_name_id, tc.qualify_type_name(struct_name_id)] {
		for field in tc.structs[candidate] or { continue } {
			if field.name == field_name {
				return field.typ
			}
		}
	}
	return none
}

fn (tc &TypeChecker) sql_expr_text_pos(node flat.Node, needle string, relative_start int, length int) token.Pos {
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	mut anchor := int_min(int_max(node.pos.offset, 0), source.len)
	if node.children_count > 0 {
		db := tc.a.child_node(&node, 0)
		anchor = int_min(int_max(db.pos.offset, 0), source.len)
	}
	line_start := if relative := source[..anchor].last_index('\n') {
		relative + 1
	} else {
		0
	}
	mut block_end := int_min(int_max(node.pos.end, anchor), source.len)
	if block_end <= anchor {
		block_end = source.index_after('}!', anchor) or { source.len }
	}
	if relative := source[line_start..block_end].index(needle) {
		start := line_start + relative + relative_start
		return token.new_span(node.pos.id, start, start + length)
	}
	return node.pos
}

fn (tc &TypeChecker) sql_orm_field_declaration_pos(field flat.Node) token.Pos {
	file := tc.a.source_files[field.pos.id] or { return field.pos }
	source := tc.source_texts_by_file[file.name] or { return field.pos }
	anchor := int_min(int_max(field.pos.offset, 0), source.len)
	line_start := if relative := source[..anchor].last_index('\n') {
		relative + 1
	} else {
		0
	}
	line_end := source.index_after('\n', anchor) or { source.len }
	line := source[line_start..line_end]
	name_start := line.index(field.value) or { return field.pos }
	type_start := line.index_after(field.typ_text(), name_start + field.value.len) or { return field.pos }
	start := line_start + name_start
	return token.new_span(field.pos.id, start, line_start + type_start + field.typ_text().len)
}

fn (tc &TypeChecker) sql_orm_field_attribute_pos(field flat.Node, attr_name string) token.Pos {
	file := tc.a.source_files[field.pos.id] or { return field.pos }
	source := tc.source_texts_by_file[file.name] or { return field.pos }
	anchor := int_min(int_max(field.pos.offset, 0), source.len)
	line_start := if relative := source[..anchor].last_index('\n') {
		relative + 1
	} else {
		0
	}
	line_end := source.index_after('\n', anchor) or { source.len }
	line := source[line_start..line_end]
	exact := '@[${attr_name}]'
	if relative := line.index(exact) {
		start := line_start + relative
		return token.new_span(field.pos.id, start, start + exact.len)
	}
	if relative := line.index(attr_name) {
		start := line_start + relative
		return token.new_span(field.pos.id, start, start + attr_name.len)
	}
	return field.pos
}

fn (tc &TypeChecker) sql_source_call_length(node flat.Node, fn_name string) int {
	file := tc.a.source_files[node.pos.id] or { return fn_name.len + 2 }
	source := tc.source_texts_by_file[file.name] or { return fn_name.len + 2 }
	mut anchor := int_min(int_max(node.pos.offset, 0), source.len)
	if node.children_count > 0 {
		db := tc.a.child_node(&node, 0)
		anchor = int_min(int_max(db.pos.offset, 0), source.len)
	}
	mut block_end := int_min(int_max(node.pos.end, anchor), source.len)
	if block_end <= anchor {
		block_end = source.index_after('}!', anchor) or { source.len }
	}
	needle := '${fn_name}('
	relative := source[anchor..block_end].index(needle) or { return fn_name.len + 2 }
	start := anchor + relative
	mut depth := 0
	for i in start + fn_name.len .. block_end {
		if source[i] == `(` {
			depth++
		} else if source[i] == `)` {
			depth--
			if depth == 0 {
				return i - start + 1
			}
		}
	}
	return fn_name.len + 2
}

fn (tc &TypeChecker) sql_expr_head_pos(node flat.Node) token.Pos {
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	mut anchor := int_min(int_max(node.pos.offset, 0), source.len)
	if node.children_count > 0 {
		db := tc.a.child_node(&node, 0)
		anchor = int_min(int_max(db.pos.offset, 0), source.len)
	}
	line_start := if relative := source[..anchor].last_index('\n') {
		relative + 1
	} else {
		0
	}
	line_end := source.index_after('\n', anchor) or { source.len }
	line := source[line_start..line_end]
	sql_start := line.index('sql ') or { return node.pos }
	sql_head := line[sql_start..]
	brace := sql_head.index('{') or { return node.pos }
	start := line_start + sql_start
	return token.new_span(node.pos.id, start, start + brace + 1)
}

fn (tc &TypeChecker) sql_expr_text_last_pos(node flat.Node, needle string, length int) token.Pos {
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	mut anchor := int_min(int_max(node.pos.offset, 0), source.len)
	if node.children_count > 0 {
		db := tc.a.child_node(&node, 0)
		anchor = int_min(int_max(db.pos.offset, 0), source.len)
	}
	line_start := if relative := source[..anchor].last_index('\n') {
		relative + 1
	} else {
		0
	}
	mut block_end := int_min(int_max(node.pos.end, anchor), source.len)
	if block_end <= anchor {
		block_end = source.index_after('}!', anchor) or { source.len }
	}
	if relative := source[line_start..block_end].last_index(needle) {
		start := line_start + relative
		return token.new_span(node.pos.id, start, start + length)
	}
	return node.pos
}

fn (tc &TypeChecker) sql_aggregate_or_expr_type(node flat.Node) ?Type {
	if node.kind != .or_expr || node.value != '!' || node.children_count < 1 {
		return none
	}
	child_id := tc.a.child(&node, 0)
	if int(child_id) < 0 || int(child_id) >= tc.a.nodes.len {
		return none
	}
	child := tc.a.nodes[int(child_id)]
	if child.kind != .sql_expr {
		return none
	}
	tokens := child.value.split(' ')
	for start, token in tokens {
		if token != 'select' {
			continue
		}
		mut select_start := start + 1
		if tokens.len > select_start && tokens[select_start] == 'distinct' {
			select_start++
		}
		if tokens.len <= select_start || tokens[select_start] !in ['sum', 'avg', 'min', 'max'] {
			continue
		}
		if select_start + 5 >= tokens.len || tokens[select_start + 1] != '('
			|| tokens[select_start + 3] != ')' || tokens[select_start + 4] != 'from' {
			continue
		}
		field_name := tokens[select_start + 2]
		table_name, _ := sql_checker_table_type_token_from(tokens, select_start + 5) or { continue }
		field_type := tc.sql_aggregate_field_type(table_name, field_name) or { continue }
		return tc.parse_canonical_type(sql_aggregate_optional_type_name(tokens[select_start], field_type))
	}
	return none
}

fn (tc &TypeChecker) sql_aggregate_field_type(table_name string, field_name string) ?Type {
	table_name_id := flat.source_type_id(table_name)
	for candidate in [table_name_id, tc.qualify_type_name(table_name_id)] {
		fields := tc.structs[candidate] or { continue }
		for field in fields {
			if field.name == field_name {
				return field.typ
			}
		}
	}
	return none
}

fn sql_aggregate_optional_type_name(aggregate string, field_type Type) u32 {
	if field_type is OptionType {
		return sql_aggregate_optional_type_name(aggregate, field_type.base_type)
	}
	if field_type is Alias {
		return sql_aggregate_optional_type_name(aggregate, field_type.base_type)
	}
	if aggregate == 'avg' {
		return checker_source_option_f64
	}
	if field_type is String {
		return checker_source_option_string
	}
	if field_type is Struct && field_type.source_type_id() == comptime_source_type_time {
		return checker_source_option_time_time
	}
	if field_type is Primitive && field_type.props.has(.float) {
		return checker_source_option_f64
	}
	return checker_source_option_int
}

fn (tc &TypeChecker) call_has_argument_count_error(id flat.NodeId) bool {
	return tc.errors.any(it.node == id && it.msg.starts_with('expected ')
		&& it.msg.contains(' arguments, but got '))
}

fn (mut tc TypeChecker) check_or_fallback_branch_node(id flat.NodeId, require_value bool) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .block {
		tc.push_scope()
		$if ownership ? {
			tc.ownership_mark_scope_node(id)
		}
		tc.check_statement_sequence(node, 0, require_value)
		tc.ownership_record_or_fallback_error_return_drops(id)
		tc.pop_scope()
		return
	}
	tc.check_node(id)
	tc.ownership_record_or_fallback_error_return_drops(id)
}

fn (mut tc TypeChecker) ownership_record_or_fallback_error_return_drops(id flat.NodeId) {
	$if ownership ? {
		if tc.fn_context.return_type !is OptionType && tc.fn_context.return_type !is ResultType {
			return
		}
		tail_id := tc.branch_tail_expr_id(id)
		if !tc.branch_tail_is_error_literal(tail_id) {
			return
		}
		tc.ownership_record_propagation_drops()
	}
}

// check_defer_stmt checks a `defer` body with the `unsafe` depth of the place where it is
// written, so a `defer` nested in an `unsafe` block stays inside that block.
// `defer_unsafe_depth` keeps an `unsafe` block written in the body from counting as nested.
fn (mut tc TypeChecker) check_defer_stmt(node flat.Node) {
	outer_defer_unsafe_depth := tc.defer_unsafe_depth
	tc.defer_unsafe_depth = tc.unsafe_depth
	// A deferred `unlock()` runs at function exit, not at the `defer` point,
	// so it must not clear the currently held guard. Likewise a deferred
	// `lock()` is not held yet. Check the body without leaking its facts.
	saved_locks, saved_modes := tc.snapshot_held_mutex_locks()
	for i in 0 .. node.children_count {
		tc.check_node(tc.a.child(&node, i))
	}
	tc.restore_held_mutex_locks(saved_locks, saved_modes)
	tc.defer_unsafe_depth = outer_defer_unsafe_depth
}

// check_defer_body_at_lexical_unsafe_context checks a deferred body again at an exit,
// using the unsafe context where it was declared instead of the exit's context.
fn (mut tc TypeChecker) check_defer_body_at_lexical_unsafe_context(id flat.NodeId, node flat.Node) {
	outer_unsafe_depth := tc.unsafe_depth
	tc.unsafe_depth = if tc.expr_is_inside_unsafe_block(id) { 1 } else { 0 }
	tc.check_defer_stmt(node)
	tc.unsafe_depth = outer_unsafe_depth
}

fn (mut tc TypeChecker) check_asm_stmt(id flat.NodeId, node flat.Node) {
	for i in 0 .. node.children_count {
		tc.check_node(tc.a.child(&node, i))
	}
	if !node.pos.is_valid() {
		return
	}
	file := tc.a.source_files[node.pos.id] or { return }
	source := tc.source_texts_by_file[file.name] or { return }
	start := int_max(0, node.pos.offset)
	end := int_min(source.len, node.pos.end)
	tc.check_inline_asm_block(id, node, source, start, end)
	mut line_start := start
	for line_start < end {
		line_end := source.index_after('\n', line_start) or { end }
		content_end := int_min(line_end, end)
		line := source[line_start..content_end].trim_right('\r\n')
		trimmed := line.trim_space()
		if trimmed == 'mov' {
			relative := line.index('mov') or { 0 }
			tc.record_error_at(.assignment_mismatch, 'asm instruction `mov` expects 2 operands, but got 0', id, token.new_span(node.pos.id, line_start + relative, line_start + relative + 'mov'.len))
		}
		if line_end >= end {
			break
		}
		line_start = line_end + 1
	}
}

// root_scope_global_name_prefix counts the leading names of `scope`, when it
// is the root of the file scope, that are globals. A scope only appends names
// until it is reset, and global_names only grows, so the count of an earlier
// call stays valid.
fn (mut tc TypeChecker) root_scope_global_name_prefix(scope &Scope) int {
	mut root := tc.file_scope
	for !isnil(root) && !isnil(root.parent) {
		root = root.parent
	}
	if voidptr(scope) != voidptr(root) {
		return 0
	}
	if voidptr(scope) != tc.root_scope_globals || scope.lifetime != tc.root_scope_global_lifetime {
		tc.root_scope_globals = voidptr(scope)
		tc.root_scope_global_lifetime = scope.lifetime
		tc.root_scope_global_prefix = 0
	}
	mut n := tc.root_scope_global_prefix
	for n < scope.names.len && scope.names[n] in tc.global_names {
		n++
	}
	tc.root_scope_global_prefix = n
	return n
}

// check_fn_literal validates check fn literal state for types.
fn (mut tc TypeChecker) check_fn_literal(id flat.NodeId, node flat.Node) {
	if node.value == 'missing_body' && !tc.is_top_level_discarded_fn_signature(id) {
		tc.record_error(.return_mismatch, 'anonymous function must declare a body', id)
		return
	}
	mut param_names := map[string]bool{}
	for i in 0 .. node.children_count {
		param_id := tc.a.child(&node, i)
		param := tc.a.node(param_id)
		if param.kind != .param {
			continue
		}
		if param.value.len == 0 {
			tc.record_error_at(.duplicate_decl, 'use `_` to name an unused parameter', param_id, param.pos)
			continue
		}
		if param.value != '_' && param_names[param.value] {
			tc.record_error_at(.duplicate_decl, 'redefinition of parameter `${param.value}`', param_id, tc.node_value_diagnostic_pos(param_id))
			continue
		}
		if param.value != '_' {
			param_names[param.value] = true
			tc.check_import_symbol_conflict(param_id, param.value)
			tc.check_generated_parameter_name(param_id, param, tc.node_value_diagnostic_pos(param_id))
		}
	}
	mut closure_copy_owners := map[string]ScopeBindingOwner{}
	mut explicit_captures := map[string]bool{}
	mut missing_capture_generic := false
	literal_generic_params := node.generic_params()
	literal_generic_param_ids := generic_param_ids(literal_generic_params)
	for i in 0 .. node.children_count {
		capture := tc.a.child_node(&node, i)
		capture_modifier := capture.kind == .ident && capture.typ in [
			checker_source_shared,
			checker_source_atomic,
		]
		if capture.kind == .ident && capture.value.len > 0 {
			explicit_captures[capture.value] = true
			qname := tc.qualify_name(capture.value)
			if capture.value in tc.global_names || qname in tc.global_names {
				capture_id := tc.a.child(&node, i)
				tc.record_error_at(.duplicate_decl, 'no need to capture global variable `${capture.value}` in closure',
					capture_id, tc.node_value_diagnostic_pos(capture_id))
			}
		}
		if capture.kind == .ident && capture.is_mut && capture.value.len > 0
			&& !tc.ident_is_mutable_lvalue(capture.value) {
			capture_id := tc.a.child(&node, i)
			tc.record_error_at(.assignment_mismatch, 'original `${capture.value}` is immutable, declare it with `mut` to make it mutable', capture_id, tc.node_value_diagnostic_pos(capture_id))
		} else if capture.kind == .ident && !capture.is_mut && !capture_modifier
			&& capture.value.len > 0 {
			if owner := tc.cur_scope.lookup_owner_id(capture.name_id()) {
				closure_copy_owners[capture.value] = owner
			}
		}
		if capture.kind == .ident && capture.value.len > 0 {
			if capture_type := tc.cur_scope.lookup_id(capture.name_id()) {
				if tc.type_has_declaration_attribute(capture_type, 'nocopy') {
					capture_id := tc.a.child(&node, i)
					tc.record_error_at(.assignment_mismatch, 'cannot capture @[nocopy] struct by value: use a reference instead', capture_id, tc.node_value_diagnostic_pos(capture_id))
				}
				capture_type_text := tc.current_fn_param_type_text(capture.value) or {
					capture_type.source_type_id()
				}
				capture_dependency_text := fn_literal_capture_generic_dependency_text(capture_type,
					capture_type_text, literal_generic_param_ids)
				for generic_name_id in tc.fn_context.generic_params {
					if generic_name_id !in literal_generic_param_ids
						&& generic_name_id in flat.source_type_syntax(capture_dependency_text).symbols() {
						generic_name := flat.source_type_name(generic_name_id)
						current_list := literal_generic_params.join(', ')
						if !missing_capture_generic {
							if tc.checker_fixture_mode && literal_generic_params.len == 0 {
								tc.record_error_at(.unsupported_generic, 'generic closure fn must specify type parameter, e.g. fn [foo] [T]()', id, node.pos)
							} else {
								capture_id := tc.a.child(&node, i)
								tc.record_error_at(.unsupported_generic, 'Add the generic type `${generic_name}` to the anon fn generic list type, that is currently `[${current_list}]`', capture_id, tc.node_value_diagnostic_pos(capture_id))
							}
						}
						missing_capture_generic = true
					}
				}
			}
		}
	}
	if missing_capture_generic {
		tc.check_invalid_fn_literal_generic_calls(node, literal_generic_params)
	}
	mut forbidden_captures := map[string]bool{}
	mut outer_scope := tc.cur_scope
	for outer_scope != unsafe { nil } {
		// The names of the root of the file scope are globals, never forbidden.
		start := if isnil(outer_scope.parent) {
			tc.root_scope_global_name_prefix(outer_scope)
		} else {
			0
		}
		for i in start .. outer_scope.names.len {
			name := outer_scope.names[i]
			// Test the cheap conditions before qualifying the name.
			if explicit_captures[name] || name in tc.global_names {
				continue
			}
			if tc.qualify_name(name) !in tc.global_names {
				forbidden_captures[name] = true
			}
		}
		outer_scope = outer_scope.parent
	}
	for name, _ in param_names {
		forbidden_captures.delete(name)
	}
	saved_fn_context := tc.fn_context
	// Keep the pattern before the closure switches to its own condition bindings.
	mut captured_interface_value_patterns := map[string]bool{}
	for name, _ in explicit_captures {
		for key, _ in tc.smartcasts {
			if key == name || key.starts_with('${name}.') || key.starts_with('${name}[') {
				captured_interface_value_patterns[key] = tc.interface_smartcast_uses_value_pattern_for_key(id, key)
			}
		}
	}
	mut captured_pointer_values := map[string][]string{}
	mut captured_mut_params := map[string]Type{}
	mut captured_shared_arrays := map[string]ScopeBindingOwner{}
	mut captured_whole_shared_arrays := map[string]bool{}
	for i in 0 .. node.children_count {
		capture := tc.a.child_node(&node, i)
		if capture.kind != .ident || capture.value.len == 0 {
			continue
		}
		capture_type := tc.cur_scope.lookup_id(capture.name_id()) or { continue }
		if tc.current_binding_has_shared_elements(capture.value) {
			if owner := tc.cur_scope.lookup_owner_id(capture.name_id()) {
				captured_shared_arrays[capture.value] = owner
				captured_whole_shared_arrays[capture.value] =
					tc.current_binding_is_shared(capture.value)
			}
		}
		if capture.is_mut {
			if base := tc.mut_param_base_for_current_ident(capture.value, capture_type) {
				captured_mut_params[capture.value] = base
			}
		}
		if unalias_type(capture_type) !is Pointer {
			continue
		}
		owner := tc.cur_scope.lookup_owner_id(capture.name_id()) or { continue }
		key := owner.storage_key()
		if key.len > 0 {
			captured_pointer_values[key] = tc.pointer_binding_ident_values(owner, saved_fn_context.pointer_binding_value_keys)
		}
	}
	// Keep the enclosing function id so lambda dependencies are attributed to
	// the declaration that owns the generated closure.
	tc.fn_context = new_function_check_context()
	tc.fn_context.node_id = saved_fn_context.node_id
	tc.fn_context.generic_params = saved_fn_context.generic_params.clone()
	tc.fn_context.method_value_locals = saved_fn_context.method_value_locals.clone()
	tc.fn_context.method_value_local_owners =
		clone_scope_binding_owner_map(saved_fn_context.method_value_local_owners)
	tc.fn_context.method_value_local_depth = saved_fn_context.method_value_local_depth.clone()
	tc.fn_context.closure_copy_owners = closure_copy_owners.clone()
	tc.fn_context.captured_interface_value_patterns = captured_interface_value_patterns
	tc.fn_context.closure_forbidden_captures = forbidden_captures.clone()
	tc.fn_context.method_value_stack_mut_owners =
		saved_fn_context.method_value_stack_mut_owners.clone()
	tc.fn_context.pointer_binding_value_keys =
		snapshot_pointer_binding_value_keys(captured_pointer_values)
	$if ownership ? {
		tc.ownership_begin_fn_literal(id, node)
	}
	// Parameter types are written in the enclosing scope.
	for i in 0 .. node.children_count {
		param := tc.a.child_node(&node, i)
		if param.kind == .param {
			tc.check_inferred_type_witnesses(param.typ)
		}
	}
	tc.push_scope()
	tc.fn_context.closure_scope = tc.cur_scope
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		child := tc.a.node(child_id)
		tc.insert_fn_param_binding(child_id, child)
		if child.kind == .ident {
			if owner := captured_shared_arrays[child.value] {
				tc.mark_shared_array_binding_owner(child.value, owner)
				if captured_whole_shared_arrays[child.value] {
					tc.mark_shared_binding_owner(child.value, owner)
				}
			}
		}
		if child.kind == .ident && (child.is_mut || child.typ == checker_source_atomic) && child.value.len > 0 {
			if owner := tc.cur_scope.lookup_owner_id(child.name_id()) {
				tc.prepare_mut_local_owner_write()
				tc.fn_context.mut_local_owners[child.value] = owner
				if base := captured_mut_params[child.value] {
					// A captured mutable parameter retains its caller-owned reference.
					tc.fn_context.mut_param_base_types[child.value] = base
					tc.fn_context.mut_param_owners[child.value] = owner
				}
			}
		}
		if child.kind == .ident && child.typ == checker_source_shared && child.value.len > 0 {
			if owner := tc.cur_scope.lookup_owner_id(child.name_id()) {
				tc.mark_shared_binding_owner(child.value, owner)
			}
		}
	}
	// A `typeof(expr)` return type is resolved and checked with the parameters
	// bound, so `fn (x string) typeof(x)` names the parameter, not an outer `x`.
	tc.check_inferred_type_witnesses(node.typ)
	tc.fn_context.return_type = tc.parse_type(node.typ)
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		child := tc.a.nodes[int(child_id)]
		if child.kind == .param || child.kind == .ident {
			continue
		}
		tc.check_stmt_node(child_id)
	}
	return_type := unalias_type(tc.parse_type(node.typ))
	if !type_allows_implicit_return(return_type) && !missing_capture_generic {
		mut body_start := 0
		for body_start < node.children_count {
			child := tc.a.child_node(&node, body_start)
			if child.kind !in [.param, .ident] {
				break
			}
			body_start++
		}
		if !tc.stmt_sequence_definitely_returns(&node, body_start) {
			tc.record_error_at(.return_mismatch, 'missing return at the end of an anonymous function', id, node.pos)
		}
	}
	for i in 0 .. node.children_count {
		capture_id := tc.a.child(&node, i)
		capture := tc.a.node(capture_id)
		capture_type_id := tc.current_fn_param_type_text(capture.value) or { u32(0) }
		capture_has_open_generic :=
			saved_fn_context.generic_params.any(it in flat.source_type_syntax(capture_type_id).symbols())
		if capture.kind == .ident && capture.value.len > 0 && !capture_has_open_generic
			&& !tc.fn_literal_body_uses_ident(node, capture.value)
			&& !tc.comptime_skipped_body_uses(node, capture.value) {
			if _ := tc.current_fn_param_type_text(capture.value) {
				tc.record_notice_at(.unknown_ident, 'unused parameter: `${capture.value}`', capture_id, tc.node_value_diagnostic_pos(capture_id))
			} else if !is_regular_v_test_file(tc.cur_file) {
				tc.record_warning_at(.unknown_ident, 'unused variable: `${capture.value}`', capture_id, tc.node_value_diagnostic_pos(capture_id))
			}
		}
	}
	for i in 0 .. node.children_count {
		param_id := tc.a.child(&node, i)
		param := tc.a.node(param_id)
		if param.kind == .param && param.value.len == 0 && param.typ != 0
			&& flat.source_type_syntax(param.typ).named_type() && !tc.type_name_known(param.typ) {
			tc.record_error_at(.unknown_type, 'unknown type `${param.typ_text()}`', param_id, param.pos)
			tc.record_malformed_fn_literal_call_mismatch(node, param_id, param)
		}
	}
	tc.pop_scope()
	$if ownership ? {
		tc.ownership_end_fn()
	}
	tc.fn_context = saved_fn_context
}

fn (tc &TypeChecker) is_top_level_discarded_fn_signature(id flat.NodeId) bool {
	mut current := id
	mut is_discard_assignment := false
	for int(current) >= 0 && int(current) < tc.parsed_nodes_len {
		parent_id := tc.parsed_parent_id(current)
		if parent_id == flat.empty_node || int(parent_id) < 0 || int(parent_id) >= tc.a.nodes.len {
			return false
		}
		parent := tc.a.node(parent_id)
		if parent.kind in [.assign, .decl_assign] && parent.children_count >= 2 {
			lhs := tc.a.child_node(parent, 0)
			is_discard_assignment = lhs.kind == .ident && lhs.value == '_'
		}
		if parent.kind in [.fn_decl, .fn_literal, .lambda_expr] {
			return false
		}
		if parent.kind == .file {
			return is_discard_assignment
		}
		current = parent_id
	}
	return false
}

fn (tc &TypeChecker) fn_literal_body_uses_ident(node flat.Node, name string) bool {
	mut stack := []flat.NodeId{}
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		if tc.a.node(child_id).kind !in [.param, .ident] {
			stack << child_id
		}
	}
	for stack.len > 0 {
		id := stack.pop()
		child := tc.a.node(id)
		if child.kind == .ident && child.value == name {
			return true
		}
		for i in 0 .. child.children_count {
			stack << tc.a.child(child, i)
		}
	}
	return false
}

fn (mut tc TypeChecker) check_invalid_fn_literal_generic_calls(node flat.Node, generic_params []string) {
	if generic_params.len == 0 || !node.pos.is_valid() {
		return
	}
	file := tc.a.source_files[node.pos.id] or { return }
	source := tc.source_texts_by_file[file.name] or { return }
	start := int_max(0, int_min(node.pos.offset, source.len))
	end := int_max(start, int_min(node.pos.end, source.len))
	literal_source := source[start..end]
	for generic_name in generic_params {
		needle := '[${generic_name}]'
		mut search_start := 0
		for search_start < literal_source.len {
			relative := literal_source[search_start..].index(needle) or { break }
			index := search_start + relative
			mut name_start := index
			for name_start > 0 && literal_source[name_start - 1] in [` `, `\t`] {
				name_start--
			}
			mut name_end := name_start
			for name_start > 0 && is_type_symbol_byte(literal_source[name_start - 1]) {
				name_start--
			}
			call_name := literal_source[name_start..name_end]
			if call_name.len > 0 {
				decl_module := tc.fn_type_modules[call_name] or { tc.cur_module }
				if decl := tc.visible_mutation_fn_decl(call_name, decl_module) {
					if tc.record_invalid_comptime_for_type(decl, generic_name) {
						return
					}
				}
			}
			search_start = index + needle.len
		}
	}
}

fn (mut tc TypeChecker) check_generic_fn_literal_capture_types(node flat.Node) {
	mut stack := []flat.NodeId{}
	for i in 0 .. node.children_count {
		stack << tc.a.child(&node, i)
	}
	for stack.len > 0 {
		id := stack.pop()
		child := tc.a.node(id)
		if child.kind == .fn_literal {
			literal_generic_params := child.generic_params()
			literal_generic_param_ids := generic_param_ids(literal_generic_params)
			mut missing_capture_generic := false
			for i in 0 .. child.children_count {
				capture_id := tc.a.child(child, i)
				capture := tc.a.node(capture_id)
				if capture.kind != .ident || capture.value.len == 0 {
					continue
				}
				capture_type := tc.cur_scope.lookup_id(capture.name_id()) or { continue }
				capture_type_text := tc.current_fn_param_type_text(capture.value) or {
					capture_type.source_type_id()
				}
				capture_dependency_text := fn_literal_capture_generic_dependency_text(capture_type,
					capture_type_text, literal_generic_param_ids)
				for generic_name_id in tc.fn_context.generic_params {
					if generic_name_id !in literal_generic_param_ids
						&& generic_name_id in flat.source_type_syntax(capture_dependency_text).symbols() {
						generic_name := flat.source_type_name(generic_name_id)
						if !missing_capture_generic {
							if tc.checker_fixture_mode && literal_generic_params.len == 0 {
								tc.record_error_at(.unsupported_generic, 'generic closure fn must specify type parameter, e.g. fn [foo] [T]()', id, child.pos)
							} else {
								current_list := literal_generic_params.join(', ')
								tc.record_error_at(.unsupported_generic, 'Add the generic type `${generic_name}` to the anon fn generic list type, that is currently `[${current_list}]`', capture_id, tc.node_value_diagnostic_pos(capture_id))
							}
						}
						missing_capture_generic = true
					}
				}
			}
			if missing_capture_generic {
				tc.check_invalid_fn_literal_generic_calls(child, literal_generic_params)
			}
			continue
		}
		for i in 0 .. child.children_count {
			stack << tc.a.child(child, i)
		}
	}
}

fn fn_literal_capture_generic_dependency_text(capture_type Type, capture_type_id u32, literal_generic_params []u32) u32 {
	// A closure without its own generic list cannot carry any open captured type.
	if literal_generic_params.len == 0 {
		return capture_type_id
	}
	// Once an explicit list establishes the outer specialization context, only a
	// captured callback's result adds another type dependency. Its parameter and
	// aggregate storage types are already fixed by the captured value.
	capture_syntax := flat.source_type_syntax(trimmed_source_type_id(capture_type_id))
	if capture_syntax.fn_prefix() && capture_syntax.function_closed() && capture_syntax.function_result() != 0 {
		return flat.source_type_composition_two(.concat, checker_source_space, capture_syntax.function_result())
	}
	if capture_fn := fn_type_from_type(capture_type) {
		return capture_fn.return_type.source_type_id()
	}
	return 0
}

fn (mut tc TypeChecker) record_invalid_comptime_for_type(decl VisibleMutationFnDecl, generic_name string) bool {
	if decl.idx < 0 || decl.idx >= tc.a.nodes.len {
		return false
	}
	mut stack := [flat.NodeId(decl.idx)]
	for stack.len > 0 {
		id := stack.pop()
		node := tc.a.node(id)
		if node.kind == .comptime_for && node.typ != 0 {
			file := tc.a.source_files[node.pos.id] or { return false }
			source := tc.source_texts_by_file[file.name] or { return false }
			start := int_max(0, int_min(node.pos.offset, source.len))
			end := int_max(start, int_min(node.pos.end, source.len))
			relative := source[start..end].index('${node.typ_text()}.') or { -1 }
			pos := if relative >= 0 {
				token.new_span(node.pos.id, start + relative, start + relative + node.typ_text().len)
			} else {
				node.pos
			}
			tc.record_error_at(.unknown_type, '\$for expects a type name or variable name to be used here, but ${generic_name} is not a type or variable name', id, pos)
			return true
		}
		for i in 0 .. node.children_count {
			stack << tc.a.child(node, i)
		}
	}
	return false
}

fn (tc &TypeChecker) current_fn_param_type_text(name string) ?u32 {
	fn_id := flat.NodeId(tc.fn_context.node_id)
	if !tc.valid_node_id(fn_id) {
		return none
	}
	fn_node := tc.a.node(fn_id)
	for i in 0 .. fn_node.children_count {
		param := tc.a.child_node(fn_node, i)
		if param.kind == .param && param.value == name {
			return param.typ
		}
	}
	return none
}

fn (tc &TypeChecker) current_fn_param_is_explicit_mut_pointer(name string) bool {
	if !tc.mut_param_binding_matches_lvalue(name) {
		return false
	}
	fn_id := flat.NodeId(tc.fn_context.node_id)
	if !tc.valid_node_id(fn_id) {
		return false
	}
	fn_node := tc.a.node(fn_id)
	for i in 0 .. fn_node.children_count {
		param := tc.a.child_node(fn_node, i)
		if param.kind == .param && param.value == name {
			return param.is_mut && param.op == .amp
		}
	}
	return false
}

fn (mut tc TypeChecker) record_malformed_fn_literal_call_mismatch(literal flat.Node, param_id flat.NodeId, param flat.Node) {
	if !literal.pos.is_valid() || param.typ == 0 {
		return
	}
	file := tc.a.source_files[literal.pos.id] or { return }
	source := tc.source_texts_by_file[file.name] or { return }
	literal_start := int_max(0, int_min(literal.pos.offset, source.len))
	literal_end := int_max(literal_start, int_min(literal.pos.end, source.len))
	before := source[..literal_start]
	assign := before.last_index(':=') or { return }
	mut name_end := assign
	for name_end > 0 && before[name_end - 1] in [` `, `\t`] {
		name_end--
	}
	mut name_start := name_end
	for name_start > 0 && is_type_symbol_byte(before[name_start - 1]) {
		name_start--
	}
	name := before[name_start..name_end]
	if name.len == 0 {
		return
	}
	relative_call := source[literal_end..].index('${name}(') or { return }
	call_start := literal_end + relative_call
	arg_start_raw := call_start + name.len + 1
	close := source.index_after(')', arg_start_raw) or { return }
	mut arg_start := arg_start_raw
	for arg_start < close && source[arg_start] in [` `, `\t`] {
		arg_start++
	}
	mut arg_end := close
	for arg_end > arg_start && source[arg_end - 1] in [` `, `\t`] {
		arg_end--
	}
	if arg_start >= arg_end || source[arg_start..arg_end].contains(',') {
		return
	}
	arg_name := source[arg_start..arg_end]
	actual := tc.cur_scope.lookup_id(flat.source_type_id(arg_name)) or { return }
	tc.record_error_at(.call_arg_mismatch, 'cannot use `${actual.name()}` as `${param.typ_text()}` in argument 1 to `${name}`', param_id, token.new_span(literal.pos.id, arg_start, arg_end))
}

// check_lambda_expr validates check lambda expr state for types.
fn (mut tc TypeChecker) check_lambda_expr(id flat.NodeId, node flat.Node) {
	if node.children_count == 0 {
		return
	}
	if tc.lambda_is_uncontextualized_if_branch_value(id) {
		tc.record_error_at(.call_arg_mismatch, 'lambda expressions are allowed only in places expecting function callbacks', id, node.pos)
	}
	expected_fn := tc.lambda_expected_fn_type(id)
	mut forbidden_captures := map[string]bool{}
	if tc.checker_fixture_mode {
		mut outer_scope := tc.cur_scope
		for outer_scope != unsafe { nil } {
			for name in outer_scope.names {
				qname := tc.qualify_name(name)
				if name !in tc.global_names && qname !in tc.global_names {
					forbidden_captures[name] = true
				}
			}
			outer_scope = outer_scope.parent
		}
	} else {
		// A lambda inside a closure cannot reach what the closure does not capture.
		for name, _ in tc.fn_context.closure_forbidden_captures {
			if tc.ident_uses_forbidden_closure_capture(name) {
				forbidden_captures[name] = true
			}
		}
	}
	saved_fn_context := tc.fn_context
	tc.fn_context = new_function_check_context()
	tc.fn_context.node_id = saved_fn_context.node_id
	tc.fn_context.generic_params = saved_fn_context.generic_params.clone()
	tc.fn_context.return_type = expected_fn.return_type
	tc.fn_context.method_value_locals = saved_fn_context.method_value_locals.clone()
	tc.fn_context.method_value_local_owners =
		clone_scope_binding_owner_map(saved_fn_context.method_value_local_owners)
	tc.fn_context.method_value_local_depth = saved_fn_context.method_value_local_depth.clone()
	tc.fn_context.method_value_stack_mut_owners =
		saved_fn_context.method_value_stack_mut_owners.clone()
	tc.fn_context.closure_forbidden_captures = forbidden_captures.clone()
	tc.fn_context.lambda_no_captures = tc.checker_fixture_mode
	$if ownership ? {
		tc.ownership_begin_lambda_expr(id, node)
	}
	tc.push_scope()
	for i in 0 .. node.children_count - 1 {
		child_id := tc.a.child(&node, i)
		child := tc.a.node(child_id)
		if child.kind == .ident && child.value.len > 0 {
			tc.check_local_binding_global_shadowing(child_id)
			param_type := if i < expected_fn.params.len {
				fn_compatible_param_type(expected_fn, i)
			} else {
				unknown_type_quoting('lambda parameter', child.value)
			}
			owner := tc.cur_scope.insert_with_owner_id(child.name_id(), child.value, param_type)
			tc.initialize_pointer_parameter_binding(owner, param_type)
			if child.is_mut {
				tc.fn_context.mut_param_base_types[child.value] = mut_param_base_type(param_type)
				tc.fn_context.mut_param_owners[child.value] = owner
			}
		}
	}
	tc.fn_context.closure_scope = tc.cur_scope
	body_id := tc.a.child(&node, node.children_count - 1)
	if expected_fn.return_type is Void {
		tc.check_stmt_node(body_id)
	} else if expected_fn.return_type !is Unknown {
		tc.check_node_with_expected_context(body_id, expected_fn.return_type)
	} else {
		tc.check_node(body_id)
	}
	if invalid_name := tc.lambda_invalid_value_name(body_id) {
		tc.record_error_at(.return_mismatch, '`${invalid_name}` used as value', id, node.pos)
	}
	body := tc.a.node(body_id)
	body_type := if body.kind == .call {
		callee := tc.a.child_node(body, 0)
		if callee.kind == .ident {
			if call_name := tc.local_bare_fn_key(callee.value) {
				tc.fn_ret_types[call_name] or { tc.resolve_type(body_id) }
			} else {
				tc.resolve_type(body_id)
			}
		} else if call_name := tc.resolved_call_name(body_id) {
			tc.fn_ret_types[call_name] or { tc.resolve_type(body_id) }
		} else {
			tc.resolve_type(body_id)
		}
	} else {
		tc.resolve_type(body_id)
	}
	if (body_type is OptionType || body_type is ResultType)
		&& expected_fn.return_type !is OptionType && expected_fn.return_type !is ResultType
		&& !tc.type_compatible(body_type, expected_fn.return_type) {
		tc.record_error_at(.return_mismatch, 'cannot use `${body_type.name()}` as type `${expected_fn.return_type.name()}` in return argument', body_id, tc.a.node(body_id).pos)
	}
	tc.pop_scope()
	$if ownership ? {
		tc.ownership_end_fn()
	}
	tc.fn_context = saved_fn_context
}

fn (tc &TypeChecker) lambda_invalid_value_name(id flat.NodeId) ?string {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind == .ident && tc.errors.any(it.node == id && it.kind == .unknown_ident
		&& (it.msg.starts_with('undefined ident')
			|| it.msg.starts_with('undefined variable'))) {
		return node.value
	}
	for i in 0 .. node.children_count {
		if name := tc.lambda_invalid_value_name(tc.a.child(node, i)) {
			return name
		}
	}
	return none
}

fn (tc &TypeChecker) lambda_is_uncontextualized_if_branch_value(id flat.NodeId) bool {
	mut branch_id := tc.direct_parent_id(id)
	if !tc.valid_node_id(branch_id) {
		return false
	}
	mut branch := tc.a.node(branch_id)
	if branch.kind == .expr_stmt {
		branch_id = tc.direct_parent_id(branch_id)
		if !tc.valid_node_id(branch_id) {
			return false
		}
		branch = tc.a.node(branch_id)
	}
	if branch.kind != .block {
		return false
	}
	if_id := tc.direct_parent_id(branch_id)
	if !tc.valid_node_id(if_id) {
		return false
	}
	if_node := tc.a.node(if_id)
	return if_node.kind == .if_expr && if_node.children_count > 1
		&& tc.a.child(if_node, 1) == branch_id
}

fn (mut tc TypeChecker) lambda_expected_fn_type(id flat.NodeId) FnType {
	if expected := tc.expected_context_for_expr(id) {
		if fn_typ := fn_type_from_type(expected) {
			return fn_typ
		}
	}
	parent_id := tc.direct_parent_id(id)
	if tc.valid_node_id(parent_id) {
		parent := tc.a.node(parent_id)
		if parent.kind == .call {
			callee := tc.a.child_node(parent, 0)
			if callee.kind == .selector && callee.value == 'map' && callee.children_count > 0 {
				receiver_type := unwrap_pointer(tc.resolve_type(tc.a.child(callee, 0)))
				if elem_type := array_like_elem_type(receiver_type) {
					return tc.fn_type([elem_type], tc.intern_type_reference(unknown_type('inferred array map lambda return type')), []bool{})
				}
			}
			if info := tc.resolve_call_info(parent_id, *parent) {
				for i in 1 .. parent.children_count {
					if tc.call_arg_value(tc.a.child(parent, i)) != id {
						continue
					}
					param_idx := i - 1 + if info.has_receiver { 1 } else { 0 }
					if param_idx >= 0 && param_idx < info.params.len {
						if fn_typ := fn_type_from_type(info.params[param_idx]) {
							return fn_typ
						}
					}
				}
			}
		}
	}
	return tc.fn_type([]Type{}, tc.intern_type_reference(unknown_type('unknown lambda return type')), []bool{})
}

// check_block validates check block state for types.
fn (mut tc TypeChecker) check_block(id flat.NodeId, node flat.Node) {
	tc.push_scope()
	is_unsafe := node.value == 'unsafe'
	if is_unsafe {
		tc.unsafe_depth++
	}
	$if ownership ? {
		tc.ownership_mark_scope_node(id)
	}
	if node.value == 'comma_exprs' {
		is_statement := tc.is_statement_node(id)
		mut first_void_value_id := flat.NodeId(-1)
		mut last_value_is_void := false
		for i in 0 .. node.children_count {
			stmt_id := tc.a.child(&node, i)
			if is_statement {
				tc.check_stmt_node(stmt_id)
			} else {
				tc.check_node(stmt_id)
			}
			stmt := tc.a.node(stmt_id)
			value_id := if stmt.kind == .expr_stmt && stmt.children_count == 1 {
				tc.a.child(stmt, 0)
			} else {
				stmt_id
			}
			value_is_void := unalias_type(tc.resolve_type(value_id)) is Void
			if value_is_void && int(first_void_value_id) < 0 {
				first_void_value_id = value_id
			}
			last_value_is_void = value_is_void
		}
		if int(first_void_value_id) >= 0 && (!is_statement || last_value_is_void) {
			value := tc.a.node(first_void_value_id)
			tc.record_error_at(.return_mismatch, 'type `void` cannot be used in multi-return', first_void_value_id, value.pos)
		}
	} else {
		value_tail := (is_unsafe && !tc.is_statement_node(id))
			|| tc.block_is_comptime_expression_value(id)
		tc.check_statement_sequence(node, 0, value_tail)
		if value_tail && node.children_count > 0 {
			// Preserve lexical smartcasts on expression-block tails. The parser's
			// block annotation can still carry the source sum type (`unsafe { expr }`),
			// but a declaration inside `if expr is Variant` must infer `Variant`.
			tc.register_synth_type(id, tc.branch_tail_type(id))
		}
	}
	if is_unsafe && tc.unsafe_depth > 0 {
		tc.unsafe_depth--
	}
	tc.pop_scope()
}

fn (tc &TypeChecker) block_is_comptime_expression_value(id flat.NodeId) bool {
	parent_id := tc.direct_parent_id(id)
	if !tc.valid_node_id(parent_id) {
		return false
	}
	parent := tc.a.node(parent_id)
	if parent.kind in [.decl_assign, .assign, .selector_assign, .index_assign, .return_stmt] {
		return true
	}
	return parent.kind == .comptime_if && !tc.is_statement_node(parent_id)
}

// check_for_stmt validates check for stmt state for types.
fn (mut tc TypeChecker) check_for_stmt(id flat.NodeId, node flat.Node) {
	tc.push_scope()
	$if ownership ? {
		if node.children_count > 0 {
			init_id := tc.a.child(&node, 0)
			if int(init_id) >= 0 && tc.a.nodes[int(init_id)].kind != .empty {
				tc.ownership_mark_scope_node(init_id)
			}
		}
	}
	if node.children_count > 0 {
		init_id := tc.a.child(&node, 0)
		if int(init_id) >= 0 {
			tc.check_node(init_id)
		}
	}
	if node.children_count > 1 {
		cond_id := tc.a.child(&node, 1)
		if int(cond_id) >= 0 {
			tc.check_for_condition(cond_id, node)
		}
	}
	mut saved_smartcasts := map[string]Type{}
	mut has_cond_smartcasts := false
	if node.children_count > 1 {
		cond_id := tc.a.child(&node, 1)
		smartcasts := tc.extract_smartcasts(cond_id)
		if smartcasts.len > 0 {
			saved_smartcasts = clone_smartcasts(tc.smartcasts)
			has_cond_smartcasts = true
			for sc in smartcasts {
				if valid_string_data(sc.name) {
					tc.smartcasts[sc.name] = sc.typ
				}
			}
		}
	}
	// Keep the decision even if the post statement later invalidates a condition alias.
	if tc.comptime_static_depth > 0 && tc.cur_comptime_variant_loop_vars.len > 0 {
		tc.fn_context.preflight_option_layers[id] = PreflightOptionLayer{
			restores_smartcasts: has_cond_smartcasts
		}
	}
	unsafe_alias_base := tc.fn_context.unsafe_reference_alias_owners.clone()
	pointer_alias_base := snapshot_pointer_binding_value_keys(tc.fn_context.pointer_binding_value_keys)
	loop_may_skip_body := node.children_count > 1 && tc.a.child_node(&node, 1).kind != .empty
	// Lock facts are function-wide: the body may run zero times, so only
	// locks held both before the loop and after the body survive.
	loop_mutex_base_locks, loop_mutex_base_modes := tc.snapshot_held_mutex_locks()
	$if ownership ? {
		if node.children_count > 2 {
			post_id := tc.a.child(&node, 2)
			if int(post_id) >= 0 {
				if has_cond_smartcasts {
					body_smartcasts := clone_smartcasts(tc.smartcasts)
					tc.smartcasts = clone_smartcasts(saved_smartcasts)
					tc.ownership_begin_suppressed_checks()
					tc.check_node(post_id)
					tc.ownership_end_suppressed_checks()
					tc.smartcasts = clone_smartcasts(body_smartcasts)
				} else {
					tc.ownership_begin_suppressed_checks()
					tc.check_node(post_id)
					tc.ownership_end_suppressed_checks()
				}
			}
		}
		tc.ownership_begin_loop_branch_group()
	} $else {
		if node.children_count > 2 {
			post_id := tc.a.child(&node, 2)
			if int(post_id) >= 0 {
				if has_cond_smartcasts {
					body_smartcasts := clone_smartcasts(tc.smartcasts)
					tc.smartcasts = clone_smartcasts(saved_smartcasts)
					tc.check_node(post_id)
					tc.smartcasts = clone_smartcasts(body_smartcasts)
				} else {
					tc.check_node(post_id)
				}
			}
		}
	}
	unsafe_alias_post := tc.fn_context.unsafe_reference_alias_owners.clone()
	pointer_alias_post := snapshot_pointer_binding_value_keys(tc.fn_context.pointer_binding_value_keys)
	tc.fn_context.unsafe_reference_alias_owners = unsafe_alias_base.clone()
	tc.fn_context.pointer_binding_value_keys = snapshot_pointer_binding_value_keys(pointer_alias_base)
	tc.fn_context.unsafe_alias_break_states << []map[string]bool{}
	tc.fn_context.pointer_alias_break_states << []map[string][]string{}
	tc.fn_context.pointer_alias_continue_states << []map[string][]string{}
	mut sequence_exited := false
	mut unreachable_id := flat.empty_node
	for i in 3 .. node.children_count {
		child_id := tc.a.child(&node, i)
		child := tc.a.node(child_id)
		if child.kind == .label_stmt {
			sequence_exited = false
			unreachable_id = flat.empty_node
		} else if sequence_exited && !tc.valid_node_id(unreachable_id) {
			unreachable_id = child_id
		}
		tc.check_stmt_node(child_id)
		tc.apply_post_if_exit_smartcasts(child_id)
		tc.apply_post_assert_smartcasts(child_id)
		if tc.statement_exits_sequence(child_id, child) {
			sequence_exited = true
		}
	}
	unsafe_alias_break_states := tc.take_unsafe_reference_alias_loop_break_states()
	pointer_alias_break_states := tc.take_pointer_binding_loop_break_states()
	pointer_alias_continue_states := tc.take_pointer_binding_loop_continue_states()
	unsafe_alias_body := tc.fn_context.unsafe_reference_alias_owners.clone()
	pointer_alias_body := snapshot_pointer_binding_value_keys(tc.fn_context.pointer_binding_value_keys)
	if tc.valid_node_id(unreachable_id) && tc.should_diagnose(unreachable_id) {
		tc.record_error_at(.return_mismatch, 'unreachable code', unreachable_id, tc.unreachable_statement_diagnostic_pos(unreachable_id))
	}
	$if ownership ? {
		body_reaches_post := tc.ownership_statement_sequence_can_reach_loop_post(node, 3)
		tc.ownership_record_current_loop_iteration_drops(true)
		if node.children_count > 2 {
			post_id := tc.a.child(&node, 2)
			if int(post_id) >= 0 {
				post_frame := tc.ownership_snapshot_frame()
				tc.check_node(post_id)
				if !body_reaches_post {
					tc.ownership_restore_frame(post_frame)
				}
			}
			tc.ownership_apply_loop_continue_snapshots(post_id)
		} else {
			tc.ownership_merge_loop_continue_snapshots()
		}
		if body_reaches_post {
			tc.ownership_end_loop_branch(node, 3)
		}
		if loop_may_skip_body {
			tc.ownership_add_branch_group_base()
		}
		tc.ownership_end_branch_group()
	}
	body_may_break := tc.unsafe_alias_statement_sequence_may_break(node, 3)
	body_reaches_post := tc.unsafe_alias_statement_sequence_can_reach_loop_post(node, 3)
	mut unsafe_alias_paths := []map[string]bool{}
	mut pointer_alias_paths := []map[string][]string{}
	if loop_may_skip_body {
		unsafe_alias_paths << unsafe_alias_base
		pointer_alias_paths << snapshot_pointer_binding_value_keys(pointer_alias_base)
	}
	if unsafe_alias_break_states.len > 0 {
		for state in unsafe_alias_break_states {
			unsafe_alias_paths << state.clone()
		}
	} else if body_may_break {
		unsafe_alias_paths << unsafe_alias_body
	}
	if pointer_alias_break_states.len > 0 {
		for state in pointer_alias_break_states {
			pointer_alias_paths << snapshot_pointer_binding_value_keys(state)
		}
	} else if body_may_break {
		pointer_alias_paths << snapshot_pointer_binding_value_keys(pointer_alias_body)
	}
	if loop_may_skip_body || body_may_break {
		for state in pointer_alias_continue_states {
			pointer_alias_paths << tc.pointer_binding_state_after_loop_post(node, state, pointer_alias_base, pointer_alias_post, has_cond_smartcasts, saved_smartcasts)
		}
	}
	if body_reaches_post && (loop_may_skip_body || body_may_break) {
		unsafe_alias_paths << apply_unsafe_reference_alias_state_delta(unsafe_alias_base, unsafe_alias_post, unsafe_alias_body)
		pointer_alias_paths << tc.pointer_binding_state_after_loop_post(node, pointer_alias_body, pointer_alias_base, pointer_alias_post, has_cond_smartcasts, saved_smartcasts)
	}
	if unsafe_alias_paths.len == 0 {
		unsafe_alias_paths << unsafe_alias_base
	}
	if pointer_alias_paths.len == 0 {
		pointer_alias_paths << snapshot_pointer_binding_value_keys(pointer_alias_base)
	}
	tc.fn_context.unsafe_reference_alias_owners = intersect_unsafe_reference_alias_states(unsafe_alias_paths, unsafe_alias_base)
	tc.fn_context.pointer_binding_value_keys = merge_pointer_binding_snapshots(pointer_alias_paths, pointer_alias_base)
	loop_mutex_body_locks, loop_mutex_body_modes := tc.snapshot_held_mutex_locks()
	tc.intersect_held_mutex_locks(loop_mutex_base_locks, loop_mutex_base_modes, loop_mutex_body_locks,
		loop_mutex_body_modes)
	if has_cond_smartcasts {
		tc.smartcasts = clone_smartcasts(saved_smartcasts)
	}
	tc.pop_scope()
}

fn (mut tc TypeChecker) record_unsafe_reference_alias_loop_break_state() {
	tc.record_unsafe_reference_alias_loop_break_state_at_depth(0)
}

fn (mut tc TypeChecker) record_unsafe_reference_alias_loop_break_state_at_depth(depth int) {
	index := tc.fn_context.unsafe_alias_break_states.len - 1 - depth
	if index < 0 {
		return
	}
	tc.fn_context.unsafe_alias_break_states[index] << tc.fn_context.unsafe_reference_alias_owners.clone()
}

fn (mut tc TypeChecker) take_unsafe_reference_alias_loop_break_states() []map[string]bool {
	if tc.fn_context.unsafe_alias_break_states.len == 0 {
		return []map[string]bool{}
	}
	index := tc.fn_context.unsafe_alias_break_states.len - 1
	mut result := []map[string]bool{cap: tc.fn_context.unsafe_alias_break_states[index].len}
	for state in tc.fn_context.unsafe_alias_break_states[index] {
		result << state.clone()
	}
	tc.fn_context.unsafe_alias_break_states.delete_last()
	return result
}

fn (mut tc TypeChecker) record_pointer_binding_loop_break_state() {
	tc.record_pointer_binding_loop_break_state_at_depth(0)
}

fn (mut tc TypeChecker) record_pointer_binding_loop_break_state_at_depth(depth int) {
	index := tc.fn_context.pointer_alias_break_states.len - 1 - depth
	if index < 0 {
		return
	}
	tc.fn_context.pointer_alias_break_states[index] << snapshot_pointer_binding_value_keys(tc.fn_context.pointer_binding_value_keys)
}

fn (mut tc TypeChecker) take_pointer_binding_loop_break_states() []map[string][]string {
	if tc.fn_context.pointer_alias_break_states.len == 0 {
		return []map[string][]string{}
	}
	index := tc.fn_context.pointer_alias_break_states.len - 1
	mut result := []map[string][]string{cap: tc.fn_context.pointer_alias_break_states[index].len}
	for state in tc.fn_context.pointer_alias_break_states[index] {
		result << snapshot_pointer_binding_value_keys(state)
	}
	tc.fn_context.pointer_alias_break_states.delete_last()
	return result
}

fn (mut tc TypeChecker) record_pointer_binding_loop_continue_state() {
	tc.record_pointer_binding_loop_continue_state_at_depth(0)
}

fn (mut tc TypeChecker) record_pointer_binding_loop_continue_state_at_depth(depth int) {
	index := tc.fn_context.pointer_alias_continue_states.len - 1 - depth
	if index < 0 {
		return
	}
	tc.fn_context.pointer_alias_continue_states[index] << snapshot_pointer_binding_value_keys(tc.fn_context.pointer_binding_value_keys)
}

fn (mut tc TypeChecker) take_pointer_binding_loop_continue_states() []map[string][]string {
	if tc.fn_context.pointer_alias_continue_states.len == 0 {
		return []map[string][]string{}
	}
	index := tc.fn_context.pointer_alias_continue_states.len - 1
	mut result := []map[string][]string{cap: tc.fn_context.pointer_alias_continue_states[index].len}
	for state in tc.fn_context.pointer_alias_continue_states[index] {
		result << snapshot_pointer_binding_value_keys(state)
	}
	tc.fn_context.pointer_alias_continue_states.delete_last()
	return result
}

fn (tc &TypeChecker) unsafe_alias_statement_sequence_may_break(node flat.Node, body_start int) bool {
	for i in body_start .. node.children_count {
		if tc.unsafe_alias_stmt_may_break(tc.a.child(&node, i)) {
			return true
		}
		if tc.unsafe_alias_stmt_definitely_exits_before_loop_post(tc.a.child(&node, i)) {
			return false
		}
	}
	return false
}

fn (tc &TypeChecker) unsafe_alias_stmt_may_break(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	match node.kind {
		.break_stmt {
			return true
		}
		.for_stmt, .for_in_stmt, .fn_literal, .lambda_expr {
			return false
		}
		.block {
			return tc.unsafe_alias_statement_sequence_may_break(*node, 0)
		}
		.if_expr {
			for i in 1 .. node.children_count {
				if tc.unsafe_alias_stmt_may_break(tc.a.child(node, i)) {
					return true
				}
			}
			return false
		}
		.match_stmt {
			for i in 1 .. node.children_count {
				branch := tc.a.child_node(node, i)
				if branch.kind == .match_branch && tc.unsafe_alias_match_branch_may_break(*branch) {
					return true
				}
			}
			return false
		}
		else {}
	}
	for i in 0 .. node.children_count {
		if tc.unsafe_alias_stmt_may_break(tc.a.child(node, i)) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) unsafe_alias_statement_sequence_can_reach_loop_post(node flat.Node, body_start int) bool {
	for i in body_start .. node.children_count {
		if tc.unsafe_alias_stmt_definitely_exits_before_loop_post(tc.a.child(&node, i)) {
			return false
		}
	}
	return true
}

fn (tc &TypeChecker) unsafe_alias_stmt_definitely_exits_before_loop_post(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	match node.kind {
		.break_stmt, .return_stmt {
			return true
		}
		.continue_stmt, .for_stmt, .for_in_stmt, .fn_literal, .lambda_expr {
			return false
		}
		.block {
			return !tc.unsafe_alias_statement_sequence_can_reach_loop_post(*node, 0)
		}
		.if_expr {
			if node.children_count < 3 {
				return false
			}
			return tc.unsafe_alias_stmt_definitely_exits_before_loop_post(tc.a.child(node, 1))
				&& tc.unsafe_alias_stmt_definitely_exits_before_loop_post(tc.a.child(node, 2))
		}
		.match_stmt {
			if node.children_count < 2 || !tc.match_has_else_or_exhaustive_coverage(*node) {
				return false
			}
			for i in 1 .. node.children_count {
				branch := tc.a.child_node(node, i)
				if branch.kind != .match_branch
					|| !tc.unsafe_alias_match_branch_definitely_exits_before_loop_post(*branch) {
					return false
				}
			}
			return true
		}
		else {}
	}
	return false
}

fn (tc &TypeChecker) unsafe_alias_match_branch_may_break(branch flat.Node) bool {
	body_start := if branch.value == 'else' { 0 } else { branch.value.int() }
	return tc.unsafe_alias_statement_sequence_may_break(branch, body_start)
}

fn (tc &TypeChecker) unsafe_alias_match_branch_definitely_exits_before_loop_post(branch flat.Node) bool {
	body_start := if branch.value == 'else' { 0 } else { branch.value.int() }
	return !tc.unsafe_alias_statement_sequence_can_reach_loop_post(branch, body_start)
}

fn (mut tc TypeChecker) check_lock_expr(id flat.NodeId, node flat.Node) {
	if node.children_count == 0 {
		return
	}
	if tc.lock_depth > 0 {
		tc.record_error_at(.assignment_mismatch, 'nested `lock`/`rlock` not allowed', id, tc.lock_keyword_diagnostic_pos(node))
	}
	mut locked_names := []string{}
	mut locked_base_keys := []string{}
	// Snapshot the mutex facts: the block exit below unwinds only the lexical
	// lock contributions of this block, retaining unrelated explicit-mutex
	// changes the body made (e.g. an `unlock()` of a mutex held before the
	// block must still be visible after it).
	saved_mutex_locks, _ := tc.snapshot_held_mutex_locks()
	mut pushed_mutex_keys := []string{}
	for i in 0 .. node.children_count - 1 {
		object_id := tc.a.child(&node, i)
		object := tc.a.node(object_id)
		mode := tc.lock_object_mode(node, i)
		tc.check_node(object_id)
		is_shared := tc.expr_is_shared_arg(object_id)
		is_mutex := !is_shared && tc.is_mutex_lock_object(object_id)
		if !is_shared && !is_mutex {
			object_type := if object.kind == .ident { 'variable' } else { 'struct element' }
			tc.record_error_at(.assignment_mismatch, '`${tc.source_text_for_node(object_id)}` must be declared as `shared` ${object_type} to be locked', object_id, object.pos)
		}
		if is_shared {
			if unstable_id := tc.lock_object_unstable_dependency(object_id) {
				tc.record_error_at(.assignment_mismatch, 'cannot lock `${tc.source_text_for_node(object_id)}`: selector bases and indices must be stable expressions', unstable_id, tc.a.node(unstable_id).pos)
			}
		}
		if is_mutex {
			if unstable_id := tc.lock_object_unstable_dependency(object_id) {
				tc.record_error_at(.assignment_mismatch, 'cannot lock `${tc.source_text_for_node(object_id)}`: selector bases and indices must be stable expressions', unstable_id, tc.a.node(unstable_id).pos)
			}
		}
		lock_name := tc.shared_lock_key(object_id)
		if is_shared && lock_name.len > 0 {
			existing_modes := tc.fn_context.locked_shared_modes[lock_name] or { []u8{} }
			if existing_modes.len > 0 {
				message := if existing_modes.last() == `r` {
					'`${lock_name}` is already read-locked'
				} else {
					'`${lock_name}` is already locked'
				}
				tc.record_error_at(.assignment_mismatch, message, object_id, object.pos)
			}
			mut modes := existing_modes.clone()
			modes << mode
			tc.fn_context.locked_shared_modes[lock_name] = modes
			tc.fn_context.locked_shared_names[lock_name]++
			locked_names << lock_name
			tc.record_locked_shared_base_keys(object_id, lock_name, mut locked_base_keys)
		}
		if is_mutex {
			mutex_key := tc.guarded_lock_identity_key(object_id)
			if mutex_key.len > 0 {
				if (tc.fn_context.held_mutex_locks[mutex_key] or { 0 }) > 0 {
					tc.record_error_at(.assignment_mismatch, '`${tc.source_text_for_node(object_id)}` is already locked',
						object_id, object.pos)
				} else {
					// Plain `sync.Mutex`/`sync.RwMutex` values have no C
					// lowering for `lock` blocks yet (`&s.mu->mtx` does not
					// compile). Keep the diagnostic until the backend
					// supports it; runtime code must use the method form.
					// The guard is still tracked for the body so only this
					// diagnostic fires, not a cascade of missing-lock errors.
					keyword := if node.value == 'rlock' { '`rlock`' } else { '`lock`' }
					suggestion := if node.value == 'rlock' {
						'use `s.mu.rlock()`/`s.mu.runlock()` instead'
					} else {
						'use `s.mu.lock()`/`s.mu.unlock()` instead'
					}
					tc.record_error_at(.assignment_mismatch, '${keyword} blocks are not supported for `sync.Mutex`/`sync.RwMutex` values yet; ${suggestion}',
						object_id, object.pos)
					tc.push_held_mutex_lock(mutex_key, mode)
					pushed_mutex_keys << mutex_key
				}
			}
		}
	}
	tc.lock_depth++
	tc.check_stmt_node(tc.a.child(&node, node.children_count - 1))
	tc.lock_depth--
	for name in locked_names {
		tc.fn_context.locked_shared_names[name]--
		mut modes := (tc.fn_context.locked_shared_modes[name] or { []u8{} }).clone()
		if modes.len > 0 {
			modes.delete_last()
		}
		if modes.len == 0 {
			tc.fn_context.locked_shared_modes.delete(name)
		} else {
			tc.fn_context.locked_shared_modes[name] = modes
		}
	}
	for key in locked_base_keys {
		tc.fn_context.locked_shared_base_names.delete(key)
	}
	// Unwind only what this block acquired: for each lexical mutex push, pop
	// down to the entry count. Body changes to unrelated mutexes (including
	// releasing a mutex held before the block) are retained instead of being
	// resurrected by a whole-snapshot restore.
	for key in pushed_mutex_keys {
		saved := saved_mutex_locks[key] or { 0 }
		for (tc.fn_context.held_mutex_locks[key] or { 0 }) > saved {
			if !tc.pop_held_mutex_lock(key) {
				break
			}
		}
	}
}

fn (tc &TypeChecker) lock_object_unstable_dependency(id flat.NodeId) ?flat.NodeId {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind == .call {
		return id
	}
	if node.kind == .index && node.children_count > 0 {
		base_id := tc.a.child(node, 0)
		base_type := tc.cached_expr_type(base_id) or { tc.resolve_type(base_id) }
		if _ := tc.index_overload_call_info(base_type, false) {
			return id
		}
	}
	for i in 0 .. node.children_count {
		if unstable_id := tc.lock_object_unstable_dependency(tc.a.child(node, i)) {
			return unstable_id
		}
	}
	return none
}

fn (mut tc TypeChecker) record_locked_shared_base_keys(id flat.NodeId, lock_name string, mut added_keys []string) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.node(id)
	if node.kind == .selector && node.children_count > 0 {
		tc.record_locked_shared_dependency_keys(tc.a.child(node, 0), lock_name, mut added_keys)
	}
}

fn (mut tc TypeChecker) record_locked_shared_dependency_keys(id flat.NodeId, lock_name string, mut added_keys []string) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.node(id)
	key := tc.expr_key(id)
	alias_key := tc.locked_shared_base_alias_key(id)
	mut dependency_keys := [key, alias_key]
	dependency_keys << tc.locked_shared_base_owner_alias_keys(id)
	if node.kind == .ident {
		if owner := tc.cur_scope.lookup_owner_id(node.name_id()) {
			storage_key := owner.storage_key()
			if storage_key.len > 0 {
				dependency_keys << locked_shared_storage_key(storage_key)
			}
		}
	}
	for dependency_key in dependency_keys {
		if dependency_key.len > 0 && dependency_key !in tc.fn_context.locked_shared_base_names {
			tc.fn_context.locked_shared_base_names[dependency_key] = lock_name
			added_keys << dependency_key
		}
	}
	match node.kind {
		.selector {
			if node.children_count > 0 {
				tc.record_locked_shared_dependency_keys(tc.a.child(node, 0), lock_name, mut added_keys)
			}
		}
		.index {
			for i in 0 .. int_min(node.children_count, 2) {
				tc.record_locked_shared_dependency_keys(tc.a.child(node, i), lock_name, mut added_keys)
			}
		}
		.paren, .prefix {
			if node.children_count > 0 {
				tc.record_locked_shared_dependency_keys(tc.a.child(node, 0), lock_name, mut added_keys)
			}
		}
		else {
			for i in 0 .. node.children_count {
				tc.record_locked_shared_dependency_keys(tc.a.child(node, i), lock_name, mut added_keys)
			}
		}
	}
}

fn (tc &TypeChecker) locked_shared_base_alias_key(id flat.NodeId) string {
	return tc.locked_shared_base_path_key(id)
}

fn locked_shared_index_key(node flat.Node) string {
	if node.kind == .int_literal {
		if value := v_int_literal_value(node.value) {
			return value.str()
		}
	}
	if node.kind == .enum_val {
		return node.value
	}
	return '*'
}

fn (tc &TypeChecker) locked_shared_selector_suffix(base_id flat.NodeId, field_name string) string {
	base_type := unalias_and_unwrap_pointer_type(tc.cached_expr_type(base_id) or {
		tc.resolve_type(base_id)
	})
	mut suffix := ''
	if base_type is Struct {
		mut seen := map[u32]bool{}
		if path := tc.locked_shared_struct_field_path(base_type.source_type_id(), field_name, mut seen) {
			for field in path {
				suffix += '.${field.name}'
			}
		}
	}
	return '${suffix}.${field_name}'
}

fn (tc &TypeChecker) locked_shared_struct_field_path(struct_name_id u32, field_name string, mut seen map[u32]bool) ?[]StructField {
	if struct_name_id in seen {
		return none
	}
	seen[struct_name_id] = true
	fields := tc.structs[struct_name_id] or { return none }
	for field in fields {
		if field.name == field_name {
			return []StructField{}
		}
	}
	for field in fields {
		embedded_type := embedded_field_type(field) or { continue }
		clean_embedded_type := unalias_and_unwrap_pointer_type(embedded_type)
		if clean_embedded_type is Struct {
			if path := tc.locked_shared_struct_field_path(clean_embedded_type.source_type_id(), field_name, mut seen) {
				mut result := []StructField{cap: path.len + 1}
				result << field
				result << path
				return result
			}
		}
	}
	return none
}

fn (tc &TypeChecker) locked_shared_base_path_key(id flat.NodeId) string {
	if !tc.valid_node_id(id) {
		return ''
	}
	node := tc.a.node(id)
	match node.kind {
		.ident {
			return node.value
		}
		.selector {
			if node.children_count == 0 {
				return ''
			}
			base_id := tc.a.child(node, 0)
			base := tc.locked_shared_base_path_key(base_id)
			if base.len > 0 && node.value.len > 0 {
				return '${base}${tc.locked_shared_selector_suffix(base_id, node.value)}'
			}
		}
		.index {
			if node.children_count < 2 {
				return ''
			}
			base := tc.locked_shared_base_path_key(tc.a.child(node, 0))
			if base.len == 0 {
				return ''
			}
			index_id := tc.unwrap_paren_expr_id(tc.a.child(node, 1))
			index_node := tc.a.node(index_id)
			index_key := locked_shared_index_key(index_node)
			return '${base}[${index_key}]'
		}
		.paren, .prefix {
			if node.children_count > 0 {
				return tc.locked_shared_base_path_key(tc.a.child(node, 0))
			}
		}
		else {}
	}
	return ''
}

fn (tc &TypeChecker) locked_shared_base_owner_alias_keys(id flat.NodeId) []string {
	if !tc.valid_node_id(id) {
		return []string{}
	}
	node := tc.a.node(id)
	match node.kind {
		.ident {
			owner := tc.cur_scope.lookup_owner_id(node.name_id()) or { return []string{} }
			mut keys := []string{}
			for value_key in tc.pointer_binding_ident_values(owner, tc.fn_context.pointer_binding_value_keys) {
				if value_key.len > 0 {
					keys << '@owner:${value_key}'
				}
			}
			return keys
		}
		.selector {
			if node.children_count == 0 || node.value.len == 0 {
				return []string{}
			}
			base_id := tc.a.child(node, 0)
			suffix := tc.locked_shared_selector_suffix(base_id, node.value)
			mut keys := []string{}
			for base in tc.locked_shared_base_owner_alias_keys_for_base(base_id) {
				keys << '${base}${suffix}'
			}
			return keys
		}
		.index {
			if node.children_count < 2 {
				return []string{}
			}
			index_id := tc.unwrap_paren_expr_id(tc.a.child(node, 1))
			index_node := tc.a.node(index_id)
			index_key := locked_shared_index_key(index_node)
			mut keys := []string{}
			for base in tc.locked_shared_base_owner_alias_keys_for_base(tc.a.child(node, 0)) {
				keys << '${base}[${index_key}]'
			}
			return keys
		}
		.paren, .prefix {
			if node.children_count > 0 {
				return tc.locked_shared_base_owner_alias_keys(tc.a.child(node, 0))
			}
		}
		else {}
	}
	return []string{}
}

fn (tc &TypeChecker) locked_shared_base_owner_alias_keys_for_base(id flat.NodeId) []string {
	clean_id := tc.unwrap_paren_expr_id(id)
	if !tc.valid_node_id(clean_id) {
		return []string{}
	}
	node := tc.a.node(clean_id)
	if node.kind != .ident {
		base_type := tc.cached_expr_type(clean_id) or { tc.resolve_type(clean_id) }
		if unalias_type(base_type) is Pointer {
			boundary_key := pointer_binding_unknown_value('@node:${int(clean_id)}')
			return [
				'@owner:${boundary_key}',
			]
		}
	}
	return tc.locked_shared_base_owner_alias_keys(clean_id)
}

fn locked_shared_base_keys_may_alias(left string, right string) bool {
	if left == '' || right == '' {
		return false
	}
	unknown_owner_prefix := '@owner:${pointer_binding_unknown_value_prefix}'
	parameter_owner_prefix := '@owner:${pointer_binding_parameter_value_prefix}'
	global_owner_prefix := '@owner:${pointer_binding_global_value_prefix}'
	left_unknown := left.starts_with(unknown_owner_prefix)
	right_unknown := right.starts_with(unknown_owner_prefix)
	left_parameter := left.starts_with(parameter_owner_prefix)
	right_parameter := right.starts_with(parameter_owner_prefix)
	left_global := left.starts_with(global_owner_prefix)
	right_global := right.starts_with(global_owner_prefix)
	if left_unknown || right_unknown
		|| (left_parameter && (right_parameter || right_global))
		|| (right_parameter && left_global) || (left_global && right_global) {
		left_suffix := locked_shared_owner_path_suffix(left) or { return false }
		right_suffix := locked_shared_owner_path_suffix(right) or { return false }
		return locked_shared_base_keys_may_alias('@path${left_suffix}', '@path${right_suffix}')
	}
	if left_parameter || right_parameter {
		return false
	}
	mut left_pos := 0
	mut right_pos := 0
	for left_pos < left.len && right_pos < right.len {
		if left[left_pos] == `[` && right[right_pos] == `[` {
			mut left_end := left_pos + 1
			for left_end < left.len && left[left_end] != `]` {
				left_end++
			}
			mut right_end := right_pos + 1
			for right_end < right.len && right[right_end] != `]` {
				right_end++
			}
			if left_end >= left.len || right_end >= right.len {
				return false
			}
			left_index := left[left_pos + 1..left_end]
			right_index := right[right_pos + 1..right_end]
			if left_index != '*' && right_index != '*' && left_index != right_index {
				return false
			}
			left_pos = left_end + 1
			right_pos = right_end + 1
			continue
		}
		if left[left_pos] != right[right_pos] {
			return false
		}
		left_pos++
		right_pos++
	}
	return left_pos == left.len && right_pos == right.len
}

fn locked_shared_owner_path_suffix(key string) ?string {
	if !key.starts_with('@owner:') {
		return none
	}
	mut pos := '@owner:'.len
	for pos < key.len && key[pos] !in [`.`, `[`] {
		pos++
	}
	return key[pos..]
}

fn (tc &TypeChecker) shared_lock_key(id flat.NodeId) string {
	if !tc.valid_node_id(id) {
		return ''
	}
	node := tc.a.node(id)
	match node.kind {
		.ident {
			return node.value
		}
		.selector {
			if node.children_count == 0 {
				return node.value
			}
			base := tc.shared_lock_key(tc.a.child(node, 0))
			return if base.len > 0 { '${base}.${node.value}' } else { node.value }
		}
		.paren {
			if node.children_count > 0 {
				return tc.shared_lock_key(tc.a.child(node, 0))
			}
		}
		.prefix {
			if node.value == 'shared' && node.children_count > 0 {
				return tc.shared_lock_key(tc.a.child(node, 0))
			}
		}
		else {}
	}
	return tc.source_text_for_node(id).trim_space()
}

fn (tc &TypeChecker) lock_object_mode(node flat.Node, index int) u8 {
	if node.value == 'rlock' {
		return `r`
	}
	if node.value.starts_with('lock_modes:') {
		modes := node.value['lock_modes:'.len..]
		if index < modes.len {
			return modes[index]
		}
	}
	return `w`
}

fn (tc &TypeChecker) lock_keyword_diagnostic_pos(node flat.Node) token.Pos {
	if node.children_count == 0 {
		return node.pos
	}
	object := tc.a.child_node(&node, 0)
	file := tc.a.source_files[object.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	line_start := if relative := source[..int_min(object.pos.offset, source.len)].last_index('\n') {
		relative + 1
	} else {
		0
	}
	keyword := if node.value == 'rlock' { 'rlock' } else { 'lock' }
	if relative := source[line_start..int_min(object.pos.offset, source.len)].last_index(keyword) {
		start := line_start + relative
		return token.new_span(object.pos.id, start, start + keyword.len)
	}
	return node.pos
}

// check_for_in_stmt validates check for in stmt state for types.
@[direct_array_access]
fn (mut tc TypeChecker) check_for_in_stmt(node flat.Node) {
	header := node.value.int()
	if header < 3 || node.children_count < 3 {
		return
	}
	tc.push_scope()
	key_id := tc.a.child(&node, 0)
	val_id := tc.a.child(&node, 1)
	container_id := tc.a.child(&node, 2)
	has_val := int(val_id) >= 0
	mut_binding_id := if has_val { val_id } else { key_id }
	mut mut_binding_name := ''
	mut had_mut_base := false
	mut saved_mut_base := builtin_void_type
	mut had_mut_owner := false
	mut saved_mut_owner := ScopeBindingOwner{}
	if node.op == .amp && tc.valid_node_id(mut_binding_id) {
		binding := tc.a.node(mut_binding_id)
		if binding.kind == .ident {
			mut_binding_name = binding.value
			if base := tc.fn_context.mut_param_base_types[mut_binding_name] {
				had_mut_base = true
				saved_mut_base = base
			}
			if owner := tc.fn_context.mut_local_owners[mut_binding_name] {
				had_mut_owner = true
				saved_mut_owner = owner
			}
		}
	}
	key_conflicts := tc.check_loop_var_const_conflict(key_id)
	mut val_conflicts := false
	if has_val {
		val_conflicts = tc.check_loop_var_const_conflict(val_id)
	}
	if key_conflicts || val_conflicts {
		tc.pop_scope()
		return
	}
	tc.check_for_in_binding_name(key_id, if has_val { 'key' } else { 'value' })
	if has_val {
		tc.check_for_in_binding_name(val_id, 'value')
	}
	same_low, same_high := tc.check_for_in_same_variable(header, key_id, val_id, container_id, if header == 4 {
		tc.a.child(&node, 3)
	} else {
		flat.NodeId(-1)
	})
	if !same_low && !(header == 3 && same_high) {
		tc.check_node(container_id)
	}
	container_node := tc.a.node(container_id)
	if header == 3 && container_node.kind == .range && container_node.children_count >= 2 {
		tc.check_for_in_range_types(tc.a.child(container_node, 0), tc.a.child(container_node, 1))
	}
	if header == 4 {
		range_end_id := tc.a.child(&node, 3)
		if !same_high {
			tc.check_node(range_end_id)
		}
		tc.check_for_in_range_types(container_id, range_end_id)
		tc.insert_loop_var(key_id, tc.range_loop_var_type(container_id, range_end_id))
	} else {
		raw_container_type := unalias_type(unwrap_pointer(tc.resolve_type(container_id)))
		raw_container_name := tc.resolve_type(container_id).name()
		mut clean := tc.for_in_iterable_type(container_id)
		if raw_container_type is ResultType {
			pos := token.new_span(container_node.pos.id, container_node.pos.offset + 3, container_node.pos.offset + 10)
			tc.record_error_at(.cannot_index, 'for in: cannot index `${raw_container_name}`', container_id, pos)
			clean = unalias_type(unwrap_pointer(raw_container_type.base_type))
		} else if raw_container_type is OptionType {
			option_base := unalias_type(unwrap_pointer(raw_container_type.base_type))
			if option_base !is Array && option_base !is ArrayFixed {
				tc.record_error_at(.cannot_index, 'for in: cannot index `${raw_container_name}`', container_id, container_node.pos)
			}
			clean = option_base
		}
		source_yields_ref := tc.for_in_iterable_yields_ref(container_id)
		yields_ref := node.op == .amp || source_yields_ref
		if same_low && container_node.kind == .range {
			tc.insert_loop_var(key_id, builtin_int_type)
		} else if same_low {
			if has_val {
				tc.record_error_at(.cannot_index, 'for in: cannot index `int`', container_id, tc.node_value_diagnostic_pos(container_id))
				tc.insert_loop_var(key_id, builtin_int_type)
				tc.insert_loop_var(val_id, builtin_void_type)
			} else {
				tc.insert_loop_var(key_id, builtin_void_type)
			}
		} else if clean is Array {
			tc.check_for_in_mutable_container(node, key_id, val_id, container_id, clean)
			elem_type := for_in_ref_binding_type(clean.elem_type, yields_ref)
			if has_val {
				tc.insert_loop_var(key_id, builtin_int_type)
				if node.op == .amp {
					tc.insert_mut_loop_var_with_source(val_id, elem_type, source_yields_ref)
				} else {
					tc.insert_loop_var(val_id, elem_type)
				}
			} else {
				if node.op == .amp {
					tc.insert_mut_loop_var_with_source(key_id, elem_type, source_yields_ref)
				} else {
					tc.insert_loop_var(key_id, elem_type)
				}
			}
		} else if clean is ArrayFixed {
			tc.check_for_in_mutable_container(node, key_id, val_id, container_id, clean)
			elem_type := for_in_ref_binding_type(clean.elem_type, yields_ref)
			if has_val {
				tc.insert_loop_var(key_id, builtin_int_type)
				if node.op == .amp {
					tc.insert_mut_loop_var_with_source(val_id, elem_type, source_yields_ref)
				} else {
					tc.insert_loop_var(val_id, elem_type)
				}
			} else {
				if node.op == .amp {
					tc.insert_mut_loop_var_with_source(key_id, elem_type, source_yields_ref)
				} else {
					tc.insert_loop_var(key_id, elem_type)
				}
			}
		} else if clean is Map {
			tc.check_for_in_mutable_container(node, key_id, val_id, container_id, clean)
			if !has_val {
				tc.record_error_at(.cannot_index, 'declare a key and a value variable when ranging a map: `for key, val in map {`\nuse `_` if you do not need the variable', key_id, tc.node_value_diagnostic_pos(key_id))
			}
			value_type := for_in_ref_binding_type(clean.value_type, yields_ref)
			if has_val {
				tc.insert_loop_var(key_id, clean.key_type)
				if node.op == .amp {
					tc.insert_mut_loop_var_with_source(val_id, value_type, source_yields_ref)
				} else {
					tc.insert_loop_var(val_id, value_type)
				}
			} else {
				if node.op == .amp {
					tc.insert_mut_loop_var_with_source(key_id, value_type, source_yields_ref)
				} else {
					tc.insert_loop_var(key_id, value_type)
				}
			}
		} else if clean is String {
			tc.check_for_in_mutable_container(node, key_id, val_id, container_id, clean)
			if has_val {
				tc.insert_loop_var(key_id, builtin_int_type)
				tc.insert_loop_var(val_id, builtin_u8_type)
			} else {
				tc.insert_loop_var(key_id, builtin_u8_type)
			}
		} else if generic_name := tc.iterator_unbounded_next_generic(clean) {
			tc.record_error_with_details_at(.cannot_index, 'cannot infer from generic type `${flat.source_type_name(generic_name)}`', key_id, tc.node_value_diagnostic_pos(key_id), [
				'type parameters defined by `next()` method should be bounded by method owner type',
			])
			if has_val {
				tc.insert_loop_var(key_id, builtin_int_type)
				tc.insert_loop_var(val_id, unknown_type('unbounded iterator generic'))
			} else {
				tc.insert_loop_var(key_id, unknown_type('unbounded iterator generic'))
			}
		} else if elem_type := tc.iterator_for_in_elem_type(clean) {
			if info := tc.iterator_for_in_next_call_info(clean) {
				if info.is_unsafe_interface_method && tc.unsafe_depth == 0
					&& !tc.current_fn_declared_unsafe() && !tc.node_is_in_translated_file(container_id) {
					tc.record_warning_at(.call_arg_mismatch, 'method `${info.name}` must be called from an `unsafe` block', container_id, container_node.pos)
				}
				symbol_id, _ := tc.intern_symbol(info.name)
				tc.record_direct_dependency(symbol_id)
			}
			if unalias_type(elem_type) is MultiReturn {
				tc.record_error_at(.cannot_index, 'iterator method `next()` must not return multiple values', container_id, container_node.pos)
			}
			if has_val {
				tc.insert_loop_var(key_id, builtin_int_type)
				if node.op == .amp {
					tc.insert_mut_loop_var(val_id, elem_type)
				} else {
					tc.insert_loop_var(val_id, elem_type)
				}
			} else {
				if node.op == .amp {
					tc.insert_mut_loop_var(key_id, elem_type)
				} else {
					tc.insert_loop_var(key_id, elem_type)
				}
			}
		} else {
			container := tc.a.nodes[int(container_id)]
			if container.kind == .range {
				if same_low || same_high {
					tc.insert_loop_var(key_id, builtin_int_type)
				} else {
					tc.insert_loop_var(key_id, tc.range_loop_var_type(tc.a.child(&container, 0), tc.a.child(&container, 1)))
				}
			} else if is_unresolved_name_type(clean) {
				// The container did not resolve, and neither do the values it holds.
				if has_val {
					tc.insert_loop_var(key_id, builtin_int_type)
					if node.op == .amp {
						tc.insert_mut_loop_var(val_id, clean)
					} else {
						tc.insert_loop_var(val_id, clean)
					}
				} else {
					tc.insert_loop_var(key_id, clean)
				}
			} else if (clean is Unknown || clean is Void) && tc.expr_subtree_has_error(container_id) {
				if has_val {
					if container.kind == .selector {
						tc.record_for_in_invalid_selector(container_id, container)
					}
					tc.insert_loop_var(key_id, builtin_int_type)
					if node.op == .amp {
						tc.insert_mut_loop_var(val_id, builtin_void_type)
					} else {
						tc.insert_loop_var(val_id, builtin_void_type)
					}
				} else {
					tc.insert_loop_var(key_id, builtin_void_type)
				}
			} else if tc.should_diagnose(container_id) {
				type_name := if container.kind == .int_literal {
					'int literal'
				} else {
					clean.name()
				}
				tc.record_error(.cannot_index, 'for in: cannot index `${type_name}`', container_id)
				if has_val {
					tc.insert_loop_var(key_id, builtin_int_type)
					if node.op == .amp {
						tc.insert_mut_loop_var(val_id, builtin_void_type)
					} else {
						tc.insert_loop_var(val_id, builtin_void_type)
					}
				} else {
					tc.insert_loop_var(key_id, builtin_void_type)
				}
			}
		}
		$if ownership ? {
			if node.op != .amp {
				tc.check_for_in_binding_clones(clean, key_id, val_id, has_val)
			}
			if clean is Map && tc.for_in_body_contains_map_delete(node, header, container_id) {
				tc.check_map_delete_snapshot_clones(clean, container_id)
			}
		}
	}
	unsafe_alias_base := tc.fn_context.unsafe_reference_alias_owners.clone()
	pointer_alias_base := snapshot_pointer_binding_value_keys(tc.fn_context.pointer_binding_value_keys)
	// Lock facts are function-wide: the body may run zero times, so only
	// locks held both before the loop and after the body survive.
	for_in_mutex_base_locks, for_in_mutex_base_modes := tc.snapshot_held_mutex_locks()
	tc.fn_context.unsafe_alias_break_states << []map[string]bool{}
	tc.fn_context.pointer_alias_break_states << []map[string][]string{}
	tc.fn_context.pointer_alias_continue_states << []map[string][]string{}
	$if ownership ? {
		tc.ownership_begin_loop_branch_group()
		if node.op != .amp {
			tc.ownership_bind_for_in_vars(key_id, val_id, container_id, has_val)
		} else {
			tc.ownership_bind_mut_for_in_var(key_id, val_id, container_id, has_val)
		}
	}
	mut sequence_exited := false
	mut unreachable_id := flat.empty_node
	for i in header .. node.children_count {
		child_id := tc.a.child(&node, i)
		child := tc.a.node(child_id)
		if child.kind == .label_stmt {
			sequence_exited = false
			unreachable_id = flat.empty_node
		} else if sequence_exited && !tc.valid_node_id(unreachable_id) {
			unreachable_id = child_id
		}
		tc.check_stmt_node(child_id)
		tc.apply_post_if_exit_smartcasts(child_id)
		tc.apply_post_assert_smartcasts(child_id)
		if tc.statement_exits_sequence(child_id, child) {
			sequence_exited = true
		}
	}
	unsafe_alias_break_states := tc.take_unsafe_reference_alias_loop_break_states()
	pointer_alias_break_states := tc.take_pointer_binding_loop_break_states()
	pointer_alias_continue_states := tc.take_pointer_binding_loop_continue_states()
	if tc.valid_node_id(unreachable_id) && tc.should_diagnose(unreachable_id) {
		tc.record_error_at(.return_mismatch, 'unreachable code', unreachable_id, tc.unreachable_statement_diagnostic_pos(unreachable_id))
	}
	$if ownership ? {
		tc.ownership_record_current_loop_iteration_drops(false)
		tc.ownership_merge_loop_continue_snapshots()
		tc.ownership_end_loop_branch(node, header)
		tc.ownership_add_branch_group_base()
		tc.ownership_end_branch_group()
	}
	mut unsafe_alias_paths := [unsafe_alias_base]
	mut pointer_alias_paths := [snapshot_pointer_binding_value_keys(pointer_alias_base)]
	for state in unsafe_alias_break_states {
		unsafe_alias_paths << state.clone()
	}
	for state in pointer_alias_break_states {
		pointer_alias_paths << snapshot_pointer_binding_value_keys(state)
	}
	for state in pointer_alias_continue_states {
		pointer_alias_paths << snapshot_pointer_binding_value_keys(state)
	}
	if !tc.stmt_sequence_definitely_returns(&node, header) {
		unsafe_alias_paths << tc.fn_context.unsafe_reference_alias_owners.clone()
		pointer_alias_paths << snapshot_pointer_binding_value_keys(tc.fn_context.pointer_binding_value_keys)
	}
	tc.fn_context.unsafe_reference_alias_owners = intersect_unsafe_reference_alias_states(unsafe_alias_paths, unsafe_alias_base)
	tc.fn_context.pointer_binding_value_keys = merge_pointer_binding_snapshots(pointer_alias_paths, pointer_alias_base)
	for_in_mutex_body_locks, for_in_mutex_body_modes := tc.snapshot_held_mutex_locks()
	tc.intersect_held_mutex_locks(for_in_mutex_base_locks, for_in_mutex_base_modes, for_in_mutex_body_locks,
		for_in_mutex_body_modes)
	tc.pop_scope()
	if mut_binding_name.len > 0 {
		if had_mut_base {
			tc.fn_context.mut_param_base_types[mut_binding_name] = saved_mut_base
		} else {
			tc.fn_context.mut_param_base_types.delete(mut_binding_name)
		}
		if had_mut_owner {
			tc.prepare_mut_local_owner_write()
			tc.fn_context.mut_local_owners[mut_binding_name] = saved_mut_owner
		} else {
			tc.prepare_mut_local_owner_write()
			tc.fn_context.mut_local_owners.delete(mut_binding_name)
		}
	}
}

fn (mut tc TypeChecker) check_loop_var_const_conflict(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind != .ident || node.value.len == 0 || node.value == '_' {
		return false
	}
	if tc.should_check_source_name(id) && !snake_case_name_is_valid(node.value) {
		tc.check_snake_case_name(id, node.value, 'variable name', tc.node_value_diagnostic_pos(id))
	}
	qname := if tc.cur_module in ['', 'main', 'builtin'] {
		node.value
	} else {
		'${tc.cur_module}.${node.value}'
	}
	if qname in tc.const_types || tc.local_name_conflicts_with_current_module_const(node.value) {
		message := 'duplicate of a const name `${node.value}`'
		pos := tc.node_value_diagnostic_pos(id)
		if !tc.errors.any(it.msg == message && it.pos == pos) {
			tc.record_error_at(.duplicate_decl, message, id, pos)
		}
		return true
	}
	return false
}

fn (mut tc TypeChecker) check_for_in_const_conflicts_preflight() {
	for i in tc.preflight_nodes(.for_in_stmt) {
		node := tc.a.nodes[i]
		if node.value.int() < 3 || node.children_count < 2 {
			continue
		}
		file := tc.a.source_files[node.pos.id] or { continue }
		if tc.diagnostic_files.len > 0 && file.name !in tc.diagnostic_files {
			continue
		}
		module_name := tc.file_modules[file.name] or { 'main' }
		has_value := int(tc.a.child(&node, 1)) >= 0
		count := if has_value { 2 } else { 1 }
		for child_index in 0 .. count {
			binding_id := tc.a.child(&node, child_index)
			binding := tc.a.node(binding_id)
			if binding.kind != .ident || binding.value.len == 0 || binding.value == '_' {
				continue
			}
			qname := if module_name in ['', 'main', 'builtin'] {
				binding.value
			} else {
				'${module_name}.${binding.value}'
			}
			full_qname := '${if module_name.len > 0 { module_name } else { 'main' }}.${binding.value}'
			if qname !in tc.const_types && full_qname !in tc.const_types
				&& !tc.bare_const_belongs_to_module(binding.value, module_name) {
				continue
			}
			saved_file := tc.cur_file
			saved_module := tc.cur_module
			tc.cur_file = file.name
			tc.cur_module = module_name
			tc.record_error_at(.duplicate_decl, 'duplicate of a const name `${binding.value}`', flat.NodeId(i), tc.node_value_diagnostic_pos(binding_id))
			tc.cur_file = saved_file
			tc.cur_module = saved_module
		}
	}
}

// bare_const_belongs_to_module reports whether the unqualified const key `name`
// (a `main` or `builtin` const) was declared by `module_name`. Another module may
// reuse that name for its own locals.
fn (tc &TypeChecker) bare_const_belongs_to_module(name string, module_name string) bool {
	if name !in tc.const_types {
		return false
	}
	owner := tc.const_modules[name] or { return true }
	normalized_owner := if owner.len == 0 { 'main' } else { owner }
	normalized_module := if module_name.len == 0 { 'main' } else { module_name }
	return normalized_owner == normalized_module
}

fn (mut tc TypeChecker) check_for_in_binding_name(id flat.NodeId, role string) {
	if !tc.valid_node_id(id) || !tc.should_check_source_name(id) {
		return
	}
	node := tc.a.node(id)
	if node.kind != .ident || node.value.len == 0 || node.value == '_' {
		return
	}
	if reserved_const_type_name(node.value) {
		tc.record_error_at(.duplicate_decl, 'invalid use of reserved type `${node.value}` as ${role} name', id, tc.node_value_diagnostic_pos(id))
		return
	}
	parent := tc.cur_scope.parent
	if parent != unsafe { nil } {
		for name in parent.names {
			if name == node.value {
				tc.record_error_at(.duplicate_decl, 'redefinition of ${role} iteration variable `${node.value}`', id, tc.node_value_diagnostic_pos(id))
				return
			}
		}
	}
}

fn (mut tc TypeChecker) check_for_in_same_variable(header int, key_id flat.NodeId, val_id flat.NodeId, low_id flat.NodeId, high_id flat.NodeId) (bool, bool) {
	if !tc.valid_node_id(key_id) || !tc.valid_node_id(low_id) {
		return false, false
	}
	mut actual_low_id := low_id
	mut actual_high_id := high_id
	mut is_range := header == 4
	container := tc.a.node(low_id)
	if header == 3 && container.kind == .range && container.children_count >= 2 {
		actual_low_id = tc.a.child(container, 0)
		actual_high_id = tc.a.child(container, 1)
		is_range = true
	}
	if !tc.should_check_source_name(actual_low_id) {
		return false, false
	}
	key := tc.a.node(key_id)
	if key.kind != .ident {
		return false, false
	}
	mut iteration_name := key.value
	if tc.valid_node_id(val_id) {
		val := tc.a.node(val_id)
		if val.kind == .ident {
			iteration_name = val.value
		}
	}
	low := tc.a.node(actual_low_id)
	mut same_low := low.kind == .ident && low.value == key.value
	if !same_low && tc.valid_node_id(val_id) {
		val := tc.a.node(val_id)
		same_low = low.kind == .ident && low.value == val.value
	}
	if same_low {
		kind := if is_range { '<range>' } else { 'array' }
		tc.record_error_at(.cannot_index, 'in a `for x in ${kind}` loop, the key or value iteration variable `${iteration_name}` can not be the same as the low variable', actual_low_id, tc.node_value_diagnostic_pos(actual_low_id))
	}
	if !is_range || !tc.valid_node_id(actual_high_id) {
		return same_low, false
	}
	high := tc.a.node(actual_high_id)
	mut same_high := high.kind == .ident && high.value == key.value
	if !same_high && tc.valid_node_id(val_id) {
		val := tc.a.node(val_id)
		same_high = high.kind == .ident && high.value == val.value
	}
	if same_high && !same_low {
		tc.record_error_at(.cannot_index, 'in a `for x in <range>` loop, the key or value iteration variable `${iteration_name}` can not be the same as the high variable', actual_high_id, tc.node_value_diagnostic_pos(actual_high_id))
	}
	return same_low, same_high
}

fn (mut tc TypeChecker) check_for_in_mutable_container(loop flat.Node, key_id flat.NodeId, val_id flat.NodeId, container_id flat.NodeId, container_type Type) {
	if loop.op != .amp || !tc.valid_node_id(container_id) {
		return
	}
	mut binding_id := key_id
	if tc.valid_node_id(val_id) {
		binding_id = val_id
	}
	if unalias_type(container_type) is String {
		tc.record_error_at(.assignment_mismatch, 'string type is immutable, it cannot be changed', binding_id, tc.for_in_mut_keyword_pos(binding_id))
		return
	}
	if tc.expr_root_is_mutable_lvalue(container_id) {
		return
	}
	// V1 permits mutable iteration over an array constant, and the C backend has
	// historically updated that array's runtime storage. Keep that compatibility
	// while still rejecting immutable local bindings and fields below.
	if tc.expr_root_constant_name(container_id) != none {
		return
	}
	mut diagnostic_id := container_id
	mut container := tc.a.node(diagnostic_id)
	for container.kind in [.paren, .or_expr, .postfix] && container.children_count > 0 {
		diagnostic_id = tc.a.child(container, 0)
		container = tc.a.node(diagnostic_id)
	}
	if container.kind == .ident {
		tc.record_error_at(.assignment_mismatch, '`${container.value}` is immutable, it cannot be changed', container_id, tc.node_value_diagnostic_pos(diagnostic_id))
		return
	}
	if container.kind == .selector && container.children_count > 0 {
		base_id := tc.a.child(container, 0)
		base_type := unalias_and_unwrap_pointer_type(tc.resolve_type(base_id))
		if base_type is Struct {
			tc.record_error_at(.assignment_mismatch, 'field `${base_type.name()}.${container.value}` is immutable, it cannot be changed', container_id, tc.node_value_diagnostic_pos(diagnostic_id))
			return
		}
	}
	if container.kind == .map_init {
		pos := token.new_span(container.pos.id, container.pos.offset, container.pos.offset + 1)
		tc.record_error_at(.assignment_mismatch, 'map literal is immutable, it cannot be changed', container_id, pos)
		return
	}
	if container.kind in [.array_literal, .array_init] {
		tc.record_error_at(.assignment_mismatch, 'array literal is immutable, it cannot be changed', container_id, tc.a.node(container_id).pos)
	}
}

fn (tc &TypeChecker) for_in_mut_keyword_pos(binding_id flat.NodeId) token.Pos {
	if !tc.valid_node_id(binding_id) {
		return token.Pos{}
	}
	binding := tc.a.node(binding_id)
	file := tc.a.source_files[binding.pos.id] or { return binding.pos }
	source := tc.source_texts_by_file[file.name] or { return binding.pos }
	end := int_min(int_max(binding.pos.end, 0), source.len)
	mut line_start := int_min(int_max(binding.pos.offset, 0), end)
	for line_start > 0 && source[line_start - 1] != `\n` {
		line_start--
	}
	if relative := source[line_start..end].last_index('mut ') {
		start := line_start + relative
		return token.new_span(binding.pos.id, start, start + 3)
	}
	return binding.pos
}

fn (mut tc TypeChecker) record_for_in_invalid_selector(id flat.NodeId, node flat.Node) {
	if node.kind != .selector || node.children_count == 0 {
		return
	}
	base := tc.a.child_node(&node, 0)
	if base.kind != .ident {
		return
	}
	tc.record_error_at(.cannot_index, '`${base.value}` does not return a value', id, tc.node_value_diagnostic_pos(id))
}

fn (mut tc TypeChecker) check_for_in_range_types(low_id flat.NodeId, high_id flat.NodeId) {
	low_type := unalias_type(tc.resolve_type(low_id))
	high_type := unalias_type(tc.resolve_type(high_id))
	if low_type is Unknown || high_type is Unknown {
		return
	}
	if low_type is MultiReturn || high_type is MultiReturn {
		tc.record_error_at(.condition_mismatch, 'multi-returns cannot be used in ranges. A range is from a single value to a single higher value.', low_id, tc.range_endpoints_pos(low_id, high_id))
		return
	}
	if tc.a.node(low_id).kind == .none_expr && tc.a.node(high_id).kind == .none_expr {
		tc.record_error_at(.condition_mismatch, 'range type can only be an integer type', low_id, tc.range_endpoints_pos(low_id, high_id))
		return
	}
	if low_type is OptionType || low_type is ResultType {
		tc.record_error_at(.condition_mismatch, 'the `low` value in a `for x in low..high {` loop, cannot be Result or Option', low_id, tc.a.node(low_id).pos)
		return
	}
	if high_type is OptionType || high_type is ResultType {
		tc.record_error_at(.condition_mismatch, 'the `high` value in a `for x in low..high {` loop, cannot be Result or Option', high_id, tc.range_bound_diagnostic_pos(high_id))
		return
	}
	low_is_numeric := low_type.is_integer() || low_type.is_float()
	high_is_numeric := high_type.is_integer() || high_type.is_float()
	if low_is_numeric && high_is_numeric && low_type.is_integer() != high_type.is_integer() {
		tc.record_error_at(.condition_mismatch, 'range types do not match', low_id, tc.a.node(low_id).pos)
		return
	}
	if !low_type.is_integer() || !high_type.is_integer() {
		tc.record_error_at(.condition_mismatch, 'range type can only be an integer type', low_id, tc.range_endpoints_pos(low_id, high_id))
		return
	}
	if tc.check_for_in_range_high_overflow(low_id, high_id) {
		return
	}
	if low := tc.match_condition_int_value(low_id) {
		if high := tc.match_condition_int_value(high_id) {
			if low > high {
				tc.record_error_at(.condition_mismatch, 'empty range: `${low} .. ${high}` will never execute', low_id, tc.range_endpoints_pos(low_id, high_id))
			}
		}
	}
}

fn (mut tc TypeChecker) check_for_in_range_high_overflow(low_id flat.NodeId, high_id flat.NodeId) bool {
	// Explicitly typed high bounds define their own range width. Only an implicit
	// or explicit `int` high bound can overflow the narrower low-bound type here.
	if unalias_type(tc.resolve_type(high_id)).source_type_id() != flat.source_type_int {
		return false
	}
	range_type := tc.range_loop_var_type(low_id, high_id)
	type_range := integer_type_range(range_type) or { return false }
	if type_range.bits <= 0 {
		return false
	}
	maximum := if type_range.is_unsigned {
		enum_backing_unsigned_max(type_range.bits)
	} else if type_range.bits >= 64 {
		u64(max_i64)
	} else {
		(u64(1) << (type_range.bits - 1)) - 1
	}
	high, high_text := tc.for_in_range_unsigned_const_value(high_id) or { return false }
	if high <= maximum {
		return false
	}
	tc.record_error_at(.condition_mismatch, '`high` value `${high_text}` does not fit in the range value type `${range_type.name()}` (max `${maximum}`); the loop variable would overflow and the loop would never terminate', low_id, tc.range_endpoints_pos(low_id, high_id))
	return true
}

fn (tc &TypeChecker) for_in_range_unsigned_const_value(id flat.NodeId) ?(u64, string) {
	if tc.valid_node_id(id) {
		node := tc.a.node(id)
		if node.kind == .ident && node.value == 'max_int' {
			return u64(max_i32), max_i32.str()
		}
	}
	mut literal_id := id
	for tc.valid_node_id(literal_id) {
		node := tc.a.node(literal_id)
		if node.kind !in [.cast_expr, .paren] || node.children_count == 0 {
			break
		}
		literal_id = tc.a.child(node, 0)
	}
	if mut literal := tc.integer_literal_source(literal_id) {
		literal = literal.replace('_', '')
		if literal.len > 0 && literal[0] != `-` {
			magnitude := if literal[0] == `+` { literal[1..] } else { literal }
			value, parse_error := strconv.common_parse_uint2(magnitude, util.v_literal_parse_base(magnitude), 64)
			if parse_error == 0 {
				return value, value.str()
			}
		}
	}
	value := tc.const_int_expr(id, tc.cur_module, []string{}) or { return none }
	if value < 0 {
		return none
	}
	return u64(value), value.str()
}

fn (tc &TypeChecker) range_bound_diagnostic_pos(id flat.NodeId) token.Pos {
	node := tc.a.node(id)
	if node.kind == .call && node.children_count > 0 {
		callee := tc.a.child_node(node, 0)
		if callee.kind == .selector {
			return tc.method_call_name_pos(node, callee)
		}
	}
	return node.pos
}

fn (tc &TypeChecker) range_endpoint_is_literal(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind in [.int_literal, .float_literal, .char_literal] {
		return true
	}
	if node.kind == .ident {
		for candidate in [tc.qualify_name(node.value), node.value] {
			if expr_id := tc.const_exprs[candidate] {
				return tc.range_endpoint_is_literal(expr_id)
			}
		}
	}
	return false
}

fn (tc &TypeChecker) range_endpoints_pos(low_id flat.NodeId, high_id flat.NodeId) token.Pos {
	low := tc.a.node(low_id)
	high := tc.a.node(high_id)
	if low.pos.id == high.pos.id && low.pos.is_valid() && high.pos.is_valid() {
		return token.new_span(low.pos.id, low.pos.offset, high.pos.end)
	}
	return low.pos
}

fn (tc &TypeChecker) for_in_body_contains_map_delete(node flat.Node, body_start int, container_id flat.NodeId) bool {
	container_key := tc.for_in_map_storage_key(container_id)
	if container_key.len == 0 {
		return false
	}
	for i in body_start .. node.children_count {
		if tc.for_in_node_contains_map_delete(tc.a.child(&node, i), container_key) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) for_in_node_contains_map_delete(id flat.NodeId, container_key string) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind in [.fn_literal, .lambda_expr, .fn_decl] {
		return false
	}
	if node.kind == .call && node.children_count > 0 {
		fn_node := tc.a.child_node(&node, 0)
		if fn_node.kind == .selector && fn_node.value == 'delete' && fn_node.children_count > 0 {
			receiver_id := tc.a.child(fn_node, 0)
			if tc.for_in_map_storage_key(receiver_id) == container_key {
				return true
			}
		}
		if fn_node.kind == .ident && fn_node.value in ['map.delete', 'map__delete']
			&& node.children_count > 1 {
			receiver_id := tc.a.child(&node, 1)
			if tc.for_in_map_storage_key(receiver_id) == container_key {
				return true
			}
		}
	}
	for i in 0 .. node.children_count {
		if tc.for_in_node_contains_map_delete(tc.a.child(&node, i), container_key) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) for_in_map_storage_key(id flat.NodeId) string {
	if !tc.valid_node_id(id) {
		return ''
	}
	node := tc.a.nodes[int(id)]
	if node.kind in [.paren, .expr_stmt, .cast_expr, .as_expr] && node.children_count > 0 {
		return tc.for_in_map_storage_key(tc.a.child(&node, 0))
	}
	if node.kind == .prefix && node.op in [.amp, .mul] && node.children_count > 0 {
		return tc.for_in_map_storage_key(tc.a.child(&node, 0))
	}
	return tc.expr_key(id)
}

fn (mut tc TypeChecker) check_map_delete_snapshot_clones(map_type Map, pos flat.NodeId) {
	if bad_type := tc.ownership_default_clone_missing_method(map_type.key_type) {
		tc.record_error(.call_arg_mismatch, 'cannot snapshot map keys for iteration with delete: `${bad_type}` requires ownership destruction but has no `clone()` method', pos)
	}
	if bad_type := tc.ownership_default_clone_missing_method(map_type.value_type) {
		tc.record_error(.call_arg_mismatch, 'cannot snapshot map values for iteration with delete: `${bad_type}` requires ownership destruction but has no `clone()` method', pos)
	}
}

fn (mut tc TypeChecker) check_for_in_binding_clones(container Type, key_id flat.NodeId, val_id flat.NodeId, has_val bool) {
	match container {
		Array {
			target_id := if has_val { val_id } else { key_id }
			tc.check_for_in_binding_clone(target_id, container.elem_type, 'array element')
		}
		ArrayFixed {
			target_id := if has_val { val_id } else { key_id }
			tc.check_for_in_binding_clone(target_id, container.elem_type, 'fixed-array element')
		}
		Map {
			if has_val {
				tc.check_for_in_binding_clone(key_id, container.key_type, 'map key')
				tc.check_for_in_binding_clone(val_id, container.value_type, 'map value')
			} else {
				tc.check_for_in_binding_clone(key_id, container.value_type, 'map value')
			}
		}
		else {}
	}
}

fn (mut tc TypeChecker) check_for_in_binding_clone(target_id flat.NodeId, typ Type, role string) {
	if !tc.valid_node_id(target_id) || tc.a.nodes[int(target_id)].value == '_' {
		return
	}
	// Legacy `-autofree` loop bindings are non-owning when a value cannot be
	// cloned. The ownership transformer already leaves those bindings out of
	// cleanup; rejecting them here would break existing autofree-compatible V.
	if tc.autofree_mode {
		return
	}
	if bad_type := tc.ownership_default_clone_missing_method(typ) {
		tc.record_error(.call_arg_mismatch, 'cannot iterate over ownership-bearing ${role}: `${bad_type}` requires ownership destruction but has no `clone()` method', target_id)
	}
}

fn (mut tc TypeChecker) check_storage_path_base_node(id flat.NodeId) {
	if !tc.valid_node_id(id) {
		return
	}
	$if ownership ? {
		node := tc.a.nodes[int(id)]
		if node.kind in [.ident, .selector, .index] {
			tc.ownership_begin_suppressed_checks()
			tc.check_node(id)
			tc.ownership_end_suppressed_checks()
			return
		}
	}
	tc.check_node(id)
}

// check_multi_return_decl_lhs_name_conflicts reports variables of a multi-return
// declaration (`a, b := f()`) named like an imported module or the current module.
// The per-variable loop of check_decl_assign, which does this for other declarations,
// does not run for them.
fn (mut tc TypeChecker) check_multi_return_decl_lhs_name_conflicts(node flat.Node) {
	for lhs_id in tc.multi_assign_lhs_ids(node) {
		lhs_node := tc.a.node(lhs_id)
		if lhs_node.kind == .ident {
			tc.check_import_symbol_conflict(lhs_id, lhs_node.value)
			tc.check_module_name_conflict(lhs_id, lhs_node.value)
		}
	}
}

// check_decl_assign validates check decl assign state for types.
fn (mut tc TypeChecker) check_decl_assign(id flat.NodeId, node flat.Node) {
	if node.children_count == 0 {
		return
	}
	tc.check_decl_lhs_global_shadowing(node)
	if tc.valid_resolution_fast {
		tc.check_valid_decl_assign(id, node)
		return
	}
	if tc.check_multi_return_decl_assign(id, node) {
		tc.check_multi_return_decl_lhs_name_conflicts(node)
		return
	}
	if tc.check_multi_value_list_decl_assign(id, node) {
		return
	}
	if tc.check_assignment_marker(id, node) {
		return
	}
	mut i := 0
	for i + 1 < node.children_count {
		lhs_id := tc.a.child(&node, i)
		rhs_id := tc.a.child(&node, i + 1)
		lhs_node := tc.a.nodes[int(lhs_id)]
		if lhs_node.kind != .ident {
			tc.check_node(rhs_id)
			if tc.record_invalid_decl_assign_lhs(node, lhs_id, rhs_id) {
				i += 2
				continue
			}
			if lhs_node.kind == .selector && lhs_node.children_count > 0 {
				base := tc.a.child_node(&lhs_node, 0)
				if !tc.is_namespace_selector(lhs_node, base) {
					tc.record_error_at(.assignment_mismatch, 'use assignment `=` instead of declaration `:=` when modifying struct fields', lhs_id, tc.assignment_operator_pos(node, lhs_id, rhs_id))
					i += 2
					continue
				}
			}
			tc.record_error_at(.assignment_mismatch, 'non-name `${tc.source_text_for_node(lhs_id)}` on left side of `:=`', lhs_id, tc.decl_non_name_lhs_pos(lhs_id))
			i += 2
			continue
		}
		if node.value == 'static' && tc.unsafe_depth == 0 && !tc.translated_files[tc.cur_file]
			&& !tc.current_fn_declared_unsafe() {
			tc.record_error_at(.assignment_mismatch, 'static variables are supported only in -translated mode, `unsafe{}` blocks, or in `@[unsafe] fn`', lhs_id, tc.node_value_diagnostic_pos(lhs_id))
		}
		tc.check_import_symbol_conflict(lhs_id, lhs_node.value)
		tc.check_module_name_conflict(lhs_id, lhs_node.value)
		if reserved_const_type_name(lhs_node.value) && tc.should_diagnose(lhs_id) {
			tc.record_error_at(.duplicate_decl, 'invalid use of reserved type `${lhs_node.value}` as a variable name', lhs_id, lhs_node.pos)
		}
		if tc.should_check_source_name(lhs_id) && !snake_case_name_is_valid(lhs_node.value) {
			tc.check_snake_case_name(lhs_id, lhs_node.value, 'variable name', tc.node_value_diagnostic_pos(lhs_id))
		}
		if lhs_node.value != '_' {
			if tc.local_name_conflicts_with_current_module_const(lhs_node.value) {
				tc.record_warning_at(.duplicate_decl, 'duplicate of a const name `${tc.qualify_name(lhs_node.value)}`', lhs_id, tc.node_value_diagnostic_pos(lhs_id))
			}
		}
		// Test files (and the preludes loaded with them) routinely declare tiny
		// fixture functions like `fn a() {}` and then shadow them freely in the
		// test bodies, so the notice is pure noise there.
		mut shadows_fn := !is_regular_v_test_file(tc.cur_file)
			&& tc.shadowed_local_fn_key(lhs_node.value) != none
		if shadows_fn && tc.imported_module_prefix(lhs_id, lhs_node.value) != none
			&& !tc.source_module_declares_fn(lhs_node.value) {
			shadows_fn = false
		}
		if shadows_fn {
			tc.record_notice_at(.unknown_ident, 'variable `${lhs_node.value}` shadows a function declaration', lhs_id, tc.node_value_diagnostic_pos(lhs_id))
		}
		// A local of the same name as a global is resolved to the global, including a
		// global in a module this file does not import, so the local is declared and
		// then never read. Report it rather than letting the two names silently mean
		// different things.
		explicit_expected := if node.children_count == 2 && node.typ != 0 {
			tc.parse_type(node.typ)
		} else {
			empty_type
		}
		saved_expected_expr_id := tc.expected_expr_id
		saved_expected_expr_type := tc.expected_expr_type
		if explicit_expected !is Void {
			tc.expected_expr_id = int(rhs_id)
			tc.expected_expr_type = explicit_expected
		}
		error_count := tc.errors.len
		saved_mut_binding_value_id := tc.mut_binding_value_id
		if lhs_node.value != '_' && tc.decl_lhs_is_mut(node, lhs_id) {
			tc.mut_binding_value_id = int(rhs_id)
		}
		tc.fn_context.undefined_variable_context_depth++
		$if ownership ? {
			if tc.ownership_should_defer_aggregate_consumption(lhs_id, .assign) {
				tc.ownership_begin_defer_aggregate_consumption(rhs_id)
				tc.check_node(rhs_id)
				tc.ownership_end_defer_aggregate_consumption(rhs_id)
			} else {
				tc.check_node(rhs_id)
			}
		} $else {
			tc.check_node(rhs_id)
		}
		tc.fn_context.undefined_variable_context_depth--
		tc.mut_binding_value_id = saved_mut_binding_value_id
		tc.expected_expr_id = saved_expected_expr_id
		tc.expected_expr_type = saved_expected_expr_type
		rhs_node := tc.a.nodes[int(rhs_id)]
		if decl_assign_is_shared_marker(node.value) && rhs_node.kind == .ident {
			qname := tc.qualify_name(rhs_node.value)
			if rhs_node.value in tc.global_names || qname in tc.global_names {
				tc.record_error_at(.assignment_mismatch, 'cannot assign global variable to shared variable',
					rhs_id, tc.node_value_diagnostic_pos(rhs_id))
			}
		}
		if rhs_node.kind == .struct_init && tc.struct_init_has_positional_fields(rhs_node)
			&& !tc.type_name_known(rhs_node.source_value_id()) {
			if lhs_node.value != '_' {
				tc.cur_scope.insert_id(lhs_node.name_id(), lhs_node.value, builtin_void_type)
			}
			i += 2
			continue
		}
		if rhs_node.kind == .call {
			rhs_type := unalias_type(tc.resolve_type(rhs_id))
			if rhs_type is ResultType {
				tc.record_unhandled_result_call(rhs_id, rhs_type)
			}
		}
		if rhs_node.kind == .ident && tc.lock_depth == 0
			&& tc.current_binding_is_shared(rhs_node.value) {
			tc.record_error_at(.assignment_mismatch, '`${rhs_node.value}` is `shared` and must be `rlock`ed or `lock`ed to be used as non-mut right-hand side of assignment', rhs_id, rhs_node.pos)
			if lhs_node.value != '_' {
				tc.cur_scope.insert_id(lhs_node.name_id(), lhs_node.value, tc.resolve_type(rhs_id))
			}
			i += 2
			continue
		}
		if rhs_node.kind == .map_init && rhs_node.children_count == 0 && rhs_node.source_value_id() == 0 {
			tc.record_error_at(.assignment_mismatch, 'invalid empty map initialisation syntax, use e.g. map[string]int{} instead', rhs_id, rhs_node.pos)
			if lhs_node.value != '_' {
				tc.cur_scope.insert_id(lhs_node.name_id(), lhs_node.value, builtin_void_type)
			}
			i += 2
			continue
		}
		if rhs_node.kind == .fn_literal && rhs_node.generic_params().len > 0 {
			tc.record_error_at(.assignment_mismatch, 'cannot assign generic function to a variable', rhs_id, rhs_node.pos)
			if lhs_node.value != '_' {
				tc.cur_scope.insert_id(lhs_node.name_id(), lhs_node.value, tc.resolve_type(rhs_id))
			}
			i += 2
			continue
		}
		if rhs_node.kind == .infix && rhs_node.op == .arrow {
			tc.record_error_at(.assignment_mismatch, 'cannot use `<-` on the right-hand side of an assignment, as it does not return any values', rhs_id, tc.infix_operator_pos(rhs_node, '<-'))
			i += 2
			continue
		}
		if unsafe_none_id := tc.unsafe_block_none_expr_id(rhs_id) {
			none_node := tc.a.node(unsafe_none_id)
			tc.record_error_at(.assignment_mismatch, 'cannot use `none` in `unsafe` blocks', unsafe_none_id, none_node.pos)
		} else if rhs_node.kind == .none_expr {
			tc.record_error_at(.assignment_mismatch, 'cannot assign a `none` value to a variable', rhs_id, rhs_node.pos)
			if lhs_node.value != '_' {
				tc.cur_scope.insert_id(lhs_node.name_id(), lhs_node.value, builtin_none_type)
			}
			i += 2
			continue
		}
		if rhs_node.kind == .nil_literal && tc.unsafe_depth == 0 {
			tc.record_error_at(.assignment_mismatch, '`nil` is only allowed in `unsafe` code', rhs_id, rhs_node.pos)
			tc.record_error_at(.assignment_mismatch, 'use of untyped nil in assignment (use `unsafe` | false)', rhs_id, rhs_node.pos)
			if lhs_node.value != '_' {
				tc.cur_scope.insert_id(lhs_node.name_id(), lhs_node.value, builtin_voidptr_type)
			}
			i += 2
			continue
		}
		lhs_is_mut := tc.decl_lhs_is_mut(node, lhs_id)
		tc.check_const_reference_assignment(lhs_id, rhs_id, true, lhs_is_mut)
		if lhs_node.value != '_' && tc.unsafe_depth == 0
			&& (lhs_is_mut || tc.slice_expr_base_is_mutable(rhs_id)) {
			tc.record_implicit_slice_clone_notice(rhs_id)
		}
		if tc.new_error_kind_since(error_count, .unknown_ident) {
			if tc.new_errors_are_forward_decl_unknowns(error_count) {
				if lhs_node.value != '_' {
					tc.cur_scope.insert_id(lhs_node.name_id(), lhs_node.value, unknown_type('initializer contains an unresolved forward declaration'))
				}
				i += 2
				continue
			}
			// The initializer uses a name that does not resolve. The variables are still
			// declared, so that their uses are not reported as undefined as well. As
			// before, the initializers after this one are not checked.
			tc.insert_decl_lhs(lhs_id, unresolved_initializer_type(tc.resolve_type(rhs_id)),
				lhs_is_mut)
			for j := i + 2; j + 1 < node.children_count; j += 2 {
				next_lhs_id := tc.a.child(&node, j)
				if tc.a.nodes[int(next_lhs_id)].kind == .ident {
					tc.insert_decl_lhs(next_lhs_id, unresolved_name_type(), tc.decl_lhs_is_mut(node,
						next_lhs_id))
				}
			}
			return
		}
		if tc.new_error_kind_since(error_count, .unknown_fn) {
			has_unknown_method :=
				tc.errors[error_count..].any(it.msg.starts_with('unknown method or field:'))
			if lhs_node.value == '_' && !has_unknown_method {
				i += 2
				continue
			}
		}
		if tc.assignment_rhs_is_void_selector(rhs_id) && !tc.unknown_imported_enum_selector(rhs_id)
			&& !tc.errors.any(it.node == rhs_id && it.msg.ends_with('must be initialized')) {
			tc.record_error_at(.assignment_mismatch, 'assignment mismatch: 1 variable 0 values', id, tc.assignment_operator_pos(node, lhs_id, rhs_id))
		}
		mut rhs_type := tc.decl_assign_inferred_type(rhs_id)
		clean_rhs_type := unalias_type(rhs_type)
		if tc.unsafe_depth == 0 && lhs_node.value != '_' && rhs_node.kind == .ident
			&& clean_rhs_type is ArrayFixed && unalias_type(clean_rhs_type.elem_type) is Pointer {
			tc.record_error_at(.assignment_mismatch, 'assignment from one fixed array to another with a pointer element type is prohibited outside of `unsafe`', id, tc.assignment_operator_pos(node, lhs_id, rhs_id))
		}
		if rhs_node.kind == .ident && tc.type_has_declaration_attribute(rhs_type, 'nocopy') {
			tc.record_error_at(.assignment_mismatch, 'cannot copy @[nocopy] struct: use a reference instead', rhs_id, rhs_node.pos)
		}
		tc.record_non_heap_pointer_param_escape(rhs_id)
		if node.value == 'static' && !tc.static_initializer_is_constant(rhs_id) {
			tc.record_error_at(.assignment_mismatch, 'cannot initialized static variable with non-constant value', lhs_id, tc.node_value_diagnostic_pos(lhs_id))
		}
		if node.value == 'static' && unalias_type(rhs_type) is Map {
			tc.record_error_at(.assignment_mismatch, 'maps cannot be static', lhs_id, tc.node_value_diagnostic_pos(lhs_id))
		}
		if assigned_fn := fn_type_from_type(rhs_type) {
			return_type_id := assigned_fn.return_type.source_type_id()
			unknown_return := assigned_fn.return_type is Unknown
				|| (flat.source_type_syntax(return_type_id).named_type() && !tc.type_name_known(return_type_id))
			if unknown_return && rhs_node.kind in [.index, .selector] {
				tc.record_error_at(.unknown_type, 'unknown return type: cannot assign `${tc.source_text_for_node(rhs_id)}` as a function variable', rhs_id, tc.index_suffix_diagnostic_pos(rhs_id))
				if lhs_node.value != '_' {
					tc.cur_scope.insert_id(lhs_node.name_id(), lhs_node.value, rhs_type)
				}
				i += 2
				continue
			}
		}
		if rhs_type is MultiReturn {
			call_name := tc.assignment_rhs_call_name(rhs_id) or { '' }
			message := if rhs_node.kind == .dump_expr || call_name.len == 0 {
				'assignment mismatch: 1 variable ${rhs_type.types.len} values'
			} else {
				'assignment mismatch: 1 variable but `${call_name}()` returns ${rhs_type.types.len} values'
			}
			tc.record_error_at(.assignment_mismatch, message, id, tc.assignment_operator_pos(node, lhs_id, rhs_id))
			if lhs_node.value != '_' {
				tc.cur_scope.insert_id(lhs_node.name_id(), lhs_node.value, rhs_type)
			}
			i += 2
			continue
		}
		if rhs_type is Void {
			if tc.expr_calls_invalid_option_void_fn(rhs_id) {
				i += 2
				continue
			}
			if call_name := tc.assignment_rhs_call_name(rhs_id) {
				message := if rhs_node.kind == .paren {
					'assignment mismatch: expected 1 value(s) but `${call_name}()` returns 0 value(s)'
				} else {
					'assignment mismatch: 1 variable but `${call_name}()` returns 0 values'
				}
				tc.record_error_at(.assignment_mismatch, message, id, tc.assignment_operator_pos(node, lhs_id, rhs_id))
				i += 2
				continue
			}
		}
		if rhs_node.kind == .array_literal && rhs_node.children_count == 0 && rhs_node.typ == 0 {
			if lhs_node.value != '_' {
				tc.cur_scope.insert_id(lhs_node.name_id(), lhs_node.value, builtin_void_type)
			}
			i += 2
			continue
		}
		if explicit_expected is Void && rhs_type.source_type_id() == flat.source_type_int
			&& tc.implicit_int_literal_overflows(rhs_id) {
			tc.record_error_at(.assignment_mismatch, 'overflow in implicit type `int`, use explicit type casting instead', rhs_id, rhs_node.pos)
		}
		rhs_is_map_value := unalias_type(rhs_type) is Map
			|| (rhs_node.kind == .ident && tc.mut_value_param_binding_matches_lvalue(rhs_node.value)
				&& unalias_and_unwrap_pointer_type(rhs_type) is Map)
		rhs_map_value_type := if rhs_type is Pointer { *rhs_type.base_type } else { rhs_type }
		is_mut_map_alias_receiver := rhs_node.kind == .ident
			&& tc.current_fn_param_is_mut_receiver(rhs_node.value) && rhs_map_value_type is Alias
			&& unalias_type(rhs_map_value_type) is Map
		if tc.unsafe_depth == 0 && !tc.current_fn_declared_unsafe() && lhs_node.value != '_'
			&& unalias_type(rhs_type) is Map {
			if tc.record_decl_map_or_unwrap_copy(rhs_id) {
				tc.notices = tc.notices.filter(!(it.node == lhs_id
					&& it.msg == 'variable `${lhs_node.value}` shadows a function declaration'))
			}
		}
		if tc.unsafe_depth == 0 && !tc.current_fn_declared_unsafe() && lhs_node.value != '_'
			&& rhs_is_map_value && rhs_node.kind == .ident
			&& !tc.expr_is_unsafe_reference_alias(rhs_id) && !is_mut_map_alias_receiver {
			tc.record_error_at(.assignment_mismatch, 'cannot copy map: call `move` or `clone` method (or use a reference)', rhs_id, rhs_node.pos)
		}
		if tc.unsafe_depth == 0 && lhs_is_mut && rhs_type is Array && rhs_node.kind == .selector
			&& tc.expr_can_take_address(rhs_id) {
			tc.record_error_at(.assignment_mismatch, 'use `mut array2 := array1.clone()` instead of `mut array2 := array1` (or use `unsafe`)', id, tc.assignment_operator_pos(node, lhs_id, rhs_id))
		}
		if rhs_type is Void && rhs_node.kind == .infix && rhs_node.op == .left_shift {
			tc.cur_scope.insert_id(lhs_node.name_id(), lhs_node.value, rhs_type)
			tc.remember_expr_type(lhs_id, rhs_type)
			i += 2
			continue
		}
		mut expected := rhs_type
		if explicit_expected !is Void {
			expected = explicit_expected
			rhs_type = tc.resolve_expr(rhs_id, expected)
			if !tc.expr_compatible(rhs_id, rhs_type, expected)
				&& !tc.pointer_value_compatible(rhs_type, expected) {
				tc.type_mismatch(.assignment_mismatch, 'cannot assign `${rhs_type.name()}` to `${expected.name()}`', id)
			}
		}
		owner := tc.insert_decl_lhs(lhs_id, expected, lhs_is_mut)
		tc.record_bool_condition_binding(owner, rhs_id, expected, lhs_is_mut)
		tc.record_pointer_binding_alias(owner, rhs_id, expected)
		clean_decl_type := unalias_type(expected)
		// A collection alias created with `unsafe` shares its source's storage: a map
		// reference (`m2 := unsafe { m1 }`) or an array slice (`view := unsafe { a[..] }`).
		// Record the binding so reads through it are treated as mutable dependencies.
		if owner.storage_key().len > 0 && tc.expr_is_unsafe_reference_alias(rhs_id)
			&& (clean_decl_type is Map || clean_decl_type is Array || clean_decl_type is ArrayFixed) {
			tc.prepare_unsafe_alias_owner_write()
			tc.fn_context.unsafe_reference_alias_owners[owner.storage_key()] = true
		}
		if lhs_node.value != '_' && lhs_is_mut {
			tc.check_mutable_array_immutable_references(rhs_id)
			tc.record_mutable_decl_branch_immutable_notices(rhs_id)
			if immutable_source_id := tc.immutable_reference_source(rhs_id, rhs_type) {
				source := tc.a.node(immutable_source_id)
				tc.record_notice_at(.assignment_mismatch, '`${source.value}` is immutable, cannot have a mutable reference to an immutable object', immutable_source_id, tc.node_value_diagnostic_pos(immutable_source_id))
				tc.fn_context.immutable_reference_aliases[lhs_node.value] = true
			}
			if tc.call_immutable_alias_source(rhs_id) != none {
				tc.fn_context.immutable_reference_aliases[lhs_node.value] = true
			}
			if rhs_node.kind == .ident && !tc.ident_is_mutable_lvalue(rhs_node.value)
				&& tc.type_contains_mutable_reference_data(rhs_type) {
				tc.fn_context.immutable_reference_aliases[lhs_node.value] = true
			}
		}
		if owner.storage_key().len > 0 && decl_assign_is_shared_marker(node.value) {
			lhs := tc.a.nodes[int(lhs_id)]
			if lhs.kind == .ident && lhs.value.len > 0 {
				tc.mark_shared_binding_owner(lhs.value, owner)
			}
		}
		if owner.storage_key().len > 0 && tc.expr_initializes_shared_array(rhs_id) {
			lhs := tc.a.nodes[int(lhs_id)]
			if lhs.kind == .ident && lhs.value.len > 0 {
				tc.mark_shared_array_binding_owner(lhs.value, owner)
			}
		}
		$if ownership ? {
			tc.ownership_after_decl_assign(lhs_id, rhs_id, expected, id)
		}
		tc.track_method_value_local(lhs_id, rhs_id)
		tc.track_variadic_fn_value_local(lhs_id, rhs_id)
		tc.track_capturing_fn_literal_local(lhs_id, rhs_id, owner)
		i += 2
	}
}

// check_valid_decl_assign performs only the resolution state updates needed by
// later expressions and code generation. The building-v input is already known
// to be valid, so recreating declaration diagnostics here is redundant work.
fn (mut tc TypeChecker) check_valid_decl_assign(id flat.NodeId, node flat.Node) {
	if tc.check_multi_return_decl_assign(id, node) {
		return
	}
	if tc.check_multi_value_list_decl_assign(id, node) {
		return
	}
	if tc.check_assignment_marker(id, node) {
		return
	}
	mut i := 0
	for i + 1 < node.children_count {
		lhs_id := tc.a.child(&node, i)
		rhs_id := tc.a.child(&node, i + 1)
		lhs_node := tc.a.node(lhs_id)
		if lhs_node.kind != .ident {
			tc.check_node(rhs_id)
			i += 2
			continue
		}
		explicit_expected := if node.children_count == 2 && node.typ != 0 {
			tc.parse_type(node.typ)
		} else {
			empty_type
		}
		if explicit_expected is Void {
			tc.check_node(rhs_id)
		} else {
			tc.check_node_with_expected_context(rhs_id, explicit_expected)
		}
		mut inferred := tc.decl_assign_inferred_type(rhs_id)
		if explicit_expected !is Void {
			inferred = tc.resolve_expr(rhs_id, explicit_expected)
		}
		lhs_is_mut := tc.decl_lhs_is_mut(node, lhs_id)
		owner := tc.insert_decl_lhs(lhs_id, if explicit_expected is Void {
			inferred
		} else {
			*explicit_expected
		}, lhs_is_mut)
		tc.record_bool_condition_binding(owner, rhs_id, if explicit_expected is Void {
			inferred
		} else {
			*explicit_expected
		}, lhs_is_mut)
		if owner.storage_key().len > 0 && decl_assign_is_shared_marker(node.value) {
			tc.mark_shared_binding_owner(lhs_node.value, owner)
		}
		if owner.storage_key().len > 0 && tc.expr_initializes_shared_array(rhs_id) {
			tc.mark_shared_array_binding_owner(lhs_node.value, owner)
		}
		i += 2
	}
}

fn (tc &TypeChecker) current_fn_declared_unsafe() bool {
	fn_id := flat.NodeId(tc.fn_context.node_id)
	return tc.valid_node_id(fn_id) && tc.declaration_has_attribute(fn_id, 'unsafe')
}

fn (tc &TypeChecker) expr_is_unsafe_reference_alias(id flat.NodeId) bool {
	return tc.expr_is_reference_alias(id, false)
}

fn (tc &TypeChecker) expr_is_reference_alias(id flat.NodeId, unsafe_context bool) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind in [.block, .match_branch] {
		if node.children_count == 0 {
			return false
		}
		return tc.expr_is_reference_alias(tc.a.child(node, node.children_count - 1), unsafe_context
			|| node.value == 'unsafe')
	}
	if node.kind == .ident {
		if unsafe_context {
			return true
		}
		owner := tc.cur_scope.lookup_owner_id(node.name_id()) or { return false }
		return tc.fn_context.unsafe_reference_alias_owners[owner.storage_key()]
	}
	if unsafe_context && node.kind in [.selector, .index] {
		return true
	}
	if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
		return tc.expr_is_reference_alias(tc.a.child(node, node.children_count - 1), unsafe_context)
	}
	if node.kind == .if_expr {
		if node.children_count < 3 {
			return false
		}
		return tc.expr_is_reference_alias(tc.a.child(node, 1), unsafe_context)
			&& tc.expr_is_reference_alias(tc.a.child(node, 2), unsafe_context)
	}
	if node.kind == .match_stmt {
		if node.children_count < 2 || !tc.match_has_else_or_exhaustive_coverage(*node) {
			return false
		}
		for i in 1 .. node.children_count {
			branch := tc.a.child_node(node, i)
			if branch.kind != .match_branch
				|| !tc.expr_is_reference_alias(tc.a.child(node, i), unsafe_context) {
				return false
			}
		}
		return true
	}
	return false
}

fn (tc &TypeChecker) static_initializer_is_constant(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind in [.int_literal, .float_literal, .bool_literal, .char_literal, .string_literal,
		.enum_val, .nil_literal, .none_expr, .sizeof_expr, .typeof_expr] {
		return true
	}
	if node.kind == .ident {
		return tc.const_key_for_name(node.value) != none
	}
	if node.kind == .selector {
		return tc.enum_selector_type(node) != none
	}
	if node.kind == .block {
		return node.value == 'unsafe' && node.children_count == 1
			&& tc.static_initializer_is_constant(tc.a.child(node, 0))
	}
	if node.kind !in [.infix, .prefix, .paren, .expr_stmt, .cast_expr, .array_literal, .array_init,
		.map_init, .struct_init, .field_init] {
		return false
	}
	for i in 0 .. node.children_count {
		if !tc.static_initializer_is_constant(tc.a.child(node, i)) {
			return false
		}
	}
	return true
}

fn (mut tc TypeChecker) check_multi_value_list_decl_assign(id flat.NodeId, node flat.Node) bool {
	lhs_ids := tc.multi_assign_lhs_ids(node)
	rhs_count := tc.multi_assign_rhs_count(node)
	if lhs_ids.len == 0 || rhs_count <= 1 {
		return false
	}
	if lhs_ids.len == 1 {
		first_rhs_id := tc.multi_assign_rhs_id(node, 0)
		tc.check_node(first_rhs_id)
		unexpected_rhs_id := tc.multi_assign_rhs_id(node, 1)
		unexpected_rhs := tc.a.node(unexpected_rhs_id)
		mut pos := unexpected_rhs.pos
		if unexpected_rhs.kind == .call && unexpected_rhs.children_count > 0 {
			callee := tc.a.child_node(unexpected_rhs, 0)
			if callee.kind == .selector {
				pos = tc.method_call_name_pos(*unexpected_rhs, *callee)
			}
		}
		tc.record_error_at(.assignment_mismatch, 'unexpected `,` in expression, use `;` or a new line to separate statements',
			unexpected_rhs_id, pos)
		tc.insert_decl_lhs(lhs_ids[0], unknown_type('invalid variable'),
			tc.decl_lhs_is_mut(node, lhs_ids[0]))
		tc.fn_context.continue_after_unknown_ident = true
		return true
	}
	mut rhs_ids := []flat.NodeId{cap: rhs_count}
	mut multi_ids := []flat.NodeId{}
	mut multi_types := []MultiReturn{}
	mut right_len := rhs_count
	for i in 0 .. rhs_count {
		rhs_id := tc.multi_assign_rhs_id(node, i)
		rhs_ids << rhs_id
		rhs_type := tc.resolve_type(rhs_id)
		if multi := tc.multi_return_assignment_type(rhs_id, rhs_type) {
			multi_ids << rhs_id
			multi_types << multi
			right_len = multi.types.len
		}
	}
	if multi_ids.len == 0 && lhs_ids.len == right_len {
		return false
	}
	for rhs_id in rhs_ids {
		tc.check_node(rhs_id)
	}
	if multi_ids.len > 0 {
		diagnostic_index := 0
		multi_id := multi_ids[diagnostic_index]
		multi_type := multi_types[diagnostic_index]
		tc.record_error_at(.assignment_mismatch, 'cannot use multi-value ${Type(multi_type).name()} in single-value context', multi_id, tc.multi_value_single_context_pos(multi_id))
	}
	if lhs_ids.len != right_len {
		variables := if lhs_ids.len == 1 { 'variable' } else { 'variables' }
		values := if right_len == 1 { 'value' } else { 'values' }
		first_rhs_id := rhs_ids[0]
		message := if call_name := tc.assignment_rhs_call_name(first_rhs_id) {
			'assignment mismatch: ${lhs_ids.len} ${variables} but `${call_name}()` returns ${right_len} ${values}'
		} else {
			'assignment mismatch: ${lhs_ids.len} ${variables} ${right_len} ${values}'
		}
		tc.record_error_at(.assignment_mismatch, message, id, tc.assignment_operator_pos(node, lhs_ids[0], first_rhs_id))
	}
	return true
}

fn (tc &TypeChecker) multi_value_single_context_pos(id flat.NodeId) token.Pos {
	node := tc.a.node(id)
	if node.kind == .if_expr {
		return token.new_span(node.pos.id, node.pos.offset, node.pos.offset + 2)
	}
	if node.kind == .match_stmt {
		file := tc.a.source_files[node.pos.id] or { return node.pos }
		source := tc.source_texts_by_file[file.name] or { return node.pos }
		start := int_max(0, node.pos.offset)
		end := int_min(source.len, node.pos.end)
		if start < end {
			if relative := source[start..end].index('{') {
				return token.new_span(node.pos.id, start, start + relative + 1)
			}
		}
	}
	return tc.array_element_diagnostic_pos(id)
}

fn (mut tc TypeChecker) check_mutable_array_immutable_references(id flat.NodeId) {
	if tc.unsafe_depth > 0 || !tc.valid_node_id(id) {
		return
	}
	node := tc.a.node(id)
	if node.kind != .array_literal {
		return
	}
	for i in 0 .. node.children_count {
		elem_id := tc.a.child(node, i)
		elem := tc.a.node(elem_id)
		if elem.kind != .prefix || elem.op != .amp || elem.children_count == 0 {
			continue
		}
		source_id := tc.a.child(elem, 0)
		source := tc.a.node(source_id)
		if source.kind == .ident && !tc.ident_is_mutable_lvalue(source.value)
			&& tc.const_key_for_name(source.value) == none {
			tc.record_warning_at(.assignment_mismatch, 'cannot add a reference to an immutable object to a mutable array', elem_id, tc.address_operator_pos(elem_id))
		}
	}
}

fn (mut tc TypeChecker) record_mutable_decl_branch_immutable_notices(id flat.NodeId) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.node(id)
	if node.kind == .if_expr || node.kind == .match_stmt {
		for i in 1 .. node.children_count {
			tc.record_mutable_decl_branch_immutable_notices(tc.branch_tail_expr_id(tc.a.child(node, i)))
		}
		return
	}
	if node.kind != .ident || tc.ident_is_mutable_lvalue(node.value) {
		return
	}
	typ := unalias_type(tc.resolve_type(id))
	// Fixed arrays own their element storage. A value copy cannot create a
	// mutable alias unless the copied elements themselves hold shared storage.
	if typ is ArrayFixed && !tc.collection_copy_shares_storage(typ) {
		return
	}
	if typ is Array || typ is ArrayFixed || typ is Map {
		tc.record_notice_at(.assignment_mismatch, 'left-side of assignment expects a mutable reference, but variable `${node.value}` is immutable, declare it with `mut` to make it mutable or clone it', id, tc.node_value_diagnostic_pos(id))
	}
}

fn (tc &TypeChecker) type_contains_mutable_reference_data(typ Type) bool {
	clean := unalias_type(typ)
	if clean is Array || clean is Map {
		return true
	}
	if clean is ArrayFixed {
		return unalias_type(clean.elem_type) is Pointer
	}
	if clean is Struct {
		for field in tc.struct_fields_for_init(clean.source_type_id()) {
			field_type := unalias_type(field.typ)
			if field_type is Array || field_type is Map {
				return true
			}
		}
	}
	return false
}

fn (mut tc TypeChecker) check_mutable_alias_assignment_lhs(id flat.NodeId, rhs_id flat.NodeId) {
	if tc.unsafe_depth > 0 || tc.node_is_in_translated_file(id)
		|| tc.expr_is_unsafe_reference_alias(rhs_id) || !tc.valid_node_id(id) {
		return
	}
	node := tc.a.node(id)
	if node.kind == .selector {
		if node.children_count > 0 {
			base_id := tc.a.child(node, 0)
			base := tc.a.node(base_id)
			if base.kind == .call && unalias_type(tc.resolve_type(base_id)) is Pointer
				&& tc.call_immutable_alias_source(base_id) != none {
				tc.record_error_at(.assignment_mismatch, '`${tc.source_text_for_node(id)}` aliases mutable data from an immutable value', id, tc.node_value_diagnostic_pos(id))
				return
			}
		}
		if root_id := tc.lvalue_root_ident(id) {
			root := tc.a.node(root_id)
			root_type := unalias_type(tc.resolve_type(root_id))
			if root.kind == .ident && (root_type is Pointer || root_type is ArrayFixed)
				&& tc.fn_context.immutable_reference_aliases[root.value] {
				tc.record_error_at(.assignment_mismatch, '`${tc.source_text_for_node(id)}` aliases mutable data from an immutable value', id, tc.node_value_diagnostic_pos(id))
			}
		}
		return
	}
	if node.kind == .index && node.children_count > 0 {
		base_id := tc.a.child(node, 0)
		base := tc.a.node(base_id)
		mut aliases :=
			(base.kind == .ident && tc.fn_context.immutable_reference_aliases[base.value])
				|| (base.kind == .call && tc.call_immutable_alias_source(base_id) != none)
		if base.kind == .selector {
			if root_id := tc.lvalue_root_ident(base_id) {
				root := tc.a.node(root_id)
				aliases = aliases || tc.fn_context.immutable_reference_aliases[root.value]
			}
		}
		if aliases && !tc.mutable_alias_has_fresh_map_storage(base_id)
			&& !tc.map_field_has_fresh_storage(base_id) && !tc.lvalue_is_inline_fixed_array(base_id) {
			tc.record_error_at(.assignment_mismatch, '`${tc.source_text_for_node(base_id)}` aliases mutable data from an immutable value, clone it first (or use `unsafe`)', base_id, if base.kind in [
				.ident,
				.selector,
			] {
				tc.node_value_diagnostic_pos(base_id)
			} else {
				base.pos
			})
		}
		return
	}
}

// A fixed array is stored inside the variable or struct that holds it, so a copy of an
// immutable value has elements of its own, and writing one of them cannot reach the
// value it was copied from.
fn (mut tc TypeChecker) lvalue_is_inline_fixed_array(id flat.NodeId) bool {
	typ := tc.lvalue_inline_storage_type(id) or { return false }
	return typ is ArrayFixed
}

// The declared type of an lvalue that a local variable holds by value: the variable
// itself, a field of a struct held that way, or an element of a fixed array held that
// way. A pointer, a dynamic array, a map or a smartcast on the way there leads to
// storage a copy still shares with its source, so none is returned for those, as it is
// for anything that cannot be looked into.
fn (mut tc TypeChecker) lvalue_inline_storage_type(id flat.NodeId) ?Type {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind == .paren && node.children_count > 0 {
		return tc.lvalue_inline_storage_type(tc.a.child(node, 0))
	}
	if node.kind !in [.ident, .selector, .index] || tc.smartcast_type(id) != none {
		return none
	}
	if node.kind == .ident {
		return *unalias_type(tc.resolve_type(id))
	}
	if node.children_count == 0 {
		return none
	}
	base_type := tc.lvalue_inline_storage_type(tc.a.child(node, 0))?
	if node.kind == .selector {
		if base_type is Struct {
			return *unalias_type(tc.struct_field_type(base_type.source_type_id(), node.value)?)
		}
		return none
	}
	if base_type is ArrayFixed && node.value != 'range' {
		return *unalias_type(base_type.elem_type)
	}
	return none
}

fn (mut tc TypeChecker) call_immutable_alias_source(id flat.NodeId) ?flat.NodeId {
	mut visiting := map[int]bool{}
	for source_id in tc.call_returned_alias_arguments(id, mut visiting) {
		if immutable := tc.immutable_alias_argument(source_id) {
			return immutable
		}
	}
	return none
}

// The `builtin` methods that answer with a new collection rather than a window onto
// the one they were called on, whatever they are given. `a[..]` is a slice and shares
// its storage, so it is not one of them; neither is `reverse`, which hands the
// receiver straight back when there are fewer than two elements to turn around.
const fresh_collection_builtins = ['array.clone', 'array.filter', 'array.map', 'array.repeat',
	'array.sorted', 'array.sorted_with_compare', 'map.clone', 'map.keys', 'map.values']!

// Whether a call is one of those, decided by the declaration it resolved to rather
// than by the name it was written with, so a method of one's own that happens to be
// called `map` is read like any other.
fn fresh_collection_builtin(resolved_name string, decl_module string) bool {
	return decl_module == 'builtin' && resolved_name in fresh_collection_builtins
}

// These build a new collection, but they fill it by copying elements across, and a
// copied element is only a copy as deep as the element goes. Copying a struct copies
// the array field inside it as a header, and the two arrays then share their data, so
// what is handed back is independent of what it was called on only where the elements
// carry nothing shareable.
//
// Which elements those are depends on the method. Most of them copy the receiver's
// across as they are, so the receiver's element type decides. `map` fills its result
// from a callback, so what the callback makes decides and the receiver's elements
// need not appear in it at all. `keys` and `values` each hand back one side of a map,
// and only that side is in what they return.
fn (mut tc TypeChecker) builtin_result_shares_storage(builtin_name string, id flat.NodeId) bool {
	receiver := tc.builtin_receiver_collection_type(id) or { return true }
	mut seen := map[u32]bool{}
	match builtin_name {
		'array.map' {
			elem := tc.array_map_result_elem_type(id) or { return true }
			return tc.type_can_hold_shared_storage(elem, mut seen)
		}
		'map.keys' {
			if receiver is Map {
				return tc.type_can_hold_shared_storage(receiver.key_type, mut seen)
			}
			return true
		}
		'map.values' {
			if receiver is Map {
				return tc.type_can_hold_shared_storage(receiver.value_type, mut seen)
			}
			return true
		}
		else {
			return tc.collection_copy_shares_storage(receiver)
		}
	}
}

// What `map` puts in the array it builds. Its element type is not resolved where this
// analysis runs, so it is read from the callback the same way the checker reads it:
// a lambda is resolved through its body, a function value through its return type,
// and an `it` expression under the binding that gives `it` its meaning.
fn (mut tc TypeChecker) array_map_result_elem_type(id flat.NodeId) ?Type {
	if !tc.valid_node_id(id) {
		return none
	}
	call := tc.a.node(id)
	elem := tc.array_map_return_elem_type(*call)
	clean := unalias_type(elem)
	if clean is Void || clean is Unknown {
		return none
	}
	return elem
}

fn (tc &TypeChecker) builtin_receiver_collection_type(id flat.NodeId) ?Type {
	if !tc.valid_node_id(id) {
		return none
	}
	call := tc.a.node(id)
	if call.children_count == 0 {
		return none
	}
	callee := tc.a.child_node(call, 0)
	if callee.kind != .selector || callee.children_count == 0 {
		return none
	}
	receiver := unalias_type(unwrap_pointer(tc.resolve_type(tc.a.child(callee, 0))))
	if receiver is Array || receiver is ArrayFixed || receiver is Map {
		return *receiver
	}
	return none
}

fn (tc &TypeChecker) collection_elements_are_known(collection Type) bool {
	clean := unalias_type(collection)
	if clean is Array {
		return unalias_type(clean.elem_type) !is Unknown
	}
	if clean is ArrayFixed {
		return unalias_type(clean.elem_type) !is Unknown
	}
	if clean is Map {
		return unalias_type(clean.value_type) !is Unknown
			&& unalias_type(clean.key_type) !is Unknown
	}
	return false
}

fn (tc &TypeChecker) collection_copy_shares_storage(collection Type) bool {
	clean := unalias_type(collection)
	mut seen := map[u32]bool{}
	if clean is Array {
		return tc.type_can_hold_shared_storage(clean.elem_type, mut seen)
	}
	if clean is ArrayFixed {
		return tc.type_can_hold_shared_storage(clean.elem_type, mut seen)
	}
	if clean is Map {
		return tc.type_can_hold_shared_storage(clean.key_type, mut seen)
			|| tc.type_can_hold_shared_storage(clean.value_type, mut seen)
	}
	return true
}

// Whether a value of this type can carry a reference to storage it shares with
// whatever it was copied from. Anything that cannot be looked into is taken to be
// able to, so an exemption resting on this is only given where it is certain.
fn (tc &TypeChecker) type_can_hold_shared_storage(typ Type, mut seen map[u32]bool) bool {
	clean := unalias_type(typ)
	if clean is Array || clean is Map || clean is Pointer || clean is Channel {
		return true
	}
	if clean is Interface || clean is SumType || clean is FnType || clean is MultiReturn {
		return true
	}
	if clean is Unknown {
		return true
	}
	if clean is ArrayFixed {
		return tc.type_can_hold_shared_storage(clean.elem_type, mut seen)
	}
	if clean is OptionType {
		return tc.type_can_hold_shared_storage(clean.base_type, mut seen)
	}
	if clean is ResultType {
		return tc.type_can_hold_shared_storage(clean.base_type, mut seen)
	}
	if clean is Struct {
		if seen[clean.source_type_id()] {
			// Already on the way in; a cycle adds nothing that is not already known.
			return false
		}
		seen[clean.source_type_id()] = true
		fields := tc.struct_fields_for_init(clean.source_type_id())
		if fields.len == 0 {
			// Nothing readable about it, so nothing about it can be ruled out.
			return true
		}
		for field in fields {
			if tc.type_can_hold_shared_storage(field.typ, mut seen) {
				return true
			}
		}
		return false
	}
	// A number, a boolean, a rune, an enum, a string: copied whole, sharing nothing
	// that can be written through.
	return false
}

fn (tc &TypeChecker) receiver_builtin_name(id flat.NodeId) ?string {
	if !tc.valid_node_id(id) {
		return none
	}
	call := tc.a.node(id)
	if call.children_count == 0 {
		return none
	}
	callee := tc.a.child_node(call, 0)
	if callee.kind != .selector || callee.children_count == 0 {
		return none
	}
	// A `&map` or `&[]T` receiver names the same builtin method as the value.
	receiver := unalias_type(unwrap_pointer(tc.resolve_type(tc.a.child(callee, 0))))
	mut qualified := ''
	if receiver is Map {
		qualified = 'map.${callee.value}'
	} else if receiver is Array {
		qualified = 'array.${callee.value}'
	} else {
		return none
	}
	if qualified in fresh_collection_builtins {
		return qualified
	}
	return none
}

fn (mut tc TypeChecker) call_returned_alias_arguments(id flat.NodeId, mut visiting map[int]bool) []flat.NodeId {
	if !tc.valid_node_id(id) {
		return []flat.NodeId{}
	}
	call := tc.a.node(id)
	if call.kind != .call || call.children_count == 0 {
		return []flat.NodeId{}
	}
	return_type := unalias_type(tc.resolve_type(id))
	if return_type is Unknown || return_type is Void {
		return tc.conservative_call_alias_arguments(*call, CallInfo{ has_receiver: true })
	}
	if return_type !is Array && return_type !is Map && return_type !is Pointer {
		return []flat.NodeId{}
	}
	info := tc.resolve_call_info(id, *call) or {
		return tc.conservative_call_alias_arguments(*call, CallInfo{})
	}
	decl_module := tc.fn_type_modules[info.name] or { tc.cur_module }
	// A builtin that builds a new collection is not a window onto the one it was
	// called on, so writing to what it hands back is not writing to the receiver.
	// Reading its body does not say so: they work through pointers this analysis has
	// to assume the worst of, and `map` and `filter` have no body here at all. They
	// are settled by the declaration the call resolved to, so a method of one's own
	// that happens to be called `map` is read like any other.
	mut builtin_name := ''
	if fresh_collection_builtin(info.name, decl_module) {
		builtin_name = info.name
	} else if info.name.len == 0 && info.has_receiver {
		// Some of them resolve to no declaration at all. Nothing of one's own can be
		// behind a name that resolved to nothing, so there it is what the receiver is
		// that names the method, and a struct of one's own is never an array or a map.
		builtin_name = tc.receiver_builtin_name(id) or { '' }
	}
	if builtin_name.len > 0 && !tc.builtin_result_shares_storage(builtin_name, id) {
		return []flat.NodeId{}
	}
	decl := tc.visible_mutation_fn_decl(info.name, decl_module) or {
		return tc.conservative_call_alias_arguments(*call, info)
	}
	if visiting[decl.idx] {
		return tc.conservative_call_alias_arguments(*call, info)
	}
	fn_node := tc.a.node(flat.NodeId(decl.idx))
	mut callee := tc.a.child_node(call, 0)
	if callee.kind == .index && callee.children_count > 0 {
		callee = tc.a.child_node(callee, 0)
	}
	mut args_by_param := map[string]flat.NodeId{}
	mut call_arg_index := 1
	mut param_index := 0
	for i in 0 .. fn_node.children_count {
		param := tc.a.child_node(fn_node, i)
		if param.kind != .param {
			break
		}
		if info.has_receiver && param_index == 0 {
			if callee.kind == .selector && callee.children_count > 0 {
				args_by_param[param.value] = tc.a.child(callee, 0)
			}
		} else if call_arg_index < call.children_count {
			args_by_param[param.value] = tc.call_arg_value(tc.a.child(call, call_arg_index))
			call_arg_index++
		}
		param_index++
	}
	// Inspect return expressions in their declaring function's scope. Resolving
	// a chained call can check its receiver, which must not see caller locals.
	file := if source := tc.a.source_files[fn_node.pos.id] { source.name } else { tc.cur_file }
	mut callee_view := tc.fork_type_parse_view(file, decl.mod)
	callee_view.smartcasts = map[string]Type{}
	// The return body belongs to the already checked program. Preserve its
	// expression and call resolution, including receivers bound as callee locals.
	callee_view.begin_sparse_transform_node_caches(tc.a.nodes.len)
	if tc.parallel_check_sparse {
		// A parallel checker owns only the dense node-cache slots of its current
		// item. The callee body can belong to an item of another worker, and the
		// types resolved here can live in this worker's scratch arena, so keep
		// entries outside that range in the view's private sparse caches.
		callee_view.check_range_lo = tc.check_range_lo
		callee_view.check_range_hi = tc.check_range_hi
	}
	callee_view.fn_context.node_id = decl.idx
	callee_view.fn_context.generic_params = generic_param_ids(fn_node.generic_params())
	callee_view.fn_context.return_type = info.return_type
	mut binding_index := 0
	for i in 0 .. fn_node.children_count {
		param := tc.a.child_node(fn_node, i)
		if param.kind != .param {
			break
		}
		param_type := if binding_index < info.params.len {
			info.params[binding_index]
		} else {
			callee_view.parse_scope_param_type(param.typ)
		}
		callee_view.cur_scope.insert_id(param.name_id(), param.value, param_type)
		binding_index++
	}
	visiting[decl.idx] = true
	mut sources := []flat.NodeId{}
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(fn_node, i)
		if tc.a.node(child_id).kind != .param {
			callee_view.collect_returned_alias_sources_in_scope(child_id, args_by_param, mut visiting,
				mut sources)
			callee_view.apply_post_if_exit_smartcasts(child_id)
			callee_view.apply_post_assert_smartcasts(child_id)
		}
	}
	visiting.delete(decl.idx)
	return sources
}

fn (mut tc TypeChecker) collect_returned_alias_sources_in_scope(id flat.NodeId, args_by_param map[string]flat.NodeId, mut visiting map[int]bool, mut sources []flat.NodeId) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr] {
		return
	}
	if node.kind == .return_stmt {
		for i in 0 .. node.children_count {
			sources << tc.returned_alias_arguments(tc.a.child(node, i), args_by_param, false,
				mut visiting)
		}
		return
	}
	if node.kind == .infix && node.op in [.logical_and, .logical_or]
		&& node.children_count >= 2 {
		lhs_id := tc.a.child(node, 0)
		tc.collect_returned_alias_sources_in_scope(lhs_id, args_by_param, mut visiting,
			mut sources)
		saved_smartcasts := clone_smartcasts(tc.smartcasts)
		smartcasts := if node.op == .logical_and {
			tc.extract_smartcasts(lhs_id)
		} else {
			tc.extract_else_branch_smartcasts(lhs_id)
		}
		for sc in smartcasts {
			if valid_string_data(sc.name) {
				tc.smartcasts[sc.name] = sc.typ
			}
		}
		tc.collect_returned_alias_sources_in_scope(tc.a.child(node, 1), args_by_param,
			mut visiting, mut sources)
		tc.smartcasts = saved_smartcasts
		return
	}
	if node.kind == .if_expr && node.children_count >= 2 {
		cond_id := tc.a.child(node, 0)
		saved_smartcasts := clone_smartcasts(tc.smartcasts)
		tc.push_scope()
		tc.collect_returned_alias_sources_in_scope(cond_id, args_by_param, mut visiting,
			mut sources)
		tc.restore_return_alias_guard_bindings(cond_id)
		for sc in tc.extract_smartcasts(cond_id) {
			tc.smartcasts[sc.name] = sc.typ
		}
		tc.collect_returned_alias_sources_in_scope(tc.a.child(node, 1), args_by_param,
			mut visiting, mut sources)
		tc.pop_scope()
		tc.smartcasts = clone_smartcasts(saved_smartcasts)
		if node.children_count >= 3 {
			tc.push_scope()
			for sc in tc.extract_else_branch_smartcasts(cond_id) {
				tc.smartcasts[sc.name] = sc.typ
			}
			tc.collect_returned_alias_sources_in_scope(tc.a.child(node, 2), args_by_param,
				mut visiting, mut sources)
			tc.pop_scope()
			tc.smartcasts = saved_smartcasts
		}
		return
	}
	if node.kind == .match_stmt && node.children_count >= 2 {
		subject_id := tc.a.child(node, 0)
		tc.collect_returned_alias_sources_in_scope(subject_id, args_by_param, mut visiting,
			mut sources)
		subject_key := tc.expr_key(subject_id)
		subject_type := unalias_type(tc.resolve_type(subject_id))
		saved_smartcasts := clone_smartcasts(tc.smartcasts)
		for i in 1 .. node.children_count {
			branch_id := tc.a.child(node, i)
			branch := tc.a.node(branch_id)
			n_conds := if branch.value == 'else' { 0 } else { branch.value.int() }
			if subject_key.len > 0 && valid_string_data(subject_key) && n_conds > 1
				&& subject_type is SumType
				&& tc.match_branch_all_sum_type_patterns(subject_type, branch, n_conds) {
				for j in 0 .. n_conds {
					cond := tc.a.node(tc.a.child(branch, j))
					pattern_source_id := tc.match_type_pattern(cond) or { continue }

					smartcast_type_source_id := tc.sum_variant_type_for_pattern(subject_type.source_type_id(), pattern_source_id) or {
						continue
					}

					tc.smartcasts = clone_smartcasts(saved_smartcasts)
					tc.smartcasts[subject_key] = tc.parse_type(smartcast_type_source_id)
					tc.collect_returned_alias_sources_in_scope(branch_id, args_by_param,
						mut visiting, mut sources)
				}
				tc.smartcasts = clone_smartcasts(saved_smartcasts)
				continue
			}
			tc.push_scope()
			tc.apply_match_branch_context_smartcasts(subject_key, subject_type,
				branch)
			tc.collect_returned_alias_sources_in_scope(branch_id, args_by_param, mut visiting,
				mut sources)
			tc.pop_scope()
			tc.smartcasts = clone_smartcasts(saved_smartcasts)
		}
		return
	}
	has_nested_scope := node.kind in [.block, .for_stmt, .for_in_stmt, .match_branch, .select_branch]
	mut saved_smartcasts := map[string]Type{}
	if has_nested_scope {
		saved_smartcasts = clone_smartcasts(tc.smartcasts)
		tc.push_scope()
	}
	for i in 0 .. node.children_count {
		if node.kind == .select_branch && node.value == 'recv' && i == 2 {
			binding_id := tc.a.child(node, 0)
			binding := tc.a.node(binding_id)
			if binding.kind == .ident && binding.value != '_' {
				typ := tc.cached_expr_type(binding_id) or {
					tc.resolve_type(tc.a.child(node, 1))
				}
				tc.cur_scope.insert_id(binding.name_id(), binding.value, typ)
			}
		}
		// Iterable and range-end handlers still see the enclosing scope.
		if node.kind == .for_in_stmt && i == node.value.int() {
			tc.restore_return_alias_for_in_bindings(*node)
		}
		// The first three loop children are init, condition, and post. Narrow
		// only the body, matching check_for_stmt's condition scope.
		if node.kind == .for_stmt && i == 3 {
			for sc in tc.extract_smartcasts(tc.a.child(node, 1)) {
				if valid_string_data(sc.name) {
					tc.smartcasts[sc.name] = sc.typ
				}
			}
		}
		child_id := tc.a.child(node, i)
		tc.collect_returned_alias_sources_in_scope(child_id, args_by_param,
			mut visiting, mut sources)
		tc.apply_post_if_exit_smartcasts(child_id)
		tc.apply_post_assert_smartcasts(child_id)
	}
	if node.kind == .decl_assign {
		for i, lhs_id in tc.multi_assign_lhs_ids(*node) {
			lhs := tc.a.node(lhs_id)
			if lhs.kind == .ident {
				typ := tc.return_alias_decl_binding_type(*node, i)
				owner := tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, typ)
				if tc.condition_type_is_bool_like(typ) && i < tc.multi_assign_rhs_count(*node) {
					tc.record_bool_condition_binding(owner, tc.multi_assign_rhs_id(*node, i),
						typ, tc.decl_lhs_is_mut(*node, lhs_id))
				}
			}
		}
	}
	if has_nested_scope {
		tc.pop_scope()
		tc.smartcasts = saved_smartcasts
	}
}

// Reconstruct lexical bindings without annotating the callee's shared AST caches.
fn (mut tc TypeChecker) restore_return_alias_for_in_bindings(node flat.Node) {
	header := node.value.int()
	if header < 3 || node.children_count < 3 {
		return
	}
	key_id := tc.a.child(&node, 0)
	val_id := tc.a.child(&node, 1)
	container_id := tc.a.child(&node, 2)
	mut key_type := builtin_int_type
	mut value_type := unknown_type('unresolved return alias iterator')
	if header == 4 {
		key_type = tc.range_loop_var_type(container_id, tc.a.child(&node, 3))
	} else {
		container := tc.for_in_iterable_type(container_id)
		yields_ref := node.op == .amp || tc.for_in_iterable_yields_ref(container_id)
		match container {
			Array, ArrayFixed {
				value_type = for_in_ref_binding_type(container.elem_type, yields_ref)
			}
			Map {
				key_type = container.key_type
				value_type = for_in_ref_binding_type(container.value_type, yields_ref)
			}
			String {
				value_type = builtin_u8_type
			}
			else {
				value_type = tc.iterator_for_in_elem_type(container) or { value_type }
			}
		}
		if !tc.valid_node_id(val_id) {
			key_type = value_type
		}
	}
	for i, binding_id in [key_id, val_id] {
		if !tc.valid_node_id(binding_id) {
			continue
		}
		binding := tc.a.node(binding_id)
		if binding.kind == .ident && binding.value != '_' {
			typ := tc.cached_expr_type(binding_id) or {
				if i == 0 { key_type } else { value_type }
			}
			tc.cur_scope.insert_id(binding.name_id(), binding.value, typ)
		}
	}
}

fn (mut tc TypeChecker) return_alias_decl_binding_type(node flat.Node, index int) Type {
	lhs_id := tc.multi_assign_lhs_id(node, index)
	cached_type_ref0 := tc.cached_expr_type_ref(lhs_id)
	if !isnil(cached_type_ref0) {
		if cached_type_ref0 !is Unknown && cached_type_ref0 !is Void {
			return *cached_type_ref0
		}
	}
	lhs_count := tc.multi_assign_lhs_count(node)
	rhs_count := tc.multi_assign_rhs_count(node)
	if rhs_count == lhs_count {
		if lhs_count == 1 && node.typ != 0 {
			return *tc.parse_type(node.typ)
		}
		return tc.resolve_type(tc.multi_assign_rhs_id(node, index))
	}
	if rhs_count == 1 {
		rhs_id := tc.multi_assign_rhs_id(node, 0)
		rhs_type := tc.resolve_type(rhs_id)
		if multi := tc.multi_return_assignment_type(rhs_id, rhs_type) {
			if index < multi.types.len {
				return multi.types[index]
			}
		}
	}
	return unknown_type('unresolved return alias binding')
}

fn (mut tc TypeChecker) restore_return_alias_guard_bindings(cond_id flat.NodeId) {
	if !tc.valid_node_id(cond_id) {
		return
	}
	cond := tc.a.node(cond_id)
	if cond.kind == .infix && cond.op == .logical_and && cond.children_count >= 2 {
		tc.restore_return_alias_guard_bindings(tc.a.child(cond, 0))
		tc.restore_return_alias_guard_bindings(tc.a.child(cond, 1))
		return
	}
	if cond.kind != .decl_assign || cond.children_count < 2 {
		return
	}
	rhs_id := tc.a.child(cond, 1)
	rhs_type := tc.cached_expr_type(rhs_id) or { tc.resolve_type(rhs_id) }
	mut payload := builtin_void_type
	if rhs_type is OptionType {
		payload = rhs_type.base_type
	} else if rhs_type is ResultType {
		payload = rhs_type.base_type
	}
	for i, lhs_id in tc.if_guard_lhs_ids(*cond) {
		lhs := tc.a.node(lhs_id)
		if lhs.kind != .ident || lhs.value == '_' {
			continue
		}
		binding_type := if payload is MultiReturn {
			payload.types[i] or { builtin_void_type }
		} else if i == 0 {
			payload
		} else {
			builtin_void_type
		}
		if binding_type !is Void {
			tc.cur_scope.insert_id(lhs.name_id(), lhs.value, binding_type)
		}
	}
}

fn (mut tc TypeChecker) returned_alias_arguments(id flat.NodeId, args_by_param map[string]flat.NodeId, addressed bool, mut visiting map[int]bool) []flat.NodeId {
	if !tc.valid_node_id(id) {
		return []flat.NodeId{}
	}
	node := tc.a.node(id)
	if node.kind == .ident && node.value in args_by_param {
		return [args_by_param[node.value]]
	}
	// Returning a stored pointer does not borrow the containing struct's storage.
	// Taking the field's address still aliases that storage.
	if node.kind == .selector && !addressed && unalias_type(tc.resolve_type(id)) is Pointer {
		return []flat.NodeId{}
	}
	if node.kind in [.index, .selector, .prefix, .paren, .cast_expr, .as_expr, .expr_stmt]
		&& node.children_count > 0 {
		return tc.returned_alias_arguments(tc.a.child(node, 0), args_by_param,
			addressed || (node.kind == .prefix && node.op == .amp), mut visiting)
	}
	if node.kind == .call {
		mut sources := []flat.NodeId{}
		for source_id in tc.call_returned_alias_arguments(id, mut visiting) {
			sources << tc.returned_alias_arguments(source_id, args_by_param, addressed, mut visiting)
		}
		return sources
	}
	return []flat.NodeId{}
}

// Without a readable callee body, pointer arguments may be returned unchanged,
// including through a voidptr result. Type erasure does not establish independence
// from those arguments; a caller can make that guarantee at an explicit unsafe boundary.
fn (tc &TypeChecker) conservative_call_alias_arguments(call flat.Node, info CallInfo) []flat.NodeId {
	mut sources := []flat.NodeId{}
	if info.has_receiver && call.children_count > 0 {
		callee := tc.a.child_node(&call, 0)
		if callee.kind == .selector && callee.children_count > 0 {
			receiver := tc.a.child(callee, 0)
			param_type := if info.params_known && info.params.len > 0 {
				info.params[0]
			} else {
				Type(Unknown{})
			}
			if tc.opaque_call_arg_can_be_returned(receiver, param_type) {
				sources << receiver
			}
		}
	}
	mut param_idx := if info.has_receiver { 1 } else { 0 }
	mut layout_known := !info.has_implicit_veb_ctx
	mut collapsed_target := Type(Unknown{})
	mut has_collapsed_target := false
	for i in 1 + info.arg_offset .. call.children_count {
		raw_arg := tc.a.child_node(&call, i)
		arg_id := tc.call_arg_value(tc.a.child(&call, i))
		if raw_arg.kind == .field_init {
			if !has_collapsed_target {
				collapsed_target = tc.opaque_call_param_type(info, param_idx, layout_known)
				has_collapsed_target = true
				param_idx++
			}
			// The fields form one temporary struct. Its reference parameter does not
			// turn a copied scalar field into a reference to the original scalar.
			field_type := tc.collapsed_field_expected_type(raw_arg.value, collapsed_target) or {
				Type(Unknown{})
			}
			if tc.opaque_call_copied_value_can_be_returned(tc.resolve_type(arg_id), field_type) {
				sources << arg_id
			}
			continue
		}
		if !info.is_variadic {
			if spread_id := tc.spread_arg_value(arg_id) {
				elem_type := array_like_elem_type(unwrap_pointer(tc.resolve_type(spread_id))) or {
					Type(Unknown{})
				}
				mut can_alias := !layout_known || !info.params_known || param_idx >= info.params.len
				for spread_param_idx in param_idx .. info.params.len {
					if tc.opaque_call_copied_value_can_be_returned(elem_type,
						tc.opaque_call_param_type(info, spread_param_idx, layout_known)) {
						can_alias = true
						break
					}
				}
				if can_alias {
					sources << spread_id
				}
				// A nonvariadic spread supplies all remaining parameters.
				param_idx = info.params.len
				layout_known = false
				continue
			}
		}
		param_type := tc.opaque_call_param_type(info, param_idx, layout_known)
		if tc.opaque_call_arg_can_be_returned(arg_id, param_type) {
			sources << arg_id
		}
		arg_type := unalias_type(tc.resolve_type(arg_id))
		param_idx += if arg_type is MultiReturn { arg_type.types.len } else { 1 }
	}
	return sources
}

fn (tc &TypeChecker) opaque_call_param_type(info CallInfo, param_idx int, layout_known bool) Type {
	formal_idx := if info.is_variadic && info.params.len > 0 && param_idx >= info.params.len - 1 {
		info.params.len - 1
	} else {
		param_idx
	}
	if !layout_known || !info.params_known || formal_idx >= info.params.len {
		return Type(Unknown{})
	}
	return tc.call_arg_expected_type(info, formal_idx)
}

// A scalar copied into a by-value parameter cannot alias the caller's storage.
// An implicit reference argument is still borrowed, even when its expression is
// scalar. Without a known formal type, keep conservative provenance. Structs and
// fixed arrays are kept because the callee can receive their storage by reference.
fn (tc &TypeChecker) opaque_call_arg_can_be_returned(id flat.NodeId, param_type Type) bool {
	typ := unalias_type(tc.resolve_type(id))
	if typ is Struct || typ is ArrayFixed {
		return true
	}
	return tc.opaque_call_copied_value_can_be_returned(typ, param_type)
}

fn (tc &TypeChecker) opaque_call_copied_value_can_be_returned(typ Type, param_type Type) bool {
	if unalias_type(param_type) is Pointer || type_contains_unknown(param_type) {
		return true
	}
	mut seen := map[u32]bool{}
	return tc.type_can_hold_shared_storage(typ, mut seen)
}

fn (tc &TypeChecker) immutable_alias_argument(id flat.NodeId) ?flat.NodeId {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind == .ident && !tc.ident_is_mutable_lvalue(node.value)
		&& tc.const_key_for_name(node.value) == none {
		return id
	}
	if node.kind in [.prefix, .paren, .cast_expr, .as_expr] && node.children_count > 0 {
		return tc.immutable_alias_argument(tc.a.child(node, 0))
	}
	return none
}

fn (mut tc TypeChecker) immutable_reference_source(id flat.NodeId, typ Type) ?flat.NodeId {
	if unalias_type(typ) !is Pointer || !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind == .ident && !tc.ident_is_mutable_lvalue(node.value)
		&& tc.const_key_for_name(node.value) == none {
		return id
	}
	if node.kind != .call {
		return none
	}
	// A pointer-returning constructor may accept borrowed pointer inputs without
	// returning an alias of them. Inspect the callee's return paths instead of
	// conservatively tainting every such result.
	return tc.call_immutable_alias_source(id)
}

fn (mut tc TypeChecker) record_invalid_decl_assign_lhs(node flat.Node, lhs_id flat.NodeId, rhs_id flat.NodeId) bool {
	lhs := tc.a.node(lhs_id)
	if lhs.kind == .paren {
		tc.record_error_at(.assignment_mismatch, 'parentheses are not supported on the left side of `:=`', lhs_id, lhs.pos)
		if lhs.children_count == 0 {
			return true
		}
		inner_id := tc.a.child(lhs, 0)
		inner := tc.a.node(inner_id)
		if inner.kind == .prefix && inner.op == .mul {
			if tc.unsafe_depth == 0 {
				tc.record_error_at(.assignment_mismatch, 'modifying variables via dereferencing can only be done in `unsafe` blocks', lhs_id, tc.assignment_operator_pos(node, lhs_id, rhs_id))
			}
			tc.record_error_at(.assignment_mismatch, 'non-name on the left side of `:=`', lhs_id, tc.prefix_operator_pos(inner_id, '*'))
		}
		return true
	}
	if lhs.kind != .prefix {
		return false
	}
	op := tc.source_text_for_node(lhs_id).trim_space()[..1]
	if lhs.op == .amp {
		tc.record_error_at(.assignment_mismatch, 'cannot use a reference on the left side of `:=`', lhs_id, tc.prefix_operator_pos(lhs_id, op))
	} else {
		tc.record_error_at(.assignment_mismatch, 'cannot use `${op}` on the left of `:=`', lhs_id, tc.prefix_operator_pos(lhs_id, op))
	}
	tc.record_error_at(.assignment_mismatch, 'non-name on the left side of `:=`', lhs_id, tc.prefix_operator_pos(lhs_id, op))
	return true
}

fn (tc &TypeChecker) assignment_rhs_call_name(id flat.NodeId) ?string {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind == .call {
		callee_node := tc.a.child_node(node, 0)
		if callee_node.kind == .selector {
			if callee_node.children_count > 0 {
				base := tc.a.child_node(callee_node, 0)
				if base.kind == .ident && !tc.ident_resolves_to_value(base.value)
					&& (tc.type_symbol_known(tc.qualify_type_name(base.source_value_id()))
						|| tc.resolve_selective_import_type_symbol_text_id(base.value) != none) {
					return tc.call_display_name(node)
				}
			}
			return callee_node.value
		}
		if callee, _, _ := tc.unknown_method_call_parts(node) {
			return callee.value
		}
		return tc.call_display_name(node)
	}
	if node.kind in [.paren, .expr_stmt, .or_expr] && node.children_count > 0 {
		return tc.assignment_rhs_call_name(tc.a.child(node, 0))
	}
	return none
}

fn (tc &TypeChecker) unresolved_multi_assign_method_call_name(id flat.NodeId) ?string {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind in [.paren, .expr_stmt, .or_expr] && node.children_count > 0 {
		return tc.unresolved_multi_assign_method_call_name(tc.a.child(node, 0))
	}
	if node.kind != .call || node.children_count == 0 {
		return none
	}
	callee := tc.a.child_node(node, 0)
	if callee.kind != .selector || callee.children_count == 0 {
		return none
	}
	base := tc.a.child_node(callee, 0)
	if base.kind == .ident && tc.resolve_import_alias(base.value) == none
		&& !tc.lvalue_ident_is_known(base.value)
		&& tc.static_assoc_fn_key_for_base(base.source_value_id(), callee.value) == none {
		return callee.value
	}
	return none
}

fn (tc &TypeChecker) unsafe_block_none_expr_id(id flat.NodeId) ?flat.NodeId {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind != .block || node.value != 'unsafe' {
		return none
	}
	tail_id := tc.branch_tail_expr_id(id)
	if tc.valid_node_id(tail_id) && tc.a.node(tail_id).kind == .none_expr {
		return tail_id
	}
	return none
}

fn (mut tc TypeChecker) check_const_reference_assignment(lhs_id flat.NodeId, rhs_id flat.NodeId, is_decl bool, decl_is_mut bool) {
	lhs := tc.a.node(lhs_id)
	if const_id := tc.addressed_const_ident(rhs_id) {
		const_node := tc.a.node(const_id)
		key := tc.const_key_for_name(const_node.value) or { return }
		if is_decl {
			if expr_id := tc.const_exprs[key] {
				expr := tc.a.node(expr_id)
				if expr.kind == .int_literal {
					value := tc.source_text_for_node(expr_id)
					tc.record_error_with_details_at(.assignment_mismatch, 'cannot assign a pointer to a constant with an integer literal value', const_id, tc.node_value_diagnostic_pos(const_id), [
						'Specify the type for the constant value. Example:',
						'         `const ${const_node.value} = int(${value})`',
					])
				}
			}
		}
		const_type := unalias_type(tc.const_types[key] or { Type(Unknown{}) })
		if const_type is Array {
			return
		}
		if lhs.kind == .ident && lhs.value != '_' {
			tc.record_error_at(.assignment_mismatch, 'cannot have mutable reference to const `${const_node.value}`', rhs_id, tc.address_operator_pos(rhs_id))
		}
	}
	addressed_id := tc.addressed_ident(rhs_id) or { return }
	addressed := tc.a.node(addressed_id)
	requests_mutable_reference := if is_decl {
		decl_is_mut
	} else {
		tc.assignment_target_requests_mutable_reference(lhs_id, false)
	}
	if requests_mutable_reference && tc.unsafe_depth == 0 && !tc.expr_is_inside_unsafe_block(rhs_id)
		&& !tc.ident_is_mutable_lvalue(addressed.value) {
		tc.record_error_at(.assignment_mismatch, '`${addressed.value}` is immutable, cannot have a mutable reference to it', rhs_id, tc.address_operator_pos(rhs_id))
	}
}

fn (tc &TypeChecker) addressed_const_ident(id flat.NodeId) ?flat.NodeId {
	ident_id := tc.addressed_ident(id) or { return none }
	name := tc.a.node(ident_id).value
	// A local or a parameter of the same name shadows the const, as in check_ident.
	if tc.cur_scope != unsafe { nil } {
		if _ := tc.non_file_scope_type(name) {
			return none
		}
	}
	if _ := tc.const_key_for_name(name) {
		return ident_id
	}
	return none
}

fn (tc &TypeChecker) addressed_ident(id flat.NodeId) ?flat.NodeId {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind != .prefix || node.op != .amp || node.children_count == 0 {
		return none
	}
	mut child_id := tc.a.child(node, 0)
	mut child := tc.a.node(child_id)
	for child.kind == .paren && child.children_count > 0 {
		child_id = tc.a.child(child, 0)
		child = tc.a.node(child_id)
	}
	if child.kind != .ident {
		return none
	}
	return child_id
}

fn (tc &TypeChecker) assignment_target_requests_mutable_reference(lhs_id flat.NodeId, is_decl bool) bool {
	lhs := tc.a.node(lhs_id)
	if lhs.kind != .ident || lhs.value == '_' {
		return false
	}
	if is_decl {
		return false
	}
	return tc.ident_is_mutable_lvalue(lhs.value)
}

fn (tc &TypeChecker) address_operator_pos(id flat.NodeId) token.Pos {
	if !tc.valid_node_id(id) {
		return token.Pos{}
	}
	node := tc.a.node(id)
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	start := int_max(0, node.pos.offset)
	end := int_min(node.pos.end, source.len)
	if start < end {
		if relative := source[start..end].index('&') {
			op_start := start + relative
			return token.new_span(node.pos.id, op_start, op_start + 1)
		}
	}
	return node.pos
}

fn (tc &TypeChecker) decl_non_name_lhs_pos(id flat.NodeId) token.Pos {
	if !tc.valid_node_id(id) {
		return token.Pos{}
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .selector {
		return tc.node_value_diagnostic_pos(id)
	}
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	start := int_max(0, node.pos.offset)
	end := int_min(node.pos.end, source.len)
	if start < end {
		if relative := source[start..end].last_index('[') {
			suffix_start := start + relative
			return token.new_span(node.pos.id, suffix_start, end)
		}
	}
	return node.pos
}

// cur_scope_depth returns the number of enclosing scopes (the current scope's parent-chain
// length), used to tell a dominating top-level reassignment from one nested in a branch/loop.
fn (tc &TypeChecker) cur_scope_depth() int {
	mut d := 0
	mut s := tc.cur_scope
	for s != unsafe { nil } {
		d++
		s = s.parent
	}
	return d
}

fn clone_scope_binding_owner_map(src map[string][]ScopeBindingOwner) map[string][]ScopeBindingOwner {
	mut out := src.clone()
	for _, mut owners in out {
		owners = owners.clone()
	}
	return out
}

// track_method_value_local records (or clears) a local variable bound to a method value, so a
// later `return cb` / `arr << cb` retains any stack-backed mutable-receiver lifetime hazard.
fn (mut tc TypeChecker) track_method_value_local(lhs_id flat.NodeId, rhs_id flat.NodeId) {
	if int(lhs_id) < 0 {
		return
	}
	lhs := tc.a.nodes[int(lhs_id)]
	if lhs.kind != .ident || lhs.value.len == 0 || lhs.value == '_' {
		return
	}
	if tc.expr_is_method_value(rhs_id) {
		tc.fn_context.method_value_locals[lhs.value] = true
		tc.fn_context.method_value_local_depth[lhs.value] = tc.cur_scope_depth()
		tc.mark_method_value_local_owner(lhs.value)
		if tc.method_value_has_stack_mut_receiver(rhs_id) {
			if owner := tc.cur_scope.lookup_owner_id(lhs.name_id()) {
				owner_key := owner.storage_key()
				if owner_key.len > 0 {
					tc.fn_context.method_value_stack_mut_owners[owner_key] = true
				}
			}
		}
	} else if lhs.value in tc.fn_context.method_value_locals {
		// Reassigned to a non-method-value. Only clear the marker when this reassignment
		// dominates later uses — at the same or a shallower scope than where the local was
		// marked. A reassignment in a deeper conditional/loop scope does not run on every path
		// (`mut cb := c.report; if x { cb = plain }; return cb`), so the local may still hold the
		// method value; keep the maybe-method marker and let the later escape be rejected.
		marked_depth := tc.fn_context.method_value_local_depth[lhs.value] or { 0 }
		if tc.cur_scope_depth() <= marked_depth {
			tc.unmark_current_method_value_local_owner(lhs.value)
		}
	}
}

fn (mut tc TypeChecker) mark_method_value_local_owner(name string) {
	if tc.cur_scope == unsafe { nil } {
		return
	}
	owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(name)) or { return }
	owner_key := owner.storage_key()
	if owner_key.len == 0 {
		return
	}
	mut owners := tc.fn_context.method_value_local_owners[name] or { []ScopeBindingOwner{} }
	for existing in owners {
		if existing.storage_key() == owner_key {
			return
		}
	}
	owners << owner
	tc.fn_context.method_value_local_owners[name] = owners
}

fn (mut tc TypeChecker) unmark_current_method_value_local_owner(name string) {
	if tc.cur_scope == unsafe { nil } {
		return
	}
	owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(name)) or { return }
	owner_key := owner.storage_key()
	if owner_key.len == 0 {
		return
	}
	owners := tc.fn_context.method_value_local_owners[name] or { return }
	mut keep := []ScopeBindingOwner{cap: owners.len}
	for existing in owners {
		if existing.storage_key() != owner_key {
			keep << existing
		} else {
			tc.fn_context.method_value_stack_mut_owners.delete(owner_key)
		}
	}
	if keep.len == 0 {
		tc.fn_context.method_value_locals.delete(name)
		tc.fn_context.method_value_local_depth.delete(name)
		tc.fn_context.method_value_local_owners.delete(name)
	} else {
		tc.fn_context.method_value_local_owners[name] = keep
	}
}

fn (tc &TypeChecker) current_binding_is_method_value_local(name string) bool {
	if name == '' || name !in tc.fn_context.method_value_locals {
		return false
	}
	if tc.cur_scope == unsafe { nil } {
		return true
	}
	owners := tc.fn_context.method_value_local_owners[name] or { return true }
	current_owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(name)) or {
		// Fn literals can be checked after their body has been lifted away from the
		// lexical scope that declared the captured alias. If there is no nearer
		// binding, keep treating the tracked name as the outer method-value local so
		// mutable-receiver escape checks can still follow it.
		return true
	}
	current_key := current_owner.storage_key()
	for owner in owners {
		if current_key.len > 0 && owner.storage_key() == current_key {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) current_method_value_local_has_stack_mut_receiver(name string) bool {
	if name == '' {
		return false
	}
	owners := tc.fn_context.method_value_local_owners[name] or { return false }
	if tc.cur_scope != unsafe { nil } {
		if current_owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(name)) {
			current_key := current_owner.storage_key()
			if current_key.len > 0 {
				return tc.fn_context.method_value_stack_mut_owners[current_key]
			}
		}
	}
	// A lifted nested literal can be checked without the outer lexical scope that
	// owns a captured method-value alias. Conservatively retain its mutable-receiver
	// marker.
	for owner in owners {
		if tc.fn_context.method_value_stack_mut_owners[owner.storage_key()] {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) track_variadic_fn_value_local(lhs_id flat.NodeId, rhs_id flat.NodeId) {
	if int(lhs_id) < 0 {
		return
	}
	lhs := tc.a.nodes[int(lhs_id)]
	if lhs.kind != .ident || lhs.value.len == 0 || lhs.value == '_' {
		return
	}
	if tc.expr_is_variadic_fn_value(rhs_id) {
		tc.fn_context.fn_value_variadic_locals[lhs.value] = true
		tc.fn_context.fn_value_variadic_local_depth[lhs.value] = tc.cur_scope_depth()
		tc.mark_variadic_fn_value_local_owner(lhs.value)
	} else if lhs.value in tc.fn_context.fn_value_variadic_locals {
		marked_depth := tc.fn_context.fn_value_variadic_local_depth[lhs.value] or { 0 }
		if tc.cur_scope_depth() <= marked_depth {
			tc.unmark_current_variadic_fn_value_local_owner(lhs.value)
		}
	}
}

fn (mut tc TypeChecker) mark_variadic_fn_value_local_owner(name string) {
	if tc.cur_scope == unsafe { nil } {
		return
	}
	owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(name)) or { return }
	owner_key := owner.storage_key()
	if owner_key.len == 0 {
		return
	}
	mut owners := tc.fn_context.fn_value_variadic_local_owners[name] or { []ScopeBindingOwner{} }
	for existing in owners {
		if existing.storage_key() == owner_key {
			return
		}
	}
	owners << owner
	tc.fn_context.fn_value_variadic_local_owners[name] = owners
}

fn (mut tc TypeChecker) unmark_current_variadic_fn_value_local_owner(name string) {
	if tc.cur_scope == unsafe { nil } {
		return
	}
	owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(name)) or { return }
	owner_key := owner.storage_key()
	if owner_key.len == 0 {
		return
	}
	owners := tc.fn_context.fn_value_variadic_local_owners[name] or { return }
	mut keep := []ScopeBindingOwner{cap: owners.len}
	for existing in owners {
		if existing.storage_key() != owner_key {
			keep << existing
		}
	}
	if keep.len == 0 {
		tc.fn_context.fn_value_variadic_locals.delete(name)
		tc.fn_context.fn_value_variadic_local_depth.delete(name)
		tc.fn_context.fn_value_variadic_local_owners.delete(name)
	} else {
		tc.fn_context.fn_value_variadic_local_owners[name] = keep
	}
}

fn (tc &TypeChecker) current_binding_is_variadic_fn_value_local(name string) bool {
	if name == '' || name !in tc.fn_context.fn_value_variadic_locals {
		return false
	}
	if tc.cur_scope == unsafe { nil } {
		return true
	}
	owners := tc.fn_context.fn_value_variadic_local_owners[name] or { return true }
	for owner in owners {
		if tc.cur_scope.nearest_binding_owned_by_id(flat.source_type_id(name), owner) {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) mark_capturing_fn_literal_local_owner(name string) {
	if tc.cur_scope == unsafe { nil } {
		return
	}
	owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(name)) or { return }
	owner_key := owner.storage_key()
	if owner_key.len == 0 {
		return
	}
	mut owners := tc.fn_context.capturing_fn_literal_local_owners[name] or { []ScopeBindingOwner{} }
	for existing in owners {
		if existing.storage_key() == owner_key {
			return
		}
	}
	owners << owner
	tc.fn_context.capturing_fn_literal_local_owners[name] = owners
}

fn (mut tc TypeChecker) unmark_current_capturing_fn_literal_local_owner(name string) {
	if tc.cur_scope == unsafe { nil } {
		return
	}
	owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(name)) or { return }
	owner_key := owner.storage_key()
	if owner_key.len == 0 {
		return
	}
	owners := tc.fn_context.capturing_fn_literal_local_owners[name] or { return }
	mut keep := []ScopeBindingOwner{cap: owners.len}
	for existing in owners {
		if existing.storage_key() != owner_key {
			keep << existing
		}
	}
	if keep.len == 0 {
		tc.fn_context.capturing_fn_literal_locals.delete(name)
		tc.fn_context.capturing_fn_literal_local_depth.delete(name)
		tc.fn_context.capturing_fn_literal_local_owners.delete(name)
	} else {
		tc.fn_context.capturing_fn_literal_local_owners[name] = keep
	}
}

fn (tc &TypeChecker) current_binding_is_capturing_fn_literal_local(name string) bool {
	if name == '' || name !in tc.fn_context.capturing_fn_literal_locals {
		return false
	}
	if tc.cur_scope == unsafe { nil } {
		return true
	}
	owners := tc.fn_context.capturing_fn_literal_local_owners[name] or { return true }
	for owner in owners {
		if tc.cur_scope.nearest_binding_owned_by_id(flat.source_type_id(name), owner) {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) mark_shared_binding_owner(name string, owner ScopeBindingOwner) {
	owner_key := owner.storage_key()
	if name == '' || owner_key.len == 0 {
		return
	}
	mut owners := tc.fn_context.shared_owners[name] or { []ScopeBindingOwner{} }
	for existing in owners {
		if existing.storage_key() == owner_key {
			return
		}
	}
	owners << owner
	tc.fn_context.shared_owners[name] = owners
}

fn (mut tc TypeChecker) mark_shared_array_binding_owner(name string, owner ScopeBindingOwner) {
	owner_key := owner.storage_key()
	if name == '' || owner_key.len == 0 {
		return
	}
	mut owners := tc.fn_context.shared_array_owners[name] or { []ScopeBindingOwner{} }
	for existing in owners {
		if existing.storage_key() == owner_key {
			return
		}
	}
	owners << owner
	tc.fn_context.shared_array_owners[name] = owners
}

fn (tc &TypeChecker) current_binding_is_shared(name string) bool {
	if name == '' || tc.cur_scope == unsafe { nil } {
		return false
	}
	// Without a `shared` global only the local bindings below can be shared.
	if tc.shared_global_names.len > 0 {
		if owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(name)) {
			if tc.binding_owner_is_global(owner) && tc.shared_global_names[name] {
				return true
			}
		}
		qname := tc.qualify_name(name)
		if qname != name {
			if owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(qname)) {
				if tc.binding_owner_is_global(owner) && tc.shared_global_names[qname] {
					return true
				}
			}
		}
	}
	owners := tc.fn_context.shared_owners[name] or { return false }
	for owner in owners {
		if tc.cur_scope.nearest_binding_owned_by_id(flat.source_type_id(name), owner) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) current_binding_is_shared_array(name string) bool {
	if name == '' || tc.cur_scope == unsafe { nil } {
		return false
	}
	if tc.current_binding_has_shared_elements(name) {
		return true
	}
	if !tc.current_binding_is_shared(name) {
		return false
	}
	typ := tc.cur_scope.lookup_id(flat.source_type_id(name)) or { return false }
	return unalias_and_unwrap_pointer_type(typ) is Array
}

fn (tc &TypeChecker) current_binding_has_shared_elements(name string) bool {
	if name == '' || tc.cur_scope == unsafe { nil } {
		return false
	}
	if owners := tc.fn_context.shared_array_owners[name] {
		for owner in owners {
			if tc.cur_scope.nearest_binding_owned_by_id(flat.source_type_id(name), owner) {
				return true
			}
		}
	}
	return false
}

fn (tc &TypeChecker) current_binding_is_shared_map(name string) bool {
	if !tc.current_binding_is_shared(name) {
		return false
	}
	typ := tc.cur_scope.lookup_id(flat.source_type_id(name)) or { return false }
	return unalias_and_unwrap_pointer_type(typ) is Map
}

fn (tc &TypeChecker) expr_initializes_shared_array(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .paren && node.children_count > 0 {
		return tc.expr_initializes_shared_array(tc.a.child(node, 0))
	}
	if node.kind !in [.array_init, .array_literal] {
		return false
	}
	return flat.source_type_syntax(node.typ).shared_fragment() || tc.node_source_starts_with(id, '[]shared ')
}

fn (tc &TypeChecker) shared_array_element_index(id flat.NodeId) ?flat.NodeId {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind == .index && node.children_count > 0 {
		base_id := tc.a.child(node, 0)
		base := tc.a.node(base_id)
		if base.kind == .ident && tc.current_binding_has_shared_elements(base.value) {
			return id
		}
		return tc.shared_array_element_index(base_id)
	}
	if node.kind in [.selector, .paren] && node.children_count > 0 {
		return tc.shared_array_element_index(tc.a.child(node, 0))
	}
	return none
}

fn (tc &TypeChecker) shared_array_autolock_lvalue(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .ident && tc.current_binding_is_shared_array(node.value) {
		parent_id := tc.direct_parent_id(id)
		if tc.valid_node_id(parent_id) {
			parent := tc.a.node(parent_id)
			return parent.kind == .infix && parent.op == .left_shift && parent.children_count >= 2
				&& tc.a.child(parent, 0) == id && tc.expr_is_standalone_statement(parent_id)
		}
	}
	if node.kind == .index && node.children_count > 0 {
		base := tc.a.child_node(node, 0)
		if base.kind != .ident || (!tc.current_binding_is_shared_array(base.value)
			&& !tc.current_binding_is_shared_map(base.value)) {
			return false
		}
		parent_id := tc.direct_parent_id(id)
		if tc.valid_node_id(parent_id) {
			parent := tc.a.node(parent_id)
			return parent.kind == .postfix && parent.op in [.inc, .dec]
				&& parent.children_count == 1 && tc.a.child(parent, 0) == id
				&& tc.expr_is_standalone_statement(parent_id)
		}
	}
	return false
}

fn (tc &TypeChecker) expr_is_variadic_fn_value(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= tc.a.nodes.len {
		return false
	}
	if fn_type := fn_type_from_type(tc.resolve_type(id)) {
		if fn_type.is_variadic {
			return true
		}
	}

	if name := tc.resolved_fn_value_name(id) {
		return tc.fn_variadic[name] or { false }
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.ident {
			if tc.current_binding_is_variadic_fn_value_local(node.value) {
				return true
			}
			if !tc.name_bound_as_value(node.value) {
				key := tc.ident_fn_value_key(node.value) or { return false }
				return tc.fn_variadic[key] or { false }
			}
			return false
		}
		.selector {
			if tc.selector_base_bound_as_value(node) {
				return false
			}
			key := tc.selector_fn_value_key(node) or { return false }
			return tc.fn_variadic[key] or { false }
		}
		.cast_expr, .paren, .expr_stmt {
			if node.children_count == 0 {
				return false
			}
			return tc.expr_is_variadic_fn_value(tc.a.child(&node, 0))
		}
		else {
			return false
		}
	}
}

fn (mut tc TypeChecker) track_capturing_fn_literal_local(lhs_id flat.NodeId, rhs_id flat.NodeId, owner ScopeBindingOwner) {
	if int(lhs_id) < 0 {
		return
	}
	lhs := tc.a.nodes[int(lhs_id)]
	if lhs.kind != .ident || lhs.value.len == 0 || lhs.value == '_' {
		return
	}
	mut binding_owner := owner
	if binding_owner.storage_key().len == 0 {
		binding_owner = tc.cur_scope.lookup_owner_id(lhs.name_id()) or { ScopeBindingOwner{} }
	}
	if binding_owner.storage_key().len == 0 {
		return
	}
	binding_key := binding_owner.storage_key()
	if tc.expr_is_capturing_fn_literal_value(rhs_id) {
		tc.capturing_fn_literal_locals[binding_key] = true
		tc.capturing_fn_literal_local_depth[binding_key] = tc.cur_scope_depth()
		tc.capturing_fn_literal_return_unsupported[binding_key] =
			tc.expr_is_unsupported_returned_capturing_fn_literal_value(rhs_id)
		return
	}
	if !tc.capturing_fn_literal_locals[binding_key] {
		return
	}
	marked_depth := tc.capturing_fn_literal_local_depth[binding_key] or { 0 }
	if tc.cur_scope_depth() <= marked_depth {
		tc.capturing_fn_literal_locals.delete(binding_key)
		tc.capturing_fn_literal_local_depth.delete(binding_key)
		tc.capturing_fn_literal_return_unsupported.delete(binding_key)
	}
}

fn (mut tc TypeChecker) decl_assign_inferred_type(rhs_id flat.NodeId) Type {
	if int(rhs_id) < 0 || int(rhs_id) >= tc.a.nodes.len {
		return unknown_type('missing declaration initializer')
	}
	rhs := tc.a.nodes[int(rhs_id)]
	if rhs.kind == .cast_expr && rhs.source_value_id() != 0 {
		typ := tc.parse_type(rhs.source_value_id())
		if typ !is Unknown {
			return *typ
		}
	}
	if smartcast := tc.smartcast_type(rhs_id) {
		if rhs.kind == .ident && tc.lexical_smartcast_type(rhs_id, rhs.value) == none
			&& !tc.none_guard_fallthrough_unwraps(rhs_id, rhs.value)
			&& !(tc.comptime_static_depth > 0 && tc.cur_comptime_variant_loop_vars.len > 0) {
			// A guard/assert fallthrough narrows reads of the original binding, but V1
			// infers a new declaration from its declared type. Lexical branch and loop
			// smartcasts, and the `if x == none { return }` unwrap, still infer the
			// narrowed type.
			if declared := tc.cur_scope.lookup_id(rhs.name_id()) {
				return declared
			}
		}
		return smartcast
	}
	ident_id := tc.unwrap_value_expr_id(rhs_id)
	ident := tc.a.node(ident_id)
	if ident.kind == .ident {
		raw_type := tc.resolve_type(ident_id)
		if base := tc.mut_param_base_for_current_ident(ident.value, raw_type) {
			if !isnil(tc.fn_context.closure_scope)
				&& tc.current_fn_param_is_mut_receiver(ident.value)
				&& tc.type_has_declaration_attribute(base, 'heap') {
				return Type(Pointer{ base_type: tc.intern_type_reference(base) })
			}
			return base
		}
	}
	if rhs.kind == .selector {
		if declared := tc.selector_declared_value_type(rhs) {
			if declared is OptionType || declared is ResultType {
				return declared
			}
		}
	}
	if typ := tc.infer_fn_value_decl_type(rhs_id) {
		return typ
	}
	if rhs.kind == .if_expr {
		return tc.if_expr_tail_type(rhs_id)
	}
	return tc.resolve_type(rhs_id)
}

fn (mut tc TypeChecker) record_decl_map_or_unwrap_copy(rhs_id flat.NodeId) bool {
	clean_id := tc.unwrap_paren_expr_id(rhs_id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	or_expr := tc.a.node(clean_id)
	if or_expr.kind != .or_expr || or_expr.children_count == 0 {
		return false
	}
	source_id := tc.a.child(or_expr, 0)
	source := tc.a.node(source_id)
	if source.kind == .call || (or_expr.value == '!'
		&& tc.a.node(tc.unwrap_paren_expr_id(source_id)).kind == .map_init) {
		return false
	}
	if or_expr.value in ['?', '!'] {
		tc.record_error_at(.assignment_mismatch, 'cannot copy map: call `move` or `clone` method (or use a reference)', clean_id, source.pos)
		return true
	}
	if or_expr.children_count < 2 {
		return false
	}
	pos := if clean_id != rhs_id {
		tc.a.node(rhs_id).pos
	} else {
		match source.kind {
			.selector { tc.node_value_diagnostic_pos(source_id) }
			.ident { source.pos }
			.index { tc.or_block_operator_pos(source_id, tc.a.child(or_expr, 1)) }
			.prefix { tc.prefix_operator_pos(source_id, '<-') }
			else { source.pos }
		}
	}
	tc.record_error_at(.assignment_mismatch, 'cannot copy map: unwrapping a map with `or {}` still copies it; use `(x or { ... }).clone()` (or a reference)', clean_id, pos)
	return true
}

fn (mut tc TypeChecker) infer_fn_value_decl_type(rhs_id flat.NodeId) ?Type {
	if int(rhs_id) < 0 || int(rhs_id) >= tc.a.nodes.len {
		return none
	}
	rhs := tc.a.nodes[int(rhs_id)]
	if rhs.kind == .cast_expr {
		cast_type := tc.parse_type(rhs.source_value_id())
		if cast_type is OptionType || cast_type is ResultType {
			return none
		}
	}
	if tc.fn_value_shadowed_by_value(rhs) {
		return none
	}
	key := tc.fn_value_key(rhs) or { return none }
	typ := tc.fn_type_from_key(key) or { return none }
	tc.remember_resolved_fn_value_chain(rhs_id, key)
	tc.register_synth_type(rhs_id, typ)
	return typ
}

fn (tc &TypeChecker) fn_value_shadowed_by_value(node flat.Node) bool {
	match node.kind {
		.ident {
			return tc.name_bound_as_value(node.value)
		}
		.selector {
			return tc.selector_base_bound_as_value(node)
		}
		.cast_expr, .paren, .expr_stmt {
			if node.children_count == 0 {
				return false
			}
			return tc.fn_value_shadowed_by_value(tc.a.child_node(&node, 0))
		}
		else {
			return false
		}
	}
}

// lvalue_is_local_var reports whether an assignment target is safe to receive a method value:
// the blank discard `_` (stores nothing) or a plain function-local variable bound under its bare
// name in the current scope. Non-local storage (a struct field `h.cb`, an array/map element
// `cbs[i]`, or a module-level global, which lives in file_scope under its qualified name and so
// misses a bare lookup) is not. A method value may alias a local (tracked for a later escape) but
// must not be stored into anything that outlives the call site.
fn (tc &TypeChecker) lvalue_is_local_var(lhs_id flat.NodeId) bool {
	if int(lhs_id) < 0 {
		return false
	}
	lhs := tc.a.nodes[int(lhs_id)]
	if lhs.kind != .ident || lhs.value.len == 0 {
		return false
	}
	if lhs.value == '_' {
		return true
	}
	return tc.cur_scope.lookup_id(lhs.name_id()) != none
}

fn (tc &TypeChecker) selector_base_bound_as_value(node flat.Node) bool {
	if node.children_count == 0 {
		return false
	}
	base := tc.a.child_node(&node, 0)
	match base.kind {
		.ident {
			return tc.name_bound_as_value(base.value)
		}
		.selector {
			return tc.selector_base_bound_as_value(base)
		}
		.cast_expr, .paren, .expr_stmt {
			if base.children_count == 0 {
				return false
			}
			return tc.fn_value_shadowed_by_value(tc.a.child_node(base, 0))
		}
		else {
			return false
		}
	}
}

fn (tc &TypeChecker) name_bound_as_value(name string) bool {
	if name == '' {
		return false
	}
	if typ := tc.cur_scope.lookup_id(flat.source_type_id(name)) {
		return typ !is Void
	}
	if typ := tc.file_scope.lookup_id(flat.source_type_id(name)) {
		return typ !is Void
	}
	return false
}

// check_multi_return_decl_assign validates check multi return decl assign state for types.
fn (mut tc TypeChecker) check_multi_return_decl_assign(id flat.NodeId, node flat.Node) bool {
	if node.children_count < 3 {
		return false
	}
	rhs_id := tc.a.child(&node, 1)
	rhs := tc.a.nodes[int(rhs_id)]
	lhs_ids := tc.multi_assign_lhs_ids(node)
	if tc.multi_assign_rhs_count(node) != 1 {
		return false
	}
	if lhs_ids.len > 1 {
		if call_name := tc.unresolved_multi_assign_method_call_name(rhs_id) {
			tc.check_node(rhs_id)
			if tc.errors.len > 0 && is_unresolved_name_type(tc.resolve_type(rhs_id)) {
				// The receiver did not resolve, so the number of values is unknown.
				for lhs_id in lhs_ids {
					tc.insert_decl_lhs(lhs_id, unresolved_name_type(), tc.decl_lhs_is_mut(node,
						lhs_id))
				}
				return true
			}
			if tc.should_diagnose(id) {
				tc.record_error_at(.assignment_mismatch, 'assignment mismatch: ${lhs_ids.len} variables but `${call_name}()` returns 0 values', id, tc.assignment_operator_pos(node, lhs_ids[0], rhs_id))
			}
			for lhs_id in lhs_ids {
				tc.insert_decl_lhs(lhs_id, unknown_type('invalid variable'), tc.decl_lhs_is_mut(node, lhs_id))
			}
			tc.fn_context.continue_after_unknown_ident = true
			return true
		}
	}
	if lhs_ids.len > 1 && rhs.kind == .ident && !tc.lvalue_ident_is_known(rhs.value) {
		variables := if lhs_ids.len == 1 { 'variable' } else { 'variables' }
		tc.record_error_at(.assignment_mismatch, 'assignment mismatch: ${lhs_ids.len} ${variables} 1 value', id, tc.assignment_operator_pos(node, lhs_ids[0], rhs_id))
		for lhs_id in lhs_ids {
			tc.insert_decl_lhs(lhs_id, unknown_type('invalid variable'), tc.decl_lhs_is_mut(node, lhs_id))
		}
		return true
	}
	if rhs.kind == .match_stmt {
		tc.check_node(rhs_id)
		if !tc.match_has_else_or_exhaustive_coverage(rhs) {
			if tc.should_diagnose(id) {
				tc.record_error(.assignment_mismatch, 'match expression must be exhaustive for multi-return assignment', id)
			}
			tc.insert_match_multi_return_recovery_bindings(rhs, lhs_ids, node)
			return true
		}
		if rhs_types := tc.match_multi_return_types(rhs_id, lhs_ids.len) {
			tc.register_synth_type(rhs_id, MultiReturn{
				types: rhs_types
			})
			for i, lhs_id in lhs_ids {
				tc.insert_decl_lhs(lhs_id, rhs_types[i], tc.decl_lhs_is_mut(node, lhs_id))
			}
			$if ownership ? {
				tc.ownership_after_multi_return_decl_assign(lhs_ids, rhs_id, MultiReturn{
					types: rhs_types
				}, id)
			}
			return true
		}
		if tc.match_has_incompatible_multi_return_branches(rhs_id, lhs_ids.len) {
			if tc.should_diagnose(id) {
				tc.record_error(.assignment_mismatch, 'multi-return assignment mismatch: expression branches must all produce ${lhs_ids.len} compatible values', id)
			}
			tc.insert_match_multi_return_recovery_bindings(rhs, lhs_ids, node)
			return true
		}
		// Tuple tails (`.a { c, '.zst', 'zstd' }`) resolve like if-expr branches.
		if rhs_types := tc.multi_expr_tail_types(rhs_id, lhs_ids.len) {
			if tc.reject_all_none_multi_tail_slot(rhs_id, rhs_types, lhs_ids, node) {
				return true
			}
			tc.register_synth_type(rhs_id, MultiReturn{
				types: rhs_types
			})
			for i, lhs_id in lhs_ids {
				tc.insert_decl_lhs(lhs_id, rhs_types[i], tc.decl_lhs_is_mut(node, lhs_id))
			}
			$if ownership ? {
				tc.ownership_after_multi_return_decl_assign(lhs_ids, rhs_id, MultiReturn{
					types: rhs_types
				}, id)
			}
			return true
		}
		if tc.should_diagnose(id) {
			if tc.match_has_tuple_tail_values(rhs_id, lhs_ids.len) {
				tc.record_error(.assignment_mismatch, 'match expression branches cannot produce multiple assignment values', id)
			} else {
				tc.record_error(.assignment_mismatch, 'multi-return assignment mismatch: expression branches must all produce ${lhs_ids.len} compatible values', id)
			}
		}
		tc.insert_match_multi_return_recovery_bindings(rhs, lhs_ids, node)
		return true
	}
	if rhs.kind == .if_expr {
		tc.check_node(rhs_id)
		if rhs_types := tc.multi_expr_tail_types(rhs_id, lhs_ids.len) {
			if tc.reject_all_none_multi_tail_slot(rhs_id, rhs_types, lhs_ids, node) {
				return true
			}
			tc.register_synth_type(rhs_id, MultiReturn{
				types: rhs_types
			})
			for i, lhs_id in lhs_ids {
				tc.insert_decl_lhs(lhs_id, rhs_types[i], tc.decl_lhs_is_mut(node, lhs_id))
			}
			$if ownership ? {
				tc.ownership_after_multi_return_decl_assign(lhs_ids, rhs_id, MultiReturn{
					types: rhs_types
				}, id)
			}
			return true
		}
		if tc.expr_subtree_has_error(rhs_id) {
			// Keep bindings after a branch mismatch to avoid undefined-variable cascades.
			if groups := tc.multi_expr_tail_type_groups(rhs_id, lhs_ids.len) {
				if groups.len > 0 {
					for i, lhs_id in lhs_ids {
						tc.insert_decl_lhs(lhs_id, groups[0][i], tc.decl_lhs_is_mut(node, lhs_id))
					}
					return true
				}
			}
		}
		rhs_type := tc.resolve_type(rhs_id)
		if rhs_type !is MultiReturn || tc.expr_has_tuple_tail_values(rhs_id, lhs_ids.len) {
			if tc.should_diagnose(id) {
				tc.record_error(.assignment_mismatch, 'multi-return assignment mismatch: expression branches must all produce ${lhs_ids.len} compatible values', id)
			}
			return true
		}
	}
	if rhs.kind == .lock_expr {
		tc.check_node(rhs_id)
		if rhs_types := tc.multi_expr_tail_types(rhs_id, lhs_ids.len) {
			if tc.reject_all_none_multi_tail_slot(rhs_id, rhs_types, lhs_ids, node) {
				return true
			}
			tc.register_synth_type(rhs_id, MultiReturn{
				types: rhs_types
			})
			for i, lhs_id in lhs_ids {
				tc.insert_decl_lhs(lhs_id, rhs_types[i], tc.decl_lhs_is_mut(node, lhs_id))
			}
			$if ownership ? {
				tc.ownership_after_multi_return_decl_assign(lhs_ids, rhs_id, MultiReturn{
					types: rhs_types
				}, id)
			}
			return true
		}
	}
	mut rhs_type := tc.multi_assign_rhs_type(rhs_id, rhs)
	mut rhs_checked := false
	mut rhs_multi := MultiReturn{}
	mut found_multi := false
	mut unhandled_multi := false
	for _ in 0 .. 2 {
		if multi := tc.multi_return_assignment_type(rhs_id, rhs_type) {
			rhs_multi = multi
			found_multi = true
			break
		}
		if _ := tc.unhandled_wrapped_multi_return_type(rhs_id, rhs_type) {
			unhandled_multi = true
			break
		}
		if rhs_checked {
			break
		}
		tc.check_node(rhs_id)
		rhs_checked = true
		rhs_type = tc.multi_assign_rhs_type(rhs_id, rhs)
	}
	invalid_return_count := rhs_type is Unknown
		|| (rhs_type is MultiReturn && rhs_type.types.len == 0)
		|| rhs_type.source_type_id() == flat.source_type_unknown
	if lhs_ids.len > 1 && invalid_return_count {
		if call_name := tc.assignment_rhs_call_name(rhs_id) {
			if tc.should_diagnose(id) {
				tc.record_error_at(.assignment_mismatch, 'assignment mismatch: ${lhs_ids.len} variables but `${call_name}()` returns 0 values', id, tc.assignment_operator_pos(node, lhs_ids[0], rhs_id))
			}
			for lhs_id in lhs_ids {
				tc.insert_decl_lhs(lhs_id, unknown_type('invalid variable'), tc.decl_lhs_is_mut(node, lhs_id))
			}
			return true
		}
	}
	rhs_type_name := rhs_type.name()
	if unhandled_multi {
		if !rhs_checked {
			tc.check_node(rhs_id)
		}
		if tc.should_diagnose(id) {
			if rhs.kind == .call {
				handler := if rhs_type is OptionType { '?' } else { '!' }
				tc.record_error_at(.assignment_mismatch, '${tc.call_display_name(rhs)}() returns `${rhs_type_name}`, so it should have either an `or {}` block, or `${handler}` at the end', rhs_id, rhs.pos)
			} else {
				tc.record_error(.assignment_mismatch, 'multi-return assignment from `${rhs_type_name}` requires `or {}`, `!`, or `?` handling', id)
			}
		}
		if wrapped_multi := multi_return_payload_type(rhs_type) {
			for i, lhs_id in lhs_ids {
				if i < wrapped_multi.types.len {
					tc.insert_decl_lhs(lhs_id, wrapped_multi.types[i], tc.decl_lhs_is_mut(node, lhs_id))
				}
			}
		}
		return true
	}
	if found_multi {
		if !rhs_checked {
			tc.check_node(rhs_id)
		}
		if lhs_ids.len != rhs_multi.types.len {
			if tc.should_diagnose(id) {
				tc.record_error(.assignment_mismatch, 'multi-return assignment mismatch: ${lhs_ids.len} variables but `${rhs_type_name}` has ${rhs_multi.types.len} values', id)
			}
			return true
		}
		for i, lhs_id in lhs_ids {
			tc.insert_decl_lhs(lhs_id, rhs_multi.types[i], tc.decl_lhs_is_mut(node, lhs_id))
		}
		$if ownership ? {
			tc.ownership_after_multi_return_decl_assign(lhs_ids, rhs_id, rhs_multi, id)
		}
		return true
	}
	if lhs_ids.len > 1 {
		if !rhs_checked {
			tc.check_node(rhs_id)
		}
		if tc.should_diagnose(id) {
			tc.record_error(.assignment_mismatch, 'multi-return assignment mismatch: ${lhs_ids.len} variables but `${rhs_type_name}` has 1 values', id)
		}
		return true
	}
	return false
}

fn (mut tc TypeChecker) multi_assign_rhs_type(rhs_id flat.NodeId, rhs flat.Node) Type {
	if rhs.kind == .call {
		if info0 := tc.resolve_call_info(rhs_id, rhs) {
			info := tc.specialized_plain_generic_call_info(rhs, info0)
			if info.return_type !is Unknown && info.return_type !is Void {
				return info.return_type
			}
		}
	}
	return tc.resolve_type(rhs_id)
}

fn (mut tc TypeChecker) insert_match_multi_return_recovery_bindings(match_node flat.Node, lhs_ids []flat.NodeId, decl_node flat.Node) {
	mut recovered_types := []Type{}
	for i in 1 .. match_node.children_count {
		branch_id := tc.a.child(&match_node, i)
		if groups := tc.multi_expr_branch_tail_type_groups(branch_id, lhs_ids.len, true) {
			if groups.len > 0 {
				recovered_types = groups[0]
				break
			}
		}
	}
	for i, lhs_id in lhs_ids {
		typ := recovered_types[i] or { unknown_type('invalid variable') }
		tc.insert_decl_lhs(lhs_id, typ, tc.decl_lhs_is_mut(decl_node, lhs_id))
	}
}

fn (tc &TypeChecker) multi_expr_tail_types(expr_id flat.NodeId, count int) ?[]Type {
	groups := tc.multi_expr_tail_type_groups(expr_id, count) or { return none }
	if groups.len == 0 {
		return none
	}
	for group in groups {
		if group.len != count {
			return none
		}
	}
	mut tail_types := []Type{cap: count}
	for slot in 0 .. count {
		mut promoted := builtin_none_type
		mut has_value := false
		mut has_none := false
		// Infer the payload across every value arm before applying `none`.
		// An inferred Option must not look like an explicit wrapped-call mismatch
		// when another plain value arm follows it.
		for group in groups {
			actual := group[slot]
			if unalias_type(actual) is None {
				has_none = true
				continue
			}
			if has_value {
				promoted = tc.promoted_multi_tail_type(promoted, actual) or { return none }
			} else {
				promoted = actual
				has_value = true
			}
		}
		if has_none {
			promoted = tc.promoted_multi_tail_type(promoted, builtin_none_type) or { return none }
		}
		tail_types << promoted
	}
	return tail_types
}

fn (mut tc TypeChecker) reject_all_none_multi_tail_slot(expr_id flat.NodeId, tail_types []Type, lhs_ids []flat.NodeId, decl_node flat.Node) bool {
	for typ in tail_types {
		if unalias_type(typ) is None {
			tc.record_error_at(.assignment_mismatch, 'cannot assign a `none` value to a variable',
				expr_id, tc.a.node(expr_id).pos)
			for i, lhs_id in lhs_ids {
				tc.insert_decl_lhs(lhs_id, tail_types[i], tc.decl_lhs_is_mut(decl_node, lhs_id))
			}
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) enclosing_multi_assign_value_count(expr_id flat.NodeId) int {
	parent_id := tc.direct_parent_id(expr_id)
	if !tc.valid_node_id(parent_id) {
		return 0
	}
	parent := tc.a.nodes[int(parent_id)]
	if parent.kind !in [.decl_assign, .assign] || tc.multi_assign_rhs_count(parent) != 1 {
		return 0
	}
	lhs_count := tc.multi_assign_lhs_count(parent)
	if lhs_count <= 1 || tc.multi_assign_rhs_id(parent, 0) != expr_id {
		return 0
	}
	return lhs_count
}

fn (tc &TypeChecker) multi_expr_tail_type_groups(expr_id flat.NodeId, count int) ?[][]Type {
	if count <= 0 || !tc.valid_node_id(expr_id) {
		return none
	}
	node := tc.a.nodes[int(expr_id)]
	match node.kind {
		.if_expr {
			if node.children_count < 3 {
				return none
			}
			mut groups := tc.multi_expr_branch_tail_type_groups(tc.a.child(&node, 1), count, false) or {
				return none
			}
			else_groups := tc.multi_expr_tail_type_groups(tc.a.child(&node, 2), count) or {
				return none
			}
			groups << else_groups
			return groups
		}
		.match_stmt {
			if node.children_count < 2 || !tc.match_has_else_or_exhaustive_coverage(node) {
				return none
			}
			mut groups := [][]Type{}
			for i in 1 .. node.children_count {
				branch_groups := tc.multi_expr_branch_tail_type_groups(tc.a.child(&node, i), count, true) or {
					return none
				}
				groups << branch_groups
			}
			return groups
		}
		.block, .match_branch {
			return tc.multi_expr_branch_tail_type_groups(expr_id, count, false)
		}
		.lock_expr {
			if node.children_count > 0 {
				return tc.multi_expr_tail_type_groups(tc.a.child(&node, node.children_count - 1), count)
			}
		}
		.expr_stmt {
			if node.children_count > 0 {
				return tc.multi_expr_tail_type_groups(tc.a.child(&node, 0), count)
			}
		}
		else {}
	}
	return none
}

fn (tc &TypeChecker) multi_expr_branch_tail_type_groups(branch_id flat.NodeId, count int, explicit_comma_tail bool) ?[][]Type {
	if groups := tc.tuple_tail_value_groups(branch_id, count, explicit_comma_tail) {
		mut result := [][]Type{cap: groups.len}
		for group in groups {
			mut tail_types := []Type{cap: group.len}
			for value_id in group {
				typ := if tc.a.nodes[int(value_id)].kind == .none_expr {
					builtin_none_type
				} else {
					tc.expr_type(value_id) or { tc.resolve_type(value_id) }
				}
				if !type_has_runtime_value(typ) && typ !is None {
					return none
				}
				tail_types << typ
			}
			result << tail_types
		}
		return result
	}
	tail_id := tc.branch_tail_expr_id(branch_id)
	if !tc.valid_node_id(tail_id) {
		return none
	}
	if tc.branch_tail_never_returns(branch_id) {
		return [][]Type{}
	}
	tail := tc.a.nodes[int(tail_id)]
	if tail.kind in [.if_expr, .match_stmt] {
		return tc.multi_expr_tail_type_groups(tail_id, count)
	}
	tail_type := tc.expr_type(tail_id) or { tc.resolve_type(tail_id) }
	multi := tc.multi_return_assignment_type(tail_id, tail_type) or { return none }
	if multi.types.len != count {
		return none
	}
	for typ in multi.types {
		if !type_has_runtime_value(typ) && typ !is None {
			return none
		}
	}
	return [multi.types.clone()]
}

fn (mut tc TypeChecker) multi_expr_tail_assign_types(id flat.NodeId, expr_id flat.NodeId, lhs_ids []flat.NodeId) ?[]Type {
	groups := tc.multi_expr_tail_value_groups(expr_id, lhs_ids.len, false) or { return none }
	if groups.len == 0 {
		return none
	}
	mut lhs_types := []Type{cap: lhs_ids.len}
	for lhs_id in lhs_ids {
		lhs_types << tc.resolve_lvalue_type(lhs_id)
	}
	for group in groups {
		if group.len != lhs_types.len {
			return none
		}
		for i, value_id in group {
			actual := tc.resolve_expr(value_id, lhs_types[i])
			if !tc.type_compatible(actual, lhs_types[i]) {
				tc.type_mismatch(.assignment_mismatch, 'cannot assign `${actual.name()}` to `${lhs_types[i].name()}`', id)
			}
		}
	}
	return lhs_types
}

fn (tc &TypeChecker) match_multi_return_types(expr_id flat.NodeId, count int) ?[]Type {
	if count <= 0 || !tc.valid_node_id(expr_id) {
		return none
	}
	node := tc.a.nodes[int(expr_id)]
	if node.kind != .match_stmt || node.children_count < 2 {
		return none
	}
	if !tc.match_has_else_or_exhaustive_coverage(node) {
		return none
	}
	mut match_types := []Type{}
	mut saw_value_branch := false
	for i in 1 .. node.children_count {
		branch_id := tc.a.child(&node, i)
		if !tc.valid_node_id(branch_id) {
			continue
		}
		branch := tc.a.nodes[int(branch_id)]
		if branch.kind != .match_branch {
			continue
		}
		tail_id := tc.branch_tail_expr_id(branch_id)
		if !tc.valid_node_id(tail_id) {
			return none
		}
		tail := tc.a.nodes[int(tail_id)]
		if tail.kind == .return_stmt || tc.branch_tail_never_returns(branch_id) {
			continue
		}
		multi := multi_return_payload_type(tc.resolve_type(tail_id)) or { return none }
		if multi.types.len != count {
			return none
		}
		for typ in multi.types {
			if !type_has_runtime_value(typ) {
				return none
			}
		}
		if !saw_value_branch {
			match_types = multi.types.clone()
			saw_value_branch = true
			continue
		}
		for j, actual in multi.types {
			if actual.source_type_id() != match_types[j].source_type_id() {
				return none
			}
		}
	}
	if !saw_value_branch {
		return none
	}
	return match_types
}

fn (tc &TypeChecker) match_has_incompatible_multi_return_branches(expr_id flat.NodeId, count int) bool {
	if count <= 0 || !tc.valid_node_id(expr_id) {
		return false
	}
	node := tc.a.nodes[int(expr_id)]
	if node.kind != .match_stmt || node.children_count < 2 {
		return false
	}
	mut expected := []Type{}
	mut saw_value_branch := false
	for i in 1 .. node.children_count {
		branch_id := tc.a.child(&node, i)
		if !tc.valid_node_id(branch_id) {
			continue
		}
		tail_id := tc.branch_tail_expr_id(branch_id)
		if !tc.valid_node_id(tail_id) || tc.branch_tail_never_returns(branch_id) {
			continue
		}
		multi := multi_return_payload_type(tc.resolve_type(tail_id)) or { return false }
		if multi.types.len != count {
			return false
		}
		if !saw_value_branch {
			expected = multi.types.clone()
			saw_value_branch = true
			continue
		}
		for j, actual in multi.types {
			promoted := tc.promoted_multi_tail_type(expected[j], actual) or { return true }
			expected[j] = promoted
		}
	}
	return false
}

fn (tc &TypeChecker) match_has_tuple_tail_values(expr_id flat.NodeId, count int) bool {
	if count <= 0 || !tc.valid_node_id(expr_id) {
		return false
	}
	node := tc.a.nodes[int(expr_id)]
	if node.kind != .match_stmt || node.children_count < 2 {
		return false
	}
	for i in 1 .. node.children_count {
		branch_id := tc.a.child(&node, i)
		if groups := tc.tuple_tail_value_groups(branch_id, count, false) {
			if groups.len > 0 {
				return true
			}
		}
	}
	return false
}

fn (tc &TypeChecker) expr_has_noncomma_tuple_tail_values(expr_id flat.NodeId, count int) bool {
	if count <= 0 || !tc.valid_node_id(expr_id) {
		return false
	}
	node := tc.a.nodes[int(expr_id)]
	match node.kind {
		.if_expr {
			if node.children_count > 1
				&& tc.expr_has_noncomma_tuple_tail_values(tc.a.child(&node, 1), count) {
				return true
			}
			return node.children_count > 2
				&& tc.expr_has_noncomma_tuple_tail_values(tc.a.child(&node, 2), count)
		}
		.match_stmt {
			for i in 1 .. node.children_count {
				if tc.expr_has_noncomma_tuple_tail_values(tc.a.child(&node, i), count) {
					return true
				}
			}
		}
		.block, .match_branch {
			body_start := if node.kind == .match_branch {
				if node.value == 'else' { 0 } else { node.value.int() }
			} else {
				0
			}
			if node.children_count <= body_start {
				return false
			}
			last_id := tc.a.child(&node, node.children_count - 1)
			last := tc.a.nodes[int(last_id)]
			if last.kind in [.block, .match_branch, .if_expr, .match_stmt] {
				return tc.expr_has_noncomma_tuple_tail_values(last_id, count)
			}
			if node.value == 'comma_exprs' {
				return false
			}
			if groups := tc.tuple_tail_value_groups(expr_id, count, false) {
				if groups.len > 0 {
					return true
				}
			}
			return tc.expr_has_noncomma_tuple_tail_values(last_id, count)
		}
		.expr_stmt {
			return node.children_count > 0
				&& tc.expr_has_noncomma_tuple_tail_values(tc.a.child(&node, 0), count)
		}
		else {}
	}
	return false
}

fn (tc &TypeChecker) expr_has_tuple_tail_values(expr_id flat.NodeId, count int) bool {
	if count <= 0 || !tc.valid_node_id(expr_id) {
		return false
	}
	if groups := tc.tuple_tail_value_groups(expr_id, count, false) {
		if groups.len > 0 {
			return true
		}
	}
	node := tc.a.nodes[int(expr_id)]
	match node.kind {
		.if_expr {
			if node.children_count > 1 && tc.expr_has_tuple_tail_values(tc.a.child(&node, 1), count) {
				return true
			}
			return node.children_count > 2
				&& tc.expr_has_tuple_tail_values(tc.a.child(&node, 2), count)
		}
		.match_stmt {
			return tc.match_has_tuple_tail_values(expr_id, count)
		}
		.block, .match_branch {
			body_start := if node.kind == .match_branch {
				if node.value == 'else' { 0 } else { node.value.int() }
			} else {
				0
			}
			if node.children_count <= body_start {
				return false
			}
			return tc.expr_has_tuple_tail_values(tc.a.child(&node, node.children_count - 1), count)
		}
		.expr_stmt {
			return node.children_count > 0
				&& tc.expr_has_tuple_tail_values(tc.a.child(&node, 0), count)
		}
		else {
			return false
		}
	}
}

// multi_expr_tail_types_for_transform returns promoted multi-expression tail
// types for transform lowering without duplicating checker compatibility rules.
pub fn (tc &TypeChecker) multi_expr_tail_types_for_transform(expr_id flat.NodeId, count int) ?[]Type {
	return tc.multi_expr_tail_types(expr_id, count)
}

fn multi_tail_wrappers_match(current Type, actual Type) bool {
	clean_current := unalias_type(current)
	clean_actual := unalias_type(actual)
	if clean_current is Nil || clean_actual is Nil {
		return true
	}
	if clean_current is None && clean_actual is OptionType {
		return true
	}
	if clean_actual is None && clean_current is OptionType {
		return true
	}
	if is_ierror_type(current) && clean_actual is ResultType {
		return true
	}
	if is_ierror_type(actual) && clean_current is ResultType {
		return true
	}
	return (clean_current is OptionType) == (clean_actual is OptionType)
		&& (clean_current is ResultType) == (clean_actual is ResultType)
}

fn (tc &TypeChecker) promoted_multi_tail_type(current Type, actual Type) ?Type {
	if !multi_tail_wrappers_match(current, actual) {
		return none
	}
	// `none` still requires an Option when paired with a bare error; keep that
	// constraint until a later branch provides a concrete wrapped type.
	if unalias_type(current) is None && is_ierror_type(actual) {
		return current
	}
	if is_ierror_type(current) && unalias_type(actual) is None {
		return actual
	}
	if unalias_type(current) is None && unalias_type(actual) is OptionType {
		return actual
	}
	if unalias_type(actual) is None && unalias_type(current) is OptionType {
		return current
	}
	if unalias_type(current) is None {
		if inferred := optional_if_type_from_value(actual) {
			return inferred
		}
	}
	if unalias_type(actual) is None {
		if inferred := optional_if_type_from_value(current) {
			return inferred
		}
	}
	if is_ierror_type(actual) && unalias_type(current) is ResultType {
		return current
	}
	if is_ierror_type(current) && unalias_type(actual) is ResultType {
		return actual
	}
	if (current.source_type_id() == flat.source_type_voidptr || unalias_type(current) is Nil)
		&& unalias_type(actual) is Pointer {
		return Type(Pointer{})
	}
	if (actual.source_type_id() == flat.source_type_voidptr || unalias_type(actual) is Nil)
		&& unalias_type(current) is Pointer {
		return Type(Pointer{})
	}
	if tc.type_compatible(actual, current) {
		return current
	}
	if tc.type_compatible(current, actual) {
		return actual
	}
	if current.is_integer() && actual.is_float() {
		return actual
	}
	if current.is_float() && actual.is_integer() {
		return current
	}
	return none
}

fn (tc &TypeChecker) multi_expr_tail_value_groups(expr_id flat.NodeId, count int, explicit_comma_tail bool) ?[][]flat.NodeId {
	if count <= 0 || !tc.valid_node_id(expr_id) {
		return none
	}
	node := tc.a.nodes[int(expr_id)]
	match node.kind {
		.if_expr {
			if node.children_count < 3 {
				return none
			}
			mut groups := [][]flat.NodeId{}
			then_groups := tc.tuple_tail_value_groups(tc.a.child(&node, 1), count, explicit_comma_tail) or { return none }
			for group in then_groups {
				groups << group
			}
			else_id := tc.a.child(&node, 2)
			else_groups := tc.multi_expr_tail_value_groups(else_id, count, explicit_comma_tail) or {
				return none
			}
			for group in else_groups {
				groups << group
			}
			return groups
		}
		.match_stmt {
			if node.children_count < 2 || !tc.match_has_else_or_exhaustive_coverage(node) {
				return none
			}
			mut groups := [][]flat.NodeId{}
			for i in 1 .. node.children_count {
				branch_id := tc.a.child(&node, i)
				// Match multi-value tails must be comma expressions, not adjacent statements.
				branch_groups := tc.tuple_tail_value_groups(branch_id, count, true) or {
					return none
				}
				for group in branch_groups {
					groups << group
				}
			}
			return groups
		}
		.block, .match_branch {
			return tc.tuple_tail_value_groups(expr_id, count, explicit_comma_tail)
		}
		.lock_expr {
			if node.children_count > 0 {
				return tc.multi_expr_tail_value_groups(tc.a.child(&node, node.children_count - 1), count, explicit_comma_tail)
			}
		}
		.expr_stmt {
			if node.children_count > 0 {
				return tc.multi_expr_tail_value_groups(tc.a.child(&node, 0), count, explicit_comma_tail)
			}
		}
		else {}
	}

	return none
}

fn (tc &TypeChecker) wrapped_multi_return_value_groups(expr_id flat.NodeId, count int, explicit_comma_tail bool, wrapper Type) ?[][]flat.NodeId {
	if count <= 0 || !tc.valid_node_id(expr_id) {
		return none
	}
	node := tc.a.nodes[int(expr_id)]
	match node.kind {
		.if_expr {
			if node.children_count < 3 {
				return none
			}
			mut groups := [][]flat.NodeId{}
			then_groups := tc.wrapped_multi_return_branch_groups(tc.a.child(&node, 1), count, explicit_comma_tail, wrapper) or { return none }
			for group in then_groups {
				groups << group
			}
			else_id := tc.a.child(&node, 2)
			else_groups := tc.wrapped_multi_return_branch_groups(else_id, count, explicit_comma_tail, wrapper) or { return none }
			for group in else_groups {
				groups << group
			}
			return groups
		}
		.match_stmt {
			if node.children_count < 2 || !tc.match_has_else_or_exhaustive_coverage(node) {
				return none
			}
			mut groups := [][]flat.NodeId{}
			for i in 1 .. node.children_count {
				branch_groups := tc.wrapped_multi_return_branch_groups(tc.a.child(&node, i), count, true, wrapper) or { return none }
				for group in branch_groups {
					groups << group
				}
			}
			return groups
		}
		.block, .match_branch {
			return tc.wrapped_multi_return_branch_groups(expr_id, count, explicit_comma_tail, wrapper)
		}
		.lock_expr {
			if node.children_count > 0 {
				return tc.wrapped_multi_return_value_groups(tc.a.child(&node, node.children_count - 1), count, explicit_comma_tail, wrapper)
			}
		}
		.expr_stmt {
			if node.children_count > 0 {
				return tc.wrapped_multi_return_value_groups(tc.a.child(&node, 0), count, explicit_comma_tail, wrapper)
			}
		}
		else {}
	}

	return none
}

fn (tc &TypeChecker) wrapped_multi_return_branch_groups(branch_id flat.NodeId, count int, explicit_comma_tail bool, wrapper Type) ?[][]flat.NodeId {
	if !tc.valid_node_id(branch_id) {
		return none
	}
	if tc.wrapped_multi_return_tail_is_error(branch_id, wrapper) {
		return [][]flat.NodeId{}
	}
	return tc.multi_expr_tail_value_groups(branch_id, count, explicit_comma_tail)
}

fn (tc &TypeChecker) wrapped_multi_return_tail_is_error(branch_id flat.NodeId, wrapper Type) bool {
	if wrapper !is OptionType && wrapper !is ResultType {
		return false
	}
	tail_id := tc.branch_tail_expr_id(branch_id)
	if !tc.valid_node_id(tail_id) {
		return false
	}
	if tc.branch_tail_never_returns(branch_id) {
		return true
	}
	if wrapper is OptionType && tc.branch_tail_is_none_literal(tail_id) {
		return true
	}
	if wrapper is ResultType && tc.branch_tail_is_error_literal(tail_id) {
		return true
	}
	raw_type := tc.resolve_type(tail_id)
	return wrapper is ResultType
		&& (is_ierror_type(raw_type) || tc.type_compatible_with_ierror_payload(raw_type))
}

fn (tc &TypeChecker) tuple_tail_value_groups(body_id flat.NodeId, count int, explicit_comma_tail bool) ?[][]flat.NodeId {
	if count <= 0 || !tc.valid_node_id(body_id) {
		return none
	}
	body := tc.a.nodes[int(body_id)]
	body_start := if body.kind == .match_branch {
		if body.value == 'else' { 0 } else { body.value.int() }
	} else {
		0
	}
	if body.kind !in [.block, .match_branch] || body.children_count <= body_start {
		return none
	}
	last_id := tc.a.child(&body, body.children_count - 1)
	if tc.valid_node_id(last_id) {
		last := tc.a.nodes[int(last_id)]
		if last.kind in [.block, .match_branch, .if_expr, .match_stmt] {
			return tc.multi_expr_tail_value_groups(last_id, count, explicit_comma_tail)
		}
		if last.kind == .return_stmt {
			return [][]flat.NodeId{}
		}
		if tc.branch_tail_never_returns(body_id) {
			return [][]flat.NodeId{}
		}
	}
	is_comma_tail := body.value == 'comma_exprs'
	if explicit_comma_tail && !is_comma_tail {
		return none
	}
	mut values := []flat.NodeId{}
	for i := int(body.children_count) - 1; i >= body_start; i-- {
		child_id := tc.a.child(&body, i)
		if !tc.valid_node_id(child_id) {
			return none
		}
		child := tc.a.nodes[int(child_id)]
		if child.kind != .expr_stmt || child.children_count == 0 {
			if is_comma_tail {
				return none
			}
			break
		}
		for j := int(child.children_count) - 1; j >= 0; j-- {
			values.prepend(tc.a.child(&child, j))
			if !is_comma_tail && values.len == count {
				break
			}
		}
		if !is_comma_tail && values.len == count {
			mut groups := [][]flat.NodeId{}
			groups << values
			return groups
		}
	}
	if is_comma_tail && values.len == count {
		return [values]
	}
	return none
}

// multi_assign_lhs_ids supports multi assign lhs ids handling for TypeChecker.
fn (tc &TypeChecker) multi_assign_lhs_ids(node flat.Node) []flat.NodeId {
	lhs_count := tc.multi_assign_lhs_count(node)
	mut lhs_ids := []flat.NodeId{cap: lhs_count}
	for i in 0 .. lhs_count {
		lhs_ids << tc.multi_assign_lhs_id(node, i)
	}
	return lhs_ids
}

fn (tc &TypeChecker) multi_assign_lhs_count(node flat.Node) int {
	if node.value.is_int() {
		count := node.value.int()
		if count > 0 && count <= int(node.children_count) {
			return count
		}
	}
	if node.children_count <= 2 {
		return if node.children_count > 0 { 1 } else { 0 }
	}
	return int(node.children_count) - 1
}

fn (tc &TypeChecker) multi_assign_rhs_count(node flat.Node) int {
	lhs_count := tc.multi_assign_lhs_count(node)
	rhs_count := int(node.children_count) - lhs_count
	return if rhs_count > 0 { rhs_count } else { 0 }
}

fn (tc &TypeChecker) multi_assign_lhs_id(node flat.Node, index int) flat.NodeId {
	rhs_count := tc.multi_assign_rhs_count(node)
	child_index := if index < rhs_count { index * 2 } else { rhs_count + index }
	return tc.a.child(&node, child_index)
}

fn (tc &TypeChecker) multi_assign_rhs_id(node flat.Node, index int) flat.NodeId {
	lhs_count := tc.multi_assign_lhs_count(node)
	child_index := if index < lhs_count { index * 2 + 1 } else { lhs_count + index }
	return tc.a.child(&node, child_index)
}

// insert_decl_lhs updates insert decl lhs state for types.
fn (tc &TypeChecker) decl_lhs_is_mut(node flat.Node, lhs_id flat.NodeId) bool {
	if node.is_mut {
		return true
	}
	if int(lhs_id) < 0 || int(lhs_id) >= tc.a.nodes.len {
		return false
	}
	lhs := tc.a.nodes[int(lhs_id)]
	if lhs.is_mut {
		return true
	}
	if lhs.kind == .ident && lhs.value.len > 0 {
		if file := tc.a.source_files[lhs.pos.id] {
			if source := tc.source_texts_by_file[file.name] {
				start := int_min(int_max(lhs.pos.offset, 0), source.len)
				mut line_start := start
				for line_start > 0 && source[line_start - 1] != `\n` {
					line_start--
				}
				line_end := source.index_after('\n', start) or { source.len }
				if source_has_mut_decl_between(source, lhs.value, line_start, line_end) {
					return true
				}
			}
		}
	}
	return false
}

// source_has_mut_decl_between reports whether `mut <name> :=` lies within
// source[lo..end]. It matches `last_index_between` with that needle, without
// building the needle string for every declaration.
fn source_has_mut_decl_between(source string, name string, lo int, end int) bool {
	stop := int_min(end, source.len)
	low := int_max(lo, 0)
	needle_len := name.len + 7
	if stop - low < needle_len {
		return false
	}
	for i := stop - needle_len; i >= low; i-- {
		if unsafe {
			source.str[i] != `m` || source.str[i + 1] != `u` || source.str[i + 2] != `t`
				|| source.str[i + 3] != ` `
		} {
			continue
		}
		mut k := 0
		for k < name.len && unsafe { source.str[i + 4 + k] == name.str[k] } {
			k++
		}
		if k < name.len {
			continue
		}
		tail := i + 4 + name.len
		if unsafe {
			source.str[tail] == ` ` && source.str[tail + 1] == `:`
				&& source.str[tail + 2] == `=`
		} {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) insert_decl_lhs(lhs_id flat.NodeId, typ Type, is_mut bool) ScopeBindingOwner {
	if int(lhs_id) < 0 || typ is Void {
		return ScopeBindingOwner{}
	}
	lhs := tc.a.nodes[int(lhs_id)]
	if lhs.kind in [.ident, .param] && lhs.value.len > 0 {
		if lhs.value != '_' && (tc.visible_local_scope_owns_name(lhs.value)
			|| tc.visible_mut_param_binding_owns_name(lhs.value))
			&& !(tc.unsafe_depth > tc.defer_unsafe_depth + 1
				&& !tc.current_local_scope_owns_name(lhs.value))
			&& !tc.decl_shadows_implicit_or_err(lhs_id, lhs.value) {
			tc.record_error(.assignment_mismatch, 'redefinition of `${lhs.value}`', lhs_id)
			return ScopeBindingOwner{}
		}
		owner := tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, typ)
		if lhs.value != '_' {
			// The alias marker is keyed by name; an earlier binding of the same name in
			// a finished sibling scope must not taint this one. check_decl_assign sets
			// it again when this binding's own value aliases an immutable one.
			tc.fn_context.immutable_reference_aliases.delete(lhs.value)
		}
		if is_mut && lhs.value != '_' {
			if previous_owner := tc.fn_context.mut_local_owners[lhs.value] {
				// A `for mut` pointer binding records its pointee type so reads inside
				// the loop have value semantics. Do not let that name-based metadata
				// leak into a later, unrelated mutable local with the same name.
				if previous_owner.storage_key() != owner.storage_key() {
					tc.fn_context.mut_param_base_types.delete(lhs.value)
				}
			}
			tc.prepare_mut_local_owner_write()
			tc.fn_context.mut_local_owners[lhs.value] = owner
		}
		tc.register_synth_type(lhs_id, typ)
		return owner
	}
	return ScopeBindingOwner{}
}

// decl_shadows_implicit_or_err permits a nested lexical scope inside an `or {}`
// fallback to reuse the synthetic `err` name. A declaration directly in the
// fallback still conflicts with the implicit binding.
fn (tc &TypeChecker) decl_shadows_implicit_or_err(lhs_id flat.NodeId, name string) bool {
	if name != 'err' || !tc.valid_node_id(lhs_id) {
		return false
	}
	mut child_id := lhs_id
	mut block_depth := 0
	mut parent_id := tc.direct_parent_id(child_id)
	for tc.valid_node_id(parent_id) {
		parent := tc.a.node(parent_id)
		if parent.kind in [.fn_decl, .fn_literal, .lambda_expr] {
			return false
		}
		if parent.kind == .block {
			block_depth++
		}
		if parent.kind == .or_expr {
			return parent.value !in ['?', '!'] && parent.children_count >= 2
				&& tc.a.child(parent, 1) == child_id && block_depth > 1
		}
		child_id = parent_id
		parent_id = tc.direct_parent_id(parent_id)
	}
	return false
}

fn (tc &TypeChecker) current_local_scope_owns_name(name string) bool {
	if name == '' || tc.cur_scope == unsafe { nil } {
		return false
	}
	for i := tc.cur_scope.names.len - 1; i >= 0; i-- {
		if tc.cur_scope.names[i] == name {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) record_bool_condition_binding(owner ScopeBindingOwner, rhs_id flat.NodeId, typ Type, is_mut bool) {
	key := owner.storage_key()
	if key.len == 0 || is_mut || !tc.condition_type_is_bool_like(typ)
		|| tc.condition_references_mutable_binding(rhs_id) {
		return
	}
	tc.fn_context.bool_condition_exprs[key] = rhs_id
}

fn (tc &TypeChecker) condition_references_mutable_binding(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .ident && tc.ident_is_mutable_lvalue(node.value) {
		return true
	}
	// A value read through a pointer/reference touches storage another alias can mutate
	// even when the pointer variable itself is immutable (for example `p := &holder;
	// p.value is Foo` while `holder.value` is reassigned elsewhere). The recorded
	// condition would then smartcast stale storage, so treat such reads as mutable.
	if node.kind == .prefix && node.op == .mul {
		return true
	}
	if node.kind in [.selector, .index] && node.children_count > 0 {
		base_id := tc.a.child(node, 0)
		if unalias_type(tc.resolve_type(base_id)) is Pointer {
			return true
		}
		// A reference-backed collection alias (for example `view := unsafe { values[..] }`)
		// deliberately shares another binding's mutable storage, so a read through it can
		// be invalidated by a write to that storage even though its base resolves to Array
		// rather than Pointer. Treat it as a mutable dependency using the alias provenance.
		if tc.expr_is_reference_alias(base_id, false) {
			return true
		}
	}
	for i in 0 .. node.children_count {
		if tc.condition_references_mutable_binding(tc.a.child(node, i)) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) visible_mut_param_binding_owns_name(name string) bool {
	param_owner := tc.fn_context.mut_param_owners[name] or { return false }
	owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(name)) or { return false }
	return voidptr(owner.scope) == voidptr(param_owner.scope) && owner.index == param_owner.index
		&& owner.generation == param_owner.generation
}

fn (tc &TypeChecker) visible_local_scope_owns_name(name string) bool {
	if name == '' || tc.cur_scope == unsafe { nil } {
		return false
	}
	mut scope := unsafe { &Scope(tc.cur_scope) }
	for scope != unsafe { nil } && voidptr(scope) != voidptr(tc.file_scope) {
		for i := scope.names.len - 1; i >= 0; i-- {
			if scope.names[i] == name {
				return true
			}
		}
		// A closure is a separate function scope. Its locals may shadow bindings
		// from the enclosing function even though scope lookup can still reach
		// those bindings to diagnose missing explicit captures.
		if tc.fn_context.closure_scope != unsafe { nil }
			&& voidptr(scope) == voidptr(tc.fn_context.closure_scope) {
			return false
		}
		scope = scope.parent
	}
	return false
}

// check_assign validates check assign state for types.
fn (mut tc TypeChecker) check_assign(id flat.NodeId, node flat.Node) {
	if node.children_count < 2 {
		return
	}
	if tc.valid_resolution_fast {
		tc.check_valid_assign(id, node)
		return
	}
	if _ := tc.malformed_const_keyword_pos(id) {
		return
	}
	if node.kind == .index_assign && tc.reject_unlowered_map_mutation
		&& tc.index_assign_lhs_is_map(node) {
		if tc.should_diagnose(id) {
			tc.record_error(.assignment_mismatch, 'internal compiler error: unlowered map index assignment reached post-transform checker', id)
		}
		for i := 1; i < node.children_count; i += 2 {
			tc.check_node(tc.a.child(&node, i))
		}
		return
	}
	if tc.check_assignment_marker(id, node) {
		return
	}
	if node.is_mut {
		lhs_id := tc.a.child(&node, 0)
		rhs_id := tc.a.child(&node, 1)
		tc.record_error_at(.assignment_mismatch, 'expecting `:=` (e.g. `mut x :=`)', id, tc.assignment_operator_pos(node, lhs_id, rhs_id))
		return
	}
	// Rebinding an identifier invalidates lock identities that mention it:
	// `stores[idx]` names a different mutex after `idx = 1`.
	for pair_idx := 0; pair_idx + 1 < node.children_count; pair_idx += 2 {
		rebound_id := tc.unwrap_paren_expr_id(tc.a.child(&node, pair_idx))
		rebound := tc.a.node(rebound_id)
		if rebound.kind == .ident && rebound.value.len > 0 && rebound.value != '_' {
			tc.invalidate_guarded_locks_for_rebinding(rebound.value)
		}
	}
	if tc.check_multi_return_assign(id, node) {
		return
	}
	mut i := 0
	mut ownership_lhs_ids := []flat.NodeId{}
	mut ownership_rhs_ids := []flat.NodeId{}
	mut ownership_lhs_types := []Type{}
	mut ownership_rhs_types := []Type{}
	mut smartcast_write_keys := []string{}
	mut smartcast_descendant_write_keys := []string{}
	mut option_assignment_smartcasts := []LocalBinding{}
	assignment_is_translated := tc.node_is_from_translated_file(node)
	is_cross_assignment := node.op == .assign && node.children_count > 2
	pointer_alias_assignment_rhs := if is_cross_assignment {
		snapshot_pointer_binding_value_keys(tc.fn_context.pointer_binding_value_keys)
	} else {
		map[string][]string{}
	}
	for i + 1 < node.children_count {
		lhs_id := tc.a.child(&node, i)
		rhs_id := tc.a.child(&node, i + 1)
		lhs_node := tc.a.nodes[int(lhs_id)]
		effective_lhs_id := tc.unwrap_paren_expr_id(lhs_id)
		effective_lhs_node := tc.a.node(effective_lhs_id)
		if tc.record_invalid_literal_assign_lhs(lhs_id, node.op) {
			tc.check_node(rhs_id)
			i += 2
			continue
		}
		mut has_range_index_setter := false
		if effective_lhs_node.kind == .index && effective_lhs_node.value == 'range'
			&& effective_lhs_node.children_count > 0 {
			base_id := tc.a.child(effective_lhs_node, 0)
			if _ := tc.index_overload_call_info(tc.resolve_type(base_id), true) {
				has_range_index_setter = true
			}
		}
		if node.kind == .index_assign && effective_lhs_node.kind == .index
			&& effective_lhs_node.value == 'range' && !has_range_index_setter {
			tc.check_node(rhs_id)
			tc.record_error_at(.assignment_mismatch, 'cannot reassign using range expression on the left side of an assignment', effective_lhs_id, tc.index_brackets_pos(effective_lhs_node))
			i += 2
			continue
		}
		if effective_lhs_node.kind == .call {
			tc.check_node(effective_lhs_id)
			tc.check_node(rhs_id)
			callee := tc.a.child_node(effective_lhs_node, 0)
			name := if callee.value.len > 0 {
				callee.value
			} else {
				tc.source_text_for_node(effective_lhs_id)
			}
			tc.record_error_at(.assignment_mismatch, 'cannot call function `${name}()` on the left side of an assignment', effective_lhs_id, effective_lhs_node.pos)
			i += 2
			continue
		}
		if effective_lhs_node.kind == .prefix && effective_lhs_node.op != .mul {
			tc.check_node(rhs_id)
			op := tc.source_text_for_node(effective_lhs_id).trim_space()[..1]
			message := if effective_lhs_node.op == .amp {
				'cannot use a reference on the left side of `=`'
			} else {
				'cannot use `${op}` on the left of `=`'
			}
			tc.record_error_at(.assignment_mismatch, message, effective_lhs_id, tc.prefix_operator_pos(effective_lhs_id, op))
			i += 2
			continue
		}
		if effective_lhs_node.kind == .prefix && effective_lhs_node.op == .mul
			&& effective_lhs_node.children_count > 0 {
			deref_child := tc.a.child_node(effective_lhs_node, 0)
			if deref_child.kind == .call && !assignment_is_translated {
				tc.record_error_at(.assignment_mismatch, 'cannot dereference a function call on the left side of an assignment, use a temporary variable', effective_lhs_id, tc.prefix_operator_pos(effective_lhs_id, '*'))
			}
			if tc.unsafe_depth == 0 && !assignment_is_translated {
				tc.record_error_at(.assignment_mismatch, 'modifying variables via dereferencing can only be done in `unsafe` blocks', id, tc.assignment_operator_pos(node, lhs_id, rhs_id))
			}
		}
		if lhs_node.kind == .selector && lhs_node.children_count > 0 {
			base_type := unalias_type(tc.resolve_type(tc.a.child(&lhs_node, 0)))
			// Like V1, the body of an `@[unsafe]` function counts as `unsafe` here.
			if tc.unsafe_depth == 0 && !tc.current_fn_declared_unsafe() && lhs_node.value == 'len'
				&& (base_type is String || base_type is Array) {
				kind := if base_type is String { 'string' } else { 'array' }
				tc.check_node(rhs_id)
				tc.record_error_at(.assignment_mismatch, '`${kind}` can not be modified', lhs_id, tc.node_value_diagnostic_pos(lhs_id))
				i += 2
				continue
			}
		}
		if lhs_node.kind == .ident && lhs_node.value == '_' && node.op != .assign {
			tc.record_error_at(.assignment_mismatch, 'cannot modify blank `_` identifier', lhs_id, tc.node_value_diagnostic_pos(lhs_id))
			tc.check_node(rhs_id)
			i += 2
			continue
		}
		nonmut_smartcast_assignment := !assignment_is_translated && lhs_node.kind == .ident
			&& lhs_node.value in tc.smartcasts
			&& !tc.ident_is_mutable_lvalue(lhs_node.value)
		unknown_assign_ident := lhs_node.kind == .ident && lhs_node.value != '_'
			&& !tc.lvalue_ident_is_known(lhs_node.value)
		if nonmut_smartcast_assignment {
			tc.record_error_at(.assignment_mismatch, 'cannot mutate `${lhs_node.value}` in a non-mut smartcast, use `if mut ${lhs_node.value} ...`', lhs_id, tc.node_value_diagnostic_pos(lhs_id))
		} else if unknown_assign_ident {
			tc.record_error_at(.unknown_ident, 'undefined ident: `${lhs_node.value}` (use `:=` to declare a variable)', lhs_id, tc.node_value_diagnostic_pos(lhs_id))
		} else {
			tc.check_lvalue_mutability_with_translated_rules(lhs_id, assignment_is_translated)
		}
		lhs_type := if unknown_assign_ident {
			builtin_void_type
		} else if node.kind == .index_assign {
			tc.compound_assignment_lvalue_type(lhs_id, node.op, tc.resolve_index_lvalue_type(lhs_id,
				node.op))
		} else {
			tc.compound_assignment_lvalue_type(lhs_id, node.op, tc.resolve_lvalue_type(lhs_id))
		}
		if lhs_node.kind == .selector && lhs_type is Void && lhs_node.children_count > 0 {
			base_id := tc.a.child(&lhs_node, 0)
			if tc.expr_subtree_has_error(base_id) {
				tc.record_error_at(.assignment_mismatch, 'unexpected symbol `void`', lhs_id, tc.node_value_diagnostic_pos(lhs_id))
			}
		}
		tc.remember_expr_type(lhs_id, lhs_type)
		if tc.struct_guarded_by.len > 0 {
			tc.check_guarded_assign_lhs(lhs_id)
		}
		source_rhs_type := tc.resolve_type(rhs_id)
		expected_type := tc.narrowed_sum_assignment_expected_type(node.op, lhs_id, rhs_id,
			source_rhs_type, tc.assignment_expected_type(lhs_id, lhs_type))
		tc.annotate_expected_expr(rhs_id, expected_type)
		saved_mut_binding_value_id := tc.mut_binding_value_id
		if node.op == .assign && lhs_node.kind == .ident && lhs_node.value != '_'
			&& tc.ident_is_mutable_lvalue(lhs_node.value) {
			tc.mut_binding_value_id = int(rhs_id)
		}
		$if ownership ? {
			if tc.ownership_should_defer_aggregate_consumption(lhs_id, node.op) {
				tc.ownership_begin_defer_aggregate_consumption(rhs_id)
				tc.check_node_with_expected_context(rhs_id, expected_type)
				tc.ownership_end_defer_aggregate_consumption(rhs_id)
			} else {
				tc.check_node_with_expected_context(rhs_id, expected_type)
			}
		} $else {
			tc.check_node_with_expected_context(rhs_id, expected_type)
		}
		tc.mut_binding_value_id = saved_mut_binding_value_id
		if node.op == .assign {
			tc.record_null_constant_reference_error(.assignment_mismatch, rhs_id, expected_type)
		}
		if lhs_node.kind == .ident && tc.ident_is_mutable_lvalue(lhs_node.value) {
			tc.check_mutable_array_immutable_references(rhs_id)
		}
		tc.check_mutable_alias_assignment_lhs(lhs_id, rhs_id)
		tc.track_fresh_map_field_assignment(node.op, lhs_id, rhs_id)
		if tc.warn_about_allocs && node.op == .assign {
			tc.warn_implicit_interface_conversion(rhs_id, tc.resolve_type(rhs_id), expected_type)
		}
		rhs_node := tc.a.nodes[int(rhs_id)]
		if lhs_node.kind == .ident && lhs_node.value == '_' && rhs_node.kind == .none_expr {
			tc.record_error_at(.assignment_mismatch, 'cannot assign a `none` value to blank `_` identifier', rhs_id, rhs_node.pos)
			i += 2
			continue
		}
		if lhs_node.kind == .index && lhs_node.children_count > 0
			&& unalias_type(tc.resolve_type(tc.a.child(&lhs_node, 0))) is String {
			tc.record_error_at(.assignment_mismatch, 'cannot assign to s[i] since V strings are immutable\n(note, that variables may be mutable but string values are always immutable, like in Go and Java)', lhs_id, tc.decl_non_name_lhs_pos(lhs_id))
			i += 2
			continue
		}
		tc.check_const_reference_assignment(lhs_id, rhs_id, false, false)
		dynamic_array_to_fixed := unalias_type(expected_type) is ArrayFixed
			&& rhs_node.kind == .array_literal && rhs_node.typ == 0
		mut rhs_type := tc.resolve_expr(rhs_id, expected_type)
		if rhs_node.kind == .call {
			if call_info := tc.resolve_call_info(rhs_id, rhs_node) {
				if call_info.return_type !is Unknown && call_info.return_type !is Void {
					rhs_type = call_info.return_type
					tc.remember_expr_type(rhs_id, rhs_type)
				}
			}
		}
		if rhs_node.kind == .or_expr && type_contains_unknown(rhs_type)
			&& !type_contains_unknown(source_rhs_type) {
			rhs_type = source_rhs_type
		}
		if rhs_type is Void {
			if tc.expr_subtree_has_undefined_ident_error(rhs_id) {
				i += 2
				continue
			}
			if tc.expr_calls_invalid_option_void_fn(rhs_id) {
				i += 2
				continue
			}
			if call_name := tc.assignment_rhs_call_name(rhs_id) {
				tc.record_error_at(.assignment_mismatch, 'assignment mismatch: 1 variable but `${call_name}()` returns 0 values', id, tc.assignment_operator_pos(node, lhs_id, rhs_id))
				if node.kind == .decl_assign && lhs_node.kind == .ident && lhs_node.value != '_' {
					tc.record_error_at(.unknown_ident, 'unknown identifier `${lhs_node.value}`', lhs_id, lhs_node.pos)
				}
				i += 2
				continue
			}
			if rhs_node.kind in [.if_expr, .match_stmt] {
				tc.record_error_at(.assignment_mismatch, 'assignment mismatch: 1 variable 0 values', id, tc.assignment_operator_pos(node, lhs_id, rhs_id))
				i += 2
				continue
			}
		}
		if !tc.node_is_in_translated_file(rhs_id) && type_is_unsigned_integer(expected_type)
			&& tc.expr_is_negative_integer_literal(rhs_id) {
			tc.record_error_at(.assignment_mismatch, 'cannot assign negative value to unsigned integer type', rhs_id, rhs_node.pos)
			i += 2
			continue
		}
		if dynamic_array_to_fixed {
			lhs_name := tc.source_text_for_node(lhs_id)
			actual_type := if rhs_node.children_count > 0 {
				Type(Array{
					elem_type: tc.intern_type_reference(tc.resolve_type(tc.a.child(&rhs_node, 0)))
				})
			} else {
				Type(Array{})
			}
			tc.record_error_with_details_at(.assignment_mismatch, 'cannot assign to `${lhs_name}`: expected `${expected_type.name()}`, not `${actual_type.name()}`', rhs_id, rhs_node.pos, [
				'try adding `!` after the array literal, e.g.: `${lhs_name} = [...]!`',
			])
			i += 2
			continue
		}
		clean_expected_type := unalias_type(expected_type)
		clean_rhs_type := unalias_type(rhs_type)
		clean_source_rhs_type := unalias_type(source_rhs_type)
		if rhs_node.kind == .match_stmt && tc.expr_has_match_branch_type_error(rhs_id) {
			i += 2
			continue
		}
		if node.op == .assign && rhs_node.kind == .ident && lhs_node.kind == .ident
			&& lhs_node.value != '_' {
			// Like V1, a type alias of an array (`type Values = []Value`) is not
			// treated as an array here.
			is_array_copy := expected_type is Array && rhs_type is Array
				&& expected_type.source_type_id() == rhs_type.source_type_id()
			is_map_copy := clean_expected_type is Map && clean_rhs_type is Map
			if tc.unsafe_depth == 0 && (is_array_copy || is_map_copy) {
				if !tc.ident_is_mutable_lvalue(rhs_node.value) {
					tc.record_notice_at(.assignment_mismatch, 'left-side of assignment expects a mutable reference, but variable `${rhs_node.value}` is immutable, declare it with `mut` to make it mutable or clone it', rhs_id, rhs_node.pos)
				}
				if is_array_copy {
					tc.record_error_at(.assignment_mismatch, 'use `array2 = array1.clone()` instead of `array2 = array1` (or use `unsafe`)', id, tc.assignment_operator_pos(node, lhs_id, rhs_id))
				} else {
					tc.record_error_at(.assignment_mismatch, 'cannot copy map: call `move` or `clone` method (or use a reference)', rhs_id, rhs_node.pos)
				}
			} else if !assignment_is_translated && clean_source_rhs_type is ArrayFixed
				&& (clean_expected_type is Pointer || expected_type.source_type_id() == flat.source_type_voidptr)
				&& !tc.ident_is_explicitly_mutable_lvalue(rhs_node.value) {
				tc.record_notice_at(.assignment_mismatch, 'left-side of assignment expects a mutable reference, but variable `${rhs_node.value}` is immutable, declare it with `mut` to make it mutable or clone it', rhs_id, rhs_node.pos)
			}
		}
		if clean_expected_type is OptionType && tc.expr_tail_is_nil(rhs_id) {
			if unalias_type(clean_expected_type.base_type) is Pointer && tc.unsafe_depth > 0 {
				i += 2
				continue
			}
			if lhs_node.kind == .ident {
				base_type := unalias_type(clean_expected_type.base_type)
				tc.record_warning_at(.assignment_mismatch, 'cannot assign a reference to a value (this will be an error soon) left=${base_type.name()} false right=nil true ptr=false', id, tc.assignment_operator_pos(node, lhs_id, rhs_id))
			}
			tc.record_error_at(.assignment_mismatch, 'cannot assign `nil` to option value', rhs_id, tc.array_element_diagnostic_pos(rhs_id))
			i += 2
			continue
		}
		if tc.anonymous_struct_assignment_mismatch(rhs_id, rhs_type, expected_type) {
			tc.record_error_at(.assignment_mismatch, 'cannot assign anonymous `struct` to a typed `struct`', rhs_id, tc.anonymous_struct_literal_brace_pos(rhs_id))
			i += 2
			continue
		}
		if tc.assignment_rhs_is_void_selector(rhs_id) {
			tc.record_error_at(.assignment_mismatch, 'assignment mismatch: 1 variable 0 values', id, tc.assignment_operator_pos(node, lhs_id, rhs_id))
			i += 2
			continue
		}
		rhs_call_has_no_value := rhs_type is Unknown || rhs_type is Void
			|| (rhs_type is MultiReturn && rhs_type.types.len == 0)
		if node.op != .assign && rhs_node.kind == .call && rhs_call_has_no_value
			&& tc.expr_subtree_has_error(rhs_id) {
			call_name := tc.call_display_name(rhs_node)
			op_text := tc.compound_assignment_source_operator(lhs_id, rhs_id, node.op)
			tc.record_error_at(.assignment_mismatch, 'assignment mismatch: 1 variable but `${call_name}()` returns 0 values', id, tc.compound_assignment_operator_pos(lhs_id, rhs_id, op_text))
			i += 2
			continue
		}
		if node.op != .assign {
			tc.record_compound_assignment_operand_errors(node.op, lhs_id, rhs_id, expected_type, rhs_type)
		}
		// An undefined lvalue already has a precise diagnostic. Do not follow it
		// with a misleading `void` assignment mismatch.
		if lhs_type is Void && tc.expr_subtree_has_undefined_variable_error(lhs_id) {
			i += 2
			continue
		}
		// A `mut` struct parameter is a reference, so like V1 it can be stored
		// where a pointer to its struct is expected: `*d.tail = mag`.
		rhs_value_type := if clean_expected_type is Pointer && tc.expr_is_mut_struct_param(rhs_id)
			&& unalias_type(clean_expected_type.base_type).source_type_id() == unalias_type(rhs_type).source_type_id() {
			Type(Pointer{
				base_type: tc.intern_type_reference(rhs_type)
			})
		} else {
			rhs_type
		}
		deref_pointer_mismatch := effective_lhs_node.kind == .prefix
			&& effective_lhs_node.op == .mul
			&& type_pointer_depth(expected_type) != type_pointer_depth(rhs_value_type)
			&& expected_type.source_type_id() != flat.source_type_voidptr && rhs_type.source_type_id() !in [
			flat.source_type_voidptr,
			flat.source_type_nil,
		]
		sum_source_type := if source_rhs_type is Unknown { rhs_type } else { source_rhs_type }
		sum_variant_mismatch := if clean_expected_type is SumType {
			!tc.direct_sum_assignment_variant_matches(sum_source_type, clean_expected_type)
		} else {
			false
		}
		invalid_comptime_selector_lhs := effective_lhs_node.kind == .selector
			&& effective_lhs_node.value == '$' && lhs_type is Void
		defer_open_generic_mismatch := tc.fn_context.generic_params.len > 0
			&& (type_contains_unknown(rhs_type) || type_contains_unknown(source_rhs_type))
			&& !invalid_comptime_selector_lhs
		fixed_array_pointer_mismatch := node.op == .assign && clean_rhs_type is ArrayFixed
			&& (clean_expected_type is Pointer || expected_type.source_type_id() == flat.source_type_voidptr)
			&& !tc.translated_fixed_array_pointer_compatible(rhs_id, rhs_type,
				expected_type)
		if fixed_array_pointer_mismatch {
			tc.record_error_at(.assignment_mismatch, 'mismatched types `${expected_type.name()}` and `${rhs_type.name()}`', id, tc.assignment_operator_pos(node, lhs_id, rhs_id))
		}
		if deref_pointer_mismatch {
			tc.record_error_at(.assignment_mismatch, 'cannot use `${rhs_type.name()}` (right side) as `${expected_type.name()}` (left side) in assignment', id, tc.assignment_operator_pos(node, lhs_id, rhs_id))
		} else {
			string_char_append := node.op == .plus_assign && type_is_string_like(expected_type)
				&& rhs_type.source_type_id() in [flat.source_type_char, flat.source_type_rune]
			if !defer_open_generic_mismatch && !string_char_append && (sum_variant_mismatch
				|| !tc.assignment_types_compatible(rhs_id, rhs_value_type, expected_type, node.op)) {
				if clean_expected_type is Pointer && unalias_type(rhs_type) is Struct {
					tc.record_error_at(.assignment_mismatch, 'mismatched types `${expected_type.name()}` and `${rhs_type.name()}`', id, tc.assignment_operator_pos(node, lhs_id, rhs_id))
				} else if unalias_type(rhs_type) is OptionType
					&& unalias_type(expected_type) !is OptionType && lhs_node.kind == .ident {
					tc.record_error_at(.assignment_mismatch, 'cannot assign an Option value to a non-option variable', rhs_id, tc.array_element_diagnostic_pos(rhs_id))
				} else {
					lhs_source := if lhs_node.pos.is_valid() {
						tc.source_text_for_node(lhs_id)
					} else {
						''
					}
					lhs_name := if lhs_source.len > 0 {
						lhs_source
					} else {
						tc.assignment_lhs_source_text(node, lhs_id)
					}
					diagnostic_rhs_type := if sum_variant_mismatch {
						source_rhs_type
					} else if mut_base := tc.mut_param_expr_base(rhs_id, rhs_type) {
						mut_base
					} else {
						rhs_type
					}
					rhs_name := tc.diagnostic_expr_type_name(rhs_id, diagnostic_rhs_type)
					diagnostic_expected_type := if lhs_node.kind == .ident
						&& lhs_type is Pointer
						&& lhs_node.value in tc.fn_context.mut_param_base_types {
						Type(lhs_type)
					} else {
						expected_type
					}
					expected_name := diagnostic_expected_type.name().replace_once('fn(', 'fn (')
					diagnostic_id := if fixed_array_pointer_mismatch {
						id
					} else if tc.should_diagnose(rhs_id) {
						rhs_id
					} else if tc.should_diagnose(lhs_id) {
						lhs_id
					} else {
						id
					}
					diagnostic_pos := if rhs_node.kind == .or_expr && rhs_node.children_count > 0
						&& tc.a.child_node(&rhs_node, 0).kind == .selector {
						selector_id := tc.a.child(&rhs_node, 0)
						tc.assignment_or_selector_diagnostic_pos(node, lhs_id, selector_id)
					} else if rhs_node.kind == .prefix && rhs_node.op == .amp
						&& rhs_node.children_count > 0
						&& tc.a.child_node(&rhs_node, 0).kind == .array_literal {
						tc.address_operator_pos(rhs_id)
					} else if rhs_node.kind == .prefix && rhs_node.op == .arrow {
						tc.prefix_operator_pos(rhs_id, '<-')
					} else if rhs_node.pos.is_valid() {
						tc.array_element_diagnostic_pos(rhs_id)
					} else {
						tc.assignment_rhs_diagnostic_pos(node, lhs_id, rhs_id)
					}
					message := if lhs_name.len == 0
						&& tc.assignment_source_line_contains_or_block(node, lhs_id) {
						'wrong return type `${rhs_name}` in the `or {}` block, expected `${expected_name}`'
					} else {
						'cannot assign to `${lhs_name}`: expected `${expected_name}`, not `${rhs_name}`'
					}
					tc.record_error_at(.assignment_mismatch, message, diagnostic_id, diagnostic_pos)
				}
			}
		}
		if node.op == .power_assign && expected_type !is Unknown && rhs_type !is Unknown
			&& tc.should_diagnose(id) && (!infix_power_type_is_numeric(expected_type)
			|| !infix_power_type_is_numeric(rhs_type)) {
			_ := tc.infix_operator_return_type(.power, expected_type, rhs_type) or {
				tc.record_error(.assignment_mismatch, 'operator `**=` requires numeric operands; got `${expected_type.name()}` and `${rhs_type.name()}`', id)
				builtin_void_type
			}
		}
		$if ownership ? {
			tc.check_ownership_map_assignment_key(lhs_id, node.op)
			tc.check_ownership_uncloneable_overlapping_map_assignment(lhs_id, rhs_id, lhs_type, node.op, id)
			ownership_lhs_ids << lhs_id
			ownership_rhs_ids << rhs_id
			ownership_lhs_types << lhs_type
			ownership_rhs_types << rhs_type
		}
		if node.kind in [.assign, .selector_assign, .index_assign] {
			if tc.expr_is_method_value(rhs_id) && !tc.lvalue_is_local_var(lhs_id) {
				// Storing a method value into a struct field (`h.cb = ..`), an array/map element
				// (`cbs[i] = ..`), or a global lets it outlive the per-site static `_mvctx_N`
				// receiver slot, which the next evaluation of the same site overwrites — so every
				// stored callback would use the last receiver. Reject it like the other escapes.
				tc.reject_stored_method_value(rhs_id)
			} else {
				tc.track_method_value_local(lhs_id, rhs_id)
			}
			if tc.expr_is_capturing_fn_literal_value(rhs_id) && !tc.lvalue_is_local_var(lhs_id) {
				if node.kind == .index_assign {
					tc.reject_stored_capturing_fn_literal(rhs_id)
				} else {
					tc.reject_stored_or_returned_capturing_fn_literal(rhs_id)
				}
			} else {
				tc.track_capturing_fn_literal_local(lhs_id, rhs_id, ScopeBindingOwner{})
			}
			tc.track_variadic_fn_value_local(lhs_id, rhs_id)
		}
		tc.update_unsafe_reference_alias_assignment(lhs_id, rhs_id, expected_type, node.op)
		rhs_alias_state := if is_cross_assignment {
			pointer_alias_assignment_rhs
		} else {
			tc.fn_context.pointer_binding_value_keys
		}
		tc.update_pointer_binding_alias_assignment(lhs_id, rhs_id, expected_type, node.op, rhs_alias_state)
		lhs_key := tc.expr_key(lhs_id)
		if lhs_key.len > 0 {
			if smartcast := tc.option_assignment_smartcast_type(lhs_id, expected_type,
				source_rhs_type, node.op)
			{
				smartcast_write_keys << lhs_key
				option_assignment_smartcasts << LocalBinding{
					name: lhs_key
					typ:  smartcast
				}
			} else if tc.assignment_preserves_smartcast(node.op, lhs_id, rhs_id, source_rhs_type) {
				smartcast_descendant_write_keys << lhs_key
			} else {
				smartcast_write_keys << lhs_key
			}
		}
		i += 2
	}
	for key in smartcast_write_keys {
		tc.invalidate_smartcasts_for_write_key(key)
	}
	for key in smartcast_descendant_write_keys {
		tc.invalidate_smartcast_descendants_for_write_key(key)
	}
	for smartcast in option_assignment_smartcasts {
		tc.smartcasts[smartcast.name] = smartcast.typ
	}
	$if ownership ? {
		tc.ownership_after_assign_pairs(ownership_lhs_ids, ownership_rhs_ids, ownership_lhs_types, ownership_rhs_types, node.op, id)
	} $else {
		_ = ownership_lhs_ids
		_ = ownership_rhs_ids
		_ = ownership_lhs_types
		_ = ownership_rhs_types
	}
}

// check_valid_assign retains expression typing and smartcast state while
// omitting assignment diagnostics for the already-validated building-v input.
fn (mut tc TypeChecker) check_valid_assign(id flat.NodeId, node flat.Node) {
	if tc.check_assignment_marker(id, node) {
		return
	}
	if tc.check_multi_return_assign(id, node) {
		return
	}
	mut smartcast_write_keys := []string{}
	mut smartcast_descendant_write_keys := []string{}
	mut option_assignment_smartcasts := []LocalBinding{}
	mut i := 0
	for i + 1 < node.children_count {
		lhs_id := tc.a.child(&node, i)
		rhs_id := tc.a.child(&node, i + 1)
		lhs_type := if node.kind == .index_assign {
			tc.compound_assignment_lvalue_type(lhs_id, node.op, tc.resolve_index_lvalue_type(lhs_id,
				node.op))
		} else {
			tc.compound_assignment_lvalue_type(lhs_id, node.op, tc.resolve_lvalue_type(lhs_id))
		}
		tc.remember_expr_type(lhs_id, lhs_type)
		source_rhs_type := tc.resolve_type(rhs_id)
		expected_type := tc.narrowed_sum_assignment_expected_type(node.op, lhs_id, rhs_id,
			source_rhs_type, tc.assignment_expected_type(lhs_id, lhs_type))
		tc.annotate_expected_expr(rhs_id, expected_type)
		tc.check_node_with_expected_context(rhs_id, expected_type)
		_ = tc.resolve_expr(rhs_id, expected_type)
		if tc.warn_about_allocs && node.op == .assign {
			tc.warn_implicit_interface_conversion(rhs_id, source_rhs_type, expected_type)
		}
		rhs_node := tc.a.node(rhs_id)
		if rhs_node.kind == .call {
			if call_info := tc.resolve_call_info(rhs_id, rhs_node) {
				if call_info.return_type !is Unknown && call_info.return_type !is Void {
					tc.remember_expr_type(rhs_id, call_info.return_type)
				}
			}
		}
		lhs_key := tc.expr_key(lhs_id)
		if lhs_key.len > 0 {
			if smartcast := tc.option_assignment_smartcast_type(lhs_id, expected_type,
				source_rhs_type, node.op)
			{
				smartcast_write_keys << lhs_key
				option_assignment_smartcasts << LocalBinding{
					name: lhs_key
					typ:  smartcast
				}
			} else if tc.assignment_preserves_smartcast(node.op, lhs_id, rhs_id, source_rhs_type) {
				smartcast_descendant_write_keys << lhs_key
			} else {
				smartcast_write_keys << lhs_key
			}
		}
		i += 2
	}
	for key in smartcast_write_keys {
		tc.invalidate_smartcasts_for_write_key(key)
	}
	for key in smartcast_descendant_write_keys {
		tc.invalidate_smartcast_descendants_for_write_key(key)
	}
	for smartcast in option_assignment_smartcasts {
		tc.smartcasts[smartcast.name] = smartcast.typ
	}
}

fn (mut tc TypeChecker) update_unsafe_reference_alias_assignment(lhs_id flat.NodeId, rhs_id flat.NodeId, lhs_type Type, op flat.Op) {
	if op != .assign || unalias_type(lhs_type) !is Map {
		return
	}
	lhs := tc.a.node(tc.unwrap_paren_expr_id(lhs_id))
	if lhs.kind != .ident || lhs.value == '_' {
		return
	}
	owner := tc.cur_scope.lookup_owner_id(lhs.name_id()) or { return }
	key := owner.storage_key()
	if key.len == 0 {
		return
	}
	tc.prepare_unsafe_alias_owner_write()
	if tc.expr_is_unsafe_reference_alias(rhs_id) {
		tc.fn_context.unsafe_reference_alias_owners[key] = true
	} else {
		tc.fn_context.unsafe_reference_alias_owners.delete(key)
	}
}

fn (mut tc TypeChecker) update_pointer_binding_alias_assignment(lhs_id flat.NodeId, rhs_id flat.NodeId, lhs_type Type, op flat.Op, rhs_alias_state map[string][]string) {
	if op != .assign || unalias_type(lhs_type) !is Pointer {
		return
	}
	lhs := tc.a.node(tc.unwrap_paren_expr_id(lhs_id))
	if lhs.kind == .prefix && lhs.op == .mul {
		target_keys := tc.indirect_pointer_lvalue_storage_keys(lhs_id) or {
			tc.invalidate_all_pointer_binding_aliases()
			return
		}
		for target_key in target_keys {
			values := tc.pointer_binding_alias_values(target_key, rhs_id, lhs_type, rhs_alias_state) or {
				tc.invalidate_all_pointer_binding_aliases()
				return
			}
			tc.prepare_pointer_binding_write()
			tc.fn_context.pointer_binding_value_keys[target_key] = values
		}
		return
	}
	if lhs.kind != .ident || lhs.value == '_' {
		return
	}
	owner := tc.cur_scope.lookup_owner_id(lhs.name_id()) or { return }
	left_key := owner.storage_key()
	values := tc.pointer_binding_alias_values(left_key, rhs_id, lhs_type, rhs_alias_state) or {
		return
	}
	tc.prepare_pointer_binding_write()
	tc.fn_context.pointer_binding_value_keys[left_key] = values
}

fn (tc &TypeChecker) indirect_pointer_lvalue_storage_keys(id flat.NodeId) ?[]string {
	lhs := tc.a.node(tc.unwrap_paren_expr_id(id))
	if lhs.kind != .prefix || lhs.op != .mul || lhs.children_count == 0 {
		return none
	}
	target_id := tc.unwrap_paren_expr_id(tc.a.child(lhs, 0))
	target := tc.a.node(target_id)
	if target.kind != .ident || target.value == '_' {
		return none
	}
	owner := tc.cur_scope.lookup_owner_id(target.name_id()) or { return none }
	values := tc.pointer_binding_ident_values(owner, tc.fn_context.pointer_binding_value_keys)
	if values.len == 0 || values.any(it.starts_with('@')) {
		return none
	}
	return values
}

fn (mut tc TypeChecker) invalidate_all_pointer_binding_aliases() {
	tc.prepare_pointer_binding_write()
	for key, _ in tc.fn_context.pointer_binding_value_keys {
		tc.fn_context.pointer_binding_value_keys[key] = [
			pointer_binding_unknown_value(key),
		]
	}
}

fn (mut tc TypeChecker) invalidate_pointer_binding_alias_after_mut_call(id flat.NodeId) {
	node := tc.a.node(tc.unwrap_paren_expr_id(id))
	if node.kind != .ident || node.value == '_' {
		return
	}
	owner := tc.cur_scope.lookup_owner_id(node.name_id()) or { return }
	typ := tc.cur_scope.lookup_id(node.name_id()) or { return }
	if unalias_type(typ) !is Pointer {
		return
	}
	key := owner.storage_key()
	if key.len == 0 {
		return
	}
	tc.prepare_pointer_binding_write()
	tc.fn_context.pointer_binding_value_keys[key] = [
		pointer_binding_unknown_value(key),
	]
}

fn (mut tc TypeChecker) record_pointer_binding_alias(owner ScopeBindingOwner, rhs_id flat.NodeId, typ Type) {
	if unalias_type(typ) !is Pointer {
		return
	}
	left_key := owner.storage_key()
	if left_key.len == 0 {
		return
	}
	values := tc.pointer_binding_alias_values(left_key, rhs_id, typ, tc.fn_context.pointer_binding_value_keys) or { return }
	tc.prepare_pointer_binding_write()
	tc.fn_context.pointer_binding_value_keys[left_key] = values
}

fn (tc &TypeChecker) pointer_binding_alias_values(left_key string, rhs_id flat.NodeId, typ Type, rhs_alias_state map[string][]string) ?[]string {
	if unalias_type(typ) !is Pointer || left_key == '' {
		return none
	}
	clean_rhs_id := tc.unwrap_paren_expr_id(rhs_id)
	rhs := tc.a.node(clean_rhs_id)
	if rhs.kind == .prefix && rhs.op == .amp && rhs.children_count > 0 {
		target_id := tc.unwrap_paren_expr_id(tc.a.child(rhs, 0))
		target := tc.a.node(target_id)
		if target.kind == .ident && target.value != '_' {
			target_owner := tc.cur_scope.lookup_owner_id(target.name_id()) or { return none }
			target_value := tc.pointer_binding_storage_value(target_owner)
			if target_value.len > 0 {
				// The address identifies the binding's storage, even when that binding
				// itself contains a pointer with a different pointee identity.
				return [target_value]
			}
		}
		if target.kind == .struct_init {
			return [
				'${pointer_binding_literal_value_prefix}${int(clean_rhs_id)}',
			]
		}
		return [pointer_binding_unknown_value(left_key)]
	}
	if rhs.kind == .ident && rhs.value != '_' {
		rhs_owner := tc.cur_scope.lookup_owner_id(rhs.name_id()) or { return none }
		values := tc.pointer_binding_ident_values(rhs_owner, rhs_alias_state)
		if values.len > 0 {
			return values
		}
	}
	if rhs.kind == .nil_literal {
		return [
			'${pointer_binding_literal_value_prefix}${int(clean_rhs_id)}',
		]
	}
	// Any other pointer-producing expression may return or select an existing pointer.
	return [pointer_binding_unknown_value(left_key)]
}

fn (tc &TypeChecker) pointer_binding_storage_value(owner ScopeBindingOwner) string {
	key := owner.storage_key()
	if key.len > 0 && tc.binding_owner_is_global(owner) {
		return pointer_binding_global_value(key)
	}
	return key
}

fn (tc &TypeChecker) pointer_binding_ident_values(owner ScopeBindingOwner, state map[string][]string) []string {
	key := owner.storage_key()
	if key.len == 0 {
		return []string{}
	}
	return (state[key] or { [tc.pointer_binding_storage_value(owner)] }).clone()
}

// share_pointer_binding_value_keys keeps a read-only branch snapshot of the current map.
@[inline]
fn (mut tc TypeChecker) share_pointer_binding_value_keys() map[string][]string {
	tc.fn_context.pointer_binding_values_shared = true
	return tc.fn_context.pointer_binding_value_keys
}

// prepare_pointer_binding_write detaches branch snapshots before replacing a value list.
@[inline]
fn (mut tc TypeChecker) prepare_pointer_binding_write() {
	if tc.fn_context.pointer_binding_values_shared {
		tc.fn_context.pointer_binding_value_keys =
			snapshot_pointer_binding_value_keys(tc.fn_context.pointer_binding_value_keys)
		tc.fn_context.pointer_binding_values_shared = false
	}
}

// snapshot_pointer_binding_value_keys copies a branch's map while sharing its immutable value lists.
// Checker updates replace a whole list; they must not append to or modify a stored list in place.
@[inline]
fn snapshot_pointer_binding_value_keys(src map[string][]string) map[string][]string {
	return src.clone()
}

fn clone_pointer_binding_value_keys(src map[string][]string) map[string][]string {
	mut result := src.clone()
	for _, mut values in result {
		values = values.clone()
	}
	return result
}

// pointer_binding_states_same reports whether `a` and `b` bind the same keys to
// the same value lists, each without repeated values: then merging them, in
// either order, gives `a` again.
fn pointer_binding_states_same(a map[string][]string, b map[string][]string) bool {
	if a.len != b.len {
		return false
	}
	for key, values in a {
		other := b[key] or { return false }
		if values.len != other.len {
			return false
		}
		for i, value in values {
			if value != other[i] {
				return false
			}
			for j in 0 .. i {
				if values[j] == value {
					return false
				}
			}
		}
	}
	return true
}

// merge_pointer_binding_value_states returns an owning copy for callers that may edit value lists.
fn merge_pointer_binding_value_states(states []map[string][]string, fallback map[string][]string) map[string][]string {
	return clone_pointer_binding_value_keys(merge_pointer_binding_snapshots(states, fallback))
}

fn merge_pointer_binding_snapshots(states []map[string][]string, fallback map[string][]string) map[string][]string {
	if states.len == 0 {
		return snapshot_pointer_binding_value_keys(fallback)
	}
	// Branches that left every binding as it was merge into the fallback itself.
	if states.all(pointer_binding_states_same(fallback, it)) {
		return snapshot_pointer_binding_value_keys(fallback)
	}
	// Merge each key once, in first-seen order: the fallback's keys, then the new
	// keys of each state in turn.
	mut result := fallback.clone()
	for key, mut values in result {
		values = merge_pointer_binding_key_values(states, fallback, key)
	}
	for state in states {
		for key, _ in state {
			if key !in result {
				result[key] = merge_pointer_binding_key_values(states, fallback, key)
			}
		}
	}
	return result
}

fn merge_pointer_binding_key_values(states []map[string][]string, fallback map[string][]string, key string) []string {
	mut merged := []string{}
	for state in states {
		values := state[key] or { fallback[key] or { [key] } }
		for value in values {
			if value !in merged {
				merged << value
			}
		}
	}
	return merged
}

fn (mut tc TypeChecker) pointer_binding_state_after_loop_post(loop_node flat.Node, incoming map[string][]string, base map[string][]string, precomputed map[string][]string, has_cond_smartcasts bool, precondition_smartcasts map[string]Type) map[string][]string {
	if incoming == base {
		return apply_pointer_binding_value_state_delta(base, precomputed, incoming)
	}
	if loop_node.children_count <= 2 {
		return clone_pointer_binding_value_keys(incoming)
	}
	post_id := tc.a.child(&loop_node, 2)
	if !tc.valid_node_id(post_id) || tc.a.node(post_id).kind == .empty {
		return clone_pointer_binding_value_keys(incoming)
	}
	mut post := tc.a.node(post_id)
	for post.kind in [.expr_stmt, .paren] && post.children_count == 1 {
		post = tc.a.child_node(post, 0)
	}
	if post.kind == .postfix && post.op in [.inc, .dec] && post.children_count == 1 {
		target_id := tc.a.child(post, 0)
		if tc.a.node(target_id).kind == .ident {
			cached_type_ref1 := tc.cached_expr_type_ref(target_id)
			if !isnil(cached_type_ref1) {
				// Rechecking a scalar counter cannot change pointer identities. The
				// post has already been checked for diagnostics above the loop body.
				if unalias_type(cached_type_ref1) is Primitive && precomputed == base {
					return clone_pointer_binding_value_keys(incoming)
				}
			}
		}
	}
	saved_fn_context := clone_function_check_context(tc.fn_context)
	saved_smartcasts := clone_smartcasts(tc.smartcasts)
	error_count := tc.errors.len
	notice_count := tc.notices.len
	pending_ierror_count := tc.pending_ierror_errors.len
	tc.fn_context.pointer_binding_value_keys = snapshot_pointer_binding_value_keys(incoming)
	if has_cond_smartcasts {
		tc.smartcasts = clone_smartcasts(precondition_smartcasts)
	}
	$if ownership ? {
		tc.ownership_begin_suppressed_checks()
	}
	tc.check_node(post_id)
	$if ownership ? {
		tc.ownership_end_suppressed_checks()
	}
	result := clone_pointer_binding_value_keys(tc.fn_context.pointer_binding_value_keys)
	tc.fn_context = saved_fn_context
	tc.smartcasts = clone_smartcasts(saved_smartcasts)
	if tc.errors.len > error_count {
		tc.errors.trim(error_count)
	}
	if tc.notices.len > notice_count {
		tc.notices.trim(notice_count)
	}
	if tc.pending_ierror_errors.len > pending_ierror_count {
		tc.pending_ierror_errors.trim(pending_ierror_count)
	}
	return result
}

fn apply_pointer_binding_value_state_delta(before map[string][]string, after map[string][]string, target map[string][]string) map[string][]string {
	mut result := clone_pointer_binding_value_keys(target)
	for key, _ in before {
		if key !in after {
			result.delete(key)
		}
	}
	for key, values in after {
		before_values := before[key] or { []string{} }
		if values != before_values {
			result[key] = values.clone()
		}
	}
	return result
}

// share_unsafe_alias_owners keeps a read-only branch snapshot until the next update.
@[inline]
fn (mut tc TypeChecker) share_unsafe_alias_owners() map[string]bool {
	tc.fn_context.unsafe_alias_owners_shared = true
	return tc.fn_context.unsafe_reference_alias_owners
}

// prepare_unsafe_alias_owner_write detaches active branch snapshots before a map update.
@[inline]
fn (mut tc TypeChecker) prepare_unsafe_alias_owner_write() {
	if tc.fn_context.unsafe_alias_owners_shared {
		tc.fn_context.unsafe_reference_alias_owners = clone_unsafe_alias_owners(tc.fn_context.unsafe_reference_alias_owners)
		tc.fn_context.unsafe_alias_owners_shared = false
	}
}

fn intersect_unsafe_reference_alias_states(states []map[string]bool, fallback map[string]bool) map[string]bool {
	if states.len == 0 {
		return fallback.clone()
	}
	mut result := states[0].clone()
	for key in result.keys() {
		if states.any(!it[key]) {
			result.delete(key)
		}
	}
	return result
}

fn apply_unsafe_reference_alias_state_delta(before map[string]bool, after map[string]bool, target map[string]bool) map[string]bool {
	mut result := target.clone()
	for key, _ in before {
		if !after[key] {
			result.delete(key)
		}
	}
	for key, _ in after {
		if !before[key] {
			result[key] = true
		}
	}
	return result
}

fn (mut tc TypeChecker) merge_unsafe_reference_alias_short_circuit_state(op flat.Op, lhs_id flat.NodeId, skipped_rhs map[string]bool) {
	executed_rhs := tc.fn_context.unsafe_reference_alias_owners.clone()
	if lhs := tc.constant_bool_value(lhs_id) {
		rhs_executes := (op == .logical_and && lhs) || (op == .logical_or && !lhs)
		tc.fn_context.unsafe_reference_alias_owners = if rhs_executes {
			executed_rhs.clone()
		} else {
			skipped_rhs.clone()
		}
		return
	}
	tc.fn_context.unsafe_reference_alias_owners = intersect_unsafe_reference_alias_states([
		skipped_rhs,
		executed_rhs,
	], skipped_rhs)
}

fn (mut tc TypeChecker) merge_pointer_binding_short_circuit_state(op flat.Op, lhs_id flat.NodeId, skipped_rhs map[string][]string) {
	// An RHS that left every binding as it was leaves nothing to merge: whether it
	// runs or not, the bindings stay those of the current state.
	if pointer_binding_states_same(skipped_rhs, tc.fn_context.pointer_binding_value_keys) {
		return
	}
	executed_rhs := snapshot_pointer_binding_value_keys(tc.fn_context.pointer_binding_value_keys)
	if lhs := tc.constant_bool_value(lhs_id) {
		rhs_executes := (op == .logical_and && lhs) || (op == .logical_or && !lhs)
		tc.fn_context.pointer_binding_value_keys = if rhs_executes {
			executed_rhs
		} else {
			snapshot_pointer_binding_value_keys(skipped_rhs)
		}
		return
	}
	tc.fn_context.pointer_binding_value_keys = merge_pointer_binding_snapshots([
		skipped_rhs,
		executed_rhs,
	], skipped_rhs)
}

fn (tc &TypeChecker) unwrap_paren_expr_id(id flat.NodeId) flat.NodeId {
	mut current_id := id
	for tc.valid_node_id(current_id) {
		current := tc.a.node(current_id)
		if current.kind != .paren || current.children_count == 0 {
			break
		}
		current_id = tc.a.child(current, 0)
	}
	return current_id
}

fn (mut tc TypeChecker) record_invalid_literal_assign_lhs(lhs_id flat.NodeId, op flat.Op) bool {
	mut diagnostic_id := lhs_id
	mut lhs := tc.a.node(lhs_id)
	if lhs.kind == .paren && lhs.children_count > 0 {
		diagnostic_id = tc.a.child(lhs, 0)
		lhs = tc.a.node(diagnostic_id)
	}
	if lhs.kind == .infix {
		op_text := infix_operator_name(lhs.op) or { '' }
		tc.record_error_at(.assignment_mismatch, 'cannot use infix expression on the left side of `${assignment_operator_text(op)}`', diagnostic_id, tc.infix_operator_pos(lhs, op_text))
		if !tc.expr_subtree_contains_ident(diagnostic_id) {
			display := tc.source_text_for_node(diagnostic_id)
			tc.record_error_at(.assignment_mismatch, 'non-name literal value `${display}` on left side of `${assignment_operator_text(op)}`', diagnostic_id, lhs.pos)
		}
		return true
	} else if lhs.kind !in [.int_literal, .float_literal, .bool_literal, .char_literal,
		.string_literal, .struct_init, .cast_expr] {
		return false
	}
	mut display := tc.source_text_for_node(diagnostic_id)
	if lhs.kind == .struct_init {
		display = '${lhs.value_text()}{....}'
	}
	tc.record_error_at(.assignment_mismatch, 'non-name literal value `${display}` on left side of `${assignment_operator_text(op)}`', diagnostic_id, lhs.pos)
	return true
}

fn (tc &TypeChecker) expr_subtree_contains_ident(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .ident {
		return true
	}
	for i in 0 .. node.children_count {
		if tc.expr_subtree_contains_ident(tc.a.child(node, i)) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) prefix_operator_pos(id flat.NodeId, op string) token.Pos {
	if !tc.valid_node_id(id) {
		return token.Pos{}
	}
	node := tc.a.node(id)
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	start := int_max(0, node.pos.offset)
	end := int_min(node.pos.end, source.len)
	if start < end {
		if relative := source[start..end].index(op) {
			op_start := start + relative
			return token.new_span(node.pos.id, op_start, op_start + op.len)
		}
	}
	return node.pos
}

fn (tc &TypeChecker) anonymous_struct_assignment_mismatch(expr_id flat.NodeId, actual Type, expected Type) bool {
	if !tc.valid_node_id(expr_id) {
		return false
	}
	expr := tc.a.nodes[int(expr_id)]
	if expr.kind != .struct_init {
		return false
	}
	expected_struct := struct_type_from_type(expected) or { return false }
	actual_is_anonymous := if actual_struct := struct_type_from_type(actual) {
		is_anonymous_struct_id(actual_struct.source_type_id())
	} else {
		false
	}
	return (is_anonymous_struct_id(expr.source_value_id()) || actual_is_anonymous)
		&& !is_anonymous_struct_id(expected_struct.source_type_id())
}

fn (tc &TypeChecker) anonymous_struct_literal_brace_pos(id flat.NodeId) token.Pos {
	if !tc.valid_node_id(id) {
		return token.Pos{}
	}
	node := tc.a.nodes[int(id)]
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	start := int_max(0, node.pos.offset)
	end := int_min(node.pos.end, source.len)
	if start < end {
		if relative := source[start..end].index('{') {
			brace := start + relative
			return token.new_span(node.pos.id, brace, brace + 1)
		}
	}
	return node.pos
}

fn (tc &TypeChecker) empty_map_literal_diagnostic_pos(id flat.NodeId) token.Pos {
	if !tc.valid_node_id(id) {
		return token.Pos{}
	}
	node := tc.a.node(id)
	file := tc.a.source_files[node.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	anchor := int_min(int_max(node.pos.offset, 0), source.len)
	mut line_start := anchor
	for line_start > 0 && source[line_start - 1] != `\n` {
		line_start--
	}
	line_end := source.index_after('\n', anchor) or { source.len }
	if relative := source[line_start..line_end].last_index('{}') {
		start := line_start + relative
		return token.new_span(node.pos.id, start, start + 2)
	}
	return node.pos
}

fn (tc &TypeChecker) assignment_rhs_is_void_selector(rhs_id flat.NodeId) bool {
	if !tc.valid_node_id(rhs_id) {
		return false
	}
	rhs := tc.a.nodes[int(rhs_id)]
	if rhs.kind != .selector || rhs.children_count == 0 {
		return false
	}
	if tc.errors.any(it.node == rhs_id && it.kind == .unknown_field
		&& it.msg.starts_with('ambiguous field `')) {
		return true
	}
	resolved := tc.resolve_type(rhs_id)
	if resolved !is Void && resolved !is Unknown {
		return false
	}
	base_type := unalias_and_unwrap_pointer_type(tc.resolve_type(tc.a.child(&rhs, 0)))
	if base_type is Struct && tc.embedded_field_candidates(base_type.source_type_id(), rhs.value).len > 1 {
		return true
	}
	return base_type is Void || resolved is Void
		|| (base_type !is Unknown && tc.selector_type(rhs_id, rhs) == none)
}

fn (tc &TypeChecker) unknown_imported_enum_selector(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind != .selector || node.children_count == 0 {
		return false
	}
	base := tc.a.child_node(node, 0)
	if base.kind != .selector || base.children_count == 0 || base.value.len == 0
		|| !base.value[0].is_capital() {
		return false
	}
	module_node := tc.a.child_node(base, 0)
	if module_node.kind != .ident || !tc.has_active_import(module_node.value) {
		return false
	}
	module_name := tc.resolve_import_alias(module_node.value) or { module_node.value }
	return tc.resolve_enum_name(flat.source_type_id('${module_name}.${base.value}')) == none
}

fn (tc &TypeChecker) assignment_operator_pos(node flat.Node, lhs_id flat.NodeId, rhs_id flat.NodeId) token.Pos {
	if !tc.valid_node_id(lhs_id) || !tc.valid_node_id(rhs_id) {
		return node.pos
	}
	lhs := tc.a.nodes[int(lhs_id)]
	rhs := tc.a.nodes[int(rhs_id)]
	file := tc.a.source_files[lhs.pos.id] or { return node.pos }
	source := tc.source_texts_by_file[file.name] or { return node.pos }
	start := int_max(0, lhs.pos.end)
	end := int_min(rhs.pos.offset, source.len)
	if start < end {
		if relative := source[start..end].index(':=') {
			op_start := start + relative
			return token.new_span(lhs.pos.id, op_start, op_start + 2)
		}
		if relative := source[start..end].index('=') {
			op_start := start + relative
			return token.new_span(lhs.pos.id, op_start, op_start + 1)
		}
	}
	return node.pos
}

fn (tc &TypeChecker) assignment_rhs_diagnostic_pos(node flat.Node, lhs_id flat.NodeId, rhs_id flat.NodeId) token.Pos {
	if tc.valid_node_id(rhs_id) {
		rhs := tc.a.node(rhs_id)
		if rhs.kind == .prefix && rhs.op == .arrow {
			return tc.prefix_operator_pos(rhs_id, '<-')
		}
		if rhs.pos.is_valid() {
			return tc.array_element_diagnostic_pos(rhs_id)
		}
	}
	line_pos := tc.assignment_source_line_pos(node, lhs_id) or { return node.pos }
	file := tc.a.source_files[line_pos.id] or { return line_pos }
	source := tc.source_texts_by_file[file.name] or { return line_pos }
	line := source[line_pos.offset..line_pos.end]
	op_relative := line.index('=') or { return line_pos }
	mut start := line_pos.offset + op_relative + 1
	for start < line_pos.end && source[start] in [` `, `\t`] {
		start++
	}
	mut end := line_pos.end
	for end > start && source[end - 1] in [` `, `\t`, `\r`, `\n`] {
		end--
	}
	if relative := source[start..end].index('[') {
		bracket_start := start + relative
		if close := source[bracket_start..end].index(']') {
			return token.new_span(line_pos.id, bracket_start, bracket_start + close + 1)
		}
	}
	return token.new_span(line_pos.id, start, end)
}

fn (tc &TypeChecker) assignment_or_selector_diagnostic_pos(node flat.Node, lhs_id flat.NodeId, selector_id flat.NodeId) token.Pos {
	line_pos := tc.assignment_source_line_pos(node, lhs_id) or { return node.pos }
	file := tc.a.source_files[line_pos.id] or { return line_pos }
	source := tc.source_texts_by_file[file.name] or { return line_pos }
	line := source[line_pos.offset..line_pos.end]
	op_relative := line.index('=') or { return line_pos }
	mut diagnostic_selector_id := selector_id
	for {
		current := tc.a.node(diagnostic_selector_id)
		if current.kind != .selector || current.value !in ['ok', 'value']
			|| current.children_count == 0 {
			break
		}
		base_id := tc.a.child(current, 0)
		base := tc.a.node(base_id)
		if base.kind != .selector {
			break
		}
		diagnostic_selector_id = base_id
	}
	selector := tc.a.node(diagnostic_selector_id)
	mut needle := selector.value
	mut value_offset := 0
	if selector.children_count > 0 {
		base := tc.a.child_node(selector, 0)
		if base.kind == .ident && base.value.len > 0 {
			needle = '${base.value}.${selector.value}'
			value_offset = base.value.len + 1
		}
	}
	rhs_start := line_pos.offset + op_relative + 1
	relative := source[rhs_start..line_pos.end].index(needle) or { return line_pos }
	start := rhs_start + relative + value_offset
	lhs := tc.a.node(lhs_id)
	reported_column := if lhs.pos.is_valid() && lhs.pos.offset >= line_pos.offset {
		source[line_pos.offset..lhs.pos.offset].replace('\t', '    ').len + 1
	} else {
		0
	}
	return token.new_span(line_pos.id, start, start + selector.value.len).with_reported_column(reported_column)
}

fn (tc &TypeChecker) assignment_lhs_source_text(node flat.Node, lhs_id flat.NodeId) string {
	if tc.valid_node_id(lhs_id) {
		lhs := tc.a.node(lhs_id)
		if lhs.pos.is_valid() {
			return tc.source_text_for_node(lhs_id)
		}
	}
	line_pos := tc.assignment_source_line_pos(node, lhs_id) or { return '' }
	file := tc.a.source_files[line_pos.id] or { return '' }
	source := tc.source_texts_by_file[file.name] or { return '' }
	line := source[line_pos.offset..line_pos.end]
	op_relative := line.index('=') or { return '' }
	return line[..op_relative].trim_space()
}

fn (tc &TypeChecker) assignment_source_line_contains_or_block(node flat.Node, lhs_id flat.NodeId) bool {
	line_pos := tc.assignment_source_line_pos(node, lhs_id) or { return false }
	file := tc.a.source_files[line_pos.id] or { return false }
	source := tc.source_texts_by_file[file.name] or { return false }
	return source[line_pos.offset..line_pos.end].contains('or {')
}

fn (tc &TypeChecker) assignment_source_line_pos(node flat.Node, lhs_id flat.NodeId) ?token.Pos {
	mut source_pos := node.pos
	if tc.valid_node_id(lhs_id) {
		lhs := tc.a.node(lhs_id)
		if lhs.pos.is_valid() {
			source_pos = lhs.pos
		}
	}
	if !source_pos.is_valid() {
		return none
	}
	file := tc.a.source_files[source_pos.id] or { return none }
	source := tc.source_texts_by_file[file.name] or { return none }
	mut cursor := int_min(int_max(source_pos.offset, 0), source.len)
	for _ in 0 .. 4 {
		line_start := if relative := source[..cursor].last_index('\n') {
			relative + 1
		} else {
			0
		}
		line_end := source.index_after('\n', line_start) or { source.len }
		if source[line_start..line_end].contains('=') {
			return token.new_span(source_pos.id, line_start, line_end)
		}
		if line_start == 0 {
			break
		}
		cursor = line_start - 1
	}
	return none
}

fn (mut tc TypeChecker) record_compound_assignment_operand_errors(op flat.Op, lhs_id flat.NodeId, rhs_id flat.NodeId, lhs_type Type, rhs_type Type) {
	if is_unresolved_name_type(lhs_type) || is_unresolved_name_type(rhs_type) {
		return
	}
	mut op_text := tc.compound_assignment_source_operator(lhs_id, rhs_id, op)
	if op_text.len == 0 {
		return
	}
	if op == .plus_assign && type_is_string_like(lhs_type) && rhs_type.source_type_id() in [
		flat.source_type_char,
		flat.source_type_rune,
	] {
		return
	}
	lhs_binding_id := tc.pointer_diagnostic_binding_type_id(lhs_id, lhs_type)
	if op in [.plus_assign, .minus_assign] && unalias_type(lhs_type) is Pointer
		&& lhs_binding_id !in [flat.source_type_voidptr, flat.source_type_nil]
		&& (rhs_type.is_integer() || tc.a.node(rhs_id).kind == .int_literal) {
		lhs := tc.a.node(lhs_id)
		is_implicitly_dereferenced_mut_param := lhs.kind == .ident
			&& lhs.value in tc.fn_context.mut_param_base_types
		if tc.unsafe_depth == 0 && !tc.translated_files[tc.cur_file]
			&& !is_implicitly_dereferenced_mut_param {
			tc.record_warning_at(.assignment_mismatch, 'pointer arithmetic is only allowed in `unsafe` blocks', lhs_id, tc.compound_assignment_operator_pos(lhs_id, rhs_id, op_text))
		}
		return
	}
	if infix_op := compound_assignment_infix_op(op) {
		if info := tc.c_struct_infix_operator_call_info(infix_op, lhs_type) {
			parent_id := tc.direct_parent_id(lhs_id)
			if tc.valid_node_id(parent_id) {
				tc.remember_resolved_call(parent_id, info.name)
			}
		}
		if signature := tc.infix_operator_signature(infix_op, lhs_type) {
			lhs_name := unwrap_pointer(lhs_type).name()
			if signature.param_count < 2 {
				message := if op in [.plus_assign, .minus_assign] {
					'operator `${op_text}` not defined on left operand type `${lhs_name}`'
				} else {
					'operator ${op_text} not defined on left operand type `${lhs_name}`'
				}
				tc.record_error(.assignment_mismatch, message, lhs_id)
				if !tc.infix_operator_operand_compatible(signature.return_type, lhs_type) {
					operator_name := infix_operator_name(infix_op) or { '' }
					tc.record_error_at(.assignment_mismatch, 'operator `${operator_name}` must return `${lhs_name}` to be used as an assignment operator', lhs_id, tc.compound_assignment_operator_pos(lhs_id, rhs_id, op_text))
				}
				return
			}
			operand_matches := tc.infix_operator_operand_compatible(rhs_type, lhs_type)
			if operand_matches {
				if !tc.infix_operator_operand_compatible(signature.return_type, lhs_type) {
					operator_name := infix_operator_name(infix_op) or { '' }
					tc.record_error_at(.assignment_mismatch, 'operator `${operator_name}` must return `${lhs_name}` to be used as an assignment operator', lhs_id, tc.compound_assignment_operator_pos(lhs_id, rhs_id, op_text))
				}
				return
			}
			if lhs_type is Alias && rhs_type is Alias && lhs_type.source_type_id() != rhs_type.source_type_id()
				&& tc.assignment_types_compatible(rhs_id, rhs_type, lhs_type, op) {
				lhs_text := tc.source_text_for_node(lhs_id)
				tc.record_error_at(.assignment_mismatch, 'cannot assign to `${lhs_text}`: expected `${lhs_type.name()}`, not `${rhs_type.name()}`', rhs_id, tc.array_element_diagnostic_pos(rhs_id))
			} else if op in [.plus_assign, .minus_assign] {
				if unalias_type(lhs_type) !is Struct {
					rhs_name := tc.diagnostic_expr_type_name(rhs_id, rhs_type)
					tc.record_error_at(.assignment_mismatch, 'invalid right operand: ${lhs_name} ${op_text} ${rhs_name}', rhs_id, tc.array_element_diagnostic_pos(rhs_id))
				}
			}
			return
		}
	}
	if op_text in ['&&=', '||='] {
		clean_lhs := unalias_type(lhs_type)
		clean_rhs := unalias_type(rhs_type)
		lhs_is_bool := clean_lhs is Primitive && clean_lhs.props.has(.boolean)
		rhs_is_bool := clean_rhs is Primitive && clean_rhs.props.has(.boolean)
		if !lhs_is_bool {
			tc.record_error(.assignment_mismatch, 'operator ${op_text} not defined on left operand type `${lhs_type.name()}`', lhs_id)
			return
		}
		if !rhs_is_bool {
			tc.record_error(.assignment_mismatch, 'operator ${op_text} not defined on right operand type `${rhs_type.name()}`', rhs_id)
		}
		return
	}
	if tc.node_is_in_translated_file(lhs_id) {
		if op in [.plus_assign, .minus_assign] && unalias_type(lhs_type) is Pointer
			&& translated_integer_type(rhs_type) {
			return
		}
		if op in [.plus_assign, .minus_assign, .mul_assign, .div_assign]
			&& translated_numeric_type(lhs_type) && translated_numeric_type(rhs_type) {
			return
		}
		if op in [.mod_assign, .amp_assign, .pipe_assign, .xor_assign, .left_shift_assign,
			.right_shift_assign, .right_shift_unsigned_assign]
			&& translated_integer_type(lhs_type) && translated_integer_type(rhs_type) {
			return
		}
	}
	if op == .minus_assign && (array_type_from_receiver(lhs_type) != none
		|| map_type_from_receiver(unalias_type(lhs_type)) != none) {
		tc.record_error_at(.assignment_mismatch, 'undefined operation `${lhs_type.name()}` - `${rhs_type.name()}`', lhs_id, tc.compound_assignment_operator_pos(lhs_id, rhs_id, op_text))
		return
	}
	lhs_name_id := lhs_binding_id
	rhs_name_id := tc.diagnostic_expr_type_id(rhs_id, rhs_type)
	rhs_node := tc.a.node(rhs_id)
	rhs_is_integer := unalias_type(rhs_type).is_integer() || rhs_node.kind == .int_literal
	lhs_is_string := unalias_type(lhs_type) is String
	clean_lhs_type := unalias_type(lhs_type)
	clean_rhs_type := unalias_type(rhs_type)
	lhs_is_flag_enum := clean_lhs_type is Enum
		&& (clean_lhs_type.is_flag || clean_lhs_type.source_type_id() in tc.flag_enums)
	rhs_is_flag_enum := clean_rhs_type is Enum
		&& (clean_rhs_type.is_flag || clean_rhs_type.source_type_id() in tc.flag_enums)
	lhs_is_primitive_alias := lhs_type is Alias
		&& (unalias_type(lhs_type) is Primitive || unalias_type(lhs_type) is String)
	rhs_is_primitive_alias := rhs_type is Alias
		&& (unalias_type(rhs_type) is Primitive || unalias_type(rhs_type) is String)
	lhs_supports := match op {
		.plus_assign {
			infix_power_type_is_numeric(lhs_type) || lhs_name_id == flat.source_type_string
				|| lhs_name_id == flat.source_type_rune || (unalias_type(lhs_type) is Pointer
				&& lhs_name_id !in [flat.source_type_voidptr, flat.source_type_nil] && rhs_is_integer)
				|| lhs_is_primitive_alias
		}
		.minus_assign, .mul_assign, .div_assign, .mod_assign {
			infix_power_type_is_numeric(lhs_type)
				|| (op == .minus_assign && unalias_type(lhs_type) is Pointer
					&& lhs_name_id !in [flat.source_type_voidptr, flat.source_type_nil] && rhs_is_integer)
				|| lhs_is_primitive_alias
		}
		.amp_assign, .pipe_assign, .xor_assign, .left_shift_assign, .right_shift_assign,
		.right_shift_unsigned_assign {
			unalias_type(lhs_type).is_integer() || lhs_is_flag_enum
		}
		else {
			true
		}
	}
	if !lhs_supports {
		if lhs_type is Unknown && tc.fn_context.generic_params.len > 0 {
			return
		}
		lhs_name := flat.source_type_name(lhs_name_id)
		message := if op in [.plus_assign, .minus_assign] {
			'operator `${op_text}` not defined on left operand type `${lhs_name}`'
		} else {
			'operator ${op_text} not defined on left operand type `${lhs_name}`'
		}
		tc.record_error(.assignment_mismatch, message, lhs_id)
	}
	if !lhs_supports && tc.assignment_types_compatible(rhs_id, rhs_type, lhs_type, op) {
		return
	}
	rhs_supports := match op {
		.plus_assign {
			if lhs_name_id == flat.source_type_string || lhs_is_string {
				rhs_name_id in [flat.source_type_string, flat.source_type_rune, flat.source_type_char] || clean_rhs_type is String
			} else {
				infix_power_type_is_numeric(rhs_type) || rhs_is_primitive_alias
			}
		}
		.minus_assign {
			lhs_name_id != flat.source_type_string
				&& (infix_power_type_is_numeric(rhs_type) || rhs_is_primitive_alias)
		}
		.mul_assign, .div_assign, .mod_assign {
			infix_power_type_is_numeric(rhs_type) || rhs_is_primitive_alias
		}
		.amp_assign, .pipe_assign, .xor_assign, .left_shift_assign, .right_shift_assign,
		.right_shift_unsigned_assign {
			rhs_is_integer || rhs_is_flag_enum
		}
		else {
			true
		}
	}
	if rhs_supports {
		return
	}
	lhs_name := flat.source_type_name(lhs_name_id)
	rhs_name := flat.source_type_name(rhs_name_id)
	if op in [.plus_assign, .minus_assign] {
		tc.record_error(.assignment_mismatch, 'invalid right operand: ${lhs_name} ${op_text} ${rhs_name}', rhs_id)
	} else {
		tc.record_error(.assignment_mismatch, 'operator ${op_text} not defined on right operand type `${rhs_name}`', rhs_id)
	}
}

struct ComptimeMethodCallInstance {
	decl_id flat.NodeId
	args    []u32
}

// comptime_method_call_key hashes the declaration and ordered spelling IDs.
// Bucket lookup still verifies the complete declaration and argument tuple.
fn comptime_method_call_key(decl_id flat.NodeId, args []u32) u64 {
	mut key := (u64(14_695_981_039_346_656_037) ^ u64(decl_id)) * u64(1_099_511_628_211)
	key = (key ^ u64(args.len)) * u64(1_099_511_628_211)
	for arg in args {
		key = (key ^ u64(arg)) * u64(1_099_511_628_211)
	}
	return key
}

// remember_comptime_method_call records a new instance before its checking fork
// is created, so recursive forwarding sees the visited instance.
fn remember_comptime_method_call(mut calls map[u64][]ComptimeMethodCallInstance, decl_id flat.NodeId, args []u32) bool {
	key := comptime_method_call_key(decl_id, args)
	instances := calls[key]
	for previous in instances {
		if previous.decl_id == decl_id && previous.args == args {
			return false
		}
	}
	calls[key] << ComptimeMethodCallInstance{
		decl_id: decl_id
		args:    args.clone()
	}
	return true
}

// clone_checked_comptime_method_calls isolates the fork's mutable buckets.
// Inserted argument arrays are owned and immutable, so snapshots can share them.
fn clone_checked_comptime_method_calls(calls map[u64][]ComptimeMethodCallInstance) map[u64][]ComptimeMethodCallInstance {
	mut cloned := map[u64][]ComptimeMethodCallInstance{}
	for key, instances in calls {
		cloned[key] = instances.clone()
	}
	return cloned
}

// check_instantiated_comptime_method_args checks reflection method arguments once
// an unconstrained generic receiver is known at its call site.
fn (mut tc TypeChecker) check_instantiated_comptime_method_args(call_id flat.NodeId, call flat.Node, info CallInfo) {
	if !tc.comptime_methods_loop_exists() {
		return
	}
	instantiation := tc.generic_compile_error_instantiation(call, info) or { return }
	if !tc.generic_args_are_concrete(instantiation.concrete_args.ids) {
		return
	}
	method_calls := tc.reachable_comptime_method_calls(instantiation.decl_id)
	if method_calls.len == 0 {
		return
	}
	// Inferred type names are already canonical. Lock bare program-owned names
	// before the callee's module context can rebase them onto a helper type.
	mut argument_view := tc.fork_type_parse_view('', 'main')
	concrete_args := instantiation.concrete_args.ids.map(argument_view.explicit_generic_concrete_arg_text(it))
	if !remember_comptime_method_call(mut tc.checked_comptime_method_calls, instantiation.decl_id,
		concrete_args) {
		return
	}
	fn_node := tc.a.node(instantiation.decl_id)
	mut texts := map[u32]u32{}
	for i, name in instantiation.generic_params {
		if i >= concrete_args.len { return }
		texts[name] = concrete_args[i]
	}
	mut w := tc.fork_for_parallel_check()
	w.valid_diagnostic_fast = false
	w.valid_resolution_fast = false
	// Argument validation follows imported generic forwarders too. The caller's
	// selected-file filter applies when the reflected argument errors return below.
	w.diagnostic_files = map[string]bool{}
	w.cur_module = tc.fn_type_modules[info.name] or { tc.cur_module }
	w.cur_file = tc.fn_type_files[info.name] or { tc.cur_file }
	checked := w.check_generic_fn_body_as(fn_node, int(instantiation.decl_id), texts)
	for err in checked.errors {
		if err.kind != .call_arg_mismatch { continue }
		mut current := err.node
		for _ in 0 .. 16 {
			if int(current) in method_calls {
				if !tc.has_type_error(err.kind, err.msg, err.node) {
					tc.record_ordered_error_at(err.kind, err.msg, err.node, err.pos, int(call_id) + 1)
				}
				break
			}
			current = tc.direct_parent_id(current)
			if !tc.valid_node_id(current) { break }
		}
	}
}

// reachable_comptime_method_calls collects reflected call sites reachable through
// statically resolved generic forwarders. Only completed root summaries are cached:
// a recursive declaration can be visited before another path reaches its methods.
fn (mut tc TypeChecker) reachable_comptime_method_calls(root flat.NodeId) map[int]bool {
	if calls := tc.comptime_method_calls_by_decl[int(root)] {
		return calls
	}
	mut calls := map[int]bool{}
	mut seen := map[int]bool{}
	mut pending := [root]
	mut methods := ComptimeMethodNameIndex{}
	for pending.len > 0 {
		id := pending.pop()
		if seen[int(id)] { continue }
		seen[int(id)] = true
		node := tc.a.node(id)
		mut w := tc.fork_for_parallel_check()
		if file := tc.a.source_files[node.pos.id] {
			w.cur_file = file.name
			w.cur_module = tc.file_modules[file.name] or { tc.cur_module }
		}
		w.type_param_texts = map[u32]u32{}
		w.fn_context.generic_params = tc.infer_decl_generic_param_ids(*node)
		w.push_scope()
		w.collect_comptime_method_calls(id, '', mut calls, mut pending, mut methods)
		w.pop_scope()
	}
	tc.comptime_method_calls_by_decl[int(root)] = calls
	return calls
}

// ComptimeMethodNameIndex lists, by method name, the functions that
// `receiver_method_suffix_index` names unambiguously, built on first use.
struct ComptimeMethodNameIndex {
mut:
	built bool
	names map[string][]string
}

// functions_named returns the indexed functions whose name ends with `.method`.
fn (mut index ComptimeMethodNameIndex) functions_named(tc &TypeChecker, method string) []string {
	if !index.built {
		index.built = true
		mut seen := map[u32]bool{}
		for _, name_id in tc.receiver_method_suffix_index {
			if name_id == 0 || seen[name_id] {
				continue
			}
			name := flat.source_type_name(name_id)
			if name == receiver_method_suffix_ambiguous {
				continue
			}
			seen[name_id] = true
			dot := name.last_index_u8(`.`)
			if dot >= 0 {
				index.names[name[dot + 1..]] << name
			}
		}
	}
	return index.names[method] or { []string{} }
}

// collect_comptime_method_calls keeps lexical bindings while finding reflected
// calls and static generic forwarders, excluding nested function bodies.
fn (mut tc TypeChecker) collect_comptime_method_calls(id flat.NodeId, method_var string, mut calls map[int]bool, mut pending []flat.NodeId, mut methods ComptimeMethodNameIndex) {
	node := tc.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr] { return }
	if node.kind == .param {
		tc.insert_fn_param_binding(id, node)
		return
	}
	if node.kind == .block {
		tc.push_scope()
		defer { tc.pop_scope() }
	}
	mut var_name := method_var
	if node.kind == .comptime_for {
		parts := node.value.split('|')
		if parts.len == 2 && parts[1] == 'methods' { var_name = parts[0] }
	}
	if node.kind == .call {
		if var_name.len > 0 && tc.comptime_static_is_method_var_call(*node, var_name) {
			calls[int(id)] = true
		} else if found := tc.selected_file_call_name(node) {
			tc.collect_comptime_generic_forwarder(found.name, mut pending)
		} else {
			mut callee := tc.a.child_node(node, 0)
			if callee.kind == .index && callee.children_count > 0 {
				callee = tc.a.child_node(callee, 0)
			}
			if callee.kind == .selector && callee.value != '$' {
				// An open generic receiver cannot yet select its concrete method.
				// Keep candidate generic methods for eligibility and attribution;
				// the scoped body check dispatches only the actual receiver method.
				for name in methods.functions_named(tc, callee.value) {
					module_name := tc.fn_type_modules[name] or { tc.cur_module }
					if decl := tc.visible_mutation_fn_decl(name, module_name) {
						if tc.fn_has_receiver_param(*tc.a.node(flat.NodeId(decl.idx))) {
							tc.collect_comptime_generic_forwarder(name, mut pending)
						}
					}
				}
			}
		}
	}
	for i in 0 .. node.children_count {
		tc.collect_comptime_method_calls(tc.a.child(node, i), var_name, mut calls, mut pending, mut
			methods)
	}
	if node.kind == .decl_assign {
		// Local callable values shadow static declarations only after their
		// initializer. Their types are immaterial to this declaration scan.
		for lhs in tc.multi_assign_lhs_ids(node) {
			binding := tc.a.node(lhs)
			if binding.kind == .ident && binding.value != '_' {
				tc.cur_scope.insert_id(binding.name_id(), binding.value, unknown_type('local binding'))
			}
		}
	}
}

// collect_comptime_generic_forwarder adds the static declaration of a generic
// callee to the reflection summary worklist.
fn (tc &TypeChecker) collect_comptime_generic_forwarder(name string, mut pending []flat.NodeId) {
	module_name := tc.fn_type_modules[name] or { tc.cur_module }
	decl := tc.visible_mutation_fn_decl(name, module_name) or { return }
	params := tc.fn_generic_params[name] or {
		tc.infer_decl_generic_param_ids(*tc.a.node(flat.NodeId(decl.idx)))
	}
	if params.len > 0 { pending << flat.NodeId(decl.idx) }
}

// name_text resolves the integer source type spelling for a diagnostic.
@[inline]
fn (range &IntegerTypeRange) name_text() string {
	return flat.source_type_name(range.name)
}
