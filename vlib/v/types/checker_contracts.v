module types

import v.flat

// Contract evaluation may allocate or panic (for example, a string slice or an
// out-of-bounds index), but must not call user code or mutate program state.
// The parser checks syntax and scope. This pass checks the resolved types so
// a custom comparison or index operator cannot hide behind a builtin-looking
// expression. It deliberately does not infer purity from an immutable receiver.
fn (mut tc TypeChecker) check_fn_contract(condition_id flat.NodeId) {
	fn_id := flat.NodeId(tc.fn_context.node_id)
	if tc.valid_node_id(fn_id) {
		function := tc.a.node(fn_id)
		for child_id in tc.a.children_of(function) {
			parameter := tc.a.node(child_id)
			if parameter.kind != .param {
				break
			}
			typ := tc.parse_type(parameter.typ)
			// A mutable record parameter has an implicit pointer in its signature.
			if parameter.is_mut && typ is Pointer
				&& typ.base_type is Struct && fn_contract_value_type_supported(typ.base_type) {
				continue
			}
			if !fn_contract_value_type_supported(typ) {
				tc.record_error_at(.condition_mismatch,
					'unsupported function contract parameter type `${typ.name()}`; use immutable ordinary values',
					child_id, parameter.pos)
				return
			}
		}
	}
	if tc.fn_context.return_type !is Void
		&& !fn_contract_return_type_supported(tc.fn_context.return_type) {
		tc.record_error_at(.condition_mismatch,
			'unsupported function contract return type `${tc.fn_context.return_type.name()}`; options, results, pointers, and unsupported return components need separate contract semantics',
			condition_id, tc.a.node(condition_id).pos)
		return
	}
	if unsupported_id, reason := tc.fn_contract_unsupported_expr(condition_id) {
		tc.record_error_at(.condition_mismatch, reason, unsupported_id,
			tc.a.node(unsupported_id).pos)
	}
}

// The parser only permits contracted multi-returns with named scalar slots.
fn fn_contract_return_type_supported(typ &Type) bool {
	if typ is MultiReturn {
		for part in typ.types {
			if !fn_contract_value_type_supported(&part) {
				return false
			}
		}
		return true
	}
	return fn_contract_value_type_supported(typ)
}

fn fn_contract_value_type_supported(typ &Type) bool {
	clean := unalias_type(typ)
	return match clean {
		Primitive, String, Char, Rune, ISize, USize, Enum { true }
		Array { fn_contract_value_type_supported(clean.elem_type) }
		ArrayFixed { fn_contract_value_type_supported(clean.elem_type) }
		Map {
			fn_contract_value_type_supported(clean.key_type)
				&& fn_contract_value_type_supported(clean.value_type)
		}
		Struct { !flat.source_type_query(clean.source_type_id()).has(.c_prefix) }
		// An unresolved type already has a normal type diagnostic.
		Unknown { true }
		else { false }
	}
}

fn (tc &TypeChecker) fn_contract_unsupported_expr(id flat.NodeId) ?(flat.NodeId, string) {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind == .empty {
		// An omitted lower or upper slice bound has no runtime evaluation.
		return none
	}
	if !fn_contract_value_type_supported(tc.resolve_type(id)) {
		return id, 'unsupported value in function contract; use builtin value expressions'
	}
	match node.kind {
		.infix {
			for child_id in tc.a.children_of(node) {
				if tc.comparison_calls_operator_method(tc.resolve_type(child_id), node.op) {
					return id, 'user-defined operators are unsupported in function contracts until their purity is established'
				}
			}
		}
		.index {
			base_id := tc.a.child(node, 0)
			base_type := tc.resolve_type(base_id)
			if _ := tc.index_overload_call_info(base_type, false) {
				return id, 'user-defined index operators are unsupported in function contracts until their purity is established'
			}
			clean := unalias_type(base_type)
			if clean !is Array && clean !is ArrayFixed && clean !is String {
				return id, 'function contracts support builtin array and string indexing and slicing'
			}
		}
		.selector {
			base := unalias_type(tc.resolve_type(tc.a.child(node, 0)))
			if base is Pointer && base.base_type is Struct {
				// A mut parameter is implicitly dereferenced for a direct field read.
				root := tc.a.child_node(node, 0)
				fn_id := flat.NodeId(tc.fn_context.node_id)
				if root.kind == .ident && tc.valid_node_id(fn_id) {
					for param_id in tc.a.children_of(tc.a.node(fn_id)) {
						param := tc.a.node(param_id)
						if param.kind != .param { break }
						if param.is_mut && param.value == root.value { return none }
					}
				}
				return id, 'unsupported field access in function contract'
			} else if base is Struct {
				// Ordinary field reads do not dispatch a method. A selected method
				// value has FnType, rejected by the value-type check above.
			} else if base is Array || base is ArrayFixed {
				if node.value !in ['len', 'cap'] {
					return id, 'function contracts support array length, capacity, and ordinary struct fields'
				}
			} else if base is String || base is Map {
				if node.value != 'len' {
					return id, 'function contracts support string and map length and ordinary struct fields'
				}
			} else {
				return id, 'unsupported field access in function contract'
			}
		}
		.in_expr {
			container := unalias_type(tc.resolve_type(tc.a.child(node, 1)))
			if container !is Array && container !is ArrayFixed && container !is String {
				return id, 'function contracts support builtin array and string membership'
			}
			for child_id in tc.a.children_of(node) {
				if tc.comparison_calls_operator_method(tc.resolve_type(child_id), .eq) {
					return id, 'membership with user-defined equality is unsupported in function contracts until its purity is established'
				}
			}
		}
		.call, .string_interp, .struct_init, .array_init {
			return id, 'function contract expressions cannot invoke unverified functions, formatters, or initializers'
		}
		else {}
	}
	for child_id in tc.a.children_of(node) {
		if unsupported_id, reason := tc.fn_contract_unsupported_expr(child_id) {
			return unsupported_id, reason
		}
	}
	return none
}

// A contracted interface is nominal: only direct, explicitly declared
// implementing structs with installed inherited clauses are eligible.
fn (tc &TypeChecker) spec_interface_accepts(concrete_id u32, interface_id u32) bool {
	if tc.spec_interface_files.len == 0 {
		return true
	}
	iface := tc.interface_metadata_name(interface_id)
	file := tc.spec_interface_files[iface] or { return true }
	if !tc.spec_contract_structs[concrete_id] || tc.struct_files[concrete_id] != file {
		return false
	}
	for declared in tc.struct_implements.type_ids(concrete_id) or { []u32{} } {
		if declared == iface || flat.source_type_name(declared) == flat.source_type_name(iface).all_after_last('.') {
			return true
		}
	}
	return false
}
