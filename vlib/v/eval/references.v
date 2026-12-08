module eval

import v.flat

// ReferenceValue identifies storage owned by the evaluator.
pub struct ReferenceValue {
	cell         &ReferenceCell = unsafe { nil }
	steps        []LvalueStep
	storage_type u32
pub:
	type_name u32
}

struct ReferenceCell {
mut:
	value Value
}

struct ReferenceError {
	Error
	detail string
}

fn (err ReferenceError) msg() string {
	return err.detail
}

fn reference_error(detail string) IError {
	return IError(ReferenceError{ detail: detail })
}

fn (e &Eval) validate_reference_storage(value Value) ! {
	if !e.borrowed_references { return }
	mut visited := map[voidptr]bool{}
	e.validate_reference_storage_seen(value, mut visited)!
}

fn (e &Eval) validate_reference_storage_seen(value Value, mut visited map[voidptr]bool) ! {
	match value {
		ReferenceValue {
			if has_container_element_step(value.steps) {
				return reference_error('v.eval: references to array or map elements are not supported outside a borrowed argument')
			}
			if isnil(value.cell) || voidptr(value.cell) in visited { return }
			visited[voidptr(value.cell)] = true
			// Borrowed elements can also escape through another pointer. Visit each cell once
			// so recursive structs and other reference cycles remain valid.
			e.validate_reference_storage_seen(value.cell.value, mut visited)!
		}
		ArrayValue {
			for item in value.values { e.validate_reference_storage_seen(item, mut visited)! }
		}
		MapValue {
			for entry in value.entries {
				e.validate_reference_storage_seen(entry.key, mut visited)!
				e.validate_reference_storage_seen(entry.value, mut visited)!
			}
		}
		StructValue {
			for _, field in value.fields { e.validate_reference_storage_seen(field, mut visited)! }
		}
		SumValue { e.validate_reference_storage_seen(value.payload, mut visited)! }
		TupleValue {
			for item in value.values { e.validate_reference_storage_seen(item, mut visited)! }
		}
		FnValue {
			for _, capture in value.captures {
				e.validate_reference_storage_seen(capture, mut visited)!
			}
		}
		else {}
	}
}

fn is_reference_type(typ u32) bool {
	return flat.source_type_shape(typ).has(.pointer)
		|| typ in [flat.source_type_voidptr, flat.source_type_charptr, flat.source_type_byteptr]
}

fn (e &Eval) reference_read(reference ReferenceValue) !Value {
	if isnil(reference.cell) {
		return reference_error('v.eval: cannot dereference a nil pointer')
	}
	mut value := reference.cell.value
	for step in reference.steps {
		value = e.reference_step_value(value, step)!
	}
	return value
}

fn (e &Eval) reference_step_value(value Value, step LvalueStep) !Value {
	if step.kind == .index {
		return e.index_value(value, step.index)
	}
	if step.kind == .selector {
		if value is StructValue {
			return value.fields[step.field_name] or {
				return reference_error('v.eval: unknown referenced field `${step.field_name}`')
			}
		}
		if value is SumValue {
			return e.reference_step_value(value.payload, step)
		}
	}
	return reference_error('v.eval: invalid reference path')
}

fn (mut e Eval) reference_write(reference ReferenceValue, value Value) ! {
	e.validate_reference_storage(value)!
	if isnil(reference.cell) {
		return reference_error('v.eval: cannot dereference a nil pointer')
	}
	// Read the current containers, not snapshots from before evaluation of the right side.
	mut containers := []Value{cap: reference.steps.len}
	mut current := reference.cell.value
	for step in reference.steps {
		containers << current
		current = e.reference_step_value(current, step)!
	}
	mut updated := e.adapt_value_to_type_name(value, e.dereferenced_type_name(reference.type_name))
	for i := reference.steps.len - 1; i >= 0; i-- {
		step := reference.steps[i]
		updated = if step.kind == .index {
			e.set_index_value(containers[i], step.index, updated)!
		} else {
			e.set_selector_value(containers[i], step.field_name, updated)!
		}
	}
	mut cell := reference.cell
	cell.value = updated
}

fn (mut e Eval) reference_to_variable(name string, typ u32) !ReferenceValue {
	for i := e.scopes.len - 1; i >= e.comptime_scope_start(); i-- {
		if name !in e.scopes[i].vars {
			continue
		}
		if reference := e.scopes[i].references[name] {
			return reference
		}
		reference := ReferenceValue{
			type_name: flat.source_type_composition_one(.pointer, typ)
			cell:      &ReferenceCell{ value: e.scopes[i].vars[name] or { void_value() } }
		}
		e.scopes[i].references[name] = reference
		return reference
	}
	return e.reference_to_global(e.current_module_name(), name, typ)
}

fn (mut e Eval) reference_to_global(module_name string, name string, typ u32) !ReferenceValue {
	if module_name !in e.globals || name !in e.globals[module_name] {
		return e.unknown_variable_error(name)
	}
	key := '${module_name}.${name}'
	if reference := e.global_references[key] {
		return reference
	}
	reference := ReferenceValue{
		type_name: flat.source_type_composition_one(.pointer, typ)
		cell:      &ReferenceCell{ value: e.globals[module_name][name] or { void_value() } }
	}
	e.global_references[key] = reference
	return reference
}

fn (mut e Eval) reference_from_resolved(resolved ResolvedLvalue, typ u32) !ReferenceValue {
	mut reference := ReferenceValue{}
	mut start := 0
	if resolved.indirect {
		reference = resolved.reference
	} else if resolved.steps.len > 0 && resolved.steps[0].container is ModuleValue {
		module_value := resolved.steps[0].container as ModuleValue
		global_name := resolved.steps[0].field_name
		global_type := e.global_types[module_value.name][global_name] or {
			e.runtime_type_id(e.globals[module_value.name][global_name] or { void_value() })
		}
		reference = e.reference_to_global(module_value.name, global_name, global_type)!
		start = 1
	} else {
		root := e.node(resolved.root_id)
		if root.kind != .ident {
			return reference_error('v.eval: cannot take the address of `${root.kind}`')
		}
		root_type := e.infer_expr_type_name(resolved.root_id)
		reference = e.reference_to_variable(root.value, if root_type != 0 {
			root_type
		} else {
			e.runtime_type_id(e.lookup_var(root.value).value)
		})!
	}
	mut steps := reference.steps.clone()
	steps << resolved.steps[start..]
	if has_container_element_step(steps) { e.borrowed_references = true }
	return ReferenceValue{
		type_name: flat.source_type_composition_one(.pointer, typ)
		cell:      reference.cell
		steps:     steps
	}
}

fn (mut e Eval) eval_reference_prefix_flow(node &flat.Node) !FlowSignal {
	if e.comptime_mode {
		return error('vmeta: pointer operations are not available at compile time')
	}
	operand_id := e.child(node, 0)
	if node.op == .mul {
		signal := e.eval_expr_flow(operand_id)!
		if signal.kind != .normal {
			return signal
		}
		value := flow_value(signal)
		if value !is ReferenceValue {
			return reference_error('v.eval: dereference expects a pointer')
		}
		return value_flow(e.reference_read(value)!)
	}
	if !e.is_assignable_target(operand_id) {
		signal := e.eval_expr_flow(operand_id)!
		if signal.kind != .normal {
			return signal
		}
		value := flow_value(signal)
		typ := e.infer_expr_type_name(operand_id)
		return value_flow(ReferenceValue{
			type_name: flat.source_type_composition_one(.pointer, if typ != 0 {
				typ
			} else {
				e.runtime_type_id(value)
			})
			cell:      &ReferenceCell{ value: value }
		})
	}
	resolved := e.resolve_lvalue_flow(operand_id)!
	if resolved.signal.kind != .normal {
		return resolved.signal
	}
	// Dynamic containers have allocation identity independent of their variable. Until their
	// storage is modeled, reject escaping element addresses instead of retargeting them on rebind.
	typ := e.infer_expr_type_name(operand_id)
	reference := e.reference_from_resolved(resolved, if typ != 0 {
		typ
	} else {
		e.runtime_type_id(resolved.value)
	})!
	if has_container_element_step(reference.steps) {
		return reference_error('v.eval: references to array or map elements are not supported')
	}
	return value_flow(reference)
}

fn has_container_element_step(steps []LvalueStep) bool {
	for step in steps {
		if step.kind == .index && (step.container is ArrayValue || step.container is MapValue) {
			return true
		}
	}
	return false
}

fn (mut e Eval) reference_method_receiver(resolved ResolvedLvalue, receiver_id flat.NodeId, typ u32, method_name string) !Value {
	if e.comptime_mode || resolved.value is ReferenceValue {
		return resolved.value
	}
	receiver_type := if typ != 0 { typ } else { e.runtime_type_id(resolved.value) }
	target := e.resolve_method_target(e.normalize_type_name(receiver_type), method_name) or {
		return resolved.value
	}
	decl := e.node(target.node)
	if decl.children_count == 0 || !is_reference_type(e.child_node(decl, 0).typ) {
		return resolved.value
	}
	if e.is_assignable_target(receiver_id) {
		return e.reference_from_resolved(resolved, receiver_type)!
	}
	return ReferenceValue{
		type_name: flat.source_type_composition_one(.pointer, receiver_type)
		cell:      &ReferenceCell{ value: resolved.value }
	}
}

fn (mut e Eval) dereference_lvalue(mut resolved ResolvedLvalue) ! {
	if resolved.value is ReferenceValue {
		reference := resolved.value as ReferenceValue
		resolved.indirect = true
		resolved.reference = reference
		resolved.steps.clear()
		resolved.value = e.reference_read(reference)!
	}
}

fn (e &Eval) references_equal(left ReferenceValue, right ReferenceValue) bool {
	if left.cell != right.cell || left.steps.len != right.steps.len {
		return false
	}
	for i, step in left.steps {
		other := right.steps[i]
		if step.kind != other.kind || step.field_name != other.field_name {
			return false
		}
		if step.kind == .index && !e.value_eq(step.index, other.index) {
			return false
		}
	}
	return true
}

fn (e &Eval) cast_reference(value Value, type_name u32) !Value {
	if e.comptime_mode {
		return error('vmeta: pointer operations are not available at compile time')
	}
	if value is ReferenceValue {
		storage_type := if value.storage_type != 0 { value.storage_type } else { value.type_name }
		if !isnil(value.cell) && type_name != flat.source_type_voidptr && type_name != storage_type {
			return reference_error('v.eval: native pointer reinterpretation is not supported')
		}
		return ReferenceValue{
			...value
			type_name:    type_name
			storage_type: storage_type
		}
	}
	if value is i64 && value == 0 {
		return ReferenceValue{ type_name: type_name }
	}
	return reference_error('v.eval: native pointer casts are not supported')
}
