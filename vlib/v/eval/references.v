module eval

import v.flat

// ReferenceValue identifies storage owned by the evaluator.
pub struct ReferenceValue {
	cell         &ReferenceCell    = unsafe { nil }
	allocation   &MemoryAllocation = unsafe { nil }
	offset       i64
	root_type    u32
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

fn is_reference_type(typ u32) bool {
	return flat.source_type_shape(typ).has(.pointer)
		|| typ in [flat.source_type_voidptr, flat.source_type_charptr, flat.source_type_byteptr]
}

fn (e &Eval) reference_read(reference ReferenceValue) !Value {
	if !isnil(reference.allocation) { return e.memory_read(reference) }
	if e.is_managed_memory_view(reference) {
		typ := e.reference_pointee_type(reference)
		buffer := e.memory_export(reference, e.sizeof_type_name(typ))!
		return e.memory_read_value(buffer.allocation, buffer.offset, typ)
	}
	if isnil(reference.cell) {
		return reference_error('v.eval: cannot dereference a nil pointer')
	}
	mut value := reference.cell.value
	for step in reference.steps {
		value = e.reference_step_value(value, step)!
	}
	pointee_type := e.reference_pointee_type(reference)
	if value is StructValue && value.type_name == eval_type_array
		&& flat.source_type_shape(pointee_type).has(.array_type) {
		return e.array_from_header(value, pointee_type)!
	}
	return value
}

fn (e &Eval) reference_step_value(value Value, step LvalueStep) !Value {
	if step.kind == .index {
		if value is ArrayValue {
			if !value.is_fixed {
				index := e.reference_array_storage_index(value, step.index)!
				return e.array_storage_element_value(value, index)
			}
		}
		return e.index_value(value, step.index)
	}
	if step.kind == .selector {
		if value is ArrayValue { return e.array_header_field(value, step.field_name) }
		if value is StructValue {
			return value.fields[step.field_name] or {
				return reference_error('v.eval: unknown referenced field `${step.field_name}`')
			}
		}
		if value is SumValue {
			return e.reference_step_value(value.payload, step)
		}
		if value is InterfaceValue {
			return e.reference_step_value(value.payload, step)
		}
	}
	return reference_error('v.eval: invalid reference path')
}

fn (e &Eval) reference_array_storage_index(container ArrayValue, index Value) !int {
	position := e.value_as_int(index)!
	if position < 0 || position >= container.array_storage_capacity() {
		return reference_error('v.eval: pointer access out of bounds')
	}
	return int(position)
}

fn (mut e Eval) reference_set_index_value(container Value, index Value, value Value) !Value {
	if container is ArrayValue {
		if !container.is_fixed {
			position := e.reference_array_storage_index(container, index)!
			return Value(e.set_array_storage_element_value(container, position, value)!)
		}
	}
	return e.set_index_value(container, index, value)
}

fn (mut e Eval) reference_write(reference ReferenceValue, value Value) ! {
	if !isnil(reference.allocation) { return e.memory_write(reference, value) }
	if e.is_managed_memory_view(reference) {
		typ := e.reference_pointee_type(reference)
		size := e.sizeof_type_name(typ)
		buffer := e.memory_export(reference, size)!
		e.memory_write_value(buffer.allocation, buffer.offset, typ, value)!
		e.memory_import(reference, buffer, size)!
		return
	}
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
	target_type := e.reference_pointee_type(reference)
	mut updated := if is_reference_type(target_type) && value is i64 {
		e.cast_reference(value, target_type)!
	} else {
		e.adapt_value_to_type_name(value, target_type)
	}
	if current is StructValue && current.type_name == eval_type_array && updated is ArrayValue {
		updated = e.array_to_header(updated, current)!
	}
	for i := reference.steps.len - 1; i >= 0; i-- {
		step := reference.steps[i]
		updated = if step.kind == .index {
			e.reference_set_index_value(containers[i], step.index, updated)!
		} else {
			e.set_selector_value(containers[i], step.field_name, updated)!
		}
	}
	mut cell := reference.cell
	cell.value = updated
	e.refresh_managed_memory_strings(cell)!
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

fn (e &Eval) allocated_variable_reference(name string) ?ReferenceValue {
	if e.comptime_mode { return none }
	for i := e.scopes.len - 1; i >= e.comptime_scope_start(); i-- {
		if name !in e.scopes[i].vars { continue }
		if reference := e.scopes[i].references[name] {
			if !isnil(reference.allocation) { return reference }
		}
		// A local without native storage still shadows an outer reference binding.
		return none
	}
	if reference := e.global_references['${e.current_module_name()}.${name}'] {
		if !isnil(reference.allocation) { return reference }
	}
	return none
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
	if resolved.indirect && resolved.steps.len == 0 { return reference }
	mut steps := reference.steps.clone()
	mut final_container_element := false
	for step in resolved.steps[start..] {
		if step.kind == .index && ((step.container is ArrayValue && !step.container.is_fixed) || step.container is MapValue) {
			reference = e.container_element_reference(step.container, step.index)!
			steps = reference.steps.clone()
			final_container_element = true
		} else {
			steps << step
			final_container_element = false
		}
	}
	// The allocation carries the declared element width, which a scalar Value alone
	// cannot distinguish (for example, u8 and u64 both use the i64 variant).
	if final_container_element { return reference }
	return ReferenceValue{
		type_name:  flat.source_type_composition_one(.pointer, typ)
		cell:       reference.cell
		allocation: reference.allocation
		offset:     reference.offset
		root_type:  if reference.root_type != 0 {
			reference.root_type
		} else {
			e.reference_pointee_type(reference)
		}
		steps:      steps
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
	typ := e.infer_expr_type_name(operand_id)
	reference := e.reference_from_resolved(resolved, if typ != 0 {
		typ
	} else {
		e.runtime_type_id(resolved.value)
	})!
	return value_flow(reference)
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
	if !isnil(left.allocation) || !isnil(right.allocation) {
		if left.allocation != right.allocation { return false }
		return (e.reference_address(left) or { -1 }) == (e.reference_address(right) or { -2 })
	}
	if left.cell != right.cell || left.steps.len != right.steps.len || left.offset != right.offset {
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
		if !isnil(value.allocation) {
			// Resolve the storage path before changing its exposed element type.
			// Subsequent reads and offsets must retain the explicit cast type.
			flat_reference := e.memory_flat_reference(value)!
			return ReferenceValue{
				...flat_reference
				type_name:    type_name
				storage_type: if flat_reference.storage_type != 0 {
					flat_reference.storage_type
				} else {
					flat_reference.type_name
				}
			}
		}
		storage_type := if value.storage_type != 0 { value.storage_type } else { value.type_name }
		if !isnil(value.cell) && type_name != flat.source_type_voidptr && type_name != storage_type {
			array_header := type_name == flat.source_type_composition_one(.pointer, eval_type_array)
			storage := ReferenceValue{ ...value, type_name: storage_type, storage_type: 0, offset: 0 }
			actual := e.memory_type(e.reference_pointee_type(storage))
			target := e.memory_type(e.reference_pointee_type(ReferenceValue{ type_name: type_name }))
			indexed := value.steps.len > 0 && value.steps.last().kind == .index
			mut byte_view := target == flat.source_type_u8 && indexed
			if target == flat.source_type_u8 && !indexed {
				stored := e.reference_read(storage)!
				byte_view = stored is StructValue || (stored is ArrayValue && stored.is_fixed)
			}
			if actual != target && !byte_view && (!array_header || e.reference_read(storage)! !is ArrayValue) {
				return reference_error('v.eval: native pointer reinterpretation is not supported from `${flat.source_type_name(value.type_name)}` (storage `${flat.source_type_name(storage_type)}`) to `${flat.source_type_name(type_name)}` in `${e.current_function_label()}`')
			}
		}
		return ReferenceValue{
			...value
			type_name:    type_name
			storage_type: storage_type
		}
	}
	if value is i64 {
		return e.reference_from_address(value, type_name)!
	}
	return reference_error('v.eval: native pointer casts are not supported')
}
