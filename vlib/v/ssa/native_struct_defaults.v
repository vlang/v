module ssa

import v.flat

struct NativeFieldDefault {
	module_name string
	expr        flat.NodeId
}

fn (mut b Builder) register_struct_field_defaults() {
	mut module_name := 'main'
	for node in b.a.nodes {
		if node.kind == .module_decl {
			module_name = node.value
			continue
		}
		if node.kind != .struct_decl {
			continue
		}
		typ := b.struct_type_id_for_decl(node.source_value_id(), module_name)
		b.default_struct_types[typ] = true
		for index in 0 .. node.children_count {
			field := b.a.child_node(&node, index)
			if field.kind == .field_decl && field.children_count > 0 {
				b.struct_field_defaults['${typ}.${field.value}'] = NativeFieldDefault{
					module_name: module_name
					expr:        b.a.child(field, 0)
				}
			}
		}
	}
}

fn (mut b Builder) declared_field_default_value(struct_name_id u32, field_name string) ?ValueID {
	typ, _ := b.struct_literal_type(struct_name_id)
	initializer := b.struct_field_defaults['${typ}.${field_name}'] or { return none }
	old_module := b.cur_module
	old_vars := b.vars
	old_types := b.var_type_names
	b.cur_module = initializer.module_name
	// Defaults belong to the declaration's scope, regardless of the caller's locals.
	b.vars = VarTable{
		locals: b.global_vars.clone()
	}
	b.var_type_names = b.global_type_names.clone()
	prefix := b.cur_module + '.'
	for name, address in b.global_vars {
		if name.starts_with(prefix) {
			short := name[prefix.len..]
			if !short.contains('.') {
				b.vars.set(short, address)
				b.var_type_names.set_id(short, b.global_type_names.type_id(name) or { 0 })
			}
		}
	}
	defer {
		b.cur_module = old_module
		b.vars = old_vars
		b.var_type_names = old_types
	}
	field_type_name_source_id := b.field_type_name(struct_name_id, field_name)

	field_type := b.resolve_type(field_type_name_source_id)
	mut value := b.build_field_value(initializer.expr, field_type_name_source_id)
	if b.is_option_type(field_type) && b.value_type(value) != field_type {
		is_some := b.a.nodes[int(initializer.expr)].kind != .none_expr
		if is_some {
			value = b.coerce_store_value(value, b.option_value_type(field_type))
		}
		return b.build_option_value(field_type, is_some, value)
	}
	if b.is_int_type(field_type) && b.is_int_type(b.value_type(value)) {
		value = b.coerce_int_value(value, field_type)
	}
	return b.coerce_store_value(value, field_type)
}

fn (b &Builder) struct_field_storage_type(struct_name_id u32, field_name string) ?TypeID {
	typ, _ := b.struct_literal_type(struct_name_id)
	if typ <= 0 || typ >= b.m.type_store.types.len {
		return none
	}
	structure := b.m.type_store.types[typ]
	index := structure.field_names.index(field_name)
	if index < 0 || index >= structure.fields.len {
		return none
	}
	return structure.fields[index]
}

fn (mut b Builder) nested_struct_default_value(type_name_id u32, storage_type TypeID) ?ValueID {
	if storage_type > 0 && storage_type < b.m.type_store.types.len
		&& b.m.type_store.types[storage_type].kind == .array_t
		&& b.is_fixed_array_type_name(type_name_id) {
		return b.fixed_array_struct_default_value(type_name_id, storage_type)
	}
	shape := flat.source_type_shape(type_name_id)
	if type_name_id == flat.source_type_string || type_name_id == ssa_array_source_type
		|| type_name_id == ssa_map_source_type || shape.has(.wrapped)
		|| shape.has(.leading_bracket) || shape.has(.map_type) {
		return none
	}
	if storage_type > 0 && storage_type < b.m.type_store.types.len
		&& b.m.type_store.types[storage_type].kind == .struct_t
		&& b.default_struct_types[storage_type]
		&& b.resolve_type(type_name_id) == storage_type {
		return b.build_struct_init(flat.NodeId(-1), flat.Node{
			kind:         .struct_init
			source_value: type_name_id
			typ:          type_name_id
		})
	}
	return none
}

// Build each element separately: a field default can call a function or allocate
// storage, so copying one initialized element would change its semantics.
fn (mut b Builder) fixed_array_struct_default_value(type_name_id u32, storage_type TypeID) ?ValueID {
	array_type := b.m.type_store.types[storage_type]
	elem_type := array_type.elem_type
	elem_name := b.fixed_array_elem_type_name(type_name_id)
	if !b.default_struct_types[elem_type] || array_type.len <= 0
		|| b.resolve_type(elem_name) != elem_type {
		return none
	}
	array_ptr := b.emit0(.alloca, b.m.type_store.get_ptr(storage_type))
	index_ptr := b.emit0(.alloca, b.m.type_store.get_ptr(b.i64_type))
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	count := b.m.get_or_add_const(b.i64_type, '${array_type.len}')
	stride := b.m.get_or_add_const(b.i64_type, '${b.m.type_size(elem_type)}')
	b.emit2(.store, b.void_type, zero, index_ptr)
	cond := b.m.add_block(b.cur_func, 'array_default_cond')
	body := b.m.add_block(b.cur_func, 'array_default_body')
	done := b.m.add_block(b.cur_func, 'array_default_done')
	b.emit1(.jmp, b.void_type, ValueID(cond))
	b.cur_block = cond
	index := b.emit1(.load, b.i64_type, index_ptr)
	more := b.emit2(.lt, b.i1_type, index, count)
	b.emit3(.br, b.void_type, more, ValueID(body), ValueID(done))
	b.cur_block = body
	value := b.nested_struct_default_value(elem_name, elem_type) or {
		b.default_value_for_type(elem_type)
	}
	offset := b.emit2(.mul, b.i64_type, index, stride)
	slot := b.emit2(.get_element_ptr, b.m.type_store.get_ptr(elem_type), array_ptr, offset)
	b.emit2(.store, b.void_type, value, slot)
	next := b.emit2(.add, b.i64_type, index, one)
	b.emit2(.store, b.void_type, next, index_ptr)
	b.emit1(.jmp, b.void_type, ValueID(cond))
	b.cur_block = done
	return b.emit1(.load, storage_type, array_ptr)
}
