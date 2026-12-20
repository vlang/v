module ssa

import v.flat

// Method values
//
// `f := obj.method` is not a field load: it must become a callable value that
// remembers the receiver. The C backend wraps the method in a generated
// function and stores the receiver in a closure context. SSA does the same: a
// wrapper with the method's explicit parameters reads the receiver from the
// closure context, the context is a heap copy of the receiver, and
// closure_create_with_data turns both into the executable thunk that the
// indirect call reaches.

// build_method_value lowers a bound method value to a closure. It returns none
// when the selector is not a method value or the pieces it needs are missing.
fn (mut b Builder) build_method_value(id flat.NodeId, node flat.Node) ?ValueID {
	// A specialized method value has a resolved call on the selector.
	// Its original generic declaration may already have been removed.
	if b.tc == unsafe { nil }
		|| (!b.tc.expr_is_method_value(id) && !(b.is_function_type_name(node.typ)
			&& b.resolved_call_name(id) != none)) {
		return none
	}
	method_key := b.method_value_key(id, node) or { return none }
	fn_idx := b.fn_ids[method_key] or { return none }
	signature_id := b.fn_types[method_key] or { return none }
	signature := b.m.type_store.types[signature_id]
	if signature.kind != .func_t || signature.params.len == 0 {
		return none
	}
	create_idx := b.method_value_create_fn_index() or { return none }
	recv_typ := signature.params[0]
	ret_typ := signature.ret_type
	mut wrapper_params := []TypeID{}
	for i in 1 .. signature.params.len {
		wrapper_params << signature.params[i]
	}

	// The receiver is captured by value: a copy for value receivers, the
	// address for pointer receivers (so mut methods see the caller's storage).
	base_id := b.a.child(&node, 0)
	base_typ := b.resolve_type(b.checked_expr_type_name(base_id))
	mut receiver := ValueID(0)
	if b.is_pointer_type(recv_typ) && !b.is_pointer_type(base_typ) {
		receiver = b.build_lvalue_addr(base_id)
	} else if !b.is_pointer_type(recv_typ) && b.is_pointer_type(base_typ) {
		addr := b.build_expr(base_id)
		receiver = b.emit1(.load, recv_typ, addr)
	} else {
		receiver = b.build_expr(base_id)
	}

	// Heap context, so the method value outlives the frame that made it.
	ptr_recv := b.m.type_store.get_ptr(recv_typ)
	recv_slot := b.emit0(.alloca, ptr_recv)
	b.emit2(.store, b.void_type, receiver, recv_slot)
	context := b.method_value_context(recv_slot, recv_typ)

	wrapper_name := '__ssa_mvwrap_${b.cur_func}_${b.method_value_counter}'
	b.method_value_counter++
	wrapper_id := b.register_synthetic_function(wrapper_name, ret_typ, wrapper_params)
	b.generate_method_value_wrapper(wrapper_id, fn_idx, method_key, recv_typ, wrapper_params)

	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	wrapper_ref := b.m.add_value(.func_ref, ptr_i8, wrapper_name, wrapper_id)
	create_name := b.m.funcs[create_idx].name
	create_ref := b.m.add_value(.func_ref, b.void_type, create_name, create_idx)
	mut owns_type := b.i8_type
	if create_ft_id := b.fn_types[b.m.funcs[create_idx].name] {
		ft := b.m.type_store.types[create_ft_id]
		if ft.params.len == 3 {
			owns_type = ft.params[2]
		}
	}
	owns := b.m.get_or_add_const(owns_type, '1')
	mut call_args := []ValueID{}
	call_args << create_ref
	call_args << wrapper_ref
	call_args << context
	call_args << owns
	thunk := b.m.add_instr(.call, b.cur_block, b.m.funcs[create_idx].typ, call_args)
	value_typ := b.resolve_type(node.typ)
	if b.value_type(thunk) == value_typ {
		return thunk
	}
	return b.emit1(.bitcast, value_typ, thunk)
}

// method_value_key names the method a selector refers to. The checker records
// the resolved call for most selectors; when it does not, the receiver's type
// name plus the method is tried with and without the module qualifier.
fn (b &Builder) method_value_key(id flat.NodeId, node flat.Node) ?string {
	if name := b.resolved_call_name(id) {
		return name
	}
	if node.children_count == 0 {
		return none
	}
	base_id := b.a.child(&node, 0)
	type_name_id := b.checked_expr_type_name(base_id)
	if type_name_id == 0 {
		return none
	}
	type_name := flat.source_type_name(type_name_id).trim_left('&')
	method := node.value_text()
	mut candidates := ['${type_name}.${method}']
	if type_name.contains('.') {
		candidates << '${type_name.all_after_last('.')}.${method}'
	}
	if b.cur_module.len > 0 && b.cur_module !in ['main', 'builtin'] {
		candidates << '${b.cur_module}.${type_name}.${method}'
	}
	for candidate in candidates {
		if candidate in b.fn_ids {
			return candidate
		}
	}
	return none
}

// method_value_create_fn_index finds the closure constructor in the SSA
// function table under whichever spelling this tree uses. The smallest name
// wins so a user function with a matching suffix cannot shadow it and the
// choice does not depend on map iteration order.
fn (b &Builder) method_value_create_fn_index() ?int {
	mut best_name := ''
	mut best_idx := -1
	for name, idx in b.fn_ids {
		if !name.ends_with('closure_create_with_data') {
			continue
		}
		if best_idx < 0 || name < best_name {
			best_name = name
			best_idx = idx
		}
	}
	if best_idx < 0 {
		return none
	}
	return best_idx
}

// method_value_context copies the receiver slot to the heap and returns the
// context pointer the closure stores.
fn (mut b Builder) method_value_context(slot ValueID, typ TypeID) ValueID {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	data := b.emit1(.bitcast, ptr_i8, slot)
	size := b.m.get_or_add_const(b.i64_type, '${b.m.type_size(typ)}')
	if memdup_id := b.fn_ids['__ssa_memdup'] {
		memdup_ref := b.m.add_value(.func_ref, ptr_i8, '__ssa_memdup', memdup_id)
		return b.emit3(.call, ptr_i8, memdup_ref, data, size)
	}
	malloc_ref := b.allocation_ref(b.void_type, 'malloc')
	bytes := b.emit2(.call, ptr_i8, malloc_ref, size)
	memcpy_id := b.runtime_fn_id('memcpy')
	if memcpy_id != 0 {
		memcpy_ref := b.m.add_value(.func_ref, b.void_type, 'memcpy', memcpy_id)
		b.emit4(.call, b.void_type, memcpy_ref, bytes, data, size)
	}
	return bytes
}

// generate_method_value_wrapper builds the wrapper that the closure thunk
// runs: it reads the receiver back from the context and forwards the explicit
// parameters to the method.
fn (mut b Builder) generate_method_value_wrapper(wrapper_id int, fn_idx int, method_key string, recv_typ TypeID, wrapper_params []TypeID) {
	saved_func := b.cur_func
	saved_block := b.cur_block
	entry := b.m.add_block(wrapper_id, 'entry')
	b.cur_func = wrapper_id
	b.cur_block = entry

	mut params := []ValueID{}
	for i, ptyp in wrapper_params {
		params << b.func_add_argument(wrapper_id, ptyp, 'arg${i}')
	}

	// The thunk passes the context in a scratch register, so read it before
	// anything else in the wrapper can call a function and clobber it.
	ptr_recv := b.m.type_store.get_ptr(recv_typ)
	context := b.closure_context_value()
	typed := b.emit1(.bitcast, ptr_recv, context)
	receiver := b.emit1(.load, recv_typ, typed)

	mut args := []ValueID{}
	args << b.m.add_value(.func_ref, b.void_type, method_key, fn_idx)
	args << receiver
	args << params
	ret_typ := b.m.funcs[fn_idx].typ
	result := b.m.add_instr(.call, b.cur_block, ret_typ, args)
	if ret_typ == b.void_type {
		b.emit0(.ret, b.void_type)
	} else {
		b.emit1(.ret, b.void_type, result)
	}

	b.cur_func = saved_func
	b.cur_block = saved_block
}

// closure_context_value reads the current closure context the way a lifted
// lambda does: through the closure runtime's data getter.
fn (mut b Builder) closure_context_value() ValueID {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	for global_name in ['closure.g_closure', 'g_closure'] {
		if closure_addr := b.global_vars[global_name] {
			getter_addr := b.get_field_ptr(closure_addr, 'closure_get_data')
			getter := b.emit1(.load, b.deref_type(getter_addr), getter_addr)
			return b.emit1(.call_indirect, ptr_i8, getter)
		}
	}
	panic('SSA: closure context getter requires closure.g_closure')
}
