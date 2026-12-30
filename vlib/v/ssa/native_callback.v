module ssa

fn (b &Builder) callback_without_casts(value ValueID) ValueID {
	mut current := value
	for b.m.values[current].kind == .instruction {
		ins := b.m.instrs[b.m.values[current].index]
		if ins.op != .bitcast {
			break
		}
		current = ins.operands[0]
	}
	return current
}

// A result callback receives a hidden return pointer. Forward the arguments
// through a function with that ABI and return success after the void call.
fn (mut b Builder) void_result_callback(value ValueID, target TypeID) ?ValueID {
	expected := b.m.type_store.types[target]
	if !b.is_result_type_id(expected.ret_type) || b.option_value_type(expected.ret_type) != b.void_type
	{
		return none
	}
	// For a capturing literal, adapt the entry point before the closure runtime
	// binds its context. Keep the original context and ownership arguments.
	outer := b.callback_without_casts(value)
	mut callback := outer
	mut create_args := []ValueID{}
	if b.m.values[outer].kind == .instruction {
		create := b.m.instrs[b.m.values[outer].index]
		if b.tc == unsafe { nil } || create.op != .call || create.operands.len != 4
			|| b.m.values[create.operands[0]].name != b.tc.closure_runtime_name('closure.closure_create_with_data') {
			return none
		}
		create_args = create.operands.clone()
		callback = b.callback_without_casts(create_args[1])
	}
	ref := b.m.values[callback]
	if ref.kind != .func_ref {
		return none
	}
	actual_id := b.fn_types[ref.name] or { return none }
	actual := b.m.type_store.types[actual_id]
	if actual.kind != .func_t || actual.ret_type != b.void_type || actual.params != expected.params {
		return none
	}
	name := '__ssa_result_callback_${b.m.funcs[b.cur_func].name}_${b.method_value_counter}'
	b.method_value_counter++
	adapter := b.register_synthetic_function(name, expected.ret_type, expected.params)
	entry := b.m.add_block(adapter, 'entry')
	mut args := [callback]
	for i, typ in expected.params {
		args << b.func_add_argument(adapter, typ, 'arg${i}')
	}
	b.m.add_instr(.call, entry, b.void_type, args)
	success := b.block_option_value(entry, expected.ret_type, true, ValueID(0))
	b.block_instr1(.ret, entry, b.void_type, success)
	if create_args.len > 0 {
		create_args[1] = b.m.add_value(.func_ref, b.value_type(create_args[1]), name, adapter)
		b.m.rewrite_instruction(outer, .call, create_args)
		return value
	}
	return b.m.add_value(.func_ref, target, name, adapter)
}
