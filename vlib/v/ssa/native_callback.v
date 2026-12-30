module ssa

import v.flat

// A result callback receives a hidden return pointer. Forward the arguments
// through a function with that ABI and return success after the void call.
fn (mut b Builder) void_result_callback(value ValueID, target TypeID, id flat.NodeId) ?ValueID {
	callback := b.m.values[value]
	expected := b.m.type_store.types[target]
	if !b.is_result_type_id(expected.ret_type) || b.option_value_type(expected.ret_type) != b.void_type
		|| b.m.funcs[callback.index].typ != b.void_type {
		return none
	}
	name := '__v_result_callback_${b.cur_func}_${id}'
	adapter := b.m.new_function(name, expected.ret_type)
	entry := b.m.add_block(adapter, 'entry')
	mut args := [value]
	for i, typ in expected.params {
		args << b.func_add_argument(adapter, typ, 'arg${i}')
	}
	b.m.add_instr(.call, entry, b.void_type, args)
	success := b.block_option_value(entry, expected.ret_type, true, ValueID(0))
	b.block_instr1(.ret, entry, b.void_type, success)
	return b.m.add_value(.func_ref, target, name, adapter)
}
