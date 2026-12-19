module ssa

// Panic recovery for the native backends
//
// The C backend unwinds a panic through setjmp frames. A native binary has no
// such frames, so a panic records itself in two globals and the call sites
// check them: the panic stub stores the message and sets the flag, a check
// after a call branches to the function's cleanup, and the cleanup runs the
// pending deferred blocks and returns the zero value of the result type.
// recover() in a deferred block clears the flag and yields the message, so the
// caller that sees the flag cleared continues normally. An unrecovered panic
// keeps the flag set through every return; main prints the message and exits.

const panic_active_global = '__ssa_panic_active'
const panic_message_global = '__ssa_panic_message'
const no_panic_cleanup_block = -1

// panic_recovery_enabled reports whether a kept function uses recover(),
// directly or as a function value. Without it a panic keeps the fast path:
// print the message and exit.
fn (b &Builder) panic_recovery_enabled() bool {
	return b.used_fns['recover'] || b.used_fns['builtin.recover']
}

// register_panic_globals declares the shared panic state, once per module.
fn (mut b Builder) register_panic_globals() {
	if !b.panic_recovery_enabled() {
		return
	}
	b.ensure_runtime_global(panic_active_global, b.i1_type)
	b.ensure_runtime_global(panic_message_global, b.str_type)
}

// panic_active_addr returns the address of the global panic flag.
fn (mut b Builder) panic_active_addr() ValueID {
	return b.vars.value(panic_active_global)
}

// panic_message_addr returns the address of the global panic message.
fn (mut b Builder) panic_message_addr() ValueID {
	return b.vars.value(panic_message_global)
}

// build_recover_value lowers recover() for native: it stops the panic in
// flight and yields its message, or none when there is no panic.
fn (mut b Builder) build_recover_value(opt_typ TypeID) ValueID {
	active_addr := b.panic_active_addr()
	active := b.emit1(.load, b.i1_type, active_addr)
	some_block := b.m.add_block(b.cur_func, 'recover_some')
	none_block := b.m.add_block(b.cur_func, 'recover_none')
	merge_block := b.m.add_block(b.cur_func, 'recover_merge')
	b.emit3(.br, b.void_type, active, ValueID(some_block), ValueID(none_block))

	mut incoming_values := []ValueID{}
	mut incoming_blocks := []BlockID{}

	b.cur_block = some_block
	zero := b.m.get_or_add_const(b.i1_type, '0')
	b.emit2(.store, b.void_type, zero, active_addr)
	msg_addr := b.panic_message_addr()
	msg := b.emit1(.load, b.str_type, msg_addr)
	some_value := b.build_option_value(opt_typ, true, msg)
	if !b.current_block_terminated() {
		incoming_values << some_value
		incoming_blocks << b.cur_block
		b.emit1(.jmp, b.void_type, ValueID(merge_block))
	}

	b.cur_block = none_block
	none_value := b.build_option_value(opt_typ, false, ValueID(0))
	if !b.current_block_terminated() {
		incoming_values << none_value
		incoming_blocks << b.cur_block
		b.emit1(.jmp, b.void_type, ValueID(merge_block))
	}

	b.cur_block = merge_block
	if incoming_values.len == 0 {
		return b.default_value_for_type(opt_typ)
	}
	if incoming_values.len == 1 {
		return incoming_values[0]
	}
	mut operands := []ValueID{}
	for i, value in incoming_values {
		operands << value
		operands << ValueID(incoming_blocks[i])
	}
	return b.m.add_instr(.phi, b.cur_block, opt_typ, operands)
}

// emit_panic_check branches to the function's panic cleanup when the call just
// made left a panic in flight. The continue block receives the call's result
// for the recovered case.
fn (mut b Builder) emit_panic_check() {
	if !b.panic_recovery_enabled() || b.defer_emission_depth > 0 {
		return
	}
	active_addr := b.panic_active_addr()
	active := b.emit1(.load, b.i1_type, active_addr)
	cleanup := b.panic_cleanup()
	next_block := b.m.add_block(b.cur_func, 'panic_continue')
	b.emit3(.br, b.void_type, active, ValueID(cleanup), ValueID(next_block))
	b.cur_block = next_block
}

// is_entry_function reports whether the current function is the program entry,
// where an unrecovered panic ends the program instead of propagating.
fn (b &Builder) is_entry_function() bool {
	return b.m.funcs[b.cur_func].name == 'main'
}

// panic_cleanup returns the one cleanup block of the function, building it on
// first use: it runs the pending deferred blocks and returns the zero value of
// the result type, so the caller's check continues after a recover and unwinds
// otherwise.
fn (mut b Builder) panic_cleanup() BlockID {
	if b.panic_cleanup_block != no_panic_cleanup_block {
		return BlockID(b.panic_cleanup_block)
	}
	cleanup := b.m.add_block(b.cur_func, 'panic_cleanup')
	b.panic_cleanup_block = int(cleanup)
	saved := b.cur_block
	b.cur_block = cleanup
	b.emit_deferred_stmts()
	if b.is_entry_function() {
		active_addr := b.panic_active_addr()
		active := b.emit1(.load, b.i1_type, active_addr)
		fatal := b.m.add_block(b.cur_func, 'panic_fatal')
		done := b.m.add_block(b.cur_func, 'panic_done')
		b.emit3(.br, b.void_type, active, ValueID(fatal), ValueID(done))
		b.cur_block = fatal
		msg_addr := b.panic_message_addr()
		msg := b.emit1(.load, b.str_type, msg_addr)
		if eprintln_id := b.runtime_fn_lookup('eprintln') {
			fn_ref := b.m.add_value(.func_ref, b.void_type, 'eprintln', eprintln_id)
			b.emit2(.call, b.void_type, fn_ref, msg)
		}
		if exit_id := b.runtime_fn_lookup('exit') {
			one := b.m.get_or_add_const(b.i64_type, '1')
			fn_ref := b.m.add_value(.func_ref, b.void_type, 'exit', exit_id)
			b.emit2(.call, b.void_type, fn_ref, one)
		}
		b.emit0(.unreachable, b.void_type)
		b.cur_block = done
	}
	ret_type := b.m.funcs[b.cur_func].typ
	if ret_type == b.void_type {
		b.emit0(.ret, b.void_type)
	} else {
		zero := b.default_value_for_type(ret_type)
		b.emit1(.ret, b.void_type, zero)
	}
	b.cur_block = saved
	return cleanup
}
