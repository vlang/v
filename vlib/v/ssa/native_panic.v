module ssa

// Panic recovery for the native backends
//
// The C backend unwinds a panic through setjmp frames. A native binary has no
// such frames, so a panic records itself in two globals and the call sites
// check them: the panic stub stores the message and sets the flag, a check
// after a call branches to the function's cleanup, and the cleanup runs the
// pending deferred blocks and returns the zero value of the result type.
// While the cleanup runs the deferred blocks, the panic moves from the global
// flag into slots of the function, so the calls those blocks make run normally.
// recover() directly in a deferred block clears the slot and yields the message,
// so the caller that sees the flag cleared continues normally. An unrecovered
// panic sets the flag again before every return; main prints the message and
// exits.

const panic_active_global = '__ssa_panic_active'
const panic_message_global = '__ssa_panic_message'
const no_panic_cleanup_block = -1
const no_panic_slot = -1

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

// initialize_panic_slots allocates the unwinding state of a function that has
// deferred blocks: a flag that is set while its cleanup runs them for a panic,
// and the message of that panic.
fn (mut b Builder) initialize_panic_slots() {
	if !b.panic_recovery_enabled() || b.defer_body_ids.len == 0
		|| b.panic_unwinding_slot != no_panic_slot {
		return
	}
	slot := b.emit0(.alloca, b.m.type_store.get_ptr(b.i1_type))
	b.emit2(.store, b.void_type, b.m.get_or_add_const(b.i1_type, '0'), slot)
	b.panic_unwinding_slot = int(slot)
	b.panic_message_slot = int(b.emit0(.alloca, b.m.type_store.get_ptr(b.str_type)))
}

// build_recover_value lowers recover() for native: in a deferred block that
// runs for a panic, it stops that panic and yields its message. Anywhere else,
// or when there is no panic, it yields none, as the C backend's recover does.
fn (mut b Builder) build_recover_value(opt_typ TypeID) ValueID {
	if b.panic_unwinding_slot == no_panic_slot || b.defer_emission_depth == 0 {
		return b.build_option_value(opt_typ, false, ValueID(0))
	}
	active_addr := ValueID(b.panic_unwinding_slot)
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
	msg := b.emit1(.load, b.str_type, ValueID(b.panic_message_slot))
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
// for the recovered case. Inside a deferred body, which has no cleanup of its
// own, the panic stops the body and leaves the function at once.
fn (mut b Builder) emit_panic_check() {
	if !b.panic_recovery_enabled() {
		return
	}
	active_addr := b.panic_active_addr()
	active := b.emit1(.load, b.i1_type, active_addr)
	if b.defer_emission_depth > 0 {
		exit_block := b.m.add_block(b.cur_func, 'defer_panic_exit')
		next_block := b.m.add_block(b.cur_func, 'panic_continue')
		b.emit3(.br, b.void_type, active, ValueID(exit_block), ValueID(next_block))
		b.cur_block = exit_block
		b.emit_deferred_panic_exit()
		b.cur_block = next_block
		return
	}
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

// panic_cleanup returns the cleanup block of the function: it runs the pending
// deferred blocks and returns the zero value of the result type, so the
// caller's check continues after a recover and unwinds otherwise. A cleanup
// runs only the deferred blocks whose defer statements were built before it,
// so a new one is built once another defer statement has been reached; the
// activation slots decide at run time which of them run.
fn (mut b Builder) panic_cleanup() BlockID {
	if b.panic_cleanup_block != no_panic_cleanup_block
		&& b.panic_cleanup_defers == b.defer_body_enabled.len {
		return BlockID(b.panic_cleanup_block)
	}
	cleanup := b.m.add_block(b.cur_func, 'panic_cleanup')
	b.panic_cleanup_block = int(cleanup)
	b.panic_cleanup_defers = b.defer_body_enabled.len
	saved := b.cur_block
	b.cur_block = cleanup
	active_addr := b.panic_active_addr()
	if b.panic_unwinding_slot != no_panic_slot {
		// Hand the panic to the deferred blocks: recover() reads it from the
		// slots, and calls they make see no panic in flight.
		unwinding := ValueID(b.panic_unwinding_slot)
		message := ValueID(b.panic_message_slot)
		b.emit2(.store, b.void_type, b.m.get_or_add_const(b.i1_type, '1'), unwinding)
		b.emit2(.store, b.void_type, b.emit1(.load, b.str_type, b.panic_message_addr()),
			message)
		b.emit2(.store, b.void_type, b.m.get_or_add_const(b.i1_type, '0'), active_addr)
		b.emit_deferred_stmts()
		// An unrecovered panic goes on; it wins over a newer one raised in a
		// deferred block, which is still in flight otherwise.
		still := b.emit1(.load, b.i1_type, unwinding)
		resume := b.m.add_block(b.cur_func, 'panic_resume')
		done := b.m.add_block(b.cur_func, 'panic_unwound')
		b.emit3(.br, b.void_type, still, ValueID(resume), ValueID(done))
		b.cur_block = resume
		b.emit2(.store, b.void_type, b.m.get_or_add_const(b.i1_type, '1'), active_addr)
		b.emit2(.store, b.void_type, b.emit1(.load, b.str_type, message),
			b.panic_message_addr())
		b.emit2(.store, b.void_type, b.m.get_or_add_const(b.i1_type, '0'), unwinding)
		b.emit1(.jmp, b.void_type, ValueID(done))
		b.cur_block = done
	} else {
		b.emit_deferred_stmts()
	}
	if b.is_entry_function() {
		active := b.emit1(.load, b.i1_type, active_addr)
		fatal := b.m.add_block(b.cur_func, 'panic_fatal')
		done := b.m.add_block(b.cur_func, 'panic_done')
		b.emit3(.br, b.void_type, active, ValueID(fatal), ValueID(done))
		b.cur_block = fatal
		b.emit_fatal_panic()
		b.cur_block = done
	}
	b.emit_zero_return()
	b.cur_block = saved
	return cleanup
}

// emit_zero_return ends the current block by returning the zero value of the
// current function's result type.
fn (mut b Builder) emit_zero_return() {
	ret_type := b.m.funcs[b.cur_func].typ
	if ret_type == b.void_type {
		b.emit0(.ret, b.void_type)
	} else {
		zero := b.default_value_for_type(ret_type)
		b.emit1(.ret, b.void_type, zero)
	}
}

// emit_deferred_panic_exit ends the current block of a deferred body after a
// panic in it. A deferred body has no cleanup of its own, so the function
// returns at once with the panic in flight, and the caller's check unwinds it
// as the C backend does; in main, which has no caller, the panic is fatal.
fn (mut b Builder) emit_deferred_panic_exit() {
	if b.is_entry_function() {
		b.emit_fatal_panic()
	} else {
		b.emit_zero_return()
	}
}

// end_never_returning_call ends the current block after a call that never
// returns. With recovery the panic stub returns: the call unwinds to the
// function's cleanup, or, in a deferred body, the function leaves with the
// panic in flight instead of running into the trap.
fn (mut b Builder) end_never_returning_call() {
	if b.panic_recovery_enabled() && b.defer_emission_depth > 0 {
		b.emit_deferred_panic_exit()
		return
	}
	b.emit_panic_check()
	b.emit0(.unreachable, b.void_type)
}

// emit_fatal_panic ends the current block by printing the recorded panic
// message and exiting with status 1.
fn (mut b Builder) emit_fatal_panic() {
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
}

// end_internal_panic ends `block` of the current function after a direct call
// of the panic stub (bounds checks, division by zero, thread errors), which
// returns when recovery is enabled. The block unwinds to the function's
// cleanup like a panic in a called function; inside a deferred block, which
// has no cleanup of its own, the function returns with the panic in flight.
fn (mut b Builder) end_internal_panic(block BlockID) {
	if !b.panic_recovery_enabled() {
		b.block_instr0(.unreachable, block, b.void_type)
		return
	}
	if b.defer_emission_depth == 0 {
		cleanup := b.panic_cleanup()
		b.block_instr1(.jmp, block, b.void_type, ValueID(cleanup))
		return
	}
	saved := b.cur_block
	b.cur_block = block
	b.emit_deferred_panic_exit()
	b.cur_block = saved
}

// end_panic_stub_call ends `block` of a generated runtime helper after its call
// of the panic stub: with recovery the stub returns, and so does the helper,
// leaving the unwinding to the caller.
fn (mut b Builder) end_panic_stub_call(block BlockID) {
	if b.panic_recovery_enabled() {
		b.block_instr0(.ret, block, b.void_type)
	} else {
		b.block_instr0(.unreachable, block, b.void_type)
	}
}
