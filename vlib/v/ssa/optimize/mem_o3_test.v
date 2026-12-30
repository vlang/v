// vtest batch: allowed
module optimize

import v.ssa

fn o3t_has_store_of(m &ssa.Module, blk ssa.BlockID, value ssa.ValueID) bool {
	for val_id in m.blocks[blk].instrs {
		v := m.values[val_id]
		if v.kind == .instruction && m.instrs[v.index].op == .store
			&& m.instrs[v.index].operands[0] == value {
			return true
		}
	}
	return false
}

fn o3t_ret_operand(m &ssa.Module, ret_id ssa.ValueID) ssa.ValueID {
	return m.instrs[m.values[ret_id].index].operands[0]
}

// A store that reaches a join on every path forwards to the load in the join.
fn test_mem_o3_forwards_store_into_join() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	ptr := m.type_store.get_ptr(word)
	f := m.new_function('join_store', word)
	c := m.add_value(.argument, bit, 'c', 0)
	m.func_add_param(f, c)
	entry := m.add_block(f, 'entry')
	then_b := m.add_block(f, 'then')
	join := m.add_block(f, 'join')
	slot := m.add_instr(.alloca, entry, ptr, [])
	seven := m.get_or_add_const(word, '7')
	m.add_instr(.store, entry, 0, [seven, slot])
	m.add_instr(.br, entry, 0, [c, ssa.ValueID(then_b), ssa.ValueID(join)])
	m.add_instr(.jmp, then_b, 0, [ssa.ValueID(join)])
	loaded := m.add_instr(.load, join, word, [slot])
	ret := m.add_instr(.ret, join, 0, [loaded])

	assert memory_o3(mut m)
	assert o3t_ret_operand(m, ret) == seven
	assert verify(m).len == 0
}

// Conflicting stores on two paths must not be forwarded into the join.
fn test_mem_o3_keeps_load_when_paths_disagree() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	ptr := m.type_store.get_ptr(word)
	f := m.new_function('conflict', word)
	c := m.add_value(.argument, bit, 'c', 0)
	m.func_add_param(f, c)
	entry := m.add_block(f, 'entry')
	then_b := m.add_block(f, 'then')
	else_b := m.add_block(f, 'else')
	join := m.add_block(f, 'join')
	slot := m.add_instr(.alloca, entry, ptr, [])
	five := m.get_or_add_const(word, '5')
	six := m.get_or_add_const(word, '6')
	m.add_instr(.br, entry, 0, [c, ssa.ValueID(then_b), ssa.ValueID(else_b)])
	m.add_instr(.store, then_b, 0, [five, slot])
	m.add_instr(.jmp, then_b, 0, [ssa.ValueID(join)])
	m.add_instr(.store, else_b, 0, [six, slot])
	m.add_instr(.jmp, else_b, 0, [ssa.ValueID(join)])
	loaded := m.add_instr(.load, join, word, [slot])
	ret := m.add_instr(.ret, join, 0, [loaded])

	_ := memory_o3(mut m)
	assert o3t_ret_operand(m, ret) == loaded
	assert o3t_has_store_of(m, then_b, five)
	assert o3t_has_store_of(m, else_b, six)
	assert verify(m).len == 0
}

// A load on one dominating path eliminates a redundant load on another.
fn test_mem_o3_eliminates_redundant_load_across_blocks() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	ptr := m.type_store.get_ptr(word)
	f := m.new_function('reload', word)
	c := m.add_value(.argument, bit, 'c', 0)
	p := m.add_value(.argument, ptr, 'p', 1)
	m.func_add_param(f, c)
	m.func_add_param(f, p)
	entry := m.add_block(f, 'entry')
	later := m.add_block(f, 'later')
	done := m.add_block(f, 'done')
	first := m.add_instr(.load, entry, word, [p])
	m.add_instr(.br, entry, 0, [c, ssa.ValueID(later), ssa.ValueID(done)])
	again := m.add_instr(.load, later, word, [p])
	ret := m.add_instr(.ret, later, 0, [again])
	m.add_instr(.ret, done, 0, [first])

	assert memory_o3(mut m)
	assert o3t_ret_operand(m, ret) == first
	assert verify(m).len == 0
}

// A store fully overwritten on all paths before any read is dead.
fn test_mem_o3_eliminates_overwritten_store_across_blocks() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	global := m.add_global('o3t_slot', word)
	f := m.new_function('overwrite', word)
	entry := m.add_block(f, 'entry')
	mid := m.add_block(f, 'mid')
	one := m.get_or_add_const(word, '1')
	two := m.get_or_add_const(word, '2')
	m.add_instr(.store, entry, 0, [one, global])
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(mid)])
	m.add_instr(.store, mid, 0, [two, global])
	loaded := m.add_instr(.load, mid, word, [global])
	ret := m.add_instr(.ret, mid, 0, [loaded])

	assert memory_o3(mut m)
	assert !o3t_has_store_of(m, entry, one)
	assert o3t_has_store_of(m, mid, two)
	assert o3t_ret_operand(m, ret) == two
	assert verify(m).len == 0
}

// A store read on one branch cannot be dropped even if another branch overwrites it.
fn test_mem_o3_keeps_store_read_on_one_path() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	ptr := m.type_store.get_ptr(word)
	f := m.new_function('partial', word)
	c := m.add_value(.argument, bit, 'c', 0)
	m.func_add_param(f, c)
	entry := m.add_block(f, 'entry')
	then_b := m.add_block(f, 'then')
	else_b := m.add_block(f, 'else')
	join := m.add_block(f, 'join')
	slot := m.add_instr(.alloca, entry, ptr, [])
	one := m.get_or_add_const(word, '1')
	two := m.get_or_add_const(word, '2')
	m.add_instr(.store, entry, 0, [one, slot])
	m.add_instr(.br, entry, 0, [c, ssa.ValueID(then_b), ssa.ValueID(else_b)])
	m.add_instr(.store, then_b, 0, [two, slot])
	m.add_instr(.jmp, then_b, 0, [ssa.ValueID(join)])
	early := m.add_instr(.load, else_b, word, [slot])
	m.add_instr(.ret, else_b, 0, [early])
	late := m.add_instr(.load, join, word, [slot])
	m.add_instr(.ret, join, 0, [late])

	_ := memory_o3(mut m)
	assert o3t_has_store_of(m, entry, one)
	assert verify(m).len == 0
}

// Calls, atomics and fences block forwarding to escaped memory.
fn test_mem_o3_barriers_block_escaped_forwarding() {
	for barrier in ['none', 'call', 'fence', 'atomic_store', 'cmpxchg', 'inline_asm', 'go_call'] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		ptr := m.type_store.get_ptr(word)
		bit := m.type_store.get_int(1)
		f := m.new_function('barrier_${barrier}', word)
		c := m.add_value(.argument, bit, 'c', 0)
		p := m.add_value(.argument, ptr, 'p', 1)
		m.func_add_param(f, c)
		m.func_add_param(f, p)
		entry := m.add_block(f, 'entry')
		mid := m.add_block(f, 'mid')
		done := m.add_block(f, 'done')
		seven := m.get_or_add_const(word, '7')
		m.add_instr(.store, entry, 0, [seven, p])
		m.add_instr(.br, entry, 0, [c, ssa.ValueID(mid), ssa.ValueID(done)])
		match barrier {
			'call' {
				callee := m.add_value(.func_ref, 0, 'unknown_write', 0)
				m.add_instr(.call, mid, 0, [callee, p])
			}
			'fence' { m.add_instr(.fence, mid, 0, []) }
			'atomic_store' { m.add_instr(.atomic_store, mid, 0, [seven, p]) }
			'cmpxchg' { m.add_instr(.cmpxchg, mid, word, [p, seven, seven]) }
			'inline_asm' {
				m.add_inline_asm_spec(ssa.InlineAsmSpec{ arch: 'amd64', insts: ['nop'] })
				m.add_instr(.inline_asm, mid, 0, [])
			}
			'go_call' {
				callee := m.add_value(.func_ref, 0, 'launch', 0)
				m.add_instr(.go_call, mid, 0, [callee])
			}
			else {}
		}
		loaded := m.add_instr(.load, mid, word, [p])
		ret := m.add_instr(.ret, mid, 0, [loaded])
		m.add_instr(.ret, done, 0, [seven])

		_ := memory_o3(mut m)
		if barrier == 'none' {
			assert o3t_ret_operand(m, ret) == seven
		} else {
			assert o3t_ret_operand(m, ret) == loaded
		}
		assert verify(m).len == 0
	}
}

// A loop backedge store invalidates a value stored before the loop.
fn test_mem_o3_loop_backedge_prevents_stale_forward() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	ptr := m.type_store.get_ptr(word)
	f := m.new_function('loop', word)
	c := m.add_value(.argument, bit, 'c', 0)
	m.func_add_param(f, c)
	entry := m.add_block(f, 'entry')
	header := m.add_block(f, 'header')
	body := m.add_block(f, 'body')
	exit := m.add_block(f, 'exit')
	slot := m.add_instr(.alloca, entry, ptr, [])
	one := m.get_or_add_const(word, '1')
	two := m.get_or_add_const(word, '2')
	m.add_instr(.store, entry, 0, [one, slot])
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(header)])
	loaded := m.add_instr(.load, header, word, [slot])
	m.add_instr(.br, header, 0, [c, ssa.ValueID(body), ssa.ValueID(exit)])
	m.add_instr(.store, body, 0, [two, slot])
	m.add_instr(.jmp, body, 0, [ssa.ValueID(header)])
	ret := m.add_instr(.ret, exit, 0, [loaded])

	_ := memory_o3(mut m)
	assert o3t_ret_operand(m, ret) == loaded
	assert verify(m).len == 0
}

// Disjoint struct fields do not invalidate each other across blocks.
fn test_mem_o3_disjoint_fields_forward_across_blocks() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	byte_t := m.type_store.get_int(8)
	rec := m.type_store.register(ssa.Type{
		kind:   .struct_t
		fields: [byte_t, word]
	})
	f := m.new_function('fields', byte_t)
	entry := m.add_block(f, 'entry')
	other := m.add_block(f, 'other')
	slot := m.add_instr(.alloca, entry, m.type_store.get_ptr(rec), [])
	zero := m.get_or_add_const(word, '0')
	eight := m.get_or_add_const(word, '8')
	state := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(byte_t), [slot, zero])
	data := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(word), [slot, eight])
	nine := m.get_or_add_const(byte_t, '9')
	val := m.get_or_add_const(word, '42')
	m.add_instr(.store, entry, 0, [nine, state])
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(other)])
	m.add_instr(.store, other, 0, [val, data])
	loaded := m.add_instr(.load, other, byte_t, [state])
	ret := m.add_instr(.ret, other, 0, [loaded])

	assert memory_o3(mut m)
	assert o3t_ret_operand(m, ret) == nine
	assert verify(m).len == 0
}

fn test_mem_o3_returns_false_when_nothing_changes() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	f := m.new_function('plain', word)
	entry := m.add_block(f, 'entry')
	seven := m.get_or_add_const(word, '7')
	m.add_instr(.ret, entry, 0, [seven])

	assert !memory_o3(mut m)
	assert !memory_o3(mut m)
	assert verify(m).len == 0
}

// A partial overwrite does not kill the earlier store's remaining bytes.
fn test_mem_o3_partial_overwrite_keeps_earlier_store() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	byte_t := m.type_store.get_int(8)
	ptr_w := m.type_store.get_ptr(word)
	ptr_b := m.type_store.get_ptr(byte_t)
	f := m.new_function('partial_byte', byte_t)
	entry := m.add_block(f, 'entry')
	mid := m.add_block(f, 'mid')
	slot := m.add_instr(.alloca, entry, ptr_w, [])
	wide := m.get_or_add_const(word, '33900691364196576')
	narrow := m.get_or_add_const(byte_t, '7')
	zero := m.get_or_add_const(word, '0')
	m.add_instr(.store, entry, 0, [wide, slot])
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(mid)])
	first_byte := m.add_instr(.get_element_ptr, mid, ptr_b, [slot, zero])
	m.add_instr(.store, mid, 0, [narrow, first_byte])
	last_byte := m.add_instr(.get_element_ptr, mid, ptr_b, [slot, m.get_or_add_const(word, '7')])
	loaded := m.add_instr(.load, mid, byte_t, [last_byte])
	ret := m.add_instr(.ret, mid, 0, [loaded])

	_ := memory_o3(mut m)
	assert o3t_has_store_of(m, entry, wide)
	assert o3t_has_store_of(m, mid, narrow)
	assert o3t_ret_operand(m, ret) == loaded
	assert verify(m).len == 0
}

// A call that reads escaped memory makes an earlier store observable.
fn test_mem_o3_call_prevents_dse_on_escaped_slot() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	ptr := m.type_store.get_ptr(word)
	f := m.new_function('call_dse', word)
	entry := m.add_block(f, 'entry')
	mid := m.add_block(f, 'mid')
	p := m.add_value(.argument, ptr, 'p', 0)
	m.func_add_param(f, p)
	one := m.get_or_add_const(word, '1')
	two := m.get_or_add_const(word, '2')
	callee := m.add_value(.func_ref, 0, 'reads_p', 0)
	m.add_instr(.store, entry, 0, [one, p])
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(mid)])
	m.add_instr(.call, mid, 0, [callee, p])
	m.add_instr(.store, mid, 0, [two, p])
	loaded := m.add_instr(.load, mid, word, [p])
	ret := m.add_instr(.ret, mid, 0, [loaded])

	_ := memory_o3(mut m)
	assert o3t_has_store_of(m, entry, one)
	assert o3t_has_store_of(m, mid, two)
	assert o3t_ret_operand(m, ret) == two
	assert verify(m).len == 0
}

// A store of a wider constant forwards to a narrower load with identical bits.
fn test_mem_o3_forwards_narrowed_integer_constant() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	byte_t := m.type_store.get_int(8)
	rec := m.type_store.register(ssa.Type{
		kind:   .struct_t
		fields: [byte_t, word]
	})
	f := m.new_function('narrow', byte_t)
	entry := m.add_block(f, 'entry')
	mid := m.add_block(f, 'mid')
	slot := m.add_instr(.alloca, entry, m.type_store.get_ptr(rec), [])
	state := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(byte_t), [slot,
		m.get_or_add_const(word, '0')])
	wide_one := m.get_or_add_const(word, '1')
	m.add_instr(.store, entry, 0, [wide_one, state])
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(mid)])
	loaded := m.add_instr(.load, mid, byte_t, [state])
	ret := m.add_instr(.ret, mid, 0, [loaded])

	assert memory_o3(mut m)
	repl := o3t_ret_operand(m, ret)
	assert m.values[repl].kind == .constant
	assert m.values[repl].typ == byte_t
	assert m.values[repl].name == '1'
	assert verify(m).len == 0
}

fn test_mem_o3_exit_overwrite_keeps_observed_loop_store() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	ptr := m.type_store.get_ptr(word)
	f := m.new_function('loop_store', word)
	p := m.add_value(.argument, ptr, 'p', 0)
	m.func_add_param(f, p)
	entry := m.add_block(f, 'entry')
	header := m.add_block(f, 'header')
	body := m.add_block(f, 'body')
	done := m.add_block(f, 'done')
	seven := m.get_or_add_const(word, '7')
	zero := m.get_or_add_const(word, '0')
	observe := m.add_value(.func_ref, 0, 'observe', 0)
	more := m.add_value(.func_ref, 0, 'more', 0)
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(header)])
	c := m.add_instr(.call, header, bit, [more])
	m.add_instr(.store, header, 0, [seven, p])
	m.add_instr(.br, header, 0, [c, ssa.ValueID(body), ssa.ValueID(done)])
	m.add_instr(.call, body, 0, [observe, p])
	m.add_instr(.jmp, body, 0, [ssa.ValueID(header)])
	m.add_instr(.store, done, 0, [zero, p])
	m.add_instr(.ret, done, 0, [zero])
	_ := memory_o3(mut m)
	assert o3t_has_store_of(m, header, seven)
	assert verify(m).len == 0
}
