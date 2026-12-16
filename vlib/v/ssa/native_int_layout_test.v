module ssa

fn test_arm64_literal_initialization_follows_non_repeating_uses() {
	for track in [false, true] {
		mut m := Module.new()
		m.target = TargetData{ arch: 'arm64' }
		m.track_uses = track
		byte_type := m.type_store.get_int(8)
		word := m.type_store.get_int(64)
		data := m.type_store.get_ptr(byte_type)
		str := m.type_store.register(Type{ kind: .struct_t, fields: [data, word, word] })
		mut b := Builder{ m: m, i8_type: byte_type, i64_type: word, str_type: str }
		f := m.new_function('choose', str)
		entry := m.add_block(f, 'entry')
		left := m.add_block(f, 'left')
		right := m.add_block(f, 'right')
		header := m.add_block(f, 'header')
		cold := m.add_block(f, 'cold')
		done := m.add_block(f, 'done')
		cond := m.get_or_add_const(m.type_store.get_int(1), '1')
		local := m.add_value(.string_literal, str, 'local', 0)
		shared := m.add_value(.string_literal, str, 'shared', 0)
		repeated := m.add_value(.string_literal, str, 'loop', 0)
		rare := m.add_value(.string_literal, str, 'diagnostic', 0)
		result := m.add_value(.string_literal, str, 'result', 0)
		m.add_instr(.br, entry, TypeID(0), [cond, ValueID(left), ValueID(right)])
		l := m.add_instr(.select, left, str, [cond, local, shared])
		m.add_instr(.jmp, left, TypeID(0), [ValueID(header)])
		m.add_instr(.ret, right, TypeID(0), [shared])
		h := m.add_instr(.select, header, str, [cond, repeated, l])
		m.add_instr(.br, header, TypeID(0), [cond, ValueID(cold), ValueID(done)])
		c := m.add_instr(.select, cold, str, [cond, rare, h])
		m.add_instr(.jmp, cold, TypeID(0), [ValueID(header)])
		r := m.add_instr(.ret, done, TypeID(0), [result])
		b.materialize_function_string_literals(m.funcs[f])
		for i, id in [l, l, h, r, c] {
			operand := m.instrs[m.values[id].index].operands[[1, 2, 1, 0, 1][i]]
			expected := [left, entry, entry, done, cold][i]
			assert m.instrs[m.values[operand].index].block == expected
			assert operand in m.blocks[expected].instrs
		}
	}
}

fn test_arm64_literal_phi_inputs_are_ready_on_their_own_edges() {
	mut m := Module.new()
	m.target = TargetData{ arch: 'arm64' }
	byte_type := m.type_store.get_int(8)
	word := m.type_store.get_int(64)
	data := m.type_store.get_ptr(byte_type)
	str := m.type_store.register(Type{ kind: .struct_t, fields: [data, word, word] })
	mut b := Builder{ m: m, i8_type: byte_type, i64_type: word, str_type: str }
	f := m.new_function('choose', str)
	entry := m.add_block(f, 'entry')
	// The jump from right to done is backward in layout, but has no cycle.
	done := m.add_block(f, 'done')
	left := m.add_block(f, 'left')
	right := m.add_block(f, 'right')
	cond := m.get_or_add_const(m.type_store.get_int(1), '1')
	a := m.add_value(.string_literal, str, 'a', 0)
	z := m.add_value(.string_literal, str, 'z', 0)
	m.add_instr(.br, entry, TypeID(0), [cond, ValueID(left), ValueID(right)])
	m.add_instr(.jmp, left, TypeID(0), [ValueID(done)])
	m.add_instr(.jmp, right, TypeID(0), [ValueID(done)])
	phi := m.add_instr(.phi, done, str, [a, ValueID(left), z, ValueID(right)])
	m.add_instr(.ret, done, TypeID(0), [phi])
	b.materialize_function_string_literals(m.funcs[f])
	assert m.blocks[entry].instrs.len == 1
	for i, pred in [left, right] {
		assert m.instrs[m.values[phi].index].operands[i * 2] == m.blocks[pred].instrs[0]
	}
}
