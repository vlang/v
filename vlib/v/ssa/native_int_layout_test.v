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
		done := m.add_block(f, 'done')
		cond := m.get_or_add_const(m.type_store.get_int(1), '1')
		local := m.add_value(.string_literal, str, 'local', 0)
		shared := m.add_value(.string_literal, str, 'shared', 0)
		repeated := m.add_value(.string_literal, str, 'loop', 0)
		result := m.add_value(.string_literal, str, 'result', 0)
		m.add_instr(.br, entry, TypeID(0), [cond, ValueID(left), ValueID(right)])
		l := m.add_instr(.select, left, str, [cond, local, shared])
		m.add_instr(.jmp, left, TypeID(0), [ValueID(header)])
		m.add_instr(.ret, right, TypeID(0), [shared])
		h := m.add_instr(.select, header, str, [cond, repeated, l])
		m.add_instr(.br, header, TypeID(0), [cond, ValueID(header), ValueID(done)])
		r := m.add_instr(.ret, done, TypeID(0), [result])
		b.materialize_function_string_literals(m.funcs[f])
		for i, id in [l, l, h, r] {
			operand := m.instrs[m.values[id].index].operands[[1, 2, 1, 0][i]]
			expected := [left, entry, entry, done][i]
			assert m.instrs[m.values[operand].index].block == expected
			assert operand in m.blocks[expected].instrs
		}
	}
}
