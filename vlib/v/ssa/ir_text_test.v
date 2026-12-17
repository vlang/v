module ssa

// build_ir_text_sample builds a module exercising constants, globals,
// arguments, branches, phis, calls, structs, maps, and asm specs.
fn build_ir_text_sample() &Module {
	mut m := Module.new()
	void_t := TypeID(0)
	i32_type := m.type_store.get_int(32)
	i64_type := m.type_store.get_int(64)
	pair := m.type_store.register(Type{
		kind:        .struct_t
		fields:      [i32_type, i64_type]
		field_names: ['tag', 'payload']
	})
	_ = m.add_global('counter', i32_type)
	callee := m.new_function('add1', i32_type)
	centry := m.add_block(callee, 'entry')
	one := m.get_or_add_const(i32_type, '1')
	px := m.add_value(.argument, i32_type, 'x', 0)
	m.func_add_param(callee, px)
	sum := m.add_instr(.add, centry, i32_type, [px, one])
	asm_val := m.add_instr(.inline_asm, centry, void_t, [one])
	spec_id := m.add_inline_asm_spec(InlineAsmSpec{
		arch:      'x86_64'
		insts:     ['nop']
		clobbered: ['memory']
	})
	m.instruction_set_asm_id(asm_val, spec_id)
	_ = m.add_instr(.ret, centry, i32_type, [sum])
	main_fn := m.new_function('main', i32_type)
	arg := m.add_value(.argument, i32_type, 'argc', 0)
	m.func_add_param(main_fn, arg)
	entry := m.add_block(main_fn, 'entry')
	left := m.add_block(main_fn, 'left')
	right := m.add_block(main_fn, 'right')
	merge := m.add_block(main_fn, 'merge')
	zero := m.get_or_add_const(i32_type, '0')
	ten := m.get_or_add_const(i32_type, '10')
	cmp := m.add_instr(.gt, entry, i32_type, [arg, zero])
	_ = m.add_instr(.br, entry, void_t, [cmp, ValueID(left), ValueID(right)])
	lv := m.add_instr(.add, left, i32_type, [arg, ten])
	_ = m.add_instr(.jmp, left, void_t, [ValueID(merge)])
	add1_ref := m.add_value(.func_ref, i32_type, 'add1', callee)
	rv := m.add_instr(.call, right, i32_type, [add1_ref, arg])
	_ = m.add_instr(.jmp, right, void_t, [ValueID(merge)])
	phi := m.add_instr(.phi, merge, i32_type, [lv, ValueID(left), rv, ValueID(right)])
	_ = m.add_instr(.ret, merge, i32_type, [phi])
	m.c_struct_names[int(pair)] = 'Pair'
	m.export_c_names['main'] = 'c_main'
	m.noinline_fns['add1'] = true
	m.inline_fns['main'] = true
	m.arm64_bit_counts['add1'] = 'trailing_zeros_64'
	m.array_push_id = int(callee)
	return m
}

fn test_ir_text_golden_simple_add() {
	mut m := Module.new()
	i32_type := m.type_store.get_int(32)
	fid := m.new_function('main', i32_type)
	entry := m.add_block(fid, 'entry')
	c1 := m.get_or_add_const(i32_type, '1')
	c2 := m.get_or_add_const(i32_type, '2')
	s := m.add_instr(.add, entry, i32_type, [c1, c2])
	_ = m.add_instr(.ret, entry, i32_type, [s])
	text := module_to_text(m)!
	expected := 'vir 1\n' + 'target os - arch - ptr 8 endian little\n' + 'type %t0 = void\n' +
		'type %t1 = i32\n' + 'const %v1 %t1 "1"\n' + 'const %v2 %t1 "2"\n' +
		'func 0 "main" -> %t1 linkage external callconv c_decl params ()\n' +
		'@b0 "entry" :\n' + '  %v3 = add %t1, %v1, %v2\n' + '  %v4 = ret %t1, %v3\n'
	assert text == expected
}

fn test_ir_text_round_trip_is_stable() {
	m := build_ir_text_sample()
	text1 := module_to_text(m)!
	mut m2 := module_from_text(text1)!
	text2 := module_to_text(m2)!
	assert text1 == text2
	assert m2.funcs.len == 2
	assert m2.values.len == m.values.len
	assert m2.type_store.types.len == m.type_store.types.len
	assert m2.globals.len == 1
	assert m2.asm_specs.len == 1
	assert m2.const_cache.len == 3
	// CFG edges were rebuilt from terminators: merge has two predecessors.
	assert m2.blocks[4].preds == [BlockID(2), BlockID(3)]
	assert m2.blocks[4].succs == []
	// Use-lists were rebuilt: the comparison feeds the branch.
	cmp_id := ValueID(10)
	assert m2.values[cmp_id].uses.len == 1
	// Side tables survived.
	assert m2.export_c_names['main'] == 'c_main'
	assert m2.noinline_fns['add1'] == true
	assert m2.inline_fns['main'] == true
	assert m2.inline_fns.len == 1
	assert m2.arm64_bit_counts['add1'] == 'trailing_zeros_64'
	assert m2.array_push_id == m.array_push_id
	assert text1.contains('meta inline_fns { "main" }\n')
	assert text1.contains('meta arm64_bit_counts { "add1" : "trailing_zeros_64" }\n')
	assert text1.contains('meta array_push_id { fn 0 }\n')
	assert m2.asm_specs[0].arch == 'x86_64'
	assert m2.asm_specs[0].insts == ['nop']
}

fn test_ir_text_detached_instructions_round_trip() {
	mut m := Module.new()
	i32_type := m.type_store.get_int(32)
	fid := m.new_function('main', i32_type)
	entry := m.add_block(fid, 'entry')
	c1 := m.get_or_add_const(i32_type, '1')
	c2 := m.get_or_add_const(i32_type, '2')
	s := m.add_instr(.add, entry, i32_type, [c1, c2])
	_ = m.add_instr(.ret, entry, i32_type, [c2])
	// Simulate optimizer dead-code removal: detach the add from its block.
	m.detach_instruction_uses(s)
	mut blk := m.blocks[entry]
	blk.instrs.delete(0)
	m.blocks[entry] = blk
	text := module_to_text(m)!
	assert text.contains('detached\n')
	mut m2 := module_from_text(text)!
	assert module_to_text(m2)! == text
	assert m2.values[s].kind == .instruction
	assert m2.values[s].index >= 0
}

fn test_ir_text_phi_result_value_round_trip() {
	mut m := Module.new()
	i32_type := m.type_store.get_int(32)
	fid := m.new_function('main', i32_type)
	entry := m.add_block(fid, 'entry')
	c1 := m.get_or_add_const(i32_type, '1')
	// A phi result left behind by phi elimination: detached, by value.
	pr := m.add_value(.phi_result, i32_type, '', -1)
	_ = m.add_instr(.ret, entry, i32_type, [c1])
	text := module_to_text(m)!
	assert text.contains('phi_result')
	mut m2 := module_from_text(text)!
	assert module_to_text(m2)! == text
	assert m2.values[pr].kind == .phi_result
}

fn assert_ir_text_rejected(src string, want string) {
	_ = module_from_text(src) or {
		assert err.msg().contains(want), 'got `${err.msg()}`, want `${want}`'
		return
	}
	assert false, 'expected error containing `${want}`'
}

fn test_ir_text_rejects_bad_input() {
	assert_ir_text_rejected('', 'empty')
	assert_ir_text_rejected('vir 2\n', 'version')
	assert_ir_text_rejected('vir 1\nbogus line here\n', 'cannot parse')
	m := build_ir_text_sample()
	good := module_to_text(m)!
	assert_ir_text_rejected(good.replace('= add ', '= plus '), 'unknown opcode')
	assert_ir_text_rejected(good.replace('%t1 = i32', '%t1 = i33x'), 'bad integer')
	// A terminal escape leaves no closing quote: an error, not a panic.
	assert_ir_text_rejected('vir 1\n"ab\\\n', 'unterminated')
	assert_ir_text_rejected('"\\\n', 'unterminated')
}

fn test_ir_text_interleaved_block_ids_round_trip() {
	// Block IDs are global: f0 may own @b0 and @b2 while f1 owns @b1. The
	// printer groups blocks by function, so materialization must restore the
	// global IDs independently of that order, then keep each layout.
	mut m := Module.new()
	i32_type := m.type_store.get_int(32)
	zero := m.get_or_add_const(i32_type, '0')
	f0 := m.new_function('f0', i32_type)
	f1 := m.new_function('f1', i32_type)
	e0 := m.add_block(f0, 'entry')
	e1 := m.add_block(f1, 'entry')
	t0 := m.add_block(f0, 'tail')
	_ = m.add_instr(.ret, e0, i32_type, [zero])
	_ = m.add_instr(.ret, e1, i32_type, [zero])
	_ = m.add_instr(.ret, t0, i32_type, [zero])
	text1 := module_to_text(m)!
	mut m2 := module_from_text(text1)!
	text2 := module_to_text(m2)!
	assert text1 == text2
	assert m2.funcs[f0].blocks == [e0, t0]
	assert m2.funcs[f1].blocks == [e1]
	assert m2.blocks[e0].parent == f0
	assert m2.blocks[e1].parent == f1
	assert m2.blocks[t0].parent == f0
}

fn test_ir_text_tuple_attributes_round_trip() {
	// Unnamed aggregates print in tuple form but keep their attributes; the
	// parser must accept them instead of failing on trailing tokens.
	mut m := Module.new()
	i32_type := m.type_store.get_int(32)
	packed := m.type_store.register(Type{
		kind:      .struct_t
		fields:    [i32_type]
		is_packed: true
	})
	text1 := module_to_text(m)!
	assert text1.contains('packed')
	mut m2 := module_from_text(text1)!
	text2 := module_to_text(m2)!
	assert text1 == text2
	assert m2.type_store.types[int(packed)].is_packed
}

fn test_ir_text_c_struct_unknown_offset_round_trip() {
	// A C layout probe records -1 for a field it did not find; the printer
	// emits that sentinel verbatim and the parser must accept it.
	mut m := Module.new()
	i32_type := m.type_store.get_int(32)
	cs := m.type_store.register(Type{
		kind:          .struct_t
		fields:        [i32_type, i32_type]
		field_names:   ['x', 'missing']
		is_c_struct:   true
		size:          8
		field_offsets: [0, -1]
	})
	text1 := module_to_text(m)!
	assert text1.contains('offsets [0,-1]')
	mut m2 := module_from_text(text1)!
	text2 := module_to_text(m2)!
	assert text1 == text2
	assert m2.type_store.types[int(cs)].field_offsets == [0, -1]
}

fn test_ir_text_global_load_store_round_trip() {
	mut m := Module.new()
	void_t := TypeID(0)
	i32_type := m.type_store.get_int(32)
	g := m.add_global('counter', i32_type)
	// The global SSA value holds a pointer to the element type.
	assert m.type_store.types[m.values[g].typ].kind == .ptr_t
	fid := m.new_function('main', i32_type)
	entry := m.add_block(fid, 'entry')
	loaded := m.add_instr(.load, entry, i32_type, [g])
	one := m.get_or_add_const(i32_type, '1')
	next := m.add_instr(.add, entry, i32_type, [loaded, one])
	_ = m.add_instr(.store, entry, void_t, [next, g])
	_ = m.add_instr(.ret, entry, i32_type, [next])
	text1 := module_to_text(m)!
	mut m2 := module_from_text(text1)!
	text2 := module_to_text(m2)!
	assert text1 == text2
	// Pointer type survived the round-trip (printer shows element type).
	assert m2.values[g].typ == m.values[g].typ
	assert m2.type_store.types[m2.values[g].typ].kind == .ptr_t
	assert m2.globals.len == 1
	assert m2.globals[0].typ == i32_type
}

fn test_ir_text_distinct_empty_structs_round_trip() {
	mut m := Module.new()
	empty_a := m.type_store.register(Type{
		kind:   .struct_t
		fields: []TypeID{}
	})
	empty_b := m.type_store.register(Type{
		kind:   .struct_t
		fields: []TypeID{}
	})
	assert empty_a != empty_b
	m.c_struct_names[int(empty_a)] = 'EmptyA'
	m.c_struct_names[int(empty_b)] = 'EmptyB'
	text1 := module_to_text(m)!
	mut m2 := module_from_text(text1)!
	text2 := module_to_text(m2)!
	assert text1 == text2
	assert m2.type_store.types.len == m.type_store.types.len
	assert m2.c_struct_names[int(empty_a)] == 'EmptyA'
	assert m2.c_struct_names[int(empty_b)] == 'EmptyB'
}

fn test_ir_text_umulh_and_unset_array_push_id_round_trip() {
	mut m := Module.new()
	i64_type := m.type_store.get_int(64)
	fid := m.new_function('main', i64_type)
	entry := m.add_block(fid, 'entry')
	c1 := m.get_or_add_const(i64_type, '3')
	c2 := m.get_or_add_const(i64_type, '5')
	hi := m.add_instr(.umulh, entry, i64_type, [c1, c2])
	_ = m.add_instr(.ret, entry, i64_type, [hi])
	text := module_to_text(m)!
	assert text.contains('= umulh %t')
	assert !text.contains('array_push_id')
	mut m2 := module_from_text(text)!
	assert module_to_text(m2)! == text
	assert m2.instrs[m2.values[hi].index].op == .umulh
	assert m2.array_push_id == -1
}

fn test_ir_text_rejects_array_push_id_out_of_range() {
	mut m := Module.new()
	i32_type := m.type_store.get_int(32)
	fid := m.new_function('main', i32_type)
	entry := m.add_block(fid, 'entry')
	c1 := m.get_or_add_const(i32_type, '1')
	_ = m.add_instr(.ret, entry, i32_type, [c1])
	text := module_to_text(m)! + 'meta array_push_id { fn 7 }\n'
	if _ := module_from_text(text) {
		assert false, 'expected an out-of-range array_push_id to be rejected'
	}
}
