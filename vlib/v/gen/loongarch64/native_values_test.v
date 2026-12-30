module loongarch64

import encoding.binary
import v.ssa

fn generated_cast_words(from_width int, to_width int) []u32 {
	mut m := ssa.Module.new()
	src := m.type_store.get_float(from_width)
	dst := m.type_store.get_float(to_width)
	f := m.add_function('cast_value', dst)
	arg := m.add_value(.argument, src, 'x', 0)
	m.func_add_param(f, arg)
	entry := m.add_block(f, 'entry')
	cast := m.add_instr(.bitcast, entry, dst, [arg])
	m.add_instr(.ret, entry, 0, [cast])
	mut g := Gen.new(m)
	g.gen()
	mut words := []u32{}
	for i := 0; i < g.elf.text_data.len; i += 4 {
		words << binary.little_endian_u32(g.elf.text_data[i..])
	}
	return words
}

fn test_numeric_float_casts_convert_instead_of_copying_bits() {
	assert u32(0x01191800) in generated_cast_words(64, 32)
	assert u32(0x01192400) in generated_cast_words(32, 64)
	assert u32(0x01192400) !in generated_cast_words(32, 32)
}

fn test_positive_word_immediate_at_sign_boundary() {
	mut g := Gen.new(ssa.Module.new())
	g.emit_mov_imm(rv_reg_t0, 0x7fffffff)
	assert binary.little_endian_u32(g.elf.text_data) == u32(0x1500000c)
	assert binary.little_endian_u32(g.elf.text_data[4..]) == u32(0x02bffd8c)
}

fn test_globals_follow_hash_constants_and_keep_initial_data() {
	mut m := ssa.Module.new()
	byte_type := m.type_store.get_uint(8)
	m.add_global_with_data('table', byte_type, true, [u8(1), 2, 3, 4, 5, 6, 7, 8, 9])
	m.add_global('flag', byte_type)
	mut g := Gen.new(m)
	g.gen()
	table := g.elf.symbols[g.elf.symbol_by_name['table']]
	flag := g.elf.symbols[g.elf.symbol_by_name['flag']]
	assert table.value == 32
	assert flag.value == 48
	assert g.elf.data_data[32..41] == [u8(1), 2, 3, 4, 5, 6, 7, 8, 9]
	assert g.elf.data_data[48] == 0
}

fn test_aggregate_tail_preserves_adjacent_fields() {
	mut m := ssa.Module.new()
	byte_type := m.type_store.get_uint(8)
	bytes := m.type_store.get_array(byte_type, 9)
	mut g := Gen.new(m)
	g.emit_zero_aggregate(rv_reg_t2, bytes, 9)
	assert g.elf.text_data.len == 8
	assert binary.little_endian_u32(g.elf.text_data) == rv_sd(rv_reg_zero, rv_reg_t2, 0)
	assert binary.little_endian_u32(g.elf.text_data[4..]) == rv_sb(rv_reg_zero, rv_reg_t2, 8)
	g.elf.text_data.clear()
	g.emit_zero_aggregate(rv_reg_t2, bytes, 3)
	assert g.elf.text_data.len == 12
	for i in 0 .. 3 {
		assert binary.little_endian_u32(g.elf.text_data[4 * i..]) == rv_sb(rv_reg_zero, rv_reg_t2, i)
	}
	g.elf.text_data.clear()
	g.emit_load_chunk(rv_reg_t0, rv_reg_t2, 8, 1)
	assert g.elf.text_data.len == 4
	assert binary.little_endian_u32(g.elf.text_data) == rv_lbu(rv_reg_t0, rv_reg_t2, 8)
}

fn test_narrow_integer_results_preserve_signedness() {
	mut m := ssa.Module.new()
	unsigned := m.type_store.get_uint(32)
	signed := m.type_store.get_int(16)
	mut g := Gen.new(m)
	g.normalize_int_result(rv_reg_t0, unsigned)
	g.normalize_int_result(rv_reg_t0, signed)
	assert g.elf.text_data.len == 16
	assert binary.little_endian_u32(g.elf.text_data[4..]) == rv_srli(rv_reg_t0, rv_reg_t0, 32)
	assert binary.little_endian_u32(g.elf.text_data[12..]) == rv_srai(rv_reg_t0, rv_reg_t0, 48)
}

fn test_two_word_result_saves_both_registers() {
	mut m := ssa.Module.new()
	word := m.type_store.get_uint(64)
	pair := m.type_store.get_array(word, 2)
	callee := m.add_function('producer', pair)
	m.func_set_c_extern(callee, true)
	func_ref := m.add_value(.func_ref, pair, 'producer', callee)
	caller := m.add_function('caller', pair)
	entry := m.add_block(caller, 'entry')
	call := m.add_instr(.call, entry, pair, [func_ref])
	mut g := Gen.new(m)
	g.reset_value_slots(&m.funcs[caller])
	g.set_stack_slot(call, -32)
	g.gen_instr(call)
	end := g.elf.text_data.len
	assert end >= 8
	assert binary.little_endian_u32(g.elf.text_data[end - 8..]) == rv_sd(rv_reg_a0, rv_reg_fp, -32)
	assert binary.little_endian_u32(g.elf.text_data[end - 4..]) == rv_sd(rv_reg_a0 + 1, rv_reg_fp, -24)
}

fn test_u64_float_conversions_use_unsigned_runtime_helpers() {
	mut m := ssa.Module.new()
	word := m.type_store.get_uint(64)
	f := m.add_function('roundtrip', word)
	arg := m.add_value(.argument, word, 'x', 0)
	m.func_add_param(f, arg)
	entry := m.add_block(f, 'entry')
	for width in [32, 64] {
		ft := m.type_store.get_float(width)
		fp := m.add_instr(.uitofp, entry, ft, [arg])
		m.add_instr(.fptoui, entry, word, [fp])
	}
	m.add_instr(.ret, entry, 0, [arg])
	mut g := Gen.new(m)
	g.gen()
	for name in ['__floatundisf', '__floatundidf', '__fixunssfdi', '__fixunsdfdi'] {
		assert name in g.elf.symbol_by_name, name
		idx := g.elf.symbol_by_name[name]
		assert g.elf.text_relocs.any(int(it.info >> 32) == idx && u32(it.info) == rv_reloc_call_plt)
	}
}

fn test_bool_and_switch_keep_canonical_results() {
	mut m := ssa.Module.new()
	boolean := m.type_store.get_int(1)
	word := m.type_store.get_int(32)
	caller := m.add_function('choose', word)
	entry := m.add_block(caller, 'entry')
	fallback := m.add_block(caller, 'fallback')
	first := m.add_block(caller, 'first')
	second := m.add_block(caller, 'second')
	x := m.get_or_add_const(word, '20')
	y := m.get_or_add_const(word, '10')
	branch := m.add_instr(.switch_, entry, 0, [x, ssa.ValueID(fallback), y, ssa.ValueID(first),
		x, ssa.ValueID(second)])
	mut g := Gen.new(m)
	g.normalize_int_result(rv_reg_t0, boolean)
	assert binary.little_endian_u32(g.elf.text_data[4..]) == rv_srli(rv_reg_t0, rv_reg_t0, 63)
	g.elf.text_data.clear()
	g.gen_instr(branch)
	assert g.pending_jmps.len == 3
	assert g.pending_jmps[0].block_id == int(first)
	assert g.pending_jmps[1].block_id == int(second)
	assert g.pending_jmps[2].block_id == int(fallback)
	for jump in g.pending_jmps[..2] {
		assert binary.little_endian_u32(g.elf.text_data[jump.text_pos - 4..]) == rv_branch(1,
			rv_reg_t0, rv_reg_t1, 8)
	}
}
