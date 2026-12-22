module wasm

// Opcode tests for the `Function` instruction emitters that the modules in
// tests/ do not use. Each expected byte comes from the WebAssembly binary
// specification (https://webassembly.github.io/spec/core/binary/instructions.html),
// so a passing assertion pins the encoding rather than the implementation.

fn opcode_function() Function {
	return Function{
		code: []u8{cap: 32}
	}
}

fn patch_positions(patches []FunctionPatch) []int {
	mut positions := []int{cap: patches.len}
	for patch in patches {
		positions << patch.pos
	}
	return positions
}

fn test_patch_pos_tracks_the_code_length() {
	mut func := Function{}
	assert func.patch_pos() == 0

	func.code << [u8(0xaa), 0xbb, 0xcc]
	assert func.patch_pos() == 3
}

fn test_patch_is_a_noop_for_equal_positions() {
	mut func := Function{}
	func.code = [u8(1), 2, 3]
	func.patches << FunctionGlobalPatch{
		idx: 0
		pos: 1
	}

	func.patch(2, 2)
	assert func.code == [u8(1), 2, 3]
	assert patch_positions(func.patches) == [1]
}

// patch moves code[begin..] to loc, shifts patch positions that pointed into
// the moved block or into the gap it left behind, and keeps them sorted.
fn test_patch_moves_code_and_updates_patch_positions() {
	mut func := Function{}
	func.code = [u8(1), 2, 3, 4, 5, 6]
	func.patches << FunctionGlobalPatch{
		idx: 0
		pos: 1
	}
	func.patches << FunctionGlobalPatch{
		idx: 0
		pos: 2
	}
	func.patches << FunctionGlobalPatch{
		idx: 0
		pos: 4
	}
	func.patches << FunctionGlobalPatch{
		idx: 0
		pos: 5
	}

	func.patch(2, 4)
	assert func.code == [u8(1), 2, 5, 6, 3, 4]
	// 1 stays; 2 shifts right by the 2 moved bytes; 4 and 5 follow the block.
	assert patch_positions(func.patches) == [1, 2, 3, 4]
}

fn test_div_and_rem_opcodes() {
	mut func := opcode_function()
	func.div(.i32_t, true)
	func.div(.i32_t, false)
	func.div(.i64_t, true)
	func.div(.i64_t, false)
	func.div(.f32_t, false)
	func.div(.f64_t, false)
	// i32.div_s/u, i64.div_s/u, f32.div, f64.div.
	assert func.code == [u8(0x6d), 0x6e, 0x7f, 0x80, 0x95, 0xa3]

	func.code.clear()
	func.rem(.i32_t, true)
	func.rem(.i32_t, false)
	func.rem(.i64_t, true)
	func.rem(.i64_t, false)
	// i32.rem_s/u, i64.rem_s/u.
	assert func.code == [u8(0x6f), 0x70, 0x81, 0x82]
}

fn test_rotate_opcodes() {
	mut func := opcode_function()
	func.rotl(.i32_t)
	func.rotl(.i64_t)
	func.rotr(.i32_t)
	func.rotr(.i64_t)
	// i32.rotl, i64.rotl, i32.rotr, i64.rotr.
	assert func.code == [u8(0x77), 0x89, 0x78, 0xa8]
}

fn test_float_min_max_and_copysign_opcodes() {
	mut func := opcode_function()
	func.min(.f32_t)
	func.min(.f64_t)
	func.max(.f32_t)
	func.max(.f64_t)
	func.copysign(.f32_t)
	func.copysign(.f64_t)
	// f32/f64 variants of min, max and copysign.
	assert func.code == [u8(0x96), 0xa4, 0x97, 0xa5, 0x98, 0xa6]
}

fn test_sign_extension_opcodes() {
	mut func := opcode_function()
	func.sign_extend8(.i32_t)
	func.sign_extend8(.i64_t)
	func.sign_extend16(.i32_t)
	func.sign_extend16(.i64_t)
	func.sign_extend32()
	// i32.extend8_s, i64.extend8_s, i32.extend16_s, i64.extend16_s, i64.extend32_s.
	assert func.code == [u8(0xc0), 0xc2, 0xc1, 0xc3, 0xc4]
}

fn test_cast_non_trapping_opcodes() {
	mut func := opcode_function()
	// Float sources use saturating truncation (0xfc prefix) or float conversion.
	func.cast(.f32_t, false, .i32_t)
	func.cast(.f32_t, false, .i64_t)
	func.cast(.f32_t, false, .f64_t)
	assert func.code == [u8(0xfc), 0x00, 0xfc, 0x04, 0xbb]

	func.code.clear()
	func.cast(.f64_t, false, .i32_t)
	func.cast(.f64_t, false, .i64_t)
	func.cast(.f64_t, false, .f32_t)
	assert func.code == [u8(0xfc), 0x02, 0xfc, 0x06, 0xb6]

	// Wrapping i64 to i32 has no signed or unsigned variant.
	func.code.clear()
	func.cast(.i64_t, false, .i32_t)
	assert func.code == [u8(0xa7)]

	func.code.clear()
	func.cast(.i32_t, true, .i64_t)
	func.cast(.i32_t, true, .f32_t)
	func.cast(.i32_t, true, .f64_t)
	func.cast(.i64_t, true, .f32_t)
	func.cast(.i64_t, true, .f64_t)
	// i64.extend_i32_s, f32/f64.convert_i32_s, f32/f64.convert_i64_s.
	assert func.code == [u8(0xac), 0xb2, 0xb7, 0xb4, 0xb9]

	func.code.clear()
	func.cast(.i32_t, false, .i64_t)
	func.cast(.i32_t, false, .f32_t)
	func.cast(.i32_t, false, .f64_t)
	func.cast(.i64_t, false, .f32_t)
	func.cast(.i64_t, false, .f64_t)
	// The unsigned counterparts must not reuse the signed opcodes.
	assert func.code == [u8(0xad), 0xb3, 0xb8, 0xb5, 0xba]
}

fn test_cast_trapping_opcodes() {
	mut func := opcode_function()
	func.cast_trapping(.f32_t, true, .i32_t)
	func.cast_trapping(.f32_t, true, .i64_t)
	func.cast_trapping(.f64_t, true, .i32_t)
	func.cast_trapping(.f64_t, true, .i64_t)
	func.cast_trapping(.f32_t, false, .i32_t)
	func.cast_trapping(.f32_t, false, .i64_t)
	func.cast_trapping(.f64_t, false, .i32_t)
	func.cast_trapping(.f64_t, false, .i64_t)
	// i32/i64.trunc_f32_s, then the f64 sources, then the unsigned variants.
	assert func.code == [u8(0xa8), 0xae, 0xaa, 0xb0, 0xa9, 0xaf, 0xab, 0xb1]

	// Non-float operands fall through to the non-trapping encoder.
	func.code.clear()
	func.cast_trapping(.i32_t, true, .i64_t)
	assert func.code == [u8(0xac)]
}

fn test_reinterpret_opcodes() {
	mut func := opcode_function()
	func.reinterpret(.f32_t)
	func.reinterpret(.i32_t)
	func.reinterpret(.f64_t)
	func.reinterpret(.i64_t)
	// i32.reinterpret_f32, f32.reinterpret_i32, i64.reinterpret_f64,
	// f64.reinterpret_i64.
	assert func.code == [u8(0xbc), 0xbe, 0xbd, 0xbf]
}

fn test_load_opcodes_and_immediates() {
	mut func := opcode_function()
	func.load(.i32_t, 0, 0)
	assert func.code == [u8(0x28), 0x00, 0x00]

	func.code.clear()
	func.load(.i64_t, 3, 300)
	// The opcode, then alignment and offset as unsigned leb128 immediates.
	assert func.code == [u8(0x29), 0x03, 0xac, 0x02]

	func.code.clear()
	func.load(.f32_t, 2, 4)
	assert func.code == [u8(0x2a), 0x02, 0x04]

	func.code.clear()
	func.load(.f64_t, 3, 8)
	assert func.code == [u8(0x2b), 0x03, 0x08]
}

fn test_load16_and_load32_i64_opcodes() {
	mut func := opcode_function()
	func.load16(.i32_t, true, 0, 0)
	func.load16(.i32_t, false, 0, 0)
	func.load16(.i64_t, true, 0, 0)
	func.load16(.i64_t, false, 0, 0)
	// i32.load16_s/u, i64.load16_s/u, each followed by its two immediates.
	assert func.code == [u8(0x2e), 0x00, 0x00, 0x2f, 0x00, 0x00, 0x32, 0x00, 0x00, 0x33, 0x00,
		0x00]

	func.code.clear()
	func.load32_i64(true, 2, 16)
	assert func.code == [u8(0x34), 0x02, 0x10]

	func.code.clear()
	func.load32_i64(false, 2, 16)
	assert func.code == [u8(0x35), 0x02, 0x10]
}

fn test_store_opcodes_and_immediates() {
	mut func := opcode_function()
	func.store(.i32_t, 0, 0)
	func.store(.i64_t, 0, 0)
	func.store(.f32_t, 0, 0)
	func.store(.f64_t, 0, 0)
	// i32.store, i64.store, f32.store, f64.store, each with align and offset.
	assert func.code == [u8(0x36), 0x00, 0x00, 0x37, 0x00, 0x00, 0x38, 0x00, 0x00, 0x39, 0x00,
		0x00]

	func.code.clear()
	func.store8(.i32_t, 0, 0)
	func.store8(.i64_t, 0, 0)
	func.store16(.i32_t, 0, 0)
	func.store16(.i64_t, 0, 0)
	func.store32_i64(0, 0)
	// i32/i64.store8, i32/i64.store16, i64.store32.
	assert func.code == [u8(0x3a), 0x00, 0x00, 0x3c, 0x00, 0x00, 0x3b, 0x00, 0x00, 0x3d, 0x00,
		0x00, 0x3e, 0x00, 0x00]
}

fn test_memory_size_emits_the_reserved_zero() {
	mut func := opcode_function()
	func.memory_size()
	// memory.size takes a single reserved zero byte in the MVP encoding.
	assert func.code == [u8(0x3f), 0x00]
}

fn test_ref_null_and_ref_is_null_opcodes() {
	mut func := opcode_function()
	func.ref_null(.funcref_t)
	assert func.code == [u8(0xd0), u8(RefType.funcref_t)]

	func.code.clear()
	func.ref_null(.externref_t)
	assert func.code == [u8(0xd0), u8(RefType.externref_t)]

	func.code.clear()
	func.ref_is_null(.funcref_t)
	func.ref_is_null(.externref_t)
	// ref.is_null has no immediate; the reference type is not encoded.
	assert func.code == [u8(0xd1), 0xd1]
}

fn test_ref_func_import_records_an_import_patch() {
	mut func := Function{}
	func.ref_func_import('env', 'fn')
	assert func.code == [u8(0xd2)]
	assert func.patches.len == 1
	match func.patches[0] {
		CallPatch {
			assert func.patches[0].pos == 1
		}
		FunctionGlobalPatch {
			assert false, 'ref.func must produce a call patch'
		}
	}
}

fn test_table_opcodes() {
	mut func := opcode_function()
	func.table_get(0)
	assert func.code == [u8(0x25), 0x00]

	func.code.clear()
	func.table_get(300)
	// A table index past 127 needs a two-byte leb128.
	assert func.code == [u8(0x25), 0xac, 0x02]

	func.code.clear()
	func.table_set(1)
	assert func.code == [u8(0x26), 0x01]

	func.code.clear()
	func.table_size(5)
	// table.size is a 0xfc-prefixed opcode with the table index.
	assert func.code == [u8(0xfc), 0x10, 0x05]

	func.code.clear()
	func.table_fill(5)
	assert func.code == [u8(0xfc), 0x11, 0x05]
}

fn test_export_name_sets_the_public_name() {
	mut func := Function{}
	assert func.export_name == none

	func.export_name('renamed')
	assert func.export_name? == 'renamed'
}
