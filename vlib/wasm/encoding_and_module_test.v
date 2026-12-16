module wasm

import math.bits

// The `wasm` module serialises a module into the WebAssembly binary format.
// These byte-level tests complement the modules validated in tests/ and cover
// the section encoders and public compile function without external tools.
//
// The expectations here are byte-level and derived from the spec or computed
// by hand, not measured off the implementation, so a green test means the
// encoding is right rather than merely self-consistent. Where a value is a
// floating-point bit pattern it is written as the little-endian byte sequence
// the spec mandates.

fn make_test_module() Module {
	return Module{
		functions: map[string]Function{}
	}
}

fn make_encoding_module() Module {
	return Module{
		buf: []u8{cap: 8}
	}
}

// push_f32 writes the value as four little-endian bytes.
fn test_push_f32_is_little_endian() {
	mut buf := []u8{cap: 4}
	push_f32(mut buf, 1.5)
	// f32 1.5 is 0x3FC00000, least significant byte first.
	assert buf == [u8(0x00), 0x00, 0xc0, 0x3f]

	mut negative := []u8{cap: 4}
	push_f32(mut negative, -1.5)
	// f32 -1.5 is 0xBFC00000, which must not collapse to the positive pattern.
	assert negative == [u8(0x00), 0x00, 0xc0, 0xbf]
	assert negative != buf
}

// push_f64 writes the value as eight little-endian bytes.
fn test_push_f64_is_little_endian() {
	mut buf := []u8{cap: 8}
	push_f64(mut buf, 1.5)
	// f64 1.5 is 0x3FF8000000000000.
	assert buf == [u8(0x00), 0x00, 0x00, 0x00, 0x00, 0x00, 0xf8, 0x3f]

	mut negative := []u8{cap: 8}
	push_f64(mut negative, -1.5)
	assert negative == [u8(0x00), 0x00, 0x00, 0x00, 0x00, 0x00, 0xf8, 0xbf]
}

// The round trip through the bit pattern must land back on the same float,
// which is what makes the byte assertions above meaningful.
fn test_push_float_round_trips_through_bits() {
	mut buf := []u8{cap: 4}
	push_f32(mut buf, 0.15625)
	assert bits.f32_from_bits(u32(buf[0]) | u32(buf[1]) << 8 | u32(buf[2]) << 16 | u32(buf[3]) << 24) == 0.15625

	mut dbuf := []u8{cap: 8}
	push_f64(mut dbuf, 0.15625)
	mut word := u64(0)
	for i, b in dbuf {
		word |= u64(b) << u64(8 * i)
	}
	assert bits.f64_from_bits(word) == 0.15625
}

fn test_result_type_encodes_count_then_each_type() {
	mut mod := make_encoding_module()
	mod.result_type([]ValType{})
	// Zero results is a bare count byte.
	assert mod.buf == [u8(0)]

	mod.buf.clear()
	mod.result_type([ValType.i32_t, ValType.f64_t])
	// Two results, then each type byte in order.
	assert mod.buf == [u8(2), u8(ValType.i32_t), u8(ValType.f64_t)]
}

fn test_function_type_encodes_0x60_then_both_result_vectors() {
	mut mod := make_encoding_module()
	mod.function_type(FuncType{
		parameters: [ValType.i32_t]
		results:    [ValType.i64_t]
	})
	assert mod.buf == [u8(0x60), u8(1), u8(ValType.i32_t), u8(1), u8(ValType.i64_t)]
}

fn test_global_type_encodes_value_type_then_mutability() {
	mut mod := make_encoding_module()
	mod.global_type(ValType.i32_t, false)
	assert mod.buf == [u8(ValType.i32_t), u8(0)]

	mod.buf.clear()
	mod.global_type(ValType.f64_t, true)
	assert mod.buf == [u8(ValType.f64_t), u8(1)]
}

// `name` is a leb128 length prefix followed by the raw bytes, no terminator.
fn test_name_encodes_length_then_bytes() {
	mut mod := make_encoding_module()
	mod.name('')
	assert mod.buf == [u8(0)]

	mod.buf.clear()
	mod.name('ab')
	assert mod.buf == [u8(2), u8(`a`), u8(`b`)]

	// A name long enough to need a two-byte leb128 length must not be
	// truncated to one byte.
	mod.buf.clear()
	long := 'x'.repeat(128)
	mod.name(long)
	assert mod.buf[0] == u8(0x80)
	assert mod.buf[1] == u8(0x01)
	assert mod.buf.len == 130
}

// start_section writes the section id and returns the offset where the length
// will be inserted later; it does not write a placeholder byte.
fn test_start_and_end_section_backfill_the_length() {
	mut mod := make_encoding_module()
	patch := mod.start_section(Section.type_section)
	assert mod.buf == [u8(Section.type_section)]

	mod.buf << [u8(0xde), 0xad, 0xbe, 0xef]
	mod.end_section(patch)
	// The id, then the length of everything after the insertion point.
	assert mod.buf == [u8(Section.type_section), u8(4), 0xde, 0xad, 0xbe, 0xef]
}

fn test_start_subsection_writes_id_and_patches_the_length_later() {
	mut mod := make_encoding_module()
	patch := mod.start_subsection(Subsection.name_function)
	assert mod.buf == [u8(Subsection.name_function)]

	mod.buf << [u8(1), 2, 3]
	mod.end_section(patch)
	assert mod.buf == [u8(Subsection.name_function), u8(3), 1, 2, 3]
}

// patch_len inserts, rather than overwrites, so the length prefix is written
// before the payload is known.
fn test_patch_len_inserts_and_keeps_the_payload() {
	mut mod := make_test_module()
	pos := mod.patch_start()
	assert pos == 0

	mod.buf << [u8(1), 2, 3, 4, 5]
	mod.patch_len(pos)
	assert mod.buf == [u8(5), 1, 2, 3, 4, 5]
}

fn test_patch_u32_inserts_the_encoded_value_at_the_position() {
	mut mod := make_test_module()
	pos := mod.patch_start()
	mod.buf << [u8(9), 9]
	mod.patch_u32(pos, 300)
	// 300 in leb128 is 0xAC 0x02, and the original payload follows untouched.
	assert mod.buf == [u8(0xac), u8(0x02), 9, 9]
}

fn test_u32_appends_leb128_in_place() {
	mut mod := make_encoding_module()
	mod.u32(0)
	mod.u32(127)
	mod.u32(128)
	mod.u32(300)
	assert mod.buf == [u8(0), u8(127), u8(0x80), u8(0x01), u8(0xac), u8(0x02)]
}

fn test_get_local_func_idx_adds_the_import_count() {
	mut mod := make_test_module()
	mod.functions['inner'] = Function{
		idx: 0
	}
	mod.fn_imports = [FunctionImport{}, FunctionImport{}]
	// Local indices are offset past the imported functions.
	assert mod.get_local_func_idx('inner') == 2
}

// NOTE: `get_local_func_idx` panics for an unknown name, and V has no
// assert_panics to catch it, so that defensive branch has no test here.

fn test_get_function_idx_resolves_a_local_call_patch() {
	mut mod := make_test_module()
	mod.functions['target'] = Function{
		idx: 5
	}
	// With no imports the local index passes through unchanged.
	assert mod.get_function_idx(FunctionCallPatch{
		name: 'target'
	}) == 5
}

fn test_get_function_idx_resolves_an_import_call_patch() {
	mut mod := make_test_module()
	mod.fn_imports = [
		FunctionImport{
			mod:  'env'
			name: 'first'
		},
		FunctionImport{
			mod:  'env'
			name: 'second'
		},
	]
	assert mod.get_function_idx(ImportCallPatch{
		mod:  'env'
		name: 'second'
	}) == 1
}

// NOTE: `get_function_idx` panics for an unknown import, which V cannot catch
// in a test, so that branch is untested here.

fn test_patch_emits_code_around_resolved_indices() {
	mut mod := make_test_module()
	mod.functions['callee'] = Function{
		idx: 3
	}
	mod.fn_imports = []FunctionImport{}

	ft := Function{
		patches: [CallPatch(FunctionCallPatch{
			name: 'callee'
			pos:  2
		})]
		code:    [u8(0xaa), 0xbb, 0xcc, 0xdd]
	}
	mod.patch(ft)
	// Everything before the patch position, then the resolved index (3), then the rest.
	assert mod.buf == [u8(0xaa), 0xbb, u8(3), 0xcc, 0xdd]
}

fn test_patch_with_no_patches_emits_code_verbatim() {
	mut mod := make_test_module()
	ft := Function{
		code: [u8(1), 2, 3]
	}
	mod.patch(ft)
	assert mod.buf == [u8(1), 2, 3]
}

fn test_constexpr_value_dispatches_on_the_value_type() {
	assert constexpr_value(7).code == [u8(0x41), 7]
	assert constexpr_value(i64(7)).code == [u8(0x42), 7]
	assert constexpr_value(0.5).code == [u8(0x44), 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0xe0, 0x3f]
}

fn test_constexpr_value_zero_covers_every_permitted_type() {
	assert constexpr_value_zero(.i32_t).code == [u8(0x41), 0]
	assert constexpr_value_zero(.i64_t).code == [u8(0x42), 0]
	assert constexpr_value_zero(.f32_t).code == [u8(0x43), 0, 0, 0, 0]
	assert constexpr_value_zero(.f64_t).code == [u8(0x44), 0, 0, 0, 0, 0, 0, 0, 0]

	// Reference types become ref.null rather than a numeric zero.
	expr := constexpr_value_zero(.funcref_t)
	assert expr.code == [u8(0xd0), u8(RefType.funcref_t)]
}

// Every WebAssembly module starts with the eight magic bytes.
fn test_compile_emits_magic_and_version() {
	mut mod := Module{
		functions: map[string]Function{}
	}
	out := mod.compile()
	assert out.len >= 8
	// The magic word is "\0asm" and the version is 1.
	assert out[0] == 0x00
	assert out[1] == u8(`a`)
	assert out[2] == u8(`s`)
	assert out[3] == u8(`m`)
	assert out[4] == 0x01
	assert out[5] == 0x00
	assert out[6] == 0x00
	assert out[7] == 0x00
}

// Coverage for the `Function` instruction emitters. Each one appends a
// WebAssembly opcode and its leb128 operands to `func.code`, so the tests
// assert the exact byte sequence against the opcode numbers in the spec
// (https://webassembly.github.io/spec/core/binary/instructions.html), not
// against whatever the implementation happens to produce.

fn make_test_function() Function {
	return Function{
		locals: []FunctionLocal{}
	}
}

fn make_opcode_function(capacity int) Function {
	return Function{
		code: []u8{cap: capacity}
	}
}

fn test_const_instructions_emit_opcode_then_operand() {
	mut func := make_opcode_function(9)

	func.i32_const(-1)
	// 0x41 i32.const, then the leb128 signed encoding of -1.
	assert func.code == [u8(0x41), 0x7f]

	func.code.clear()
	func.i64_const(0)
	assert func.code == [u8(0x42), 0x00]

	func.code.clear()
	func.f32_const(1.5)
	assert func.code == [u8(0x43), 0x00, 0x00, 0xc0, 0x3f]

	func.code.clear()
	func.f64_const(1.5)
	assert func.code == [u8(0x44), 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0xf8, 0x3f]
}

fn test_local_instructions_emit_opcode_then_index() {
	mut func := make_opcode_function(3)

	func.local_get(0)
	assert func.code == [u8(0x20), 0x00]

	func.code.clear()
	func.local_set(1)
	assert func.code == [u8(0x21), 0x01]

	func.code.clear()
	func.local_tee(2)
	assert func.code == [u8(0x22), 0x02]

	// An index past 127 needs a two-byte leb128, not a truncated byte.
	func.code.clear()
	func.local_get(300)
	assert func.code == [u8(0x20), 0xac, 0x02]
}

fn test_global_get_emits_index_for_an_imported_global() {
	mut func := make_test_function()
	func.global_get(GlobalImportIndex(3))
	assert func.code == [u8(0x23), 0x03]

	func.code.clear()
	func.global_set(GlobalImportIndex(0))
	assert func.code == [u8(0x24), 0x00]
}

// A local global is resolved at compile time, so `global_get` records a patch
// with the position rather than emitting the index.
fn test_global_get_records_a_patch_for_a_local_global() {
	mut func := make_test_function()
	func.global_get(GlobalIndex(2))
	assert func.code == [u8(0x23)]
	assert func.patches.len == 1
	match func.patches[0] {
		FunctionGlobalPatch {
			assert func.patches[0].idx == GlobalIndex(2)
			// The position is where the index will be written in.
			assert func.patches[0].pos == 1
		}
		else {
			assert false, 'a local global must produce a FunctionGlobalPatch'
		}
	}

	func.code.clear()
	func.global_set(GlobalIndex(1))
	assert func.patches.len == 2
}

fn test_drop_and_select_emit_bare_opcodes() {
	mut func := make_test_function()
	func.drop()
	assert func.code == [u8(0x1a)]

	func.code.clear()
	func.c_select()
	assert func.code == [u8(0x1b)]
}

// The arithmetic families are contiguous per type, and the opcode depends on
// the `NumType` passed in, so the four types must land in different blocks.
fn test_arithmetic_opcodes_differ_per_type() {
	mut func := make_opcode_function(3)

	func.add(.i32_t)
	func.sub(.i32_t)
	func.mul(.i32_t)
	// 0x6a add, 0x6b sub, 0x6c mul.
	assert func.code == [u8(0x6a), 0x6b, 0x6c]

	func.code.clear()
	func.add(.i64_t)
	func.sub(.i64_t)
	func.mul(.i64_t)
	// 0x7c add, 0x7d sub, 0x7e mul.
	assert func.code == [u8(0x7c), 0x7d, 0x7e]

	func.code.clear()
	func.add(.f32_t)
	func.sub(.f32_t)
	func.mul(.f32_t)
	assert func.code == [u8(0x92), 0x93, 0x94]

	func.code.clear()
	func.add(.f64_t)
	func.sub(.f64_t)
	func.mul(.f64_t)
	assert func.code == [u8(0xa0), 0xa1, 0xa2]
}

fn test_bitwise_opcodes_are_contiguous_per_type() {
	mut func := make_opcode_function(5)

	func.b_and(.i32_t)
	func.b_or(.i32_t)
	func.b_xor(.i32_t)
	func.b_shl(.i32_t)
	func.b_shr(.i32_t, false)
	// 0x71 and, 0x72 or, 0x73 xor, 0x74 shl, 0x76 shr_u.
	assert func.code == [u8(0x71), 0x72, 0x73, 0x74, 0x76]

	func.code.clear()
	func.b_shr(.i32_t, true)
	// 0x75 shr_s, which must differ from shr_u.
	assert func.code == [u8(0x75)]

	func.code.clear()
	func.b_and(.i64_t)
	func.b_or(.i64_t)
	func.b_xor(.i64_t)
	assert func.code == [u8(0x83), 0x84, 0x85]
}

fn test_unary_count_opcodes() {
	mut func := make_opcode_function(3)

	func.clz(.i32_t)
	func.ctz(.i32_t)
	func.popcnt(.i32_t)
	// 0x67 clz, 0x68 ctz, 0x69 popcnt.
	assert func.code == [u8(0x67), 0x68, 0x69]

	func.code.clear()
	func.clz(.i64_t)
	func.ctz(.i64_t)
	func.popcnt(.i64_t)
	assert func.code == [u8(0x79), 0x7a, 0x7b]
}

fn test_comparison_opcodes_differ_per_type() {
	mut func := make_opcode_function(7)

	func.eqz(.i32_t)
	func.eq(.i32_t)
	func.ne(.i32_t)
	func.lt(.i32_t, true)
	func.gt(.i32_t, true)
	func.le(.i32_t, true)
	func.ge(.i32_t, true)
	// 0x45 eqz, 0x46 eq, 0x47 ne, 0x48 lt_s, 0x4a gt_s, 0x4c le_s, 0x4e ge_s.
	assert func.code == [u8(0x45), 0x46, 0x47, 0x48, 0x4a, 0x4c, 0x4e]

	// Unsigned comparisons use different opcodes, and the signed/unsigned
	// distinction is exactly the kind of thing that regresses silently.
	func.code.clear()
	func.lt(.i32_t, false)
	func.gt(.i32_t, false)
	func.le(.i32_t, false)
	func.ge(.i32_t, false)
	// 0x49 lt_u, 0x4b gt_u, 0x4d le_u, 0x4f ge_u.
	assert func.code == [u8(0x49), 0x4b, 0x4d, 0x4f]
}

fn test_float_unary_opcodes_differ_per_type() {
	mut func := make_opcode_function(7)

	func.abs(.f32_t)
	func.neg(.f32_t)
	func.ceil(.f32_t)
	func.floor(.f32_t)
	func.trunc(.f32_t)
	func.nearest(.f32_t)
	func.sqrt(.f32_t)
	assert func.code == [u8(0x8b), 0x8c, 0x8d, 0x8e, 0x8f, 0x90, 0x91]

	func.code.clear()
	func.abs(.f64_t)
	func.neg(.f64_t)
	assert func.code == [u8(0x99), 0x9a]
}

fn test_control_flow_opcodes() {
	mut func := make_test_function()

	func.unreachable()
	assert func.code == [u8(0x00)]

	func.code.clear()
	func.nop()
	assert func.code == [u8(0x01)]

	func.code.clear()
	func.c_return()
	assert func.code == [u8(0x0f)]
}

fn test_new_local_returns_sequential_indices_and_stores_the_type() {
	mut func := Function{
		locals: []FunctionLocal{cap: 3}
	}

	assert func.new_local(.i32_t) == 0
	assert func.new_local(.i64_t) == 1
	assert func.new_local(.f32_t) == 2
	// The index is the position before the append, so the third call saw two.
	assert func.locals.len == 3
	assert func.locals[0].typ == .i32_t
	assert func.locals[1].typ == .i64_t
	assert func.locals[2].typ == .f32_t
}

fn test_new_local_named_keeps_the_name_for_debug_info() {
	mut func := Function{
		locals: []FunctionLocal{cap: 1}
	}

	idx := func.new_local_named(.i32_t, 'counter')
	assert idx == 0
	assert func.locals[0].name? == 'counter'
	assert func.locals[0].typ == .i32_t
}

fn test_call_emits_opcode_then_records_a_patch() {
	mut func := make_test_function()
	func.patches = []

	// `call` records the target as a patch resolved at compile time, so the
	// index is absent from the emitted code.
	func.call('target')
	assert func.code == [u8(0x10)]
	assert func.patches.len == 1
	match func.patches[0] {
		FunctionCallPatch {
			assert func.patches[0].name == 'target'
		}
		ImportCallPatch {
			assert false, 'a local call must not resolve to an import patch'
		}
		FunctionGlobalPatch {
			assert false, 'a local call must not resolve to a global patch'
		}
	}
}
