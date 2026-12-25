module runtime

import encoding.leb128
import math.bits
import wasm

// Round trips between the `wasm` encoder and the runtime decoder, plus the
// decoder's rejection of malformed binaries. The valid inputs are built with
// the public builder API; the invalid ones are hand-written bytes whose error
// is pinned to the check that must fire.

fn decoder_error(bytes []u8) string {
	load(bytes) or { return err.msg() }
	assert false, 'accepted invalid binary: ${bytes.hex()}'
	return ''
}

fn module_header() []u8 {
	return [u8(0), 0x61, 0x73, 0x6d, 1, 0, 0, 0]
}

// raw_single_function builds the smallest module with one function, for cases
// the builder cannot express (raw opcodes and immediates).
fn raw_single_function(parameters []u8, results []u8, instructions []u8) []u8 {
	mut types := [u8(1), 0x60, u8(parameters.len)]
	types << parameters
	types << u8(results.len)
	types << results

	mut body := [u8(0)] // no locals
	body << instructions
	mut code := [u8(1)]
	code << leb128.encode_u32(u32(body.len))
	code << body

	mut bytes := module_header()
	bytes << [u8(1)]
	bytes << leb128.encode_u32(u32(types.len))
	bytes << types
	bytes << [u8(3), 0x02, 0x01, 0x00]
	bytes << [u8(10)]
	bytes << leb128.encode_u32(u32(code.len))
	bytes << code
	return bytes
}

fn test_value_helpers_preserve_bits() {
	assert Value.i32(-1).as_i32() == -1
	assert Value.i32(42).as_i32() == 42
	assert Value.i64(-2).as_i64() == -2
	assert Value.f32(1.5).as_f32() == 1.5
	assert Value.f64(-1.5).as_f64() == -1.5
}

fn test_load_accepts_an_empty_module() ! {
	mod := load(module_header())!
	assert mod.exports.len == 0
	assert mod.functions.len == 0
	assert mod.data_count == -1
}

fn test_load_skips_custom_sections() ! {
	mut bytes := module_header()
	// Section id 0 with a one-byte name "x" is a custom section.
	bytes << [u8(0), 0x02, 0x01, `x`]
	mod := load(bytes)!
	assert mod.functions.len == 0
}

// The decoder reads f32/f64 initialisers bit by bit and marks a `ref.func`
// global initialiser as a declared reference.
fn test_load_decodes_float_and_function_reference_globals() ! {
	mut m := wasm.Module{}
	mut f := m.new_function('f', [], [])
	m.commit(f, false)

	mut f32_init := wasm.ConstExpression{}
	f32_init.f32_const(1.5)
	m.new_global('gf32', false, .f32_t, false, f32_init)

	mut f64_init := wasm.ConstExpression{}
	f64_init.f64_const(-2.5)
	m.new_global('gf64', false, .f64_t, false, f64_init)

	mut ref_init := wasm.ConstExpression{}
	ref_init.ref_func('f')
	m.new_global('gref', false, .funcref_t, false, ref_init)

	mod := load(m.compile())!
	assert mod.globals.len == 3
	assert mod.globals[0].typ == .f32
	assert mod.globals[0].value == u64(bits.f32_bits(1.5))
	assert mod.globals[1].typ == .f64
	assert mod.globals[1].value == bits.f64_bits(-2.5)
	assert mod.globals[2].typ == .funcref
	assert mod.globals[2].value == 1
}

fn test_load_rejects_malformed_headers_and_sections() {
	assert decoder_error([u8(0), 0x61, 0x73]).contains('truncated')
	assert decoder_error([u8(1), 0x61, 0x73, 0x6d, 1, 0, 0, 0]).contains('magic')
	assert decoder_error([u8(0), 0x61, 0x73, 0x6d, 2, 0, 0, 0]).contains('magic')

	mut oversized := module_header()
	// The section declares five bytes but only one follows.
	oversized << [u8(1), 0x05, 0x01]
	assert decoder_error(oversized).contains('truncated')

	mut trailing := module_header()
	// A complete empty type section followed by an unused byte.
	trailing << [u8(1), 0x05, 0x01, 0x60, 0x00, 0x00, 0x00]
	assert decoder_error(trailing).contains('trailing')

	mut bad_marker := module_header()
	bad_marker << [u8(1), 0x04, 0x01, 0x5f, 0x00, 0x00]
	assert decoder_error(bad_marker).contains('unsupported')

	mut bad_type := module_header()
	bad_type << [u8(1), 0x05, 0x01, 0x60, 0x01, 0x7a, 0x00]
	assert decoder_error(bad_type).contains('unsupported')

	mut duplicate := module_header()
	duplicate << [u8(1), 0x04, 0x01, 0x60, 0x00, 0x00]
	duplicate << [u8(1), 0x04, 0x01, 0x60, 0x00, 0x00]
	assert decoder_error(duplicate).contains('order')
}

fn test_load_rejects_invalid_leb128_section_size() {
	// A u32 leb128 may not use six bytes, even with continuation bits set.
	too_long := [u8(0), 0x61, 0x73, 0x6d, 1, 0, 0, 0, 1, 0x80, 0x80, 0x80, 0x80, 0x80]
	assert decoder_error(too_long).contains('too long')

	// The fifth byte of a u32 may only hold four payload bits.
	out_of_range := [u8(0), 0x61, 0x73, 0x6d, 1, 0, 0, 0, 1, 0x80, 0x80, 0x80, 0x80, 0x10]
	assert decoder_error(out_of_range).contains('out of range')
}

fn test_load_rejects_invalid_names_exports_and_indices() {
	mut bad_utf8 := module_header()
	// Import section whose module name is a lone 0xff byte.
	bad_utf8 << [u8(2), 0x04, 0x01, 0x01, 0xff, 0x00]
	assert decoder_error(bad_utf8).contains('UTF-8')

	mut bad_kind := module_header()
	bad_kind << [u8(7), 0x05, 0x01, 0x01, `f`, 0x09, 0x00]
	assert decoder_error(bad_kind).contains('export kind')

	mut missing_index := module_header()
	missing_index << [u8(7), 0x05, 0x01, 0x01, `f`, 0x00, 0x00]
	assert decoder_error(missing_index).contains('invalid WebAssembly index')

	mut duplicate_export := module_header()
	duplicate_export << [u8(1), 0x04, 0x01, 0x60, 0x00, 0x00]
	duplicate_export << [u8(3), 0x02, 0x01, 0x00]
	duplicate_export << [u8(7), 0x09, 0x02, 0x01, `f`, 0x00, 0x00, 0x01, `f`, 0x00, 0x00]
	duplicate_export << [u8(10), 0x04, 0x01, 0x02, 0x00, 0x0b]
	assert decoder_error(duplicate_export).contains('duplicate export')
}

fn test_load_rejects_inconsistent_code_and_data_counts() {
	mut missing_body := module_header()
	missing_body << [u8(1), 0x04, 0x01, 0x60, 0x00, 0x00]
	missing_body << [u8(3), 0x02, 0x01, 0x00]
	assert decoder_error(missing_body).contains('missing function bodies')

	mut extra_body := module_header()
	extra_body << [u8(1), 0x04, 0x01, 0x60, 0x00, 0x00]
	extra_body << [u8(3), 0x02, 0x01, 0x00]
	extra_body << [u8(10), 0x07, 0x02, 0x02, 0x00, 0x0b, 0x02, 0x00, 0x0b]
	assert decoder_error(extra_body).contains('counts differ')

	mut data_count := module_header()
	data_count << [u8(12), 0x01, 0x01]
	assert decoder_error(data_count).contains('data count mismatch')
}

fn test_load_rejects_segments_without_their_targets() {
	mut element := module_header()
	// Active element segment (flags 0) with no table.
	element << [u8(9), 0x06, 0x01, 0x00, 0x41, 0x00, 0x0b, 0x00]
	assert decoder_error(element).contains('element segment without a table')

	mut data := module_header()
	// Active data segment (flags 0) with no memory.
	data << [u8(11), 0x05, 0x01, 0x00, 0x41, 0x00, 0x0b]
	assert decoder_error(data).contains('data segment without memory')
}

// A global initialiser must match the global's declared type.
fn test_load_rejects_a_mismatched_constant_expression() {
	mut m := wasm.Module{}
	mut init := wasm.ConstExpression{}
	init.i32_const(1)
	m.new_global('g', false, .f32_t, false, init)
	assert decoder_error(m.compile()).contains('constant type mismatch')
}

fn test_signature_of_an_exported_function() ! {
	mut m := wasm.Module{}
	mut f := m.new_function('f', [.i32_t], [.i64_t])
	f.i64_const(0)
	m.commit(f, true)
	mod := load(m.compile())!
	sig := mod.signature('f')!
	assert sig.parameters == [ValueType.i32]
	assert sig.results == [ValueType.i64]

	mod.signature('missing') or {
		assert err.msg().contains('unknown function export')
		return
	}
	assert false
}

fn test_default_host_callback_reports_a_missing_callback() ! {
	mut m := wasm.Module{}
	m.new_function_import('host', 'f', [], [])
	mut run := m.new_function('run', [], [])
	run.call_import('host', 'f')
	m.commit(run, true)
	mod := load(m.compile())!
	mut instance := instantiate(mod, [HostFunction{
		module:    'host'
		name:      'f'
		signature: Signature{}
	}], Config{})!
	instance.call('run', []) or {
		assert err.msg().contains('missing host callback')
		return
	}
	assert false
}

// Covers the numeric signature groups and the reference/table/return
// validation paths with a single well-formed function.
fn test_validate_numeric_reference_and_return_opcodes() ! {
	mut m := wasm.Module{}
	tidx := m.assign_table('t', false, .funcref_t, 1, none)
	mut f := m.new_function('f', [], [])
	f.i32_const(1)
	f.i32_const(2)
	f.eq(.i32_t)
	f.drop()
	f.i64_const(1)
	f.eqz(.i64_t)
	f.drop()
	f.i64_const(1)
	f.i64_const(2)
	f.eq(.i64_t)
	f.drop()
	f.f32_const(1.0)
	f.f32_const(2.0)
	f.eq(.f32_t)
	f.drop()
	f.f64_const(1.0)
	f.f64_const(2.0)
	f.eq(.f64_t)
	f.drop()
	f.i32_const(1)
	f.clz(.i32_t)
	f.drop()
	f.i64_const(1)
	f.clz(.i64_t)
	f.drop()
	f.f32_const(1.0)
	f.abs(.f32_t)
	f.drop()
	f.f64_const(1.0)
	f.abs(.f64_t)
	f.drop()
	f.i32_const(1)
	f.cast(.i32_t, true, .f32_t)
	f.drop()
	f.f32_const(1.0)
	f.cast(.f32_t, true, .i32_t)
	f.drop()
	f.i32_const(1)
	f.i32_const(2)
	f.i32_const(0)
	f.c_select()
	f.drop()
	f.i32_const(0)
	f.table_get(tidx)
	f.ref_is_null(.funcref_t)
	f.drop()
	f.ref_null(.funcref_t)
	f.drop()
	// A block with parameters needs a full type index in its block type.
	f.i32_const(1)
	blk := f.c_block([.i32_t], [.i32_t])
	f.c_end(blk)
	f.drop()
	// An if without else is valid when parameters and results agree.
	f.i32_const(1)
	if_label := f.c_if([], [])
	f.nop()
	f.c_end(if_label)
	m.commit(f, true)

	mut ret := m.new_function('ret', [], [.i32_t])
	ret.i32_const(7)
	ret.c_return()
	m.commit(ret, true)

	mod := load(m.compile())!
	mut instance := instantiate(mod, [], Config{})!
	assert instance.call('ret', [])![0].as_i32() == 7
}

// Runs the encoded rotates, so a wrong opcode fails validation or gives a wrong value.
fn test_rotate_instructions_execute() ! {
	mut m := wasm.Module{}
	mut rotl32 := m.new_function('rotl32', [], [.i32_t])
	rotl32.i32_const(min_i32)
	rotl32.i32_const(1)
	rotl32.rotl(.i32_t)
	m.commit(rotl32, true)
	mut rotr32 := m.new_function('rotr32', [], [.i32_t])
	rotr32.i32_const(1)
	rotr32.i32_const(1)
	rotr32.rotr(.i32_t)
	m.commit(rotr32, true)
	mut rotl64 := m.new_function('rotl64', [], [.i64_t])
	rotl64.i64_const(min_i64)
	rotl64.i64_const(1)
	rotl64.rotl(.i64_t)
	m.commit(rotl64, true)
	mut rotr64 := m.new_function('rotr64', [], [.i64_t])
	rotr64.i64_const(1)
	rotr64.i64_const(1)
	rotr64.rotr(.i64_t)
	m.commit(rotr64, true)

	mod := load(m.compile())!
	mut instance := instantiate(mod, [], Config{})!
	assert instance.call('rotl32', [])![0].as_i32() == 1
	assert instance.call('rotr32', [])![0].as_i32() == min_i32
	assert instance.call('rotl64', [])![0].as_i64() == 1
	assert instance.call('rotr64', [])![0].as_i64() == min_i64
}

fn test_validate_rejects_if_without_else_and_wrong_results() ! {
	mut m := wasm.Module{}
	mut f := m.new_function('f', [], [])
	f.i32_const(1)
	label := f.c_if([], [.i64_t])
	f.i64_const(2)
	f.c_end(label)
	m.commit(f, true)
	assert decoder_error(m.compile()).contains('if without else')
}

// Typed select (0x1c) has no builder method, so the body is raw bytes.
fn test_validate_typed_select() ! {
	valid := raw_single_function([], [u8(0x7f)], [
		u8(0x41),
		1,
		0x41,
		2,
		0x41,
		0,
		0x1c,
		0x01,
		0x7f,
		0x0b,
	])
	mod := load(valid)!
	assert mod.functions[0].stack_size > 0

	// A typed select must name exactly one type.
	invalid := raw_single_function([], [u8(0x7f)], [
		u8(0x41),
		1,
		0x41,
		2,
		0x41,
		0,
		0x1c,
		0x02,
		0x7f,
		0x7f,
		0x0b,
	])
	assert decoder_error(invalid).contains('exactly one type')
}
