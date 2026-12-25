module wasm

// Whole-module byte tests for the `compile` branches that the modules in
// tests/ do not reach: global imports, memories and tables without a maximum,
// tables and globals in the export section, element segments on a non-zero
// table, data segments, and the start section.
//
// Every expected array is derived from the WebAssembly binary format
// (https://webassembly.github.io/spec/core/binary/modules.html) and written as
// the exact bytes a conforming encoder must produce, so a green assertion
// pins the encoding rather than the current output.

fn empty_module() Module {
	return Module{
		functions: map[string]Function{}
	}
}

fn section_module() Module {
	return Module{
		buf: []u8{cap: 8}
	}
}

// u32 is unsigned leb128: seven payload bits per byte, low group first.
fn test_u32_leb128_boundaries() {
	mut mod := section_module()
	mod.u32(624485)
	// 624485 = 0x98765 -> 0xE5 0x8E 0x26.
	assert mod.buf == [u8(0xe5), 0x8e, 0x26]

	mod.buf.clear()
	mod.u32(0xffff_ffff)
	// The largest u32 fits in five bytes, the last holding four bits.
	assert mod.buf == [u8(0xff), 0xff, 0xff, 0xff, 0x0f]

	mod.buf.clear()
	mod.u32(16384)
	assert mod.buf == [u8(0x80), 0x80, 0x01]
}

// Signed leb128 must keep the sign bit of the last payload group, which forces
// an extra byte for positive values whose top payload bit is set.
fn test_signed_leb128_boundaries() {
	mut func := Function{
		code: []u8{cap: 16}
	}

	func.i32_const(127)
	assert func.code == [u8(0x41), 0xff, 0x00]

	func.code.clear()
	func.i32_const(64)
	assert func.code == [u8(0x41), 0xc0, 0x00]

	func.code.clear()
	func.i32_const(-64)
	// -64 needs no padding: the single payload byte already has the sign bit.
	assert func.code == [u8(0x41), 0x40]

	func.code.clear()
	func.i32_const(-65)
	assert func.code == [u8(0x41), 0xbf, 0x7f]

	func.code.clear()
	func.i32_const(2147483647)
	assert func.code == [u8(0x41), 0xff, 0xff, 0xff, 0xff, 0x07]

	func.code.clear()
	func.i32_const(-2147483648)
	assert func.code == [u8(0x41), 0x80, 0x80, 0x80, 0x80, 0x78]

	func.code.clear()
	func.i64_const(-123456)
	assert func.code == [u8(0x42), 0xc0, 0xbb, 0x78]

	func.code.clear()
	func.i64_const(9223372036854775807)
	assert func.code == [u8(0x42), 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x00]

	func.code.clear()
	func.i64_const(-9223372036854775808)
	assert func.code == [u8(0x42), 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x7f]
}

// patch_len inserts the length before a payload that is already written, and
// the length itself can need more than one leb128 byte.
fn test_patch_len_with_a_two_byte_length() {
	mut mod := empty_module()
	mod.buf << []u8{len: 130, init: 7}
	mod.patch_len(0)
	assert mod.buf[0] == 0x82
	assert mod.buf[1] == 0x01
	assert mod.buf.len == 132
}

fn test_compile_global_import_section() {
	mut mod := empty_module()
	mod.new_global_import('env', 'g', .i32_t, true)
	out := mod.compile()
	assert out == [
		u8(0x00),
		0x61,
		0x73,
		0x6d,
		0x01,
		0x00,
		0x00,
		0x00,
		// import section: one global import with a mutable i32 type.
		0x02,
		0x0a,
		0x01,
		0x03,
		0x65,
		0x6e,
		0x76,
		0x01,
		0x67,
		0x03,
		0x7f,
		0x01,
		// the export section is always emitted, empty here.
		0x07,
		0x01,
		0x00,
	]
}

fn test_compile_table_without_maximum_is_exported() {
	mut mod := empty_module()
	mod.assign_table('tbl', true, .funcref_t, 2, none)
	out := mod.compile()
	assert out == [
		u8(0x00),
		0x61,
		0x73,
		0x6d,
		0x01,
		0x00,
		0x00,
		0x00,
		// table section: one funcref table, limits flag 0 (no maximum), min 2.
		0x04,
		0x04,
		0x01,
		0x70,
		0x00,
		0x02,
		// export section: "tbl" refers to table 0.
		0x07,
		0x07,
		0x01,
		0x03,
		0x74,
		0x62,
		0x6c,
		0x01,
		0x00,
	]
}

fn test_compile_memory_without_maximum() {
	mut mod := empty_module()
	mod.assign_memory('mem', false, 1, none)
	out := mod.compile()
	assert out == [
		u8(0x00),
		0x61,
		0x73,
		0x6d,
		0x01,
		0x00,
		0x00,
		0x00,
		// memory section: one memory, limits flag 0, minimum one page.
		0x05,
		0x03,
		0x01,
		0x00,
		0x01,
		0x07,
		0x01,
		0x00,
	]
}

// A global initialised with `ref.func` leaves a hole in the constant
// expression that is filled with the resolved function index at compile time.
fn test_compile_global_init_patch_and_exports() {
	mut mod := empty_module()
	mut func := mod.new_function('f', [], [])
	func.export_name('renamed')
	mod.commit(func, true)

	mut init := ConstExpression{}
	init.ref_func('f')
	mod.new_global('g', true, .funcref_t, false, init)

	out := mod.compile()
	assert out == [
		u8(0x00),
		0x61,
		0x73,
		0x6d,
		0x01,
		0x00,
		0x00,
		0x00,
		// type section: () -> ().
		0x01,
		0x04,
		0x01,
		0x60,
		0x00,
		0x00,
		// function section: one function of type 0.
		0x03,
		0x02,
		0x01,
		0x00,
		// global section: funcref, immutable, ref.func 0, end.
		0x06,
		0x06,
		0x01,
		0x70,
		0x00,
		0xd2,
		0x00,
		0x0b,
		// export section: "renamed" is function 0, "g" is global 0.
		0x07,
		0x0f,
		0x02,
		0x07,
		0x72,
		0x65,
		0x6e,
		0x61,
		0x6d,
		0x65,
		0x64,
		0x00,
		0x00,
		0x01,
		0x67,
		0x03,
		0x00,
		// code section: one body with no locals and an empty instruction list.
		0x0a,
		0x04,
		0x01,
		0x02,
		0x00,
		0x0b,
	]
}

// An imported function referenced from a global initialiser is resolved to
// its import index.
fn test_compile_global_init_with_import_patch() {
	mut mod := empty_module()
	mod.new_function_import('env', 'imp', [], [])

	mut init := ConstExpression{}
	init.ref_func_import('env', 'imp')
	mod.new_global('g', false, .funcref_t, false, init)

	out := mod.compile()
	assert out == [
		u8(0x00),
		0x61,
		0x73,
		0x6d,
		0x01,
		0x00,
		0x00,
		0x00,
		0x01,
		0x04,
		0x01,
		0x60,
		0x00,
		0x00,
		// import section: "env.imp" is function 0 of type 0.
		0x02,
		0x0b,
		0x01,
		0x03,
		0x65,
		0x6e,
		0x76,
		0x03,
		0x69,
		0x6d,
		0x70,
		0x00,
		0x00,
		// global section: the patch resolves to import 0.
		0x06,
		0x06,
		0x01,
		0x70,
		0x00,
		0xd2,
		0x00,
		0x0b,
		0x07,
		0x01,
		0x00,
	]
}

fn test_compile_element_on_second_table_and_start() {
	mut mod := empty_module()
	mod.assign_table('t0', false, .funcref_t, 1, none)
	mod.assign_table('t1', false, .funcref_t, 1, ?u32(2))

	mut func := mod.new_function('f', [], [])
	mod.commit(func, false)

	mod.new_active_element(1, 3, ['f'])
	mod.assign_start('f')

	out := mod.compile()
	assert out == [
		u8(0x00),
		0x61,
		0x73,
		0x6d,
		0x01,
		0x00,
		0x00,
		0x00,
		0x01,
		0x04,
		0x01,
		0x60,
		0x00,
		0x00,
		0x03,
		0x02,
		0x01,
		0x00,
		// table section: t0 has no maximum, t1 has min 1 and max 2.
		0x04,
		0x08,
		0x02,
		0x70,
		0x00,
		0x01,
		0x70,
		0x01,
		0x01,
		0x02,
		0x07,
		0x01,
		0x00,
		// start section: function 0.
		0x08,
		0x01,
		0x00,
		// element section: active segment on table 1 at offset 3 holding func 0.
		0x09,
		0x09,
		0x01,
		0x02,
		0x01,
		0x41,
		0x03,
		0x0b,
		0x00,
		0x01,
		0x00,
		0x0a,
		0x04,
		0x01,
		0x02,
		0x00,
		0x0b,
	]
}

fn test_compile_data_segments_and_data_count() {
	mut mod := empty_module()
	mod.assign_memory('mem', false, 1, none)
	mod.new_data_segment('d0', 8, [u8(0xaa)])
	mod.new_passive_data_segment('d1', [u8(0xbb), 0xcc])

	out := mod.compile()
	assert out == [
		u8(0x00),
		0x61,
		0x73,
		0x6d,
		0x01,
		0x00,
		0x00,
		0x00,
		0x05,
		0x03,
		0x01,
		0x00,
		0x01,
		0x07,
		0x01,
		0x00,
		// data count section: two segments.
		0x0c,
		0x01,
		0x02,
		// data section: an active segment at offset 8 and a passive one.
		0x0b,
		0x0b,
		0x02,
		0x00,
		0x41,
		0x08,
		0x0b,
		0x01,
		0xaa,
		0x01,
		0x02,
		0xbb,
		0xcc,
	]
}

// NOTE: `compile` panics for a start function or a called function that does
// not exist, and V tests cannot catch a panic, so those branches stay untested.
