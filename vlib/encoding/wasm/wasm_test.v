module wasm

import os

const module_prefix = wasm_header()

fn wasm_header() []u8 {
	return [u8(0x00), 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]
}

fn tleb_u32(mut b []u8, v u32) {
	mut val := v
	for {
		byte := u8(val & 0x7F)
		val >>= 7
		if val == 0 {
			b << byte
			break
		}
		b << byte | 0x80
	}
}

fn tname(mut b []u8, s string) {
	tleb_u32(mut b, u32(s.len))
	b << s.bytes()
}

fn tsection(mut b []u8, id u8, payload []u8) {
	b << id
	tleb_u32(mut b, u32(payload.len))
	b << payload
}

// minimal_module builds a realistic module: custom section, two types, a
// function and a memory import, two functions, table/memory/global sections,
// two exports, a start function, one element segment, a data count, two code
// bodies and one data segment. The data count section sits before code, as the
// spec allows.
fn minimal_module() []u8 {
	mut b := wasm_header()
	// custom section "producers" with payload 1, 2, 3
	mut custom := []u8{cap: 13}
	tname(mut custom, 'producers')
	custom << '\x01\x02\x03'.bytes()
	tsection(mut b, 0, custom)
	// type section: two empty function types
	mut types := []u8{cap: 7}
	tleb_u32(mut types, 2)
	types << '\x60\x00\x00\x60\x00\x00'.bytes()
	tsection(mut b, 1, types)
	// imports: env.log (function type 0), env.memory (memory 1..2)
	mut imports := []u8{cap: 26}
	tleb_u32(mut imports, 2)
	tname(mut imports, 'env')
	tname(mut imports, 'log')
	imports << u8(0x00)
	tleb_u32(mut imports, 0)
	tname(mut imports, 'env')
	tname(mut imports, 'memory')
	imports << '\x02\x01'.bytes()
	tleb_u32(mut imports, 1)
	tleb_u32(mut imports, 2)
	tsection(mut b, 2, imports)
	// functions: two defined functions of types 0 and 1
	mut functions := []u8{cap: 3}
	tleb_u32(mut functions, 2)
	tleb_u32(mut functions, 0)
	tleb_u32(mut functions, 1)
	tsection(mut b, 3, functions)
	// table: one funcref table, min 1
	tsection(mut b, 4, [u8(0x01), 0x70, 0x00, 0x01])
	// memory: one memory, min 1
	tsection(mut b, 5, [u8(0x01), 0x00, 0x01])
	// global: one immutable i32 with an init expression
	tsection(mut b, 6, [u8(0x01), 0x7F, 0x00, 0x41, 0x00, 0x0B])
	// exports: "run" (function 1), "mem" (memory 1)
	mut exports := []u8{cap: 13}
	tleb_u32(mut exports, 2)
	tname(mut exports, 'run')
	exports << u8(0x00)
	tleb_u32(mut exports, 1)
	tname(mut exports, 'mem')
	exports << u8(0x02)
	tleb_u32(mut exports, 1)
	tsection(mut b, 7, exports)
	// start function 1
	tsection(mut b, 8, [u8(0x01)])
	// one active element segment
	tsection(mut b, 9, [u8(0x01), 0x00, 0x41, 0x00, 0x0B, 0x01, 0x01])
	// data count says one data segment
	tsection(mut b, 12, [u8(0x01)])
	// two code bodies
	mut code := []u8{cap: 9}
	tleb_u32(mut code, 2)
	tleb_u32(mut code, 4)
	code << '\x00\x41\x2a\x0b'.bytes()
	tleb_u32(mut code, 2)
	code << '\x00\x0b'.bytes()
	tsection(mut b, 10, code)
	// one active data segment "abc"
	tsection(mut b, 11, [u8(0x01), 0x00, 0x41, 0x00, 0x0B, 0x03, `a`, `b`, `c`])
	return b
}

fn assert_bad(data []u8) {
	if _ := parse_bytes(data) {
		assert false, 'malformed module must error'
	}
}

fn test_empty_module() {
	m := parse_bytes(module_prefix)!
	assert m.type_count == 0
	assert m.imports.len == 0
	assert m.function_types.len == 0
	assert m.exports.len == 0
	assert m.start == none
	assert m.data_count == none
	assert m.code.len == 0
	assert m.custom_sections.len == 0
	assert m.function_count() == 0
}

fn test_minimal_module() {
	m := parse_bytes(minimal_module())!
	assert m.type_count == 2
	assert m.imports.len == 2
	assert m.imports[0].module_name == 'env'
	assert m.imports[0].field_name == 'log'
	assert m.imports[0].kind == .function
	assert m.imports[0].type_index == ?u32(0)
	assert m.imports[1].module_name == 'env'
	assert m.imports[1].field_name == 'memory'
	assert m.imports[1].kind == .memory
	assert m.imports[1].type_index == none
	assert m.function_types.len == 2
	assert m.function_types[0] == 0
	assert m.function_types[1] == 1
	assert m.table_count == 1
	assert m.memory_count == 1
	assert m.global_count == 1
	assert m.exports.len == 2
	assert m.exports[0].name == 'run'
	assert m.exports[0].kind == .function
	assert m.exports[0].index == 1
	assert m.exports[1].name == 'mem'
	assert m.exports[1].kind == .memory
	assert m.exports[1].index == 1
	assert m.start == ?u32(1)
	assert m.element_count == 1
	assert m.data_count == ?u32(1)
	assert m.data_segment_count == 1
	assert m.code.len == 2
	assert m.code[0].size == 4
	assert m.code[0].body == [u8(0x00), 0x41, 0x2A, 0x0B]
	assert m.code[1].size == 2
	assert m.code[1].body == [u8(0x00), 0x0B]
	assert m.custom_sections.len == 1
	assert m.custom_sections[0].name == 'producers'
	assert m.custom_sections[0].data == [u8(1), 2, 3]
	assert m.function_count() == 3
	assert m.import_count(.function) == 1
	assert m.import_count(.memory) == 1
	assert m.import_count(.global) == 0
}

fn test_export_lookup() {
	m := parse_bytes(minimal_module())!
	if e := m.export('run') {
		assert e.kind == .function
		assert e.index == 1
	} else {
		assert false, 'run export missing'
	}
	assert m.export('missing') == none
}

fn test_custom_sections_may_repeat() {
	mut b := module_buffer(8)
	mut name := []u8{cap: 2}
	for s in ['a', 'b']! {
		name.clear()
		tname(mut name, s)
		tsection(mut b, 0, name)
	}
	m := parse_bytes(b)!
	assert m.custom_sections.len == 2
	assert m.custom_sections[0].name == 'a'
	assert m.custom_sections[1].name == 'b'
	assert m.custom_sections[1].data.len == 0
}

fn test_parse_file() {
	path := os.join_path(os.temp_dir(), 'v_wasm_parser_${os.getpid()}.wasm')
	os.write_file_array(path, minimal_module())!
	m := parse_file(path)!
	assert m.type_count == 2
	assert m.code.len == 2
	os.rm(path)!
}

fn test_rejects_bad_header() {
	assert_bad([]u8{})
	assert_bad([u8(0x00), 0x61, 0x73])
	assert_bad([u8(0x01), 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00])
	assert_bad([u8(0x00), 0x61, 0x73, 0x6D, 0x02, 0x00, 0x00, 0x00])
	assert_bad(module_prefix[..7])
}

fn module_buffer(extra int) []u8 {
	mut b := []u8{cap: module_prefix.len + extra}
	b << module_prefix
	return b
}

fn single_section_module(id u8, payload []u8) []u8 {
	// These small sections have a one-byte ID and a one-byte LEB128 size.
	mut b := module_buffer(2 + payload.len)
	tsection(mut b, id, payload)
	return b
}

fn test_rejects_truncated_section_header() {
	mut b := module_buffer(1)
	b << u8(0x01)
	assert_bad(b)
}

fn test_rejects_section_past_eof() {
	mut b := module_buffer(3)
	b << '\x01\x05\x00'.bytes()
	assert_bad(b)
}

fn test_rejects_duplicate_and_out_of_order_sections() {
	empty_vector := [u8(0x00)]
	mut dup := module_buffer(6)
	tsection(mut dup, 1, empty_vector)
	tsection(mut dup, 1, empty_vector)
	assert_bad(dup)
	mut out_of_order := module_buffer(6)
	tsection(mut out_of_order, 7, empty_vector)
	tsection(mut out_of_order, 1, empty_vector)
	assert_bad(out_of_order)
	mut late_data_count := module_buffer(6)
	tsection(mut late_data_count, 10, empty_vector)
	tsection(mut late_data_count, 12, empty_vector)
	assert_bad(late_data_count)
}

fn test_rejects_leb_overflow() {
	mut section_size := module_buffer(6)
	section_size << '\x01\x80\x80\x80\x80\x10'.bytes()
	assert_bad(section_size)
	assert_bad(single_section_module(1, [u8(0x80), 0x80, 0x80, 0x80, 0x10]))
}

fn test_rejects_invalid_utf8_name() {
	assert_bad(single_section_module(0, [u8(0x02), 0xC3, 0x28]))
}

fn test_rejects_name_past_section() {
	assert_bad(single_section_module(0, [u8(0x05), `a`]))
}

fn test_rejects_missing_custom_name() {
	assert_bad(single_section_module(0, []))
}

fn test_rejects_trailing_garbage() {
	mut trailing := minimal_module()
	trailing << u8(0xff) // unknown section ID
	assert_bad(trailing)
	trailing[trailing.len - 1] = 0x01 // type section missing its size
	assert_bad(trailing)
	mut empty_section := module_buffer(2)
	empty_section << '\x01\x00'.bytes()
	assert_bad(empty_section) // type section without a count
}

fn test_rejects_count_larger_than_payload() {
	assert_bad(single_section_module(1, [u8(0x05)]))
}

// Reserve space for a code section after the type and function sections.
fn module_with_function(code_size int) []u8 {
	mut b := module_buffer(7 + code_size)
	b << '\x01\x01\x01'.bytes() // type section, count 1
	b << '\x03\x02\x01\x00'.bytes() // one function of type 0
	return b
}

fn test_rejects_function_code_mismatch() {
	mut b := module_with_function(3)
	assert_bad(b) // missing code section
	b << '\x0a\x01\x00'.bytes() // code section with zero bodies
	assert_bad(b)
}

fn test_rejects_body_size_past_section() {
	mut b := module_with_function(5)
	b << '\x0a\x03\x01\x05\x00'.bytes() // one body claims five bytes, only one follows
	assert_bad(b)
}

fn test_rejects_data_count_mismatch() {
	mut b := module_buffer(6)
	b << '\x0c\x01\x02'.bytes() // data count declares two segments
	b << '\x0b\x01\x01'.bytes() // data section declares one
	assert_bad(b)
}

fn test_rejects_out_of_range_indices() {
	mut export_payload := []u8{cap: 5}
	tleb_u32(mut export_payload, 1)
	tname(mut export_payload, 'f')
	export_payload << u8(0x00)
	tleb_u32(mut export_payload, 0)
	assert_bad(single_section_module(7, export_payload))
	mut start := module_buffer(3)
	start << '\x08\x01\x00'.bytes() // start function 0 without a function section
	assert_bad(start)
	mut func_type := module_with_function(0)
	func_type[func_type.len - 1] = 5 // only type 0 is declared
	assert_bad(func_type)
}

// import_only wraps a single import descriptor in a module.
fn import_only(desc string) []u8 {
	prefix := '\x01\x01m\x01f' // one import with module name m and field name f
	payload_len := prefix.len + desc.len
	mut b := module_buffer(2 + payload_len)
	b << u8(2) // import section
	tleb_u32(mut b, u32(payload_len))
	b << prefix.bytes()
	b << desc.bytes()
	return b
}

fn test_rejects_bad_import_descriptors() {
	assert_bad(import_only('\x09')) // unknown kind
	assert_bad(import_only('\x00\x00')) // function type without a type section
	assert_bad(import_only('\x01\x00\x00')) // bad table reference type
	assert_bad(import_only('\x02\x09')) // unsupported memory limits
	assert_bad(import_only('\x02\x01\x05\x03')) // max below min
	assert_bad(import_only('\x03\x00\x00')) // bad global value type
	assert_bad(import_only('\x03\x7f\x02')) // bad global mutability
}

fn test_rejects_trailing_bytes_in_sections() {
	payload := [u8(0x00), 0x00]
	assert_bad(single_section_module(8, payload))
	assert_bad(single_section_module(7, payload))
	assert_bad(single_section_module(2, payload))
	assert_bad(single_section_module(12, payload))
}

fn test_rejects_duplicate_export_name() {
	mut b := module_buffer(16)
	tsection(mut b, 5, [u8(0x01), 0x00, 0x01])
	mut exports := []u8{cap: 9}
	tleb_u32(mut exports, 2)
	tname(mut exports, 'm')
	exports << u8(0x02)
	tleb_u32(mut exports, 0)
	tname(mut exports, 'm')
	exports << u8(0x02)
	tleb_u32(mut exports, 0)
	tsection(mut b, 7, exports)
	assert_bad(b)
}
