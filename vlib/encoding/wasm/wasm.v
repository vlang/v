module wasm

import os
import encoding.leb128
import encoding.utf8

// SectionKind identifies a core WebAssembly section by its binary id.
pub enum SectionKind {
	custom     = 0
	types      = 1
	imports    = 2
	functions  = 3
	tables     = 4
	memories   = 5
	globals    = 6
	exports    = 7
	start      = 8
	elements   = 9
	code       = 10
	data       = 11
	data_count = 12
}

// ExternalKind is the kind of definition an import or export refers to.
pub enum ExternalKind {
	function
	table
	memory
	global
}

// CustomSection is a custom section: a UTF-8 name followed by its raw payload.
pub struct CustomSection {
pub:
	name string
	data []u8
}

// Import describes one import entry.
pub struct Import {
pub:
	module_name string
	field_name  string
	kind        ExternalKind
	// type_index is the referenced type for function imports.
	type_index ?u32
}

// Export describes one export entry.
pub struct Export {
pub:
	name  string
	kind  ExternalKind
	index u32
}

// FunctionBody is one entry of the code section: the declared body size and
// the raw body bytes (locals and instructions, not decoded).
pub struct FunctionBody {
pub:
	size u32
	body []u8
}

// Module is a parsed WebAssembly core module (version 1). It describes binary
// structure only; nothing in it is executed. Sections whose entries are not
// decoded expose their entry count, while imports, exports, function type
// indices and code bodies are kept in full.
pub struct Module {
pub mut:
	type_count         u32
	imports            []Import
	function_types     []u32
	table_count        u32
	memory_count       u32
	global_count       u32
	exports            []Export
	start              ?u32
	element_count      u32
	data_count         ?u32
	code               []FunctionBody
	data_segment_count u32
	custom_sections    []CustomSection
}

// parse_file reads and parses the WebAssembly file at path.
pub fn parse_file(path string) !&Module {
	return parse_bytes(os.read_bytes(path)!)
}

// parse_bytes parses one in-memory WebAssembly binary module.
pub fn parse_bytes(data []u8) !&Module {
	mut r := Reader{
		data: data
	}
	if r.remaining() < 4 {
		return error('wasm: truncated magic')
	}
	magic := r.read_bytes(4)!
	if magic[0] != 0x00 || magic[1] != 0x61 || magic[2] != 0x73 || magic[3] != 0x6D {
		return error('wasm: bad magic, not a WebAssembly module')
	}
	if r.remaining() < 4 {
		return error('wasm: truncated version')
	}
	version := r.read_u32_le()!
	if version != 1 {
		return error('wasm: unsupported version ${version}, expected 1')
	}
	mut m := &Module{}
	mut seen := []bool{len: 13}
	mut last_rank := -1
	for r.remaining() > 0 {
		id := r.read_u8()!
		size := r.read_u32()!
		if u64(size) > u64(r.remaining()) {
			return error('wasm: section ${id} size ${size} exceeds the ${r.remaining()} remaining bytes')
		}
		payload := r.read_bytes(int(size))!
		kind := section_kind(id)!
		if kind != .custom {
			if seen[int(id)] {
				return error('wasm: duplicate ${kind} section')
			}
			seen[int(id)] = true
			rank := section_rank(kind)
			if rank <= last_rank {
				return error('wasm: ${kind} section is out of order')
			}
			last_rank = rank
		}
		mut sr := Reader{
			data: payload
		}
		match kind {
			.custom { m.parse_custom(mut sr)! }
			.types { m.parse_types(mut sr)! }
			.imports { m.parse_imports(mut sr)! }
			.functions { m.parse_functions(mut sr)! }
			.tables { m.table_count = parse_count(mut sr, 'table')! }
			.memories { m.memory_count = parse_count(mut sr, 'memory')! }
			.globals { m.global_count = parse_count(mut sr, 'global')! }
			.exports { m.parse_exports(mut sr)! }
			.start { m.parse_start(mut sr)! }
			.elements { m.element_count = parse_count(mut sr, 'element')! }
			.code { m.parse_code(mut sr)! }
			.data { m.data_segment_count = parse_count(mut sr, 'data segment')! }
			.data_count { m.parse_data_count(mut sr)! }
		}
	}
	m.check()!
	return m
}

// export returns the export named name, or none when there is no such export.
pub fn (m &Module) export(name string) ?Export {
	for e in m.exports {
		if e.name == name {
			return e
		}
	}
	return none
}

// import_count returns how many imports of kind the module declares.
pub fn (m &Module) import_count(kind ExternalKind) int {
	mut n := 0
	for imp in m.imports {
		if imp.kind == kind {
			n++
		}
	}
	return n
}

// function_count returns the number of functions, imported and defined.
pub fn (m &Module) function_count() int {
	return m.import_count(.function) + m.function_types.len
}

// parse_custom reads a custom section's name and keeps the remaining payload.
fn (mut m Module) parse_custom(mut r Reader) ! {
	name := r.read_name()!
	rest := r.remaining()
	m.custom_sections << CustomSection{
		name: name
		data: r.read_bytes(rest)!
	}
}

// parse_types reads the type section count. Type entries are not decoded.
fn (mut m Module) parse_types(mut r Reader) ! {
	count := r.read_u32()!
	check_vec_count(count, r.remaining(), 'type')!
	m.type_count = count
}

// parse_imports reads every import entry, including its descriptor so that the
// next entry starts at the right offset.
fn (mut m Module) parse_imports(mut r Reader) ! {
	count := r.read_u32()!
	check_vec_count(count, r.remaining(), 'import')!
	for _ in 0 .. int(count) {
		module_name := r.read_name()!
		field_name := r.read_name()!
		kind := read_external_kind(mut r)!
		mut type_index := ?u32(none)
		match kind {
			.function {
				idx := r.read_u32()!
				if idx >= m.type_count {
					return error('wasm: import function type index ${idx} out of range')
				}
				type_index = ?u32(idx)
			}
			.table {
				read_table_type(mut r)!
			}
			.memory {
				read_limits(mut r)!
			}
			.global {
				read_global_type(mut r)!
			}
		}
		m.imports << Import{
			module_name: module_name
			field_name:  field_name
			kind:        kind
			type_index:  type_index
		}
	}
	if r.remaining() != 0 {
		return error('wasm: trailing bytes in import section')
	}
}

// parse_functions reads the type index of every defined function.
fn (mut m Module) parse_functions(mut r Reader) ! {
	count := r.read_u32()!
	check_vec_count(count, r.remaining(), 'function')!
	for _ in 0 .. int(count) {
		type_index := r.read_u32()!
		if type_index >= m.type_count {
			return error('wasm: function type index ${type_index} out of range')
		}
		m.function_types << type_index
	}
	if r.remaining() != 0 {
		return error('wasm: trailing bytes in function section')
	}
}

// parse_exports reads every export entry.
fn (mut m Module) parse_exports(mut r Reader) ! {
	count := r.read_u32()!
	check_vec_count(count, r.remaining(), 'export')!
	for _ in 0 .. int(count) {
		name := r.read_name()!
		kind := read_external_kind(mut r)!
		index := r.read_u32()!
		m.exports << Export{
			name:  name
			kind:  kind
			index: index
		}
	}
	if r.remaining() != 0 {
		return error('wasm: trailing bytes in export section')
	}
}

// parse_start reads the start function index.
fn (mut m Module) parse_start(mut r Reader) ! {
	index := r.read_u32()!
	if r.remaining() != 0 {
		return error('wasm: trailing bytes in start section')
	}
	m.start = ?u32(index)
}

// parse_code reads every function body size and keeps the raw body bytes.
fn (mut m Module) parse_code(mut r Reader) ! {
	count := r.read_u32()!
	if count != u32(m.function_types.len) {
		return error('wasm: code section has ${count} bodies for ${m.function_types.len} functions')
	}
	check_vec_count(count, r.remaining(), 'code body')!
	for _ in 0 .. int(count) {
		size := r.read_u32()!
		if u64(size) > u64(r.remaining()) {
			return error('wasm: function body size ${size} exceeds the ${r.remaining()} remaining bytes')
		}
		body := r.read_bytes(int(size))!
		m.code << FunctionBody{
			size: size
			body: body
		}
	}
	if r.remaining() != 0 {
		return error('wasm: trailing bytes in code section')
	}
}

// parse_data_count reads the data count section.
fn (mut m Module) parse_data_count(mut r Reader) ! {
	count := r.read_u32()!
	if r.remaining() != 0 {
		return error('wasm: trailing bytes in data count section')
	}
	m.data_count = ?u32(count)
}

// check cross-validates counts and index spaces that are cheap to verify.
fn (m &Module) check() ! {
	if m.function_types.len != m.code.len {
		return error('wasm: ${m.function_types.len} functions but ${m.code.len} code bodies')
	}
	if count := m.data_count {
		if count != m.data_segment_count {
			return error('wasm: data count ${count} does not match ${m.data_segment_count} data segments')
		}
	}
	functions := u32(m.function_count())
	tables := u32(m.import_count(.table)) + m.table_count
	memories := u32(m.import_count(.memory)) + m.memory_count
	globals := u32(m.import_count(.global)) + m.global_count
	mut names := map[string]bool{}
	for e in m.exports {
		if e.name in names {
			return error('wasm: duplicate export name "${e.name}"')
		}
		names[e.name] = true
		limit := match e.kind {
			.function { functions }
			.table { tables }
			.memory { memories }
			.global { globals }
		}
		if e.index >= limit {
			return error('wasm: export "${e.name}" index ${e.index} out of range')
		}
	}
	if start := m.start {
		if start >= functions {
			return error('wasm: start function index ${start} out of range')
		}
	}
}

// parse_count reads a vector count and rejects one that cannot fit in the
// remaining payload. It is used for sections whose entries are not decoded.
fn parse_count(mut r Reader, what string) !u32 {
	count := r.read_u32()!
	check_vec_count(count, r.remaining(), what)!
	return count
}

// check_vec_count rejects a vector count larger than the bytes left, since
// every entry occupies at least one byte.
fn check_vec_count(count u32, remaining int, what string) ! {
	if u64(count) > u64(remaining) {
		return error('wasm: ${what} count ${count} exceeds the section payload')
	}
}

// section_kind maps a section id to its kind.
fn section_kind(id u8) !SectionKind {
	match id {
		0 { return .custom }
		1 { return .types }
		2 { return .imports }
		3 { return .functions }
		4 { return .tables }
		5 { return .memories }
		6 { return .globals }
		7 { return .exports }
		8 { return .start }
		9 { return .elements }
		10 { return .code }
		11 { return .data }
		12 { return .data_count }
		else { return error('wasm: unknown section id ${id}') }
	}
}

// section_rank returns kind's position in the required section order. The data
// count section ranks between element and code, which is the spec's exception
// to increasing section ids.
fn section_rank(kind SectionKind) int {
	return match kind {
		.custom { -1 }
		.types { 0 }
		.imports { 1 }
		.functions { 2 }
		.tables { 3 }
		.memories { 4 }
		.globals { 5 }
		.exports { 6 }
		.start { 7 }
		.elements { 8 }
		.data_count { 9 }
		.code { 10 }
		.data { 11 }
	}
}

// read_external_kind reads an import or export kind byte.
fn read_external_kind(mut r Reader) !ExternalKind {
	b := r.read_u8()!
	match b {
		0 { return .function }
		1 { return .table }
		2 { return .memory }
		3 { return .global }
		else { return error('wasm: invalid external kind ${b}') }
	}
}

// read_value_type reads and validates one value type byte.
fn read_value_type(mut r Reader) ! {
	b := r.read_u8()!
	match b {
		0x7F, 0x7E, 0x7D, 0x7C, 0x7B, 0x70, 0x6F {}
		else { return error('wasm: invalid value type ${b}') }
	}
}

// read_limits reads a limits descriptor (min, optionally max).
fn read_limits(mut r Reader) ! {
	flags := r.read_u8()!
	match flags {
		0 {
			r.read_u32()!
		}
		1 {
			min := r.read_u32()!
			max := r.read_u32()!
			if max < min {
				return error('wasm: limits maximum ${max} is smaller than minimum ${min}')
			}
		}
		else {
			return error('wasm: unsupported limits flags ${flags}')
		}
	}
}

// read_table_type reads a table descriptor (reference type and limits).
fn read_table_type(mut r Reader) ! {
	reftype := r.read_u8()!
	if reftype != 0x70 && reftype != 0x6F {
		return error('wasm: invalid reference type ${reftype}')
	}
	read_limits(mut r)!
}

// read_global_type reads a global descriptor (value type and mutability).
fn read_global_type(mut r Reader) ! {
	read_value_type(mut r)!
	mutability := r.read_u8()!
	if mutability > 1 {
		return error('wasm: invalid global mutability ${mutability}')
	}
}

// Reader is a bounds-checked cursor over a byte slice.
struct Reader {
	data []u8
mut:
	pos int
}

// remaining returns how many bytes are left.
fn (r &Reader) remaining() int {
	return r.data.len - r.pos
}

// read_u8 reads one byte.
fn (mut r Reader) read_u8() !u8 {
	if r.pos >= r.data.len {
		return error('wasm: unexpected end of input')
	}
	b := r.data[r.pos]
	r.pos++
	return b
}

// read_bytes reads n bytes as a view into the input.
fn (mut r Reader) read_bytes(n int) ![]u8 {
	if n < 0 || n > r.remaining() {
		return error('wasm: unexpected end of input')
	}
	b := r.data[r.pos..r.pos + n].clone()
	r.pos += n
	return b
}

// read_u32 reads an unsigned LEB128 u32.
fn (mut r Reader) read_u32() !u32 {
	value, n := leb128.decode_u32(r.data[r.pos..])
	if n == 0 {
		return error('wasm: truncated LEB128 u32')
	}
	if n < 0 {
		return error('wasm: LEB128 u32 overflow')
	}
	r.pos += n
	return value
}

// read_u32_le reads a fixed little-endian u32.
fn (mut r Reader) read_u32_le() !u32 {
	if r.remaining() < 4 {
		return error('wasm: truncated u32')
	}
	pos := r.pos
	r.pos += 4
	return u32(r.data[pos]) | u32(r.data[pos + 1]) << 8 | u32(r.data[pos + 2]) << 16 | u32(r.data[pos + 3]) << 24
}

// read_name reads a length-prefixed UTF-8 name.
fn (mut r Reader) read_name() !string {
	len := r.read_u32()!
	if u64(len) > u64(r.remaining()) {
		return error('wasm: name length ${len} exceeds the ${r.remaining()} remaining bytes')
	}
	name := r.read_bytes(int(len))!.bytestr()
	if !utf8.validate_str(name) {
		return error('wasm: name is not valid UTF-8')
	}
	return name
}
