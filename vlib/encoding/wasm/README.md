# encoding.wasm

`parse_file(path)!` and `parse_bytes(data)!` parse a WebAssembly core module in binary
form (magic `\0asm`, version 1). The parser reads structure only; it never executes a
module and never decodes instructions.

`Module` exposes:

- `custom_sections`: each custom section's UTF-8 name and raw payload
- `type_count`, `table_count`, `memory_count`, `global_count`, `element_count`
- `imports`: module name, field name, kind and, for functions, the type index
- `function_types`: the type index of every defined function
- `exports`: name, kind and index, plus the optional `start` function index
- `data_count`: the optional data count section, and `data_segment_count`
- `code`: each function body's declared size and raw body bytes

`module.export(name)` finds an export by name, `module.import_count(kind)` counts
imports of one kind, and `module.function_count()` counts imported and defined functions.

```v
import encoding.wasm

// section frames a payload shorter than 128 bytes (a one-byte LEB128 size).
fn section(id u8, payload []u8) []u8 {
	mut b := [id]
	b << u8(payload.len)
	b << payload
	return b
}

fn main() {
	mut data := [u8(0x00), 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00] // \0asm, version 1
	data << section(0, [u8(0x02), `h`, `i`]) // custom section "hi"
	data << section(1, [u8(0x01), 0x60, 0x00, 0x00]) // one () -> () type
	data << section(3, [u8(0x01), 0x00]) // one function of type 0
	data << section(7, [u8(0x01), 0x01, `f`, 0x00, 0x00]) // export "f" as function 0
	data << section(10, [u8(0x01), 0x02, 0x00, 0x0B]) // one empty function body
	module := wasm.parse_bytes(data) or { panic(err) }
	println(module.custom_sections[0].name) // hi
	if e := module.export('f') {
		println('${e.kind} ${e.index}')
	}
}
```

The parser rejects bad magic or version, unknown section ids, duplicate or out-of-order
sections, sections past the end of the file, LEB128 overflow, names that are not valid
UTF-8 or exceed their section, out-of-range export, start and type indices, duplicate
export names, mismatched function/code counts, mismatched data counts, and trailing
bytes inside fully decoded sections (import, function, export, start, code, data count).

Custom sections may repeat anywhere. Every other section appears at most once, in
increasing id order, except that the data count section (id 12) may sit before the code
section, as the spec allows.

Sections whose entries are not decoded (type, table, memory, global, element, data) are
bounded by the declared section size and expose only their entry count; their payloads
are not inspected further. The parser does not validate types against operators, and it
does not interpret the bytes of function bodies.