## Description

The `wasm` module is a pure V implementation of the WebAssembly bytecode module format,
available in the form of a builder.

It allows users to generate WebAssembly modules in memory.

With the V wasm module, users can create functions, opcodes, and utilize the entire wasm
specification without the need for a large dependency like binaryen. All of this
functionality is available within V itself, making the module a valuable resource for
V developers seeking to build high-performance web applications.

The module is designed to generate a `[]u8`, which can be written to a `.wasm` file
or executed in memory.

Examples are present in `examples/wasm_codegen`.

To load and execute an existing binary, use the pure V
[`wasm.runtime`](runtime/README.md) module or `v run file.wasm`.

```v
import wasm
import os

fn main() {
	mut m := wasm.Module{}
	mut func := m.new_function('add', [.i32_t, .i32_t], [.i32_t])
	{
		func.local_get(0) // | local.get 0
		func.local_get(1) // | local.get 1
		func.add(.i32_t) // | i32.add
	}
	m.commit(func, true) // `export: true`

	mod := m.compile() // []u8

	os.write_file_array('add.wasm', mod)!
}
```

`Module.add_custom_section` appends a custom section with any name and payload.

The `cabi_*` functions compute sizes, alignments and field offsets of Component Model
types in linear memory, as defined by the Canonical ABI:

```v
import wasm

fn main() {
	mut m := wasm.Module{}
	m.add_custom_section('producer', 'my tool'.bytes())
	assert m.compile().len > 8

	// record { id: u8, name: string }
	id_size, id_align := wasm.cabi_primitive_size_align('u8')
	name_size, name_align := wasm.cabi_string_layout()
	offsets, size, align := wasm.cabi_record_layout([
		wasm.CabiField{'id', id_size, id_align},
		wasm.CabiField{'name', name_size, name_align},
	])
	assert offsets == [0, 4]
	assert size == 12
	assert align == 4
}
```

This module does not perform verification of the WebAssembly output.
Use a tool like `wasm-validate` to validate, and `wasm-dis` to show a decompiled form.

## Components

`wrap_core_module` wraps a core module into a WebAssembly component, which hosts like
`wasmtime` can call with typed values. It makes component exports of the exported functions
with numeric parameters and at most one numeric result:

```v
import wasm

fn main() {
	mut m := wasm.Module{}
	mut func := m.new_function('add', [.i32_t, .i32_t], [.i32_t])
	{
		func.local_get(0)
		func.local_get(1)
		func.add(.i32_t)
	}
	m.commit(func, true)
	core := m.compile()

	component := wasm.wrap_core_module(core)
	assert wasm.is_component(component) // it is empty, when `core` is malformed
	// A component without exports ends with the core module.
	assert component#[-core.len..] != core
}
```

- i32 and i64 become `s32` and `s64`.
- The name of an export must be a Component Model label: `add-one`, but not `add_one`.
  Other exports are left out. When none is left, the component has no exports at all.
- Imported functions become component imports like `imp0-wasi-snapshot-preview1-fd-write`.
  They only pass numbers: the host gets pointers, but not the memory that they point to.

`wrap_core_module_strings` lifts chosen exports under another name, with other parameter
names and types, including `string`. See `CabiStringExport`.

These functions leave out the exports that they cannot lift. `wrap_core_module_exports` exports
exactly the functions that it is given, or returns an error. `wit.wrap_component` uses it to wrap
a module for a world of a WIT document.
