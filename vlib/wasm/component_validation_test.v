import os
import wasm

// The components of this test are checked with `wasm-tools` and `wasmtime`, as
// far as they are installed.

const tfolder = os.join_path(os.vtmp_dir(), 'wasm_component_validation_${os.getpid()}')
const wasm_tools = os.find_abs_path_of_executable('wasm-tools') or { '' }
const wasmtime = os.find_abs_path_of_executable('wasmtime') or { '' }

fn testsuite_begin() {
	os.mkdir_all(tfolder)!
	if wasm_tools == '' && wasmtime == '' {
		eprintln('> neither wasm-tools nor wasmtime found, checking only the sections')
	}
}

fn testsuite_end() {
	os.rmdir_all(tfolder) or {}
}

fn add_functions(mut m wasm.Module) {
	mut add := m.new_function('add', [.i32_t, .i32_t], [.i32_t])
	{
		add.local_get(0)
		add.local_get(1)
		add.add(.i32_t)
	}
	m.commit(add, true)
	mut mix := m.new_function('mix-all', [.i64_t, .f32_t, .f64_t], [])
	m.commit(mix, true)
}

fn add_string_functions(mut m wasm.Module) map[string]wasm.CabiStringExport {
	m.assign_memory('memory', true, 1, none)
	m.new_data_segment(none, 8, [u8(16), 0, 0, 0, 2, 0, 0, 0, `h`, `i`])
	mut realloc := m.new_function('cabi_realloc', [.i32_t, .i32_t, .i32_t, .i32_t], [
		.i32_t,
	])
	realloc.i32_const(1024)
	m.commit(realloc, true)
	mut slen := m.new_function('str_len', [.i32_t, .i32_t], [.i32_t])
	slen.local_get(1)
	m.commit(slen, true)
	mut hello := m.new_function('hello', [], [.i32_t])
	hello.i32_const(8)
	m.commit(hello, true)
	return {
		'str_len': wasm.CabiStringExport{
			wit_name:     'str-len'
			comp_params:  [u8(0x73)]
			comp_labels:  ['s']
			comp_results: [u8(0x79)]
			core_params:  [u8(0x7f), 0x7f]
			core_results: [u8(0x7f)]
		}
		'hello':   wasm.CabiStringExport{
			wit_name:     'hello'
			comp_results: [u8(0x73)]
			core_results: [u8(0x7f)]
		}
	}
}

// section_ids returns the ids of the sections, which must fill `data` exactly.
fn section_ids(data []u8) []u8 {
	mut ids := []u8{}
	mut pos := 8
	for pos < data.len {
		ids << data[pos]
		pos++
		mut size := 0
		for shift := 0; true; shift += 7 {
			b := data[pos]
			pos++
			size |= int(b & 0x7f) << shift
			if b < 0x80 {
				break
			}
		}
		pos += size
	}
	assert pos == data.len
	return ids
}

fn check(name string, component []u8, ids []u8) {
	assert wasm.is_component(component), name
	assert section_ids(component) == ids, name
	file := os.join_path(tfolder, '${name}.wasm')
	os.write_file_array(file, component) or { panic(err) }
	if wasm_tools != '' {
		res := os.exec([wasm_tools, 'validate', file])
		assert res.exit_code == 0, '${name}: ${res.output}'
	}
	if wasmtime != '' {
		res := os.exec([wasmtime, 'compile', '-o', '${file}.cwasm', file])
		assert res.exit_code == 0, '${name}: ${res.output}'
	}
}

// The sections: type 7, core module 1, import 10, canon 8 (lowered imports),
// core instance 2, alias 6, canon 8 (lifted exports), export 11.

fn test_numeric_exports() {
	mut m := wasm.Module{}
	add_functions(mut m)
	check('numeric', wasm.wrap_core_module(m.compile()), [u8(7), 1, 2, 6, 8, 11])
}

fn test_strings() {
	mut m := wasm.Module{}
	specs := add_string_functions(mut m)
	add_functions(mut m)
	core := m.compile()
	check('strings', wasm.wrap_core_module_strings(core, specs), [u8(7), 1, 2, 6, 8, 11])
	// the same module without descriptions: `hello` returns a number
	check('no_specs', wasm.wrap_core_module(core), [u8(7), 1, 2, 6, 8, 11])
}

fn test_imports() {
	mut m := wasm.Module{}
	m.new_function_import('wasi_snapshot_preview1', 'fd_write',
		[.i32_t, .i32_t, .i32_t, .i32_t], [.i32_t])
	m.new_function_import('env', '2d.log', [.i64_t], [])
	m.new_function_import('wasi_snapshot_preview1', 'proc_exit', [.i32_t], [])
	m.new_function_import('', '', [], [.f64_t])
	specs := add_string_functions(mut m)
	add_functions(mut m)
	check('imports', wasm.wrap_core_module_strings(m.compile(), specs), [u8(7), 1, 10, 8, 2, 6,
		8, 11])
}

fn test_realloc_without_memory() {
	mut m := wasm.Module{}
	mut realloc := m.new_function('cabi_realloc', [.i32_t, .i32_t, .i32_t, .i32_t], [
		.i32_t,
	])
	realloc.i32_const(0)
	m.commit(realloc, true)
	add_functions(mut m)
	check('realloc', wasm.wrap_core_module(m.compile()), [u8(7), 1, 2, 6, 8, 11])
}

fn test_plain_fallback() {
	mut empty := wasm.Module{}
	check('empty', wasm.wrap_core_module(empty.compile()), [u8(1)])
	mut m := wasm.Module{}
	m.new_global_import('env', 'g', .i32_t, false)
	add_functions(mut m)
	check('global_import', wasm.wrap_core_module(m.compile()), [u8(1)])
}

fn test_listed_exports() {
	mut m := wasm.Module{}
	m.new_function_import('env', 'log', [.i32_t], [])
	specs := add_string_functions(mut m)
	add_functions(mut m)
	core := m.compile()
	component := wasm.wrap_core_module_exports(core, specs.values())!
	check('listed', component, [u8(7), 1, 10, 8, 2, 6, 8, 11])
	// `add` and `mix-all` are not listed. Otherwise the output is the same.
	mut only_strings := wasm.Module{}
	only_strings.new_function_import('env', 'log', [.i32_t], [])
	add_string_functions(mut only_strings)
	expected := wasm.wrap_core_module_strings(only_strings.compile(), specs)
	assert component#[-150..] == expected#[-150..]
	check('none_listed', wasm.wrap_core_module_exports(core, [])!, [u8(7), 1, 10, 8, 2, 6, 8, 11])

	hello := specs['hello']
	for message, exports in {
		'does not export a function': [wasm.CabiStringExport{
			wit_name: 'missing'
		}]
		'needs the core signature':   [wasm.CabiStringExport{
			wit_name: 'hello'
		}]
		'is invalid or not unique':   [hello, hello]
		'type is not supported':      [wasm.CabiStringExport{
			wit_name:     'hello'
			comp_results: [u8(0x64)]
		}]
	} {
		wasm.wrap_core_module_exports(core, exports) or {
			assert err.msg().contains(message)
			continue
		}
		assert false, message
	}
}
