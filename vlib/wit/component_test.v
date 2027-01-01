module wit

import os
import wasm

const wasm_tools = os.find_abs_path_of_executable('wasm-tools') or { '' }
const tfolder = os.join_path(os.vtmp_dir(), 'wit_component_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir_all(tfolder)!
	if wasm_tools == '' {
		eprintln('> wasm-tools not found, checking only the decoded exports')
	}
}

fn testsuite_end() {
	os.rmdir_all(tfolder) or {}
}

struct CompReader {
	data []u8
mut:
	pos int
}

fn (mut r CompReader) byte() u8 {
	r.pos++
	return r.data[r.pos - 1]
}

fn (mut r CompReader) uleb() int {
	mut n := 0
	for shift := 0; true; shift += 7 {
		b := r.byte()
		n |= (int(b) & 0x7f) << shift
		if b < 0x80 {
			break
		}
	}
	return n
}

fn (mut r CompReader) bytes() []u8 {
	size := r.uleb()
	r.pos += size
	return r.data[r.pos - size..r.pos]
}

const type_names = {
	u8(0x7f): 'bool'
	0x7e:     's8'
	0x7d:     'u8'
	0x7c:     's16'
	0x7b:     'u16'
	0x7a:     's32'
	0x79:     'u32'
	0x78:     's64'
	0x77:     'u64'
	0x76:     'f32'
	0x75:     'f64'
	0x74:     'char'
	0x73:     'string'
}

// component_exports decodes the exports of a component like `f: func(x: u32) -> u32`.
// Imports and lifted functions use the types in order, so the index of a function is also
// the index of its type.
fn component_exports(component []u8) []string {
	mut types := []string{}
	mut exports := []string{}
	mut r := CompReader{
		data: component
		pos:  8
	}
	for r.pos < component.len {
		id := r.byte()
		mut sec := CompReader{
			data: r.bytes()
		}
		if id == 7 {
			for _ in 0 .. sec.uleb() {
				assert sec.byte() == 0x40
				mut params := []string{}
				for _ in 0 .. sec.uleb() {
					label := sec.bytes().bytestr()
					params << '${label}: ${type_names[sec.byte()]}'
				}
				result := if sec.byte() == 0 { ' -> ' + type_names[sec.byte()] } else { '' }
				if result == '' {
					assert sec.byte() == 0
				}
				types << 'func(${params.join(', ')})${result}'
			}
		} else if id == 11 {
			for _ in 0 .. sec.uleb() {
				assert sec.byte() == 0 // plain name
				name := sec.bytes().bytestr()
				assert sec.byte() == 1 // function
				exports << '${name}: ${types[sec.uleb()]}'
				assert sec.byte() == 0 // no explicit type
			}
		}
	}
	return exports
}

const i32_ = wasm.ValType.i32_t
const i64_ = wasm.ValType.i64_t

fn add_func(mut m wasm.Module, name string, params []wasm.ValType, results []wasm.ValType) {
	mut f := m.new_function(name, params, results)
	f.unreachable()
	m.commit(f, true)
}

// guest returns a module that looks like the output of `v -b wasm -d wasm_cabi`: the
// function `name` with a memory, the allocator and the internal exports of V.
fn guest(name string, params []wasm.ValType, results []wasm.ValType) wasm.Module {
	mut m := wasm.Module{}
	m.assign_memory('memory', true, 1, none)
	add_func(mut m, 'cabi_realloc', [i32_, i32_, i32_, i32_], [i32_])
	add_func(mut m, '__v_alloc', [i32_], [i32_])
	add_func(mut m, '__v_free', [i32_], [])
	add_func(mut m, '_start', [], [])
	add_func(mut m, 'main', [], [])
	add_func(mut m, name, params, results)
	return m
}

// check wraps `m` for the world `w` and compares all exports of the component. If
// `wasm-tools` is installed, it validates the component and compares it with the WIT.
fn check(mut m wasm.Module, src string, expected []string) ! {
	component := wrap_component(m.compile(), parse(src)!, 'w')!
	assert component_exports(component) == expected
	if wasm_tools == '' {
		return
	}
	wasm_file := os.join_path(tfolder, 'component.wasm')
	wit_file := os.join_path(tfolder, 'world.wit')
	os.write_file_array(wasm_file, component)!
	os.write_file(wit_file, src)!
	for args in [['validate', wasm_file],
		['component', 'targets', '--world', 'w', wit_file, wasm_file]] {
		mut command := [wasm_tools]
		command << args
		res := os.exec(command)
		assert res.exit_code == 0, '${args}: ${res.output}\n${src}'
	}
}

fn check_error(mut m wasm.Module, src string, expected []string) ! {
	wrap_component(m.compile(), parse(src)!, 'w') or {
		assert err is WitError
		for part in expected {
			assert err.msg().contains(part), '${err.msg()}\n${src}'
		}
		return
	}
	assert false, 'expected an error with ${expected}\n${src}'
}

fn test_names_and_types() {
	expected := ['add-one: func(x: u32) -> u32']
	src := 'package a:b; world w { export add-one: func(x: u32) -> u32; }'
	mut underscore := guest('add_one', [i32_], [i32_])
	check(mut underscore, src, expected)!
	mut exact := guest('add-one', [i32_], [i32_])
	check(mut exact, src, expected)!
	// The exact name has priority.
	mut both := guest('add_one', [i64_], [])
	add_func(mut both, 'add-one', [i32_], [i32_])
	check(mut both, src, expected)!
}

fn test_every_primitive_type() {
	for name, core in {
		'bool': i32_
		's8':   i32_
		'u8':   i32_
		's16':  i32_
		'u16':  i32_
		's32':  i32_
		'u32':  i32_
		'char': i32_
		's64':  i64_
		'u64':  i64_
		'f32':  wasm.ValType.f32_t
		'f64':  wasm.ValType.f64_t
	} {
		mut m := guest('f', [core, core], [core])
		check(mut m, 'package a:b; world w { export f: func(a: ${name}, b: ${name}) -> ${name}; }', [
			'f: func(a: ${name}, b: ${name}) -> ${name}',
		])!
	}
	mut text := guest('f', [i32_, i32_, i64_], [i32_])
	check(mut text, 'package a:b; world w { export f: func(s: string, n: u64) -> string; }', [
		'f: func(s: string, n: u64) -> string',
	])!
}

fn test_flat_parameter_limit() {
	for names, core_params in {
		'u32':    1
		'string': 2
	} {
		limit := 16 / core_params
		params := []string{len: limit + 1, init: 'p${index}: ${names}'}
		mut fits := guest('f', []wasm.ValType{len: 16, init: wasm.ValType.i32_t}, [])
		signature := params[..limit].join(', ')
		check(mut fits, 'package a:b; world w { export f: func(${signature}); }', [
			'f: func(${signature})',
		])!
		mut too_many := guest('f', []wasm.ValType{len: 16 + core_params, init: wasm.ValType.i32_t}, [])
		check_error(mut too_many, 'package a:b; world w { export f: func(${params.join(', ')}); }', [
			'`f`',
			'${16 + core_params} core values',
		])!
	}
}

fn test_types_are_resolved_by_scope() {
	// `num` of the first interface is not the one of the world.
	mut m := guest('f', [i64_, i32_, i32_, i32_], [i32_])
	check(mut m, 'package a:b;
interface other { type num = string; enum local { x } record name { x: u8 } }
interface base { type num = u64; type name = string; }
interface t { use base.{num as n, name}; type num = n; type text = name; }
world w {
	use t.{num as count, text};
	type num = u8;
	type local = num;
	export f: func(c: count, t: text, n: local) -> num;
}', [
		'f: func(c: u64, t: string, n: u8) -> u8',
	])!
}

fn test_unsupported_functions() {
	mut m := guest('f', [i32_], [i32_])
	for t in ['e', 'fl', 'r', 'v', 'res', 'alias', 'list<u8>', 'list<u8, 1>', 'option<u8>',
		'result<_, string>', 'result', 'tuple<u8>', 'own<res>', 'borrow<res>', 'map<u8, u8>',
		'future<u8>', 'stream', 'error-context', 'external'] {
		types := 'package a:b;
world w {
	use x:y/z.{external};
	enum e { a, b }
	flags fl { a, b }
	record r { a: u32 }
	variant v { a, b(u32) }
	resource res;
	type alias = e;
'
		check_error(mut m, types + 'export f: func(x: ${t}) -> u32; }', [
			'error_unsupported',
			'`${t}`',
			'parameter `x` of `f`',
		])!
		if !t.starts_with('borrow') {
			check_error(mut m, types + 'export f: func(x: u32) -> ${t}; }', [
				'error_unsupported',
				'result type `${t}` of `f`',
			])!
		}
	}
	check_error(mut m, 'package a:b; world w { export f: async func(x: u32) -> u32; }', [
		'error_unsupported',
		'async function `f`',
	])!
}

fn test_unsupported_worlds() {
	mut m := guest('f', [i32_], [i32_])
	f := 'f: func(x: u32) -> u32;'
	for item, expected in {
		'export api;':                  'the export of the interface `api`'
		'export x: interface { ${f} }': 'the export of the interface `x`'
		'import log: func(x: u32);':    'the import `log`'
		'import api;':                  'the import `api`'
		'import c:d/e@1.0.0;':          'the import `c:d/e@1.0.0`'
		'include base;':                '`include base`'
	} {
		check_error(mut m, 'package a:b;
interface api { ${f} }
world base { export g: func(); }
world w { export ${f} ${item} }', [
			'error_unsupported',
			expected,
		])!
	}
}

fn test_core_functions_that_do_not_match() {
	src := 'package a:b; world w { export get-it: func(x: u32) -> u32; }'
	mut missing := guest('getit', [i32_], [i32_])
	check_error(mut missing, src, ['`get-it`', 'does not export a function'])!
	mut other_type := guest('get_it', [i64_], [i32_])
	check_error(mut other_type, src, ['`get-it`', '(i32) -> (i32)', '`get_it` has `(i64) -> (i32)`'])!
	mut no_result := guest('get_it', [i32_], [])
	check_error(mut no_result, src, ['`get-it`', '`get_it` has `(i32) -> ()`'])!
	// One function is enough to make the contract wrong.
	check_error(mut no_result, 'package a:b; world w { export main: func(); export g: func(); }', [
		'`g`',
	])!

	mut no_memory := wasm.Module{}
	add_func(mut no_memory, 'f', [], [i32_])
	check_error(mut no_memory, 'package a:b; world w { export f: func() -> string; }', [
		'`f`',
		'memory',
	])!
	mut no_realloc := wasm.Module{}
	no_realloc.assign_memory('memory', true, 1, none)
	add_func(mut no_realloc, 'f', [i32_, i32_], [])
	check_error(mut no_realloc, 'package a:b; world w { export f: func(s: string); }', [
		'`f`',
		'cabi_realloc',
	])!
	// Names that differ only in hyphens are the same name for components.
	mut similar := guest('a_b', [], [])
	add_func(mut similar, 'ab', [], [])
	check_error(mut similar, 'package a:b; world w { export a-b: func(); export ab: func(); }', [
		'`ab`',
		'not unique',
	])!
}

fn test_world_selection() {
	mut m := guest('f', [], [])
	core := m.compile()
	one := parse('package a:b; world w { export f: func(); }')!
	assert component_exports(wrap_component(core, one, '')!) == ['f: func()']
	two := parse('package a:b; world w { export f: func(); } world v { export main: func(); }')!
	assert component_exports(wrap_component(core, two, 'v')!) == ['main: func()']
	for name, doc in {
		'':  two
		'x': two
	} {
		wrap_component(core, doc, name) or {
			assert err.msg().contains('error_unknown_world')
			continue
		}
		assert false
	}
	check(mut m, 'package a:b; world w {}', [])!
}

fn test_invalid_input() {
	doc := parse('package a:b; world w { export f: func(); }')!
	for core in [[]u8{}, 'not wasm'.bytes(), wasm.component_preamble()] {
		wrap_component(core, doc, 'w') or {
			assert err.msg().contains('invalid core module')
			continue
		}
		assert false
	}
	mut m := guest('f', [], [])
	check_error(mut m, 'package a:b; world w { export f: func(x: missing); }', [
		'error_unknown_type',
	])!
}

fn test_core_imports() {
	src := 'package a:b; world w { export f: func(); }'
	mut m := wasm.Module{}
	m.new_function_import('wasi_snapshot_preview1', 'fd_write', [i32_, i32_, i32_, i32_], [i32_])
	add_func(mut m, 'f', [], [])
	component := wrap_component(m.compile(), parse(src)!, '')!
	assert component_exports(component) == ['f: func()']
	assert component.bytestr().contains('imp0-wasi-snapshot-preview1-fd-write')

	mut reference := wasm.Module{}
	reference.new_function_import('env', 'g', [wasm.ValType.externref_t], [])
	add_func(mut reference, 'f', [], [])
	check_error(mut reference, src, ['`env.g`'])!
	mut global := wasm.Module{}
	global.new_global_import('env', 'g', .i32_t, false)
	add_func(mut global, 'f', [], [])
	check_error(mut global, src, ['imports other than functions'])!
}
