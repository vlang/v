module wasm

const i32x2 = [u8(0x7f), 0x7f]
const i32x4 = [u8(0x7f), 0x7f, 0x7f, 0x7f]
const slen_spec = CabiStringExport{
	wit_name:     'slen'
	comp_params:  [u8(0x73)]
	comp_labels:  ['s']
	comp_results: [u8(0x79)]
	core_params:  [u8(0x7f), 0x7f]
	core_results: [u8(0x7f)]
}
const hello_spec = CabiStringExport{
	wit_name:     'hello'
	comp_results: [u8(0x73)]
	core_results: [u8(0x7f)]
}
const sum_spec = CabiStringExport{
	wit_name:     'sum'
	comp_params:  [u8(0x79), 0x79]
	comp_labels:  ['a', 'b']
	comp_results: [u8(0x79)]
	core_params:  [u8(0x7f), 0x7f]
	core_results: [u8(0x7f)]
}

// Pieces of a core module: a type `(i32, i32) -> i32`, a function of the type
// `add_type` with its code, and its export `add`.
const add_type = [u8(0x60), 2, 0x7f, 0x7f, 1, 0x7f]
const add_code = [u8(1), 7, 0, 0x20, 0, 0x20, 1, 0x6a, 0x0b]
const add_export = [u8(1), 3, `a`, `d`, `d`, 0, 0]

fn section(id u8, payload ...[]u8) []u8 {
	mut body := []u8{}
	for p in payload {
		body << p
	}
	mut out := [id]
	write_name(mut out, body.bytestr())
	return out
}

fn core_module(sections ...[]u8) []u8 {
	mut out := core_preamble.clone()
	for s in sections {
		out << s
	}
	return out
}

// add_module exports `add`; `types` come before its type, `extra` are the
// sections between the function and the export section.
fn add_module(n_types u8, types []u8, extra ...[]u8) []u8 {
	mut sections := [section(1, [u8(n_types + 1)], types, add_type), section(3, [
		u8(1),
		n_types,
	])]
	sections << extra
	sections << section(7, add_export)
	sections << section(10, add_code)
	return core_module(...sections)
}

fn add_func(mut m Module, name string, params []u8, results []u8) {
	to_val := fn (t u8) ValType {
		return match t {
			0x7e { ValType.i64_t }
			else { ValType.i32_t }
		}
	}
	mut func := m.new_function(name, params.map(to_val(it)), results.map(to_val(it)))
	for r in results {
		if r == 0x7e {
			func.i64_const(0)
		} else {
			func.i32_const(0)
		}
	}
	m.commit(func, true)
}

// string_module exports `slen`, `hello` and optionally `memory` and an allocator.
fn string_module(memory bool, realloc string) []u8 {
	mut m := Module{}
	if realloc != '' {
		add_func(mut m, realloc, i32x4, [u8(0x7f)])
	}
	add_func(mut m, 'slen', i32x2, [u8(0x7f)])
	add_func(mut m, 'hello', [], [u8(0x7f)])
	if memory {
		m.assign_memory('memory', true, 1, none)
	}
	return m.compile()
}

fn component_payloads(data []u8, id ComponentSection) []CoreReader {
	assert is_component(data)
	mut res := []CoreReader{}
	mut r := CoreReader{
		data: data
		pos:  8
	}
	for !r.at_end() {
		sid := r.byte() or { panic(err) }
		body := r.bytes() or { panic(err) }
		if sid == u8(id) {
			res << CoreReader{
				data: body
			}
		}
	}
	return res
}

fn exported(data []u8) []string {
	mut names := []string{}
	for payload in component_payloads(data, .export_section) {
		mut r := payload
		for _ in 0 .. r.count() or { panic(err) } {
			r.pos++ // plain name
			names << r.name() or { panic(err) }
			r.pos++ // func sort
			r.u32() or { panic(err) }
			r.pos++ // no type
		}
	}
	return names
}

// lift_options returns the options of each lifted function, as the option codes
// (3: memory, 4: realloc). Modules with imports have another canon section.
fn lift_options(data []u8) [][]u8 {
	mut res := [][]u8{}
	mut r := component_payloads(data, .canon_section).last()
	for _ in 0 .. r.count() or { panic(err) } {
		r.pos += 2
		r.u32() or { panic(err) } // core func
		mut opts := []u8{}
		for _ in 0 .. r.count() or { panic(err) } {
			opts << r.byte() or { panic(err) }
			r.u32() or { panic(err) }
		}
		res << opts
		r.u32() or { panic(err) } // type
	}
	return res
}

fn test_wrap_core_module_magic() {
	core := [u8(0), `a`, `s`, `m`, 0x01, 0x00, 0x00, 0x00]
	out := wrap_core_module(core)
	assert is_component(out)
	assert out.len > core.len
}

fn test_wrap_lifts_exported_function() {
	mut m := Module{}
	mut func := m.new_function('add', [.i32_t, .i32_t], [.i32_t])
	{
		func.local_get(0)
		func.local_get(1)
		func.add(.i32_t)
	}
	m.commit(func, true)
	core := m.compile()
	out := wrap_core_module(core)
	assert is_component(out)
	assert out.len > core.len
	assert exported(out) == ['add']
}

fn test_fallback_ends_with_the_core_module() {
	mut m := Module{}
	add_func(mut m, 'add_one', [u8(0x7f)], [u8(0x7f)])
	core := m.compile()
	out := wrap_core_module(core)
	assert out == plain_component(core)
	assert exported(out) == []
	assert out#[-core.len..] == core
	lifted := add_module(0, [])
	assert wrap_core_module(lifted)#[-lifted.len..] != lifted
}

fn test_other_input_gives_an_empty_result() {
	component := wrap_core_module(add_module(0, []))
	for input in [[]u8{}, 'hello world'.bytes(), core_preamble[..7], component_preamble(), component] {
		assert wrap_core_module(input) == []
		assert wrap_core_module_strings(input, {
			'add': sum_spec
		}) == []
	}
}

fn test_truncated_modules() {
	mut m := Module{}
	m.new_function_import('env', 'log', [.i32_t], [])
	add_func(mut m, 'slen', i32x2, [u8(0x7f)])
	m.assign_memory('memory', true, 1, 2)
	core := m.compile()
	// Without the function section and all that follows, a module is complete.
	mut complete := []int{}
	mut r := CoreReader{
		data: core
		pos:  8
	}
	for !r.at_end() && core[r.pos] <= 2 {
		complete << r.pos
		r.pos++
		r.bytes()!
	}
	complete << r.pos
	assert complete.len == 3
	for n in 0 .. core.len {
		out := wrap_core_module(core[..n])
		if n in complete {
			assert out == plain_component(core[..n])
		} else {
			assert out == [], 'truncated to ${n} bytes'
		}
	}
	assert exported(wrap_core_module(core)) == ['slen']
}

fn test_malformed_lengths() {
	huge := [u8(0xff), 0xff, 0xff, 0xff, 0x0f]
	for id in [u8(1), 2, 3, 5, 7, 10] {
		assert wrap_core_module(core_module(section(id, huge))) == []
		assert wrap_core_module(core_module([id], huge)) == []
	}
	for payload in [
		// param count, result count, module name, field name
		[section(1, [u8(1), 0x60], huge)],
		[section(1, [u8(1), 0x60, 0], huge)],
		[section(2, [u8(1)], huge, 'env'.bytes())],
		[section(2, [u8(1), 1, `e`], huge, [u8(0), 0])],
		// LEB128 numbers that are too long or do not fit into 32 bits
		[section(1, [u8(0x80), 0x80, 0x80, 0x80, 0x80, 0])],
		[section(1, [u8(0x80), 0x80, 0x80, 0x80, 0x10])],
		// trailing bytes, an unknown section, type form, value type
		[section(1, [u8(0), 0])],
		[section(14)],
		[section(1, [u8(1), 0x20])],
		[section(1, [u8(1), 0x60, 1, 0x20, 0])],
		// unknown type, function and memory index, function without a body
		[section(3, [u8(1), 0]), section(10, [u8(1), 2, 0, 0x0b])],
		[section(7, [u8(1), 1, `f`, 0, 0])],
		[section(7, [u8(1), 1, `f`, 0], huge)],
		[section(7, [u8(1), 1, `m`, 2, 0])],
		[section(1, [u8(1)], add_type), section(3, [u8(1), 0])],
		// a name that is not UTF-8
		[section(2, [u8(1), 1, 0xff, 0, 0, 0])],
	] {
		assert wrap_core_module(core_module(...payload)) == [], '${payload}'
	}
}

fn test_changed_bytes_do_not_panic() {
	mut core := string_module(true, 'cabi_realloc')
	for i in 0 .. core.len {
		old := core[i]
		for b in [u8(0), 1, 0x60, 0x7f, 0x80, 0xff] {
			core[i] = b
			out := wrap_core_module_strings(core, {
				'slen':  slen_spec
				'hello': hello_spec
			})
			assert out == [] || is_component(out)
		}
		core[i] = old
	}
}

fn test_unsupported_types_fall_back() {
	for types in [
		[u8(0x5f), 1, 0x7f, 0], // struct
		[u8(0x5e), 0x7f, 1], // array
		[u8(0x50), 0, 0x60, 1, 0x7f, 0], // sub
		[u8(0x4e), 2, 0x5f, 1, 0x63, 0, 0, 0x60, 1, 0x63, 0, 0], // rec
		[u8(0x60), 1, 0x63, 0x70, 0], // func with a param (ref null func)
		[u8(0x60), 0, 1, 0x64, 0x70], // func with a result (ref func)
		[u8(0x60), 0, 1, 0x63, 0], // func with a result (ref null 0)
	] {
		core := add_module(1, types)
		assert wrap_core_module(core) == plain_component(core), '${types}'
		assert wrap_core_module(core[..core.len - add_code.len - 2]) == [] // no function bodies
	}
	// Types that the wrapper reads but cannot lift only affect their functions.
	assert exported(wrap_core_module(add_module(1, [u8(0x60), 3, 0x7b, 0x70, 0x6f, 0]))) == [
		'add',
	]
}

fn test_unsupported_imports_fall_back() {
	func_type := [u8(1), 0x60, 0, 0]
	log := [u8(1), `e`, 1, `f`, 0, 0]
	for desc in [
		[u8(1), 0x70, 0, 1], // table funcref
		[u8(1), 0x63, 0x70, 1, 1, 2], // table (ref null func)
		[u8(2), 1, 1, 2], // memory
		[u8(2), 5, 1, 2], // 64-bit memory
		[u8(2), 8, 1, 0], // memory with a page size
		[u8(3), 0x7f, 1], // global
		[u8(3), 0x64, 0x62, 0x80, 0, 0], // global (ref (exact 0))
		[u8(4), 0, 0], // tag
		[u8(5), 0xff], // unknown
	] {
		core := core_module(section(1, func_type), section(2, [u8(2), 1, `e`, 1, `x`], desc, log))
		assert wrap_core_module(core) == plain_component(core), '${desc}'
	}
}

fn test_duplicate_imports_give_an_empty_result() {
	// No component can contain such a module.
	types := section(1, [u8(1), 0x60, 0, 0])
	log := [u8(1), `e`, 1, `f`, 0, 0]
	memory := [u8(1), `e`, 1, `m`, 2, 0, 1]
	assert wrap_core_module(core_module(types, section(2, [u8(2)], log, log))) == []
	assert wrap_core_module(core_module(types, section(2, [u8(2)], memory, memory))) == []
	assert wrap_core_module(core_module(types, section(2, [u8(3)], memory, log, log))) == []
	gc := section(1, [u8(1), 0x5f, 0])
	assert wrap_core_module(core_module(gc, section(2, [u8(3)], memory, log, log))) == []
	// The same field of two modules is not a duplicate.
	two := core_module(types, section(2, [u8(2)], log, [u8(1), `g`, 1, `f`, 0, 0]))
	assert wrap_core_module(two) == plain_component(two)
}

fn test_realloc_adapter_needs_the_canonical_signature() {
	specs := {
		'slen': slen_spec
	}
	mut m := Module{}
	add_func(mut m, 'realloc', [u8(0x7e)], [])
	add_func(mut m, 'slen', i32x2, [u8(0x7f)])
	m.assign_memory('memory', true, 1, none)
	// a `realloc` of the guest API
	assert exported(wrap_core_module_strings(m.compile(), specs)) == ['realloc']
	add_func(mut m, 'cabi_realloc', i32x4, [u8(0x7f)])
	out := wrap_core_module_strings(m.compile(), specs)
	assert exported(out) == ['realloc', 'slen']
	assert lift_options(out) == [[]u8{}, [u8(3), 4]]

	assert exported(wrap_core_module_strings(string_module(true, 'realloc'), specs)) == [
		'slen',
		'hello',
	]
	mut both := Module{}
	add_func(mut both, 'realloc', i32x4, [u8(0x7f)])
	add_func(mut both, 'cabi_realloc', i32x4, [u8(0x7f)])
	assert exported(wrap_core_module(both.compile())) == ['realloc']
}

fn test_options_only_where_needed() {
	out := wrap_core_module(string_module(true, 'cabi_realloc'))
	assert exported(out) == ['slen', 'hello']
	assert lift_options(out) == [[]u8{}, []u8{}]
	strings := wrap_core_module_strings(string_module(true, 'cabi_realloc'), {
		'slen':  slen_spec
		'hello': hello_spec
	})
	assert lift_options(strings) == [[u8(3), 4], [u8(3)]]
}

fn test_string_exports_need_memory_and_realloc() {
	specs := {
		'slen':  slen_spec
		'hello': hello_spec
	}
	assert exported(wrap_core_module_strings(string_module(true, 'cabi_realloc'), specs)) == [
		'slen',
		'hello',
	]
	assert exported(wrap_core_module_strings(string_module(true, ''), specs)) == ['hello']
	assert exported(wrap_core_module_strings(string_module(false, 'cabi_realloc'), specs)) == []
	assert exported(wrap_core_module_strings(string_module(false, ''), specs)) == []
}

fn test_string_memory_must_be_a_plain_32_bit_one() {
	for flags in [u8(0), 1, 3, 4, 8] {
		mut limits := [u8(1), flags, 1]
		if flags & 1 != 0 {
			limits << 1
		}
		if flags & 8 != 0 {
			limits << 0
		}
		core := core_module(section(1, [u8(1), 0x60, 0, 1, 0x7f]), section(3, [u8(1), 0]),
			section(5, limits), section(7, [u8(2), 1, `m`, 2, 0, 5], 'hello'.bytes(), [
				u8(0),
				0,
			]), section(10, [u8(1), 4, 0, 0x41, 0, 0x0b]))
		out := wrap_core_module_strings(core, {
			'hello': hello_spec
		})
		assert exported(out) == if flags < 2 { ['hello'] } else { []string{} }, 'flags ${flags}'
		// a numeric lift does not use the memory
		assert exported(wrap_core_module(core)) == ['hello']
	}
}

fn test_invalid_descriptions_are_skipped() {
	core := add_module(0, [])
	assert exported(wrap_core_module_strings(core, {
		'add': sum_spec
	})) == ['sum']
	for spec in [
		// labels: missing, too many, invalid, duplicates
		CabiStringExport{
			...sum_spec
			comp_labels: ['a']
		},
		CabiStringExport{
			...sum_spec
			comp_labels: ['a', 'b', 'c']
		},
		CabiStringExport{
			...sum_spec
			comp_labels: ['a', 'my_b']
		},
		CabiStringExport{
			...sum_spec
			comp_labels: ['a-b', 'AB']
		},
		// component types that do not lower to the core ones, or are unknown
		CabiStringExport{
			...sum_spec
			comp_params: [u8(0x78), 0x78]
		},
		CabiStringExport{
			...sum_spec
			comp_params: [u8(0x79)]
			comp_labels: ['a']
		},
		CabiStringExport{
			...sum_spec
			comp_params: [u8(0x20), 0x79]
		},
		CabiStringExport{
			...sum_spec
			comp_params: [u8(0x64), 0x79]
		},
		CabiStringExport{
			...sum_spec
			comp_results: [u8(0x78)]
		},
		CabiStringExport{
			...sum_spec
			comp_results: []
		},
		CabiStringExport{
			...sum_spec
			comp_results: [u8(0x79), 0x79]
		},
		// core types that are not the ones of the export
		CabiStringExport{
			...sum_spec
			core_params: [u8(0x7f)]
		},
		CabiStringExport{
			...sum_spec
			core_results: []
		},
		CabiStringExport{
			...sum_spec
			core_params: [u8(0x7e), 0x7e]
			comp_params: [u8(0x78), 0x78]
		},
		CabiStringExport{
			...sum_spec
			wit_name: 'my_sum'
		},
	] {
		// neither as `sum` nor as `add`
		assert exported(wrap_core_module_strings(core, {
			'add': spec
		})) == [], '${spec}'
	}
}
