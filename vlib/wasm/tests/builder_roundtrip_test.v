module main

import wasm

// Section ids of the WebAssembly binary format.
const custom_section = u8(0)
const import_section = u8(2)
const table_section = u8(4)
const memory_section = u8(5)
const export_section = u8(7)
const start_section = u8(8)
const code_section = u8(10)
const data_section = u8(11)
const data_count_section = u8(12)

struct Reader {
mut:
	data []u8
	pos  int
}

fn (mut r Reader) byte() u8 {
	b := r.data[r.pos]
	r.pos++
	return b
}

fn (mut r Reader) uleb() int {
	mut n := 0
	mut shift := 0
	for {
		b := r.byte()
		n |= (int(b) & 0x7f) << shift
		shift += 7
		if b & 0x80 == 0 {
			break
		}
	}
	return n
}

fn (mut r Reader) raw(n int) []u8 {
	out := r.data[r.pos..r.pos + n].clone()
	r.pos += n
	return out
}

fn (mut r Reader) name() string {
	n := r.uleb()
	return r.raw(n).bytestr()
}

fn (r &Reader) done() bool {
	return r.pos == r.data.len
}

struct Section {
	id   u8
	body []u8
}

// split_sections checks the module header and returns all sections in order.
fn split_sections(b []u8) []Section {
	assert b[..8] == [u8(0x00), 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00]
	mut r := Reader{ data: b, pos: 8 }
	mut sections := []Section{}
	for !r.done() {
		id := r.byte()
		size := r.uleb()
		sections << Section{ id: id, body: r.raw(size) }
	}
	return sections
}

fn section_ids(b []u8) []u8 {
	return split_sections(b).map(it.id)
}

// section_reader returns a reader for the only section with the given id.
fn section_reader(b []u8, id u8) Reader {
	found := split_sections(b).filter(it.id == id)
	assert found.len == 1, 'expected one section ${id}'
	return Reader{ data: found[0].body }
}

// custom_section_reader returns a reader for the payload of a custom section.
fn custom_section_reader(b []u8, name string) ?Reader {
	for section in split_sections(b) {
		if section.id == custom_section {
			mut r := Reader{ data: section.body }
			if r.name() == name {
				return r
			}
		}
	}
	return none
}

struct Instruction {
	op   u8
	args []int
}

// function_instructions decodes the body of a defined function up to its final `end`.
// It knows only the instructions which the tests below emit.
fn function_instructions(b []u8, index int) []Instruction {
	mut code := section_reader(b, code_section)
	count := code.uleb()
	assert index < count
	for _ in 0 .. index {
		size := code.uleb()
		code.raw(size)
	}
	size := code.uleb()
	mut r := Reader{ data: code.raw(size) }
	for _ in 0 .. r.uleb() {
		r.uleb()
		r.byte()
	}
	mut out := []Instruction{}
	for {
		op := r.byte()
		match op {
			0x0b {
				break
			}
			// drop, i32.add
			0x1a, 0x6a {
				out << Instruction{ op: op }
			}
			// call_indirect: type index, table index
			0x11 {
				typeidx := r.uleb()
				tableidx := r.uleb()
				out << Instruction{ op: op, args: [typeidx, tableidx] }
			}
			// local.get, table.get, table.set, i32.const (small and positive), ref.func
			0x20, 0x25, 0x26, 0x41, 0xd2 {
				out << Instruction{ op: op, args: [r.uleb()] }
			}
			// ref.null: heap type
			0xd0 {
				out << Instruction{ op: op, args: [int(r.byte())] }
			}
			else {
				assert false, 'unexpected op ${op:02x}'
			}
		}
	}
	assert r.done(), 'trailing bytes after the function body'
	return out
}

fn test_memory_and_start_sections() ! {
	mut m := wasm.Module{}
	m.assign_memory('memory', true, 1, none)
	mut func := m.new_function('_start', [], [])
	{
		func.i32_const(0)
		func.drop()
	}
	m.commit(func, true)
	m.assign_start('_start')
	m.new_data_segment(none, 0, [u8(65), 66, 67])
	b := m.compile()
	validate(b)!
	ids := section_ids(b)
	assert memory_section in ids
	assert export_section in ids
	assert start_section in ids
	assert data_section in ids
}

fn test_table_and_element() ! {
	mut m := wasm.Module{}
	tidx := m.assign_table('t', false, .funcref_t, 1, none)
	mut func := m.new_function('f', [], [])
	{
		func.ref_null(.funcref_t)
		func.drop()
	}
	m.commit(func, true)
	m.new_active_element(tidx, 0, ['f'])
	b := m.compile()
	validate(b)!
	ids := section_ids(b)
	assert table_section in ids
	assert u8(9) in ids, 'element section'
}

fn test_import_section() ! {
	mut m := wasm.Module{}
	m.new_function_import('env', 'log', [.i32_t], [])
	mut func := m.new_function('main', [], [])
	{
		func.i32_const(42)
		func.call_import('env', 'log')
	}
	m.commit(func, true)
	b := m.compile()
	validate(b)!
	mut r := section_reader(b, import_section)
	assert r.uleb() == 1
	assert r.name() == 'env'
	assert r.name() == 'log'
}

fn test_custom_section_roundtrip() ! {
	mut m := wasm.Module{}
	mut func := m.new_function('f', [], [])
	{
		func.nop()
	}
	m.commit(func, false)
	m.add_custom_section('test', [u8(1), 2, 3])
	m.add_custom_section('empty', [])
	b := m.compile()
	validate(b)!
	mut r := custom_section_reader(b, 'test') or { panic('no custom section `test`') }
	assert r.raw(3) == [u8(1), 2, 3]
	assert r.done()
	empty := custom_section_reader(b, 'empty') or { panic('no custom section `empty`') }
	assert empty.done()
}

fn test_call_indirect_type_index() ! {
	mut m := wasm.Module{}
	// Take type index 0, so that the type and table indices below differ.
	m.new_functype(wasm.FuncType{ parameters: [], results: [] })
	ft := m.new_functype(wasm.FuncType{ parameters: [.i32_t, .i32_t], results: [.i32_t] })
	mut callee := m.new_function('add', [.i32_t, .i32_t], [.i32_t])
	{
		callee.local_get(0)
		callee.local_get(1)
		callee.add(.i32_t)
	}
	m.commit(callee, true)
	tidx := m.assign_table('t', false, .funcref_t, 1, none)
	m.new_active_element(tidx, 0, ['add'])
	mut caller := m.new_function('call_it', [.i32_t, .i32_t], [.i32_t])
	{
		caller.local_get(0)
		caller.local_get(1)
		caller.i32_const(0)
		caller.call_indirect(ft, tidx)
	}
	m.commit(caller, true)
	b := m.compile()
	validate(b)!
	assert int(ft) != int(tidx)
	assert function_instructions(b, 1) == [
		Instruction{0x20, [0]},
		Instruction{0x20, [1]},
		Instruction{0x41, [0]},
		Instruction{0x11, [int(ft), int(tidx)]},
	]
}

fn test_ref_table_ops_roundtrip() ! {
	mut m := wasm.Module{}
	tidx := m.assign_table('t', false, .funcref_t, 2, none)
	mut f := m.new_function('f', [], [])
	{
		f.ref_null(.funcref_t)
		f.drop()
		f.ref_func('f')
		f.drop()
		f.i32_const(1)
		f.ref_null(.funcref_t)
		f.table_set(tidx)
		f.i32_const(1)
		f.table_get(tidx)
		f.drop()
	}
	m.commit(f, true)
	b := m.compile()
	validate(b)!
	assert function_instructions(b, 0) == [
		Instruction{0xd0, [0x70]},
		Instruction{0x1a, []},
		Instruction{0xd2, [0]},
		Instruction{0x1a, []},
		Instruction{0x41, [1]},
		Instruction{0xd0, [0x70]},
		Instruction{0x26, [int(tidx)]},
		Instruction{0x41, [1]},
		Instruction{0x25, [int(tidx)]},
		Instruction{0x1a, []},
	]
}

fn test_data_count_two_segments() ! {
	mut m := wasm.Module{}
	m.assign_memory('memory', true, 1, none)
	m.new_data_segment(none, 0, [u8(9), 9, 9])
	m.new_data_segment(none, 16, [u8(7), 7])
	b := m.compile()
	validate(b)!
	mut count := section_reader(b, data_count_section)
	assert count.uleb() == 2, 'data count section must report two segments'
	mut data := section_reader(b, data_section)
	assert data.uleb() == 2
	// segment 0: active, `i32.const 0`, `end`, 3 bytes
	assert data.raw(4) == [u8(0x00), 0x41, 0, 0x0b]
	assert data.uleb() == 3
	assert data.raw(3) == [u8(9), 9, 9]
	// segment 1: active, `i32.const 16`, `end`, 2 bytes
	assert data.raw(4) == [u8(0x00), 0x41, 16, 0x0b]
	assert data.uleb() == 2
	assert data.raw(2) == [u8(7), 7]
	assert data.done()
}

fn test_name_section_roundtrip() ! {
	mut m := wasm.Module{}
	m.enable_debug('testmod')
	mut func := m.new_function('named_fn', [.i32_t], [.i32_t])
	{
		func.local_get(0)
	}
	m.commit(func, true)
	b := m.compile()
	validate(b)!
	mut r := custom_section_reader(b, 'name') or { panic('no name section') }
	mut module_name := ''
	mut function_names := []string{}
	for !r.done() {
		id := r.byte()
		size := r.uleb()
		mut sub := Reader{ data: r.raw(size) }
		if id == 0 {
			module_name = sub.name()
		} else if id == 1 {
			for _ in 0 .. sub.uleb() {
				sub.uleb()
				function_names << sub.name()
			}
		}
	}
	assert module_name == 'testmod'
	assert function_names == ['named_fn']
}
