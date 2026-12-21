module runtime

import encoding.leb128
import wasm
import math.bits
import math
import os
import v.cmdexec

fn test_builder_add_and_instance_isolation() ! {
	mut m := wasm.Module{}
	mut f := m.new_function('add', [.i32_t, .i32_t], [.i32_t])
	f.local_get(0)
	f.local_get(1)
	f.add(.i32_t)
	m.commit(f, true)
	mut bytes := m.compile()
	mod := load(bytes)!
	bytes.clear()
	mut instance := instantiate(mod, [], Config{})!
	assert instance.call('add', [Value.i32(20), Value.i32(22)])![0].as_i32() == 42
	assert instance.call('add', [Value.i32(0x7fffffff), Value.i32(1)])![0].as_i32() == -2147483648
	instance.call('add', [Value.i64(1), Value.i32(2)]) or {
		assert err.msg().contains('type mismatch')
		return
	}
	assert false
}

fn test_loop_and_recursive_calls() ! {
	mut m := wasm.Module{}
	mut f := m.new_function('sum', [.i32_t], [.i32_t])
	sum := f.new_local(.i32_t)
	done := f.c_block([], [])
	loop := f.c_loop([], [])
	f.local_get(0)
	f.eqz(.i32_t)
	f.c_br_if(done)
	f.local_get(sum)
	f.local_get(0)
	f.add(.i32_t)
	f.local_set(sum)
	f.local_get(0)
	f.i32_const(1)
	f.sub(.i32_t)
	f.local_set(0)
	f.c_br(loop)
	f.c_end(loop)
	f.c_end(done)
	f.local_get(sum)
	m.commit(f, true)
	mut rec := m.new_function('fac', [.i64_t], [.i64_t])
	rec.local_get(0)
	rec.eqz(.i64_t)
	cond := rec.c_if([], [.i64_t])
	rec.i64_const(1)
	rec.c_else(cond)
	rec.local_get(0)
	rec.local_get(0)
	rec.i64_const(1)
	rec.sub(.i64_t)
	rec.call('fac')
	rec.mul(.i64_t)
	rec.c_end(cond)
	m.commit(rec, true)
	mod := load(m.compile())!
	mut instance := instantiate(mod, [], Config{})!
	assert instance.call('sum', [Value.i32(1000)])![0].as_i32() == 500500
	assert instance.call('fac', [Value.i64(10)])![0].as_i64() == 3628800
}

fn host_double(mut instance Instance, args []Value) ![]Value {
	instance.write_memory(4, [u8(42)])!
	return [Value.i32(args[0].as_i32() * 2)]
}

fn test_host_import_and_memory() ! {
	mut m := wasm.Module{}
	m.assign_memory('memory', true, 1, 2)
	m.new_function_import('host', 'double', [.i32_t], [.i32_t])
	mut f := m.new_function('run', [.i32_t], [.i32_t])
	f.local_get(0)
	f.call_import('host', 'double')
	f.i32_const(4)
	f.load8(.i32_t, false, 0, 0)
	f.add(.i32_t)
	m.commit(f, true)
	mod := load(m.compile())!
	mut instance := instantiate(mod, [HostFunction{
		module:    'host'
		name:      'double'
		signature: Signature{ parameters: [.i32], results: [.i32] }
		callback:  host_double
	}], Config{})!
	assert instance.call('run', [Value.i32(10)])![0].as_i32() == 62
	assert instance.read_memory(4, 1)! == [u8(42)]
	assert mod.imports()[0].module == 'host'
	assert mod.imports()[0].signature.parameters == [ValueType.i32]
}

fn test_numeric_edges() ! {
	assert numeric(0x6a, 0xffffffff, 1)! == 0
	assert numeric(0x7e, ~u64(0), 2)! == ~u64(1)
	assert numeric(0x6f, 0x80000000, 0xffffffff)! == 0
	assert numeric(0x81, u64(1) << 63, ~u64(0))! == 0
	assert numeric(0x76, 0x80000000, 33)! == 0x40000000
	assert numeric(0x75, 0x80000000, 33)! == 0xc0000000
	assert numeric(0x8a, 1, 1)! == u64(1) << 63
	assert numeric(0x96, 0, 0x80000000)! == 0x80000000
	assert numeric(0x97, 0, 0x80000000)! == 0
	assert numeric(0x100, u64(bits.f32_bits(1.0e30)), 0)! == 0x7fffffff
	assert numeric(0x107, bits.f64_bits(-10.0), 0)! == 0
	assert numeric(0xa9, u64(bits.f32_bits(-0.5)), 0)! == 0
	assert numeric(0xc4, 0xffffffff, 0)! == ~u64(0)
	numeric(0x7f, u64(1) << 63, ~u64(0)) or {
		assert err.msg() == 'integer overflow'
		return
	}
	assert false
}

fn test_memory_bulk_operations_growth_and_isolation() ! {
	mut m := wasm.Module{}
	m.assign_memory('memory', true, 1, 2)
	m.new_passive_data_segment(none, [u8(1), 2, 3, 4])
	segment := wasm.DataSegmentIndex(0)
	mut f := m.new_function('initialize', [], [])
	f.i32_const(0)
	f.i32_const(0)
	f.i32_const(4)
	f.memory_init(segment)
	f.data_drop(segment)
	f.i32_const(1)
	f.i32_const(0)
	f.i32_const(4)
	f.memory_copy()
	f.i32_const(5)
	f.i32_const(255)
	f.i32_const(3)
	f.memory_fill()
	m.commit(f, true)
	mut load := m.new_function('read', [.i32_t], [.i32_t])
	load.local_get(0)
	load.load8(.i32_t, true, 0, 0)
	m.commit(load, true)
	mut grow := m.new_function('grow', [.i32_t], [.i32_t])
	grow.local_get(0)
	grow.memory_grow()
	m.commit(grow, true)
	mod := runtime.load(m.compile())!
	mut a := instantiate(mod, [], Config{})!
	mut b := instantiate(mod, [], Config{})!
	a.call('initialize', [])!
	assert a.read_memory(0, 8)! == [u8(1), 1, 2, 3, 4, 255, 255, 255]
	assert b.read_memory(0, 8)! == []u8{len: 8}
	assert a.call('read', [Value.i32(5)])![0].as_i32() == -1
	assert a.call('grow', [Value.i32(1)])![0].as_i32() == 1
	assert a.read_memory(65536, 8)! == []u8{len: 8}
	assert a.call('grow', [Value.i32(1)])![0].as_i32() == -1
	assert a.call('grow', [Value.i32(-1)])![0].as_i32() == -1
	mut trapped := false
	a.call('read', [Value.i32(-1)]) or { trapped = true }
	assert trapped
	trapped = false
	a.call('initialize', []) or { trapped = true }
	assert trapped // dropped data cannot initialize memory again
}

fn test_indirect_calls_table_growth_and_null_traps() ! {
	mut m := wasm.Module{}
	mut f := m.new_function('answer', [], [.i32_t])
	f.i32_const(42)
	m.commit(f, false)
	table := m.assign_table('table', true, .funcref_t, 2, 3)
	m.new_active_element(table, 0, ['answer'])
	typ := m.new_functype(wasm.FuncType{ results: [.i32_t] })
	mut dispatch := m.new_function('dispatch', [.i32_t], [.i32_t])
	dispatch.local_get(0)
	dispatch.call_indirect(typ, table)
	m.commit(dispatch, true)
	mut grow := m.new_function('grow', [], [.i32_t])
	grow.ref_func('answer')
	grow.i32_const(1)
	grow.table_grow(table)
	m.commit(grow, true)
	mut vm := instantiate(load(m.compile())!, [], Config{})!
	assert vm.call('dispatch', [Value.i32(0)])![0].as_i32() == 42
	for i in [1, 2, -1] {
		mut trapped := false
		vm.call('dispatch', [Value.i32(i)]) or { trapped = true }
		assert trapped
	}
	assert vm.call('grow', [])![0].as_i32() == 2
	assert vm.call('dispatch', [Value.i32(2)])![0].as_i32() == 42
	assert vm.call('grow', [])![0].as_i32() == -1
}

fn test_start_runs_once_per_instance() ! {
	mut m := wasm.Module{}
	global := m.new_global('counter', true, .i32_t, true, wasm.constexpr_value_zero(.i32_t))
	mut start := m.new_function('initialize', [], [])
	start.i32_const(42)
	start.global_set(global)
	m.commit(start, false)
	m.assign_start('initialize')
	mut get := m.new_function('get', [], [.i32_t])
	get.global_get(global)
	m.commit(get, true)
	mut vm := instantiate(load(m.compile())!, [], Config{})!
	assert vm.call('get', [])![0].as_i32() == 42
	assert vm.get_global('counter')!.as_i32() == 42
	vm.set_global('counter', Value.i32(7))!
	assert vm.call('get', [])![0].as_i32() == 7
}

fn encode_section(id u8, data []u8) []u8 {
	mut bytes := [id]
	bytes << leb128.encode_u32(u32(data.len))
	bytes << data
	return bytes
}

fn raw_module(parameters []u8, results []u8, instructions []u8) []u8 {
	mut types := [u8(1), 0x60, u8(parameters.len)]
	types << parameters
	types << u8(results.len)
	types << results
	mut body := [u8(0)]
	body << instructions
	mut code := [u8(1)]
	code << leb128.encode_u32(u32(body.len))
	code << body
	mut bytes := [u8(0), 0x61, 0x73, 0x6d, 1, 0, 0, 0]
	bytes << encode_section(1, types)
	bytes << encode_section(3, [u8(1), 0])
	bytes << encode_section(7, [u8(1), 1, `f`, 0, 0])
	bytes << encode_section(10, code)
	return bytes
}

fn reject(bytes []u8) {
	load(bytes) or {
		assert err.msg().len > 0
		return
	}
	assert false, 'accepted invalid binary: ${bytes.hex()}'
}

fn test_reject_malformed_modules_and_instructions() {
	valid := raw_module([], [u8(0x7f)], [u8(0x41), 42, 0x0b])
	// Every truncated prefix must be rejected, except a complete empty module.
	for n in 0 .. valid.len {
		if n in [8, 15] { continue } // complete header and type-only module
		reject(valid[..n])
	}
	for body in [
		[u8(0x6a), 0x0b], // stack underflow
		[u8(0x42), 0, 0x0b], // wrong return type
		[u8(0x41), 0, 0x41, 1, 0x0b], // extra return value
		[u8(0x20), 0, 0x0b], // invalid local
		[u8(0x10), 1, 0x0b], // invalid callee
		[u8(0x0c), 1, 0x0b], // invalid label
		[u8(0x41), 0, 0x0b, 1], // trailing code
		[u8(0x41), 0x80, 0x80, 0x80, 0x80, 0x08, 0x0b], // signed LEB overflow
		[u8(0x41), 0, 0x28, 2, 0, 0x0b], // missing memory
		[u8(0x05), 0x0b], // misplaced else
		[u8(0xfd), 0, 0x0b], // unsupported SIMD
		[u8(2), 0xff, 0x7e, 0x41, 42, 0x0b, 0x0b], // -129 is not an i32 block type
		[u8(2), 0xff, 0x7f, 0x41, 42, 0x0b, 0x0b], // value block types cannot be padded
		[u8(2), 0xc0, 0x7f, 1, 0x0b, 0x41, 42, 0x0b], // nor can the empty block type
	] {
		reject(raw_module([], [u8(0x7f)], body))
	}
	mut duplicate := valid.clone()
	duplicate << encode_section(1, [u8(0)])
	reject(duplicate)
}

fn test_function_references_require_a_declaration() ! {
	mut m := wasm.Module{}
	hidden := m.new_function('hidden', [], [])
	m.commit(hidden, false)
	mut probe := m.new_function('probe', [], [.funcref_t])
	probe.ref_func('hidden')
	m.commit(probe, true)
	reject(m.compile())
	m.new_declarative_element(['hidden'])
	mut vm := instantiate(load(m.compile())!, [], Config{})!
	assert vm.call('probe', [])![0].bits == 1
}

fn test_multivalue_branches_and_typed_loop_parameters() ! {
	// A type-index block takes and returns two values, jumping over unreachable code.
	bytes := raw_module([u8(0x7f), 0x7e], [u8(0x7f), 0x7e], [
		u8(0x20),
		0,
		0x20,
		1,
		0x02,
		0,
		0x0c,
		0,
		0,
		0x0b,
		0x0b,
	])
	mut vm := instantiate(load(bytes)!, [], Config{})!
	assert vm.call('f', [Value.i32(7), Value.i64(9)])! == [Value.i32(7), Value.i64(9)]
	// Branch to the implicit function label, retaining the result.
	mut root := instantiate(load(raw_module([], [u8(0x7f)], [u8(0x41), 42, 0x0c, 0, 0x0b]))!, [], Config{})!
	assert root.call('f', [])![0].as_i32() == 42
	// A br_table takes both the explicit and default edge to the same result block.
	mut table := instantiate(load(raw_module([u8(0x7f)], [u8(0x7f)], [
		u8(0x02),
		0x7f,
		0x41,
		42,
		0x20,
		0,
		0x0e,
		1,
		0,
		0,
		0x0b,
		0x0b,
	]))!, [], Config{})!
	assert table.call('f', [Value.i32(0)])![0].as_i32() == 42
	assert table.call('f', [Value.i32(-1)])![0].as_i32() == 42
}

fn test_traps_and_resource_limits_are_recoverable() ! {
	mod := load(raw_module([u8(0x7f), 0x7f], [u8(0x7f)], [u8(0x20), 0, 0x20, 1, 0x6d, 0x0b]))!
	mut vm := instantiate(mod, [], Config{})!
	for args in [[Value.i32(1), Value.i32(0)], [Value.i32(-2147483648), Value.i32(-1)]] {
		mut trapped := false
		vm.call('f', args) or { trapped = true }
		assert trapped
		assert vm.call('f', [Value.i32(6), Value.i32(2)])![0].as_i32() == 3
	}
	mut infinite := instantiate(load(raw_module([], [], [u8(3), 0x40, 0x0c, 0, 0x0b, 0x0b]))!, [],
		fuel: 100
	)!
	mut exhausted := false
	infinite.call('f', []) or {
		assert err.msg() == 'execution fuel exhausted'
		exhausted = true
	}
	assert exhausted
	mut recursive := instantiate(load(raw_module([], [], [u8(0x10), 0, 0x0b]))!, [],
		max_call_depth: 8
	)!
	exhausted = false
	recursive.call('f', []) or {
		assert err.msg() == 'call stack limit exceeded'
		exhausted = true
	}
	assert exhausted
}

fn test_leb_boundaries_and_empty_sections() ! {
	mut vm := instantiate(load(raw_module([], [u8(0x7e)], [u8(0x42), 0x80, 0x80, 0x80, 0x80, 0x80,
		0x80, 0x80, 0x80, 0x80, 0x7f, 0x0b]))!, [], Config{})!
	assert vm.call('f', [])![0].bits == u64(1) << 63
	mut bytes := [u8(0), 0x61, 0x73, 0x6d, 1, 0, 0, 0]
	bytes << encode_section(4, [u8(0)])
	bytes << encode_section(5, [u8(0)])
	load(bytes)!
}

const sqrt_source = 'import math

pub fn sqrt64(x f64) f64 {
	return math.sqrt(x)
}

pub fn sqrt32(x f32) f32 {
	return math.sqrtf(x)
}

pub fn discard(x f64) f64 {
	math.sqrt(x)
	math.sqrtf(f32(x))
	return x
}
'

fn test_wasm_math_sqrt_uses_native_instruction() ! {
	root := os.join_path(os.vtmp_dir(), 'wasm_sqrt_intrinsic_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'roots.v')
	os.write_file(source, sqrt_source)!
	wasm_file := os.join_path(root, 'roots.wasm')
	for flags in [['-b', 'wasm'], ['-b', 'wasm', '-prod']] {
		mut args := flags.clone()
		args << ['-o', wasm_file, source]
		build := cmdexec.run(@VEXE, args)
		assert build.exit_code == 0, build.output
		check_sqrt_module(os.read_bytes(wasm_file)!)!
	}
}

fn check_sqrt_module(bytes []u8) ! {
	mod := load(bytes)!
	mut instance := instantiate(mod, [], Config{})!
	for name, opcode in {
		'sqrt64': u16(0x9f)
		'sqrt32': u16(0x91)
	} {
		exports := mod.exports.filter(it.name == name)
		assert exports.len == 1
		code := mod.functions[exports[0].index].code
		assert code.any(it.op == opcode), name
	}
	for x in [4.0, 2.0, 0.0, math.copysign(0, -1), math.inf(1), math.inf(-1), -1.0, math.nan()] {
		r64 := instance.call('sqrt64', [Value.f64(x)])![0]
		r32 := instance.call('sqrt32', [Value.f32(f32(x))])![0]
		if x < 0 || math.is_nan(x) {
			assert math.is_nan(r64.as_f64())
			assert math.is_nan(r32.as_f32())
		} else {
			// Compare bits so that a lost negative zero fails the test.
			assert r64.bits == Value.f64(math.sqrt(x)).bits
			assert r32.bits == Value.f32(math.sqrtf(f32(x))).bits
		}
	}
	assert instance.call('discard', [Value.f64(9)])![0].as_f64() == 9
}
