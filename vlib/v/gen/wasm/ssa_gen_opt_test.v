module wasm

import os
import v.cmdexec
import v.ssa
import v.ssa.optimize

fn opt_test_dir(name string) string {
	dir := os.join_path(os.vtmp_dir(), 'wasm_opt_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	return dir
}

struct OptMemOp {
	op     u8
	align  u64
	offset u64
}

struct OptCodeScan {
	has_loop       bool
	has_global_get bool
	has_global_set bool
	has_call       bool
	has_mem_copy   bool
	opcodes        []u8
	mem_ops        []OptMemOp
}

struct OptCursor {
	bytes []u8
mut:
	pos int
}

fn (mut c OptCursor) read_uleb() u64 {
	mut val := u64(0)
	mut shift := u32(0)
	for {
		b := c.bytes[c.pos]
		c.pos++
		val |= u64(b & 0x7f) << shift
		if b & 0x80 == 0 {
			break
		}
		shift += 7
	}
	return val
}

fn (mut c OptCursor) skip_sleb() {
	for {
		b := c.bytes[c.pos]
		c.pos++
		if b & 0x80 == 0 {
			break
		}
	}
}

fn opt_scan_body(body []u8) OptCodeScan {
	mut c := OptCursor{
		bytes: body
	}
	nloc := int(c.read_uleb())
	for _ in 0 .. nloc {
		_ = c.read_uleb()
		c.pos++ // valtype
	}
	mut has_loop := false
	mut has_global_get := false
	mut has_global_set := false
	mut has_call := false
	mut has_mem_copy := false
	mut opcodes := []u8{}
	mut mem_ops := []OptMemOp{}
	for c.pos < body.len {
		op := body[c.pos]
		c.pos++
		opcodes << op
		if op == 0x03 {
			has_loop = true
		} else if op == 0x23 {
			has_global_get = true
		} else if op == 0x24 {
			has_global_set = true
		} else if op == 0x10 {
			has_call = true
		}
		if op in [u8(0x02), 0x03, 0x04] {
			c.pos++
		} else if op in [u8(0x0c), 0x0d, 0x10, 0x20, 0x21, 0x22, 0x23, 0x24, 0x3f, 0x40] {
			_ = c.read_uleb()
		} else if op == 0x0e {
			n := int(c.read_uleb())
			for _ in 0 .. n + 1 {
				_ = c.read_uleb()
			}
		} else if op == 0x11 {
			_ = c.read_uleb()
			_ = c.read_uleb()
		} else if op >= 0x28 && op <= 0x3e {
			align := c.read_uleb()
			offset := c.read_uleb()
			mem_ops << OptMemOp{
				op:     op
				align:  align
				offset: offset
			}
		} else if op in [u8(0x41), 0x42] {
			c.skip_sleb()
		} else if op == 0x43 {
			c.pos += 4
		} else if op == 0x44 {
			c.pos += 8
		} else if op == 0xfc {
			sub := int(c.read_uleb())
			if sub == 10 {
				has_mem_copy = true
			}
			imms := if sub <= 7 {
				0
			} else if sub == 10 {
				2
			} else {
				1
			}
			for _ in 0 .. imms {
				_ = c.read_uleb()
			}
		}
	}
	return OptCodeScan{
		has_loop:       has_loop
		has_global_get: has_global_get
		has_global_set: has_global_set
		has_call:       has_call
		has_mem_copy:   has_mem_copy
		opcodes:        opcodes
		mem_ops:        mem_ops
	}
}

fn opt_export_func_body(bytes []u8, export_name string) ?[]u8 {
	mut c := OptCursor{
		bytes: bytes
		pos:   8
	}
	mut imported_funcs := 0
	mut export_func_idx := -1
	mut bodies := [][]u8{}
	for c.pos + 2 <= bytes.len {
		sid := bytes[c.pos]
		c.pos++
		sz := int(c.read_uleb())
		end := c.pos + sz
		if sid == 2 {
			count := int(c.read_uleb())
			for _ in 0 .. count {
				mlen := int(c.read_uleb())
				c.pos += mlen
				nlen := int(c.read_uleb())
				c.pos += nlen
				kind := bytes[c.pos]
				c.pos++
				if kind == 0 {
					imported_funcs++
					_ = c.read_uleb()
				} else if kind == 1 {
					c.pos += 2
				} else if kind == 2 {
					flags := bytes[c.pos]
					c.pos++
					_ = c.read_uleb()
					if flags == 1 {
						_ = c.read_uleb()
					}
				} else if kind == 3 {
					c.pos += 2
				}
			}
		} else if sid == 7 {
			count := int(c.read_uleb())
			for _ in 0 .. count {
				nlen := int(c.read_uleb())
				name := bytes[c.pos..c.pos + nlen].bytestr()
				c.pos += nlen
				kind := bytes[c.pos]
				c.pos++
				idx := int(c.read_uleb())
				if kind == 0 && name == export_name {
					export_func_idx = idx
				}
			}
		} else if sid == 10 {
			count := int(c.read_uleb())
			for _ in 0 .. count {
				bsz := int(c.read_uleb())
				bodies << bytes[c.pos..c.pos + bsz]
				c.pos += bsz
			}
		}
		c.pos = end
	}
	if export_func_idx < imported_funcs {
		return none
	}
	local_idx := export_func_idx - imported_funcs
	if local_idx < 0 || local_idx >= bodies.len {
		return none
	}
	return bodies[local_idx]
}

fn opt_run_node(name string, bytes []u8, script string) {
	node := os.find_abs_path_of_executable('node') or {
		eprintln('> node unavailable; skipping ${name} execution')
		return
	}
	dir := opt_test_dir(name)
	defer { os.rmdir_all(dir) or {} }
	wasm_path := os.join_path(dir, '${name}.wasm')
	os.write_file_array(wasm_path, bytes) or { panic(err) }
	runner := os.join_path(dir, 'run.mjs')
	os.write_file(runner, "import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
const bytes = readFileSync(process.argv[2]);
assert.ok(WebAssembly.validate(bytes));
let instance;
const wasi = {
  wasi_snapshot_preview1: {
    fd_write(fd, iovs, count, written) {
      const memory = instance.exports.memory.buffer;
      const view = new DataView(memory);
      let total = 0;
      for (let i = 0; i < count; i++) {
        total += view.getUint32(iovs + i * 8 + 4, true);
      }
      view.setUint32(written, total, true);
      return 0;
    },
    proc_exit(code) {
      throw new Error('unexpected proc_exit ' + code);
    },
  },
};
({ instance } = await WebAssembly.instantiate(bytes, wasi));
const e = instance.exports;
${script}
") or { panic(err) }
	res := os.exec([node, runner, wasm_path])
	assert res.exit_code == 0, res.output
}

fn test_ssa_wasm_zero_frame_and_single_block_fast_paths() ! {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		ptr_size: 4
	}
	i32_t := m.type_store.get_int(32)
	ptr_t := m.type_store.get_ptr(i32_t)

	// 1. Leaf scalar single-block function: zero frame AND no dispatch loop.
	leaf := m.new_function('leaf_add', i32_t)
	a := m.add_value(.argument, i32_t, 'a', 0)
	b := m.add_value(.argument, i32_t, 'b', 1)
	m.func_add_param(leaf, a)
	m.func_add_param(leaf, b)
	le := m.add_block(leaf, 'entry')
	sum := m.add_instr(.add, le, i32_t, [a, b])
	m.add_instr(.ret, le, 0, [sum])

	// 2. Single-block function WITH an alloca: must keep stack frame prologue/epilogue,
	//    while still omitting the loop_void dispatch loop.
	framed := m.new_function('framed_single', i32_t)
	fx := m.add_value(.argument, i32_t, 'x', 0)
	m.func_add_param(framed, fx)
	fe := m.add_block(framed, 'entry')
	slot := m.add_instr(.alloca, fe, ptr_t, [])
	m.add_instr(.store, fe, 0, [fx, slot])
	loaded := m.add_instr(.load, fe, i32_t, [slot])
	m.add_instr(.ret, fe, 0, [loaded])

	// 3. Single-block self-loop (`for {}` shape): f.blocks.len == 1 with `.jmp` back
	//    to entry MUST preserve `loop_void` (`0x03`) so `br 1` remains valid.
	spin := m.new_function('self_loop', 0)
	se := m.add_block(spin, 'entry')
	m.add_instr(.jmp, se, 0, [ssa.ValueID(se)])

	// 4. Multi-block zero-frame function: must omit stack frame prologue/epilogue,
	//    while keeping `loop_void` (`0x03`) for multi-block dispatch.
	branchy := m.new_function('branchy_leaf', i32_t)
	cond := m.add_value(.argument, m.type_store.get_int(1), 'cond', 0)
	m.func_add_param(branchy, cond)
	be := m.add_block(branchy, 'entry')
	bt := m.add_block(branchy, 'then')
	bf := m.add_block(branchy, 'else')
	m.add_instr(.br, be, 0, [cond, ssa.ValueID(bt), ssa.ValueID(bf)])
	m.add_instr(.ret, bt, 0, [m.get_or_add_const(i32_t, '11')])
	m.add_instr(.ret, bf, 0, [m.get_or_add_const(i32_t, '22')])

	mut g := SSAGen.new(m)
	g.configure({
		'leaf_add':      'leaf_add'
		'framed_single': 'framed_single'
		'self_loop':     'self_loop'
		'branchy_leaf':  'branchy_leaf'
	}, [], '')
	g.gen()!
	bytes := g.mod.compile()

	leaf_scan := opt_scan_body(opt_export_func_body(bytes, 'leaf_add') or {
		panic('missing leaf_add')
	})
	assert !leaf_scan.has_loop, 'single-block non-branching function must omit loop_void'
	assert !leaf_scan.has_global_get && !leaf_scan.has_global_set, 'zero-frame function must omit stack_global prologue/epilogue'

	framed_scan := opt_scan_body(opt_export_func_body(bytes, 'framed_single') or {
		panic('missing framed_single')
	})
	assert !framed_scan.has_loop, 'single-block alloca function must omit loop_void'
	assert framed_scan.has_global_get && framed_scan.has_global_set, 'alloca function must emit stack_global prologue/epilogue'

	spin_scan := opt_scan_body(opt_export_func_body(bytes, 'self_loop') or {
		panic('missing self_loop')
	})
	assert spin_scan.has_loop, 'single-block self-loop must preserve loop_void'
	assert !spin_scan.has_global_get && !spin_scan.has_global_set, 'zero-frame self-loop must omit stack_global prologue'

	branchy_scan := opt_scan_body(opt_export_func_body(bytes, 'branchy_leaf') or {
		panic('missing branchy_leaf')
	})
	assert branchy_scan.has_loop, 'multi-block function must keep loop_void'
	assert !branchy_scan.has_global_get && !branchy_scan.has_global_set, 'zero-frame multi-block function must omit stack_global prologue/epilogue'

	opt_run_node('fast_paths', bytes, '
assert.equal(e.leaf_add(19, 23), 42);
assert.equal(e.framed_single(99), 99);
assert.equal(e.branchy_leaf(1), 11);
assert.equal(e.branchy_leaf(0), 22);
')
}

fn test_ssa_wasm_for_infinite_loop_compiles_validly() ! {
	dir := opt_test_dir('self_loop_v')
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'spin.v')
	os.write_file(path, 'module main

@[export: "spin_forever"]
pub fn spin_forever() {
	for {}
}

@[export: "ping"]
pub fn ping(x int) int {
	return x + 1
}
')!
	for production in [false, true] {
		wasm_path := os.join_path(dir, 'spin_${production}.wasm')
		mut args := ['-nocache', '-b', 'wasm']
		if production {
			args << '-prod'
		}
		args << ['-o', wasm_path, path]
		res := cmdexec.run(@VEXE, args)
		assert res.exit_code == 0, res.output
		bytes := os.read_bytes(wasm_path)!
		spin_scan := opt_scan_body(opt_export_func_body(bytes, 'spin_forever') or {
			panic('missing spin_forever')
		})
		assert spin_scan.has_loop, 'for {} must preserve loop_void'
		ping_scan := opt_scan_body(opt_export_func_body(bytes, 'ping') or {
			panic('missing ping')
		})
		assert !ping_scan.has_loop, 'ping(x) must omit loop_void'
		if production {
			assert !ping_scan.has_global_get, 'ping(x) must omit stack prologue in -prod'
		}
		opt_run_node('spin_${production}', bytes, 'assert.equal(e.ping(41), 42);')
	}
}

fn test_ssa_wasm_natural_alignment_and_gep_folding() ! {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		ptr_size: 4
	}
	m.track_uses = false
	u8_t := m.type_store.get_uint(8)
	u16_t := m.type_store.get_uint(16)
	i32_t := m.type_store.get_int(32)
	i64_t := m.type_store.get_int(64)
	f32_t := m.type_store.get_float(32)
	f64_t := m.type_store.get_float(64)
	pair_t := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [i32_t, i32_t]
		field_names: ['a', 'b']
	})
	base_ptr_t := m.type_store.get_ptr(u8_t)
	pair_ptr_t := m.type_store.get_ptr(pair_t)

	// Exercise natural alignments + GEP folding for scalar loads/stores,
	// negative/large offset safety, and aggregate copy exclusion.
	fid := m.new_function('mem_opts', i32_t)
	base := m.add_value(.argument, base_ptr_t, 'base', 0)
	m.func_add_param(fid, base)
	entry := m.add_block(fid, 'entry')

	// Folded GEP offsets: 0(u8), 2(u16), 4(i32), 8(i64), 16(f32), 24(f64).
	p0 := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(u8_t), [
		base,
		m.get_or_add_const(i32_t, '0'),
	])
	p2 := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(u16_t), [
		base,
		m.get_or_add_const(i32_t, '2'),
	])
	p4 := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(i32_t), [
		base,
		m.get_or_add_const(i32_t, '4'),
	])
	p8 := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(i64_t), [
		base,
		m.get_or_add_const(i32_t, '8'),
	])
	p16 := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(f32_t), [
		base,
		m.get_or_add_const(i32_t, '16'),
	])
	p24 := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(f64_t), [
		base,
		m.get_or_add_const(i32_t, '24'),
	])

	m.add_instr(.store, entry, 0, [m.get_or_add_const(u8_t, '7'), p0])
	m.add_instr(.store, entry, 0, [m.get_or_add_const(u16_t, '300'), p2])
	m.add_instr(.store, entry, 0, [m.get_or_add_const(i32_t, '123456'), p4])
	m.add_instr(.store, entry, 0, [m.get_or_add_const(i64_t, '9000000000'), p8])
	m.add_instr(.store, entry, 0, [m.get_or_add_const(f32_t, '1.5'), p16])
	m.add_instr(.store, entry, 0, [m.get_or_add_const(f64_t, '2.25'), p24])

	v0 := m.add_instr(.load, entry, u8_t, [p0])
	v2 := m.add_instr(.load, entry, u16_t, [p2])
	v4 := m.add_instr(.load, entry, i32_t, [p4])
	_ = m.add_instr(.load, entry, i64_t, [p8])
	_ = m.add_instr(.load, entry, f32_t, [p16])
	_ = m.add_instr(.load, entry, f64_t, [p24])

	// Negative GEP offset (-4) must NOT fold into a huge u32 immediate.
	p48 := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(i32_t), [
		base,
		m.get_or_add_const(i32_t, '48'),
	])
	p_neg := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(i32_t), [
		p48,
		m.get_or_add_const(i32_t, '-4'),
	])
	m.add_instr(.store, entry, 0, [m.get_or_add_const(i32_t, '55'), p_neg])
	v_neg := m.add_instr(.load, entry, i32_t, [p_neg])

	// Out-of-range offset (70000 > 65535) must NOT fold into immediate offset.
	p_big := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(i32_t), [
		base,
		m.get_or_add_const(i32_t, '70000'),
	])
	v_big := m.add_instr(.load, entry, i32_t, [p_big])

	// Aggregate copy through GEP(base, 32): excluded from scalar GEP folding,
	// must emit memory.copy and preserve both fields.
	agg_src := m.add_instr(.get_element_ptr, entry, pair_ptr_t, [
		base,
		m.get_or_add_const(i32_t, '32'),
	])
	agg_dst := m.add_instr(.get_element_ptr, entry, pair_ptr_t, [
		base,
		m.get_or_add_const(i32_t, '40'),
	])
	agg_val := m.add_instr(.load, entry, pair_t, [agg_src])
	m.add_instr(.store, entry, 0, [agg_val, agg_dst])

	z0 := m.add_instr(.zext, entry, i32_t, [v0])
	z2 := m.add_instr(.zext, entry, i32_t, [v2])
	s1 := m.add_instr(.add, entry, i32_t, [z0, z2])
	s2 := m.add_instr(.add, entry, i32_t, [s1, v4])
	s3 := m.add_instr(.add, entry, i32_t, [s2, v_neg])
	s4 := m.add_instr(.add, entry, i32_t, [s3, v_big])
	m.add_instr(.ret, entry, 0, [s4])

	mut g := SSAGen.new(m)
	g.configure({
		'mem_opts': 'mem_opts'
	}, [], '')
	g.gen()!
	bytes := g.mod.compile()
	scan := opt_scan_body(opt_export_func_body(bytes, 'mem_opts') or { panic('missing mem_opts') })
	assert scan.has_mem_copy, 'aggregate load/store must still emit memory.copy'

	// Check natural alignments and folded offsets in the emitted mem_ops.
	assert OptMemOp{ op: 0x3a, align: 0, offset: 0 } in scan.mem_ops
	assert OptMemOp{ op: 0x3b, align: 1, offset: 2 } in scan.mem_ops
	assert OptMemOp{ op: 0x36, align: 2, offset: 4 } in scan.mem_ops
	assert OptMemOp{ op: 0x37, align: 3, offset: 8 } in scan.mem_ops
	assert OptMemOp{ op: 0x38, align: 2, offset: 16 } in scan.mem_ops
	assert OptMemOp{ op: 0x39, align: 3, offset: 24 } in scan.mem_ops
	assert OptMemOp{ op: 0x2d, align: 0, offset: 0 } in scan.mem_ops
	assert OptMemOp{ op: 0x2f, align: 1, offset: 2 } in scan.mem_ops
	assert OptMemOp{ op: 0x28, align: 2, offset: 4 } in scan.mem_ops
	assert OptMemOp{ op: 0x29, align: 3, offset: 8 } in scan.mem_ops
	assert OptMemOp{ op: 0x2a, align: 2, offset: 16 } in scan.mem_ops
	assert OptMemOp{ op: 0x2b, align: 3, offset: 24 } in scan.mem_ops
	// Negative and >65535 GEPs keep offset 0.
	assert OptMemOp{ op: 0x36, align: 2, offset: 0 } in scan.mem_ops
	for mop in scan.mem_ops {
		assert mop.offset <= 24, 'unexpected large/wrapped offset ${mop}'
	}

	opt_run_node('mem_opts', bytes, '
const p = e.__v_alloc(70100) >>> 0;
const dv = new DataView(e.memory.buffer);
dv.setInt32(p + 32, 314, true);
dv.setInt32(p + 36, 271, true);
dv.setInt32(p + 70000, 1000, true);
const sum = e.mem_opts(p);
assert.equal(sum, 7 + 300 + 123456 + 55 + 1000);
assert.equal(dv.getUint8(p + 0), 7);
assert.equal(dv.getUint16(p + 2, true), 300);
assert.equal(dv.getInt32(p + 4, true), 123456);
assert.equal(dv.getBigInt64(p + 8, true), 9000000000n);
assert.equal(dv.getFloat32(p + 16, true), 1.5);
assert.equal(dv.getFloat64(p + 24, true), 2.25);
assert.equal(dv.getInt32(p + 40, true), 314);
assert.equal(dv.getInt32(p + 44, true), 271);
')
}

fn test_ssa_wasm_math_floor_intrinsics_and_ieee754_edge_cases() ! {
	dir := opt_test_dir('math_floor')
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'floor_intr.v')
	os.write_file(path, 'module main

import math

pub fn fl(x f64) f64 { return math.floor(x) }
pub fn flf(x f32) f32 { return math.floorf(x) }
pub fn ce(x f64) f64 { return math.ceil(x) }
pub fn tr(x f64) f64 { return math.trunc(x) }
pub fn rte(x f64) f64 { return math.round_to_even(x) }
pub fn rnd(x f64) f64 { return math.round(x) }
')!
	for production in [false, true] {
		wasm_path := os.join_path(dir, 'floor_${production}.wasm')
		mut args := ['-nocache', '-b', 'wasm']
		if production {
			args << '-prod'
		}
		args << ['-o', wasm_path, path]
		res := cmdexec.run(@VEXE, args)
		assert res.exit_code == 0, res.output
		bytes := os.read_bytes(wasm_path)!

		fl_scan := opt_scan_body(opt_export_func_body(bytes, 'fl') or { panic('missing fl') })
		assert u8(0x9c) in fl_scan.opcodes && !fl_scan.has_call, 'math.floor must emit f64.floor (0x9c) without call'

		flf_scan := opt_scan_body(opt_export_func_body(bytes, 'flf') or { panic('missing flf') })
		assert u8(0x8e) in flf_scan.opcodes && !flf_scan.has_call, 'math.floorf must emit f32.floor (0x8e) without call'

		ce_scan := opt_scan_body(opt_export_func_body(bytes, 'ce') or { panic('missing ce') })
		assert u8(0x9b) in ce_scan.opcodes && !ce_scan.has_call, 'math.ceil must emit f64.ceil (0x9b) without call'

		tr_scan := opt_scan_body(opt_export_func_body(bytes, 'tr') or { panic('missing tr') })
		assert u8(0x9d) in tr_scan.opcodes && !tr_scan.has_call, 'math.trunc must emit f64.trunc (0x9d) without call'

		rte_scan := opt_scan_body(opt_export_func_body(bytes, 'rte') or { panic('missing rte') })
		assert u8(0x9e) in rte_scan.opcodes && !rte_scan.has_call, 'math.round_to_even must emit f64.nearest (0x9e) without call'

		rnd_scan := opt_scan_body(opt_export_func_body(bytes, 'rnd') or { panic('missing rnd') })
		assert u8(0x9e) !in rnd_scan.opcodes, 'math.round (half away from zero) must NOT use f64.nearest'

		opt_run_node('floor_exec_${production}', bytes, '
assert.equal(WebAssembly.Module.imports(new WebAssembly.Module(bytes)).length, 0);
assert.equal(e.fl(3.7), 3);
assert.equal(e.fl(-3.7), -4);
assert.ok(Object.is(e.fl(-0.0), -0.0));
assert.ok(Object.is(e.fl(0.0), 0.0));
assert.equal(e.fl(Infinity), Infinity);
assert.equal(e.fl(-Infinity), -Infinity);
assert.ok(Number.isNaN(e.fl(NaN)));

assert.equal(e.flf(3.7), 3);
assert.equal(e.flf(-3.7), -4);
assert.ok(Object.is(e.flf(-0.0), -0.0));
assert.equal(e.flf(Infinity), Infinity);
assert.equal(e.flf(-Infinity), -Infinity);
assert.ok(Number.isNaN(e.flf(NaN)));

assert.equal(e.ce(3.2), 4);
assert.equal(e.ce(-3.2), -3);
assert.ok(Object.is(e.ce(-0.5), -0.0));
assert.ok(Object.is(e.ce(-0.0), -0.0));
assert.equal(e.ce(Infinity), Infinity);
assert.equal(e.ce(-Infinity), -Infinity);
assert.ok(Number.isNaN(e.ce(NaN)));

assert.equal(e.tr(3.9), 3);
assert.equal(e.tr(-3.9), -3);
assert.ok(Object.is(e.tr(-0.5), -0.0));
assert.ok(Object.is(e.tr(-0.0), -0.0));
assert.equal(e.tr(Infinity), Infinity);
assert.equal(e.tr(-Infinity), -Infinity);
assert.ok(Number.isNaN(e.tr(NaN)));

assert.equal(e.rte(2.5), 2);
assert.equal(e.rte(3.5), 4);
assert.equal(e.rte(-2.5), -2);
assert.equal(e.rte(-3.5), -4);
assert.ok(Object.is(e.rte(0.5), 0.0));
assert.ok(Object.is(e.rte(-0.5), -0.0));
assert.ok(Object.is(e.rte(-0.0), -0.0));
assert.equal(e.rte(Infinity), Infinity);
assert.equal(e.rte(-Infinity), -Infinity);
assert.ok(Number.isNaN(e.rte(NaN)));

assert.equal(e.rnd(2.5), 3);
assert.equal(e.rnd(-2.5), -3);
')
	}
}

fn test_ssa_wasm_inline_and_ssa_optimizer_passes() ! {
	// 1. Unit check: TargetData.is_wasm / uses_ssa_backend & inline/fold on wasm32.
	assert ssa.TargetData{ ptr_size: 4 }.is_wasm()
	assert ssa.TargetData{ ptr_size: 4 }.uses_ssa_backend()
	assert !ssa.TargetData{ ptr_size: 4 }.uses_native_ssa()
	assert ssa.TargetData{ arch: 'wasm32', ptr_size: 4 }.is_wasm()
	assert ssa.TargetData{ arch: 'wasm32', ptr_size: 4 }.uses_ssa_backend()
	assert !ssa.TargetData{ arch: 'arm64', ptr_size: 8 }.is_wasm()
	assert ssa.TargetData{ arch: 'arm64', ptr_size: 8 }.uses_ssa_backend()

	// Verify nested constant GEP folding + hinted inlining in optimize() on wasm32.
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		ptr_size: 4
	}
	i32_t := m.type_store.get_int(32)
	u8_t := m.type_store.get_uint(8)
	ptr_t := m.type_store.get_ptr(u8_t)

	helper := m.new_function('main__hinted_step', i32_t)
	hx := m.add_value(.argument, i32_t, 'x', 0)
	m.func_add_param(helper, hx)
	he := m.add_block(helper, 'entry')
	// Pad helper slightly above default inline_budget (40) so hinted inline (200) is exercised.
	mut acc := hx
	one := m.get_or_add_const(i32_t, '1')
	for _ in 0 .. 45 {
		acc = m.add_instr(.add, he, i32_t, [acc, one])
	}
	m.add_instr(.ret, he, 0, [acc])
	m.inline_fns['main__hinted_step'] = true

	caller := m.new_function('main__driver', i32_t)
	base := m.add_value(.argument, ptr_t, 'base', 0)
	m.func_add_param(caller, base)
	ce := m.add_block(caller, 'entry')
	g1 := m.add_instr(.get_element_ptr, ce, ptr_t, [base, m.get_or_add_const(i32_t, '8')])
	g2 := m.add_instr(.get_element_ptr, ce, m.type_store.get_ptr(i32_t), [
		g1,
		m.get_or_add_const(i32_t, '12'),
	])
	lv := m.add_instr(.load, ce, i32_t, [g2])
	href := m.add_value(.func_ref, i32_t, 'main__hinted_step', helper)
	res := m.add_instr(.call, ce, i32_t, [href, lv])
	m.add_instr(.ret, ce, 0, [res])

	optimize.optimize(mut m)
	mut g := SSAGen.new(m)
	g.configure({
		'main__driver': 'driver'
	}, [], '')
	g.gen()!
	bytes := g.mod.compile()
	scan := opt_scan_body(opt_export_func_body(bytes, 'driver') or { panic('missing driver') })
	assert !scan.has_call, '@[inline] function must be inlined on wasm32'
	assert OptMemOp{ op: 0x28, align: 2, offset: 20 } in scan.mem_ops, 'nested GEPs (8 + 12) must fold into i32.load offset=20'
	opt_run_node('opt_pipeline', bytes, '
const p = e.__v_alloc(64) >>> 0;
new DataView(e.memory.buffer).setInt32(p + 20, 100, true);
assert.equal(e.driver(p), 145);
')

	// 2. End-to-end `-b wasm -prod` compilation of @[inline] + struct field GEP folding.
	dir := opt_test_dir('e2e_inline_gep')
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'inline_gep.v')
	os.write_file(path, 'module main

struct Vec2 {
mut:
	x i32
	y i32
}

@[inline]
fn dot_self(v &Vec2) i32 {
	return v.x * v.x + v.y * v.y
}

pub fn eval_dot(x i32, y i32) i32 {
	v := Vec2{
		x: x
		y: y
	}
	return dot_self(&v)
}
')!
	wasm_path := os.join_path(dir, 'inline_gep.wasm')
	cmd_res := cmdexec.run(@VEXE, ['-nocache', '-b', 'wasm', '-prod', '-o', wasm_path, path])
	assert cmd_res.exit_code == 0, cmd_res.output
	e2e_bytes := os.read_bytes(wasm_path)!
	e2e_scan := opt_scan_body(opt_export_func_body(e2e_bytes, 'eval_dot') or {
		panic('missing eval_dot')
	})
	assert !e2e_scan.has_call, '@[inline] dot_self must be inlined in -b wasm -prod'
	assert OptMemOp{ op: 0x28, align: 2, offset: 4 } in e2e_scan.mem_ops, 'v.y load must fold GEP offset=4 with align=2'
	opt_run_node('e2e_inline_gep', e2e_bytes, 'assert.equal(e.eval_dot(3, 4), 25);')
}

fn test_ssa_wasm_math_indirect_fn_pointer() ! {
	// Taking a function pointer to a WASM-intrinsic math function (`fp := math.floor`,
	// `fp := math.ceil`) must still produce valid WebAssembly with its callees
	// (`math.is_nan`, `math.is_inf`, `math.modf`) intact rather than failing WASM
	// validation or returning stubbed 0.
	dir := opt_test_dir('math_indirect_fp')
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'indirect_fp.v')
	os.write_file(path, 'module main

import math

pub fn fp_floor(x f64) f64 {
	fp := math.floor
	return fp(x)
}

pub fn fp_ceil(x f64) f64 {
	fp := math.ceil
	return fp(x)
}
')!
	for production in [false, true] {
		wasm_path := os.join_path(dir, 'indirect_fp_${production}.wasm')
		mut args := ['-nocache', '-b', 'wasm']
		if production {
			args << '-prod'
		}
		args << ['-o', wasm_path, path]
		res := cmdexec.run(@VEXE, args)
		assert res.exit_code == 0, res.output
		bytes := os.read_bytes(wasm_path)!
		opt_run_node('math_indirect_fp_${production}', bytes, '
assert.equal(e.fp_floor(3.7), 3);
assert.equal(e.fp_floor(-3.7), -4);
assert.equal(e.fp_ceil(3.2), 4);
assert.equal(e.fp_ceil(-3.2), -3);
')
	}
}
