module wasm

import os
import v.cmdexec
import v.ssa
import v.ssa.optimize

struct IbsCursor {
	bytes []u8
mut:
	pos int
}

fn (mut c IbsCursor) read_uleb() u64 {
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

fn (mut c IbsCursor) skip_sleb() {
	for {
		b := c.bytes[c.pos]
		c.pos++
		if b & 0x80 == 0 {
			break
		}
	}
}

fn ibs_test_dir(name string) string {
	dir := os.join_path(os.vtmp_dir(), 'wasm_ibs_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	return dir
}

fn ibs_export_func_body(bytes []u8, export_name string) ?[]u8 {
	mut c := IbsCursor{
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

fn ibs_scan_opcodes(body []u8) []u8 {
	mut c := IbsCursor{
		bytes: body
	}
	nloc := int(c.read_uleb())
	for _ in 0 .. nloc {
		_ = c.read_uleb()
		c.pos++
	}
	mut opcodes := []u8{}
	for c.pos < body.len {
		op := body[c.pos]
		c.pos++
		opcodes << op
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
			_ = c.read_uleb()
			_ = c.read_uleb()
		} else if op in [u8(0x41), 0x42] {
			c.skip_sleb()
		} else if op == 0x43 {
			c.pos += 4
		} else if op == 0x44 {
			c.pos += 8
		} else if op == 0xfc {
			sub := int(c.read_uleb())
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
		} else if op == 0xfd {
			sub := c.read_uleb()
			if sub <= 11 {
				_ = c.read_uleb()
				_ = c.read_uleb()
			} else if sub == 12 || sub == 13 {
				c.pos += 16
			} else if sub >= 21 && sub <= 34 {
				c.pos++
			}
		}
	}
	return opcodes
}

fn ibs_run_node(name string, bytes []u8, script string) {
	node := os.find_abs_path_of_executable('node') or {
		eprintln('> node unavailable; skipping ${name} execution')
		return
	}
	dir := ibs_test_dir(name)
	defer { os.rmdir_all(dir) or {} }
	wasm_path := os.join_path(dir, '${name}.wasm')
	os.write_file_array(wasm_path, bytes) or { panic(err) }
	runner := os.join_path(dir, 'run.mjs')
	os.write_file(runner, "import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
const bytes = readFileSync(process.argv[2]);
assert.ok(WebAssembly.validate(bytes), 'WebAssembly.validate failed');
let instance;
const wasi = {
  wasi_snapshot_preview1: {
    fd_write(fd, iovs, count, written) {
      const view = new DataView(instance.exports.memory.buffer);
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
const module = await WebAssembly.compile(bytes);
instance = await WebAssembly.instantiate(module, WebAssembly.Module.imports(module).length ? wasi : {});
const e = instance.exports;
${script}
") or {
		panic(err)
	}
	res := cmdexec.run(node, [runner, wasm_path])
	assert res.exit_code == 0, '${name} failed:\n${res.output}'
}

fn test_wasm_inline_helper_in_hot_loop_e2e() ! {
	dir := ibs_test_dir('e2e_inline_loop')
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'inline_loop.v')
	os.write_file(path, 'module main

@[inline]
fn mix_step(acc i32, i i32) i32 {
	t := acc + i * 3
	return t ^ (i << 1)
}

pub fn hot_loop(n i32) i32 {
	mut acc := i32(7)
	for i := i32(0); i < n; i++ {
		acc = mix_step(acc, i)
	}
	return acc
}
')!
	wasm_path := os.join_path(dir, 'inline_loop.wasm')
	res := cmdexec.run(@VEXE, ['-nocache', '-b', 'wasm', '-prod', '-o', wasm_path, path])
	assert res.exit_code == 0, res.output
	bytes := os.read_bytes(wasm_path)!
	body := ibs_export_func_body(bytes, 'hot_loop') or { panic('missing hot_loop export') }
	opcodes := ibs_scan_opcodes(body)
	assert u8(0x10) !in opcodes, 'hot_loop must have 0 call instructions after inlining @[inline] mix_step'
	ibs_run_node('e2e_inline_loop', bytes, '
function refLoop(n) {
	let acc = 7;
	for (let i = 0; i < n; i++) {
		const t = (acc + Math.imul(i, 3)) | 0;
		acc = (t ^ (i << 1)) | 0;
	}
	return acc;
}
for (const n of [0, 1, 10, 100, 1000]) {
	assert.equal(e.hot_loop(n), refLoop(n), "mismatch for n=" + n);
}
')
}

fn test_wasm_br_table_dense_and_sparse_switch() ! {
	// Dense i32 switch with non-zero base (10..15, gap at 13, duplicate target for 11 & 14).
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch:     'wasm32'
		ptr_size: 4
	}
	i32_t := m.type_store.get_int(32)
	f := m.new_function('main__dense_switch', i32_t)
	x := m.add_value(.argument, i32_t, 'x', 0)
	m.func_add_param(f, x)
	entry := m.add_block(f, 'entry')
	b10 := m.add_block(f, 'b10')
	b11_14 := m.add_block(f, 'b11_14')
	b12 := m.add_block(f, 'b12')
	b15 := m.add_block(f, 'b15')
	def := m.add_block(f, 'def')
	m.add_instr(.switch_, entry, 0, [
		x,
		ssa.ValueID(def),
		m.get_or_add_const(i32_t, '10'),
		ssa.ValueID(b10),
		m.get_or_add_const(i32_t, '11'),
		ssa.ValueID(b11_14),
		m.get_or_add_const(i32_t, '12'),
		ssa.ValueID(b12),
		m.get_or_add_const(i32_t, '14'),
		ssa.ValueID(b11_14),
		m.get_or_add_const(i32_t, '15'),
		ssa.ValueID(b15),
	])
	m.add_instr(.ret, b10, 0, [m.get_or_add_const(i32_t, '100')])
	m.add_instr(.ret, b11_14, 0, [m.get_or_add_const(i32_t, '114')])
	m.add_instr(.ret, b12, 0, [m.get_or_add_const(i32_t, '120')])
	m.add_instr(.ret, b15, 0, [m.get_or_add_const(i32_t, '150')])
	m.add_instr(.ret, def, 0, [m.get_or_add_const(i32_t, '-1')])

	// Sparse switch must NOT emit br_table.
	sf := m.new_function('main__sparse_switch', i32_t)
	sx := m.add_value(.argument, i32_t, 'x', 0)
	m.func_add_param(sf, sx)
	se := m.add_block(sf, 'entry')
	s1 := m.add_block(sf, 's1')
	s2 := m.add_block(sf, 's2')
	s3 := m.add_block(sf, 's3')
	s4 := m.add_block(sf, 's4')
	sdef := m.add_block(sf, 'sdef')
	m.add_instr(.switch_, se, 0, [
		sx,
		ssa.ValueID(sdef),
		m.get_or_add_const(i32_t, '1'),
		ssa.ValueID(s1),
		m.get_or_add_const(i32_t, '100'),
		ssa.ValueID(s2),
		m.get_or_add_const(i32_t, '1000'),
		ssa.ValueID(s3),
		m.get_or_add_const(i32_t, '10000'),
		ssa.ValueID(s4),
	])
	m.add_instr(.ret, s1, 0, [m.get_or_add_const(i32_t, '11')])
	m.add_instr(.ret, s2, 0, [m.get_or_add_const(i32_t, '22')])
	m.add_instr(.ret, s3, 0, [m.get_or_add_const(i32_t, '33')])
	m.add_instr(.ret, s4, 0, [m.get_or_add_const(i32_t, '44')])
	m.add_instr(.ret, sdef, 0, [m.get_or_add_const(i32_t, '-9')])

	// Dense i64 switch must emit br_table AND guard upper 32 bits against wraparound.
	i64_t := m.type_store.get_int(64)
	lf := m.new_function('main__dense_switch_i64', i32_t)
	lx := m.add_value(.argument, i64_t, 'x', 0)
	m.func_add_param(lf, lx)
	le := m.add_block(lf, 'entry')
	l0 := m.add_block(lf, 'l0')
	l1 := m.add_block(lf, 'l1')
	l2 := m.add_block(lf, 'l2')
	l3 := m.add_block(lf, 'l3')
	ldef := m.add_block(lf, 'ldef')
	m.add_instr(.switch_, le, 0, [
		lx,
		ssa.ValueID(ldef),
		m.get_or_add_const(i64_t, '10'),
		ssa.ValueID(l0),
		m.get_or_add_const(i64_t, '11'),
		ssa.ValueID(l1),
		m.get_or_add_const(i64_t, '12'),
		ssa.ValueID(l2),
		m.get_or_add_const(i64_t, '13'),
		ssa.ValueID(l3),
	])
	m.add_instr(.ret, l0, 0, [m.get_or_add_const(i32_t, '50')])
	m.add_instr(.ret, l1, 0, [m.get_or_add_const(i32_t, '51')])
	m.add_instr(.ret, l2, 0, [m.get_or_add_const(i32_t, '52')])
	m.add_instr(.ret, l3, 0, [m.get_or_add_const(i32_t, '53')])
	m.add_instr(.ret, ldef, 0, [m.get_or_add_const(i32_t, '-2')])

	mut g := SSAGen.new(m)
	g.configure({
		'main__dense_switch':     'dense_switch'
		'main__sparse_switch':    'sparse_switch'
		'main__dense_switch_i64': 'dense_switch_i64'
	}, [], '')
	g.gen()!
	bytes := g.mod.compile()
	dense_ops := ibs_scan_opcodes(ibs_export_func_body(bytes, 'dense_switch') or {
		panic('missing dense_switch')
	})
	assert u8(0x0e) in dense_ops, 'dense switch must emit br_table (0x0e)'
	sparse_ops := ibs_scan_opcodes(ibs_export_func_body(bytes, 'sparse_switch') or {
		panic('missing sparse_switch')
	})
	assert u8(0x0e) !in sparse_ops, 'sparse switch must not emit br_table (0x0e)'
	i64_ops := ibs_scan_opcodes(ibs_export_func_body(bytes, 'dense_switch_i64') or {
		panic('missing dense_switch_i64')
	})
	assert u8(0x0e) in i64_ops, 'dense i64 switch must emit br_table (0x0e)'
	ibs_run_node('br_table_unit', bytes, '
assert.equal(e.dense_switch(9), -1);
assert.equal(e.dense_switch(10), 100);
assert.equal(e.dense_switch(11), 114);
assert.equal(e.dense_switch(12), 120);
assert.equal(e.dense_switch(13), -1);
assert.equal(e.dense_switch(14), 114);
assert.equal(e.dense_switch(15), 150);
assert.equal(e.dense_switch(16), -1);
assert.equal(e.dense_switch(-10), -1);

assert.equal(e.sparse_switch(1), 11);
assert.equal(e.sparse_switch(100), 22);
assert.equal(e.sparse_switch(1000), 33);
assert.equal(e.sparse_switch(10000), 44);
assert.equal(e.sparse_switch(2), -9);

assert.equal(e.dense_switch_i64(10n), 50);
assert.equal(e.dense_switch_i64(11n), 51);
assert.equal(e.dense_switch_i64(12n), 52);
assert.equal(e.dense_switch_i64(13n), 53);
assert.equal(e.dense_switch_i64(9n), -2);
assert.equal(e.dense_switch_i64(14n), -2);
assert.equal(e.dense_switch_i64((1n << 32n) + 10n), -2);
assert.equal(e.dense_switch_i64((1n << 32n) + 13n), -2);
')
}

fn test_wasm_dense_match_e2e_emits_br_table() ! {
	dir := ibs_test_dir('e2e_br_table')
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'dense_match.v')
	os.write_file(path, 'module main

pub fn dispatch(code i32) i32 {
	return match code {
		0 { 10 }
		1 { 20 }
		2 { 30 }
		3 { 40 }
		4 { 50 }
		5 { 60 }
		else { -7 }
	}
}
')!
	wasm_path := os.join_path(dir, 'dense_match.wasm')
	res := cmdexec.run(@VEXE, ['-nocache', '-b', 'wasm', '-prod', '-o', wasm_path, path])
	assert res.exit_code == 0, res.output
	bytes := os.read_bytes(wasm_path)!
	body := ibs_export_func_body(bytes, 'dispatch') or { panic('missing dispatch export') }
	opcodes := ibs_scan_opcodes(body)
	assert u8(0x0e) in opcodes, 'dense match compiled with -b wasm -prod must emit br_table (0x0e)'
	ibs_run_node('e2e_br_table', bytes, '
assert.equal(e.dispatch(-1), -7);
assert.equal(e.dispatch(0), 10);
assert.equal(e.dispatch(1), 20);
assert.equal(e.dispatch(2), 30);
assert.equal(e.dispatch(3), 40);
assert.equal(e.dispatch(4), 50);
assert.equal(e.dispatch(5), 60);
assert.equal(e.dispatch(6), -7);
assert.equal(e.dispatch(999), -7);
')
}

fn test_wasm_switch_chain_optimizer_for_wasm32() {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch:     'wasm32'
		ptr_size: 4
	}
	i32_t := m.type_store.get_int(32)
	bit_t := m.type_store.get_int(1)
	f := m.new_function('dense', i32_t)
	x := m.add_value(.argument, i32_t, 'x', 0)
	m.func_add_param(f, x)
	mut tests := []ssa.BlockID{}
	mut arms := []ssa.BlockID{}
	for _ in 0 .. 4 {
		tests << m.add_block(f, 'test')
	}
	for i in 0 .. 4 {
		arm := m.add_block(f, 'arm')
		m.add_instr(.ret, arm, 0, [m.get_or_add_const(i32_t, '${(i + 1) * 10}')])
		arms << arm
	}
	def := m.add_block(f, 'def')
	m.add_instr(.ret, def, 0, [m.get_or_add_const(i32_t, '-1')])
	for i in 0 .. 4 {
		hit := m.add_instr(.eq, tests[i], bit_t, [x, m.get_or_add_const(i32_t, '${i}')])
		miss := if i + 1 < 4 { tests[i + 1] } else { def }
		m.add_instr(.br, tests[i], 0, [hit, ssa.ValueID(arms[i]), ssa.ValueID(miss)])
	}
	optimize.optimize_with_options(mut m, optimize.OptimizeOptions{
		mem2reg:        true
		eliminate_phis: true
		strict_verify:  true
	})
	last_id := m.blocks[tests[0]].instrs.last()
	assert m.instrs[m.values[last_id].index].op == .switch_
}

fn test_wasm_simd128_validate_and_execute() {
	// Default SSAGen SIMD128 flag must be off for MVP compatibility.
	mut default_gen := SSAGen.new(ssa.Module.new())
	assert !default_gen.simd128
	default_gen.set_simd128(true)
	assert default_gen.simd128

	mut mod := Module.new()
	mod.set_mem_min(1)
	mod.add_export('memory', export_mem, 0)

	// f32_add_vec(a_ptr, b_ptr, out_ptr): out = f32x4.add(load(a), load(b))
	t_ppp := mod.add_type([valtype_i32, valtype_i32, valtype_i32], [])
	mut c_add := Code{}
	c_add.local_get(2)
	c_add.local_get(0)
	c_add.v128_load(4, 0)
	c_add.local_get(1)
	c_add.v128_load(4, 0)
	c_add.f32x4_add()
	c_add.v128_store(4, 0)
	c_add.end()
	mod.add_export('f32_add_vec', export_func, mod.add_func(t_ppp, [], c_add.bytes))

	// f32_ops(a_ptr, b_ptr, out_ptr): tests sub, mul, div, min, max, sqrt, abs, neg, splat, replace/extract.
	mut c_ops := Code{}
	// out[0..16] = f32x4.mul(a, b)
	c_ops.local_get(2)
	c_ops.local_get(0)
	c_ops.v128_load(4, 0)
	c_ops.local_get(1)
	c_ops.v128_load(4, 0)
	c_ops.f32x4_mul()
	c_ops.v128_store(4, 0)
	// out[16..32] = f32x4.sub(a, b)
	c_ops.local_get(2)
	c_ops.local_get(0)
	c_ops.v128_load(4, 0)
	c_ops.local_get(1)
	c_ops.v128_load(4, 0)
	c_ops.f32x4_sub()
	c_ops.v128_store(4, 16)
	// out[32..48] = f32x4.div(a, b)
	c_ops.local_get(2)
	c_ops.local_get(0)
	c_ops.v128_load(4, 0)
	c_ops.local_get(1)
	c_ops.v128_load(4, 0)
	c_ops.f32x4_div()
	c_ops.v128_store(4, 32)
	// out[48..64] = f32x4.min(a, b)
	c_ops.local_get(2)
	c_ops.local_get(0)
	c_ops.v128_load(4, 0)
	c_ops.local_get(1)
	c_ops.v128_load(4, 0)
	c_ops.f32x4_min()
	c_ops.v128_store(4, 48)
	// out[64..80] = f32x4.max(a, b)
	c_ops.local_get(2)
	c_ops.local_get(0)
	c_ops.v128_load(4, 0)
	c_ops.local_get(1)
	c_ops.v128_load(4, 0)
	c_ops.f32x4_max()
	c_ops.v128_store(4, 64)
	// out[80..96] = f32x4.sqrt(f32x4.abs(f32x4.neg(a)))
	c_ops.local_get(2)
	c_ops.local_get(0)
	c_ops.v128_load(4, 0)
	c_ops.f32x4_neg()
	c_ops.f32x4_abs()
	c_ops.f32x4_sqrt()
	c_ops.v128_store(4, 80)
	c_ops.end()
	mod.add_export('f32_ops', export_func, mod.add_func(t_ppp, [], c_ops.bytes))

	// f32_splat_replace(val, repl) -> f32: exercises v128 local type, splat, replace_lane, extract_lane.
	t_ff_f := mod.add_type([valtype_f32, valtype_f32], [valtype_f32])
	mut c_sr := Code{}
	c_sr.local_get(0)
	c_sr.f32x4_splat()
	c_sr.local_set(2)
	c_sr.local_get(2)
	c_sr.local_get(1)
	c_sr.f32x4_replace_lane(2)
	c_sr.f32x4_extract_lane(2)
	c_sr.end()
	mod.add_export('f32_splat_replace', export_func, mod.add_func(t_ff_f, [valtype_v128], c_sr.bytes))

	// f32_splat_sum(val) -> f32: extracts all 4 lanes from splat.
	t_f_f := mod.add_type([valtype_f32], [valtype_f32])
	mut c_sum := Code{}
	c_sum.local_get(0)
	c_sum.f32x4_splat()
	c_sum.local_set(1)
	c_sum.local_get(1)
	c_sum.f32x4_extract_lane(0)
	c_sum.local_get(1)
	c_sum.f32x4_extract_lane(1)
	c_sum.raw(0x92) // f32.add
	c_sum.local_get(1)
	c_sum.f32x4_extract_lane(2)
	c_sum.raw(0x92)
	c_sum.local_get(1)
	c_sum.f32x4_extract_lane(3)
	c_sum.raw(0x92)
	c_sum.end()
	mod.add_export('f32_splat_sum', export_func, mod.add_func(t_f_f, [valtype_v128], c_sum.bytes))

	// i32_vec_ops(a, b, out_ptr): exercises i32x4 splat/add/sub/mul + v128 and/or/xor + v128_const.
	mut c_i := Code{}
	// out[0..16] = i32x4.add(splat(a), splat(b))
	c_i.local_get(2)
	c_i.local_get(0)
	c_i.i32x4_splat()
	c_i.local_get(1)
	c_i.i32x4_splat()
	c_i.i32x4_add()
	c_i.v128_store(4, 0)
	// out[16..32] = i32x4.sub(splat(a), splat(b))
	c_i.local_get(2)
	c_i.local_get(0)
	c_i.i32x4_splat()
	c_i.local_get(1)
	c_i.i32x4_splat()
	c_i.i32x4_sub()
	c_i.v128_store(4, 16)
	// out[32..48] = i32x4.mul(splat(a), splat(b))
	c_i.local_get(2)
	c_i.local_get(0)
	c_i.i32x4_splat()
	c_i.local_get(1)
	c_i.i32x4_splat()
	c_i.i32x4_mul()
	c_i.v128_store(4, 32)
	// out[48..64] = v128.and(splat(a), splat(b))
	c_i.local_get(2)
	c_i.local_get(0)
	c_i.i32x4_splat()
	c_i.local_get(1)
	c_i.i32x4_splat()
	c_i.v128_and()
	c_i.v128_store(4, 48)
	// out[64..80] = v128.or(splat(a), splat(b))
	c_i.local_get(2)
	c_i.local_get(0)
	c_i.i32x4_splat()
	c_i.local_get(1)
	c_i.i32x4_splat()
	c_i.v128_or()
	c_i.v128_store(4, 64)
	// out[80..96] = v128.xor(splat(a), v128_const(0x0f...))
	c_i.local_get(2)
	c_i.local_get(0)
	c_i.i32x4_splat()
	mut mask := [16]u8{}
	for idx in 0 .. 16 {
		mask[idx] = 0x0f
	}
	c_i.v128_const(mask)
	c_i.v128_xor()
	c_i.v128_store(4, 80)
	c_i.end()
	mod.add_export('i32_vec_ops', export_func, mod.add_func(t_ppp, [], c_i.bytes))

	// i32_lane0(a, b) -> i32: exercises i32x4_extract_lane.
	t_ii_i := mod.add_type([valtype_i32, valtype_i32], [valtype_i32])
	mut c_il := Code{}
	c_il.local_get(0)
	c_il.i32x4_splat()
	c_il.local_get(1)
	c_il.i32x4_splat()
	c_il.i32x4_mul()
	c_il.i32x4_extract_lane(0)
	c_il.end()
	mod.add_export('i32_lane0', export_func, mod.add_func(t_ii_i, [], c_il.bytes))

	bytes := mod.compile()
	ibs_run_node('simd128_exec', bytes, '
assert.equal(WebAssembly.validate(bytes), true);

const f32 = new Float32Array(e.memory.buffer);
const i32 = new Int32Array(e.memory.buffer);
// a = [4, -9, 16, 25], b = [2, 3, -4, 5]
f32[0] = 4; f32[1] = -9; f32[2] = 16; f32[3] = 25;
f32[4] = 2; f32[5] = 3;  f32[6] = -4; f32[7] = 5;

e.f32_add_vec(0, 16, 32);
assert.deepEqual(Array.from(f32.slice(8, 12)), [6, -6, 12, 30]);

e.f32_ops(0, 16, 64);
assert.deepEqual(Array.from(f32.slice(16, 20)), [8, -27, -64, 125]);     // mul
assert.deepEqual(Array.from(f32.slice(20, 24)), [2, -12, 20, 20]);      // sub
assert.deepEqual(Array.from(f32.slice(24, 28)), [2, -3, -4, 5]);        // div
assert.deepEqual(Array.from(f32.slice(28, 32)), [2, -9, -4, 5]);        // min
assert.deepEqual(Array.from(f32.slice(32, 36)), [4, 3, 16, 25]);        // max
assert.deepEqual(Array.from(f32.slice(36, 40)), [2, 3, 4, 5]);          // sqrt(abs(neg(a)))

assert.equal(e.f32_splat_replace(1.5, 42.25), 42.25);
assert.equal(e.f32_splat_sum(2.5), 10.0);

e.i32_vec_ops(0x1234, 0x0f0f, 256);
assert.deepEqual(Array.from(i32.slice(64, 68)), [0x2143, 0x2143, 0x2143, 0x2143]); // add
assert.deepEqual(Array.from(i32.slice(68, 72)), [0x0325, 0x0325, 0x0325, 0x0325]); // sub
assert.deepEqual(Array.from(i32.slice(72, 76)), [Math.imul(0x1234, 0x0f0f), Math.imul(0x1234, 0x0f0f), Math.imul(0x1234, 0x0f0f), Math.imul(0x1234, 0x0f0f)]); // mul
assert.deepEqual(Array.from(i32.slice(76, 80)), [0x0204, 0x0204, 0x0204, 0x0204]); // and
assert.deepEqual(Array.from(i32.slice(80, 84)), [0x1f3f, 0x1f3f, 0x1f3f, 0x1f3f]); // or
assert.deepEqual(Array.from(i32.slice(84, 88)), [0x1234 ^ 0x0f0f0f0f, 0x1234 ^ 0x0f0f0f0f, 0x1234 ^ 0x0f0f0f0f, 0x1234 ^ 0x0f0f0f0f]); // xor
assert.equal(e.i32_lane0(6, 7), 42);
')
}
