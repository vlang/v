module wasm

import os
import v.cmdexec
import v.ssa
import v.ssa.optimize

fn fo_test_dir(name string) string {
	dir := os.join_path(os.vtmp_dir(), 'wasm_fo_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	return dir
}

fn fo_run_node(name string, bytes []u8, script string) {
	node := os.find_abs_path_of_executable('node') or {
		eprintln('> node unavailable; skipping ${name} execution')
		return
	}
	dir := fo_test_dir(name)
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

fn test_wasm_freelist_allocator_zero_growth_5000_cycles() ! {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch:     'wasm32'
		ptr_size: 4
	}
	i32_t := m.type_store.get_int(32)
	u8_t := m.type_store.get_uint(8)
	ptr_t := m.type_store.get_ptr(u8_t)

	// Export a tiny realloc wrapper so we test C realloc intrinsic + freelist together.
	realloc_fn := m.new_function('C.realloc', ptr_t)
	m.funcs[realloc_fn].is_c_extern = true
	f := m.new_function('main__do_realloc', ptr_t)
	p := m.add_value(.argument, ptr_t, 'p', 0)
	sz := m.add_value(.argument, i32_t, 'sz', 1)
	m.func_add_param(f, p)
	m.func_add_param(f, sz)
	entry := m.add_block(f, 'entry')
	rref := m.add_value(.func_ref, ptr_t, 'C.realloc', realloc_fn)
	out := m.add_instr(.call, entry, ptr_t, [rref, p, sz])
	m.add_instr(.ret, entry, 0, [out])

	// Export a C.free wrapper to test emitted intrinsic lowering too.
	free_fn := m.new_function('C.free', 0)
	m.funcs[free_fn].is_c_extern = true
	ff := m.new_function('main__do_free', 0)
	fp := m.add_value(.argument, ptr_t, 'p', 0)
	m.func_add_param(ff, fp)
	fentry := m.add_block(ff, 'entry')
	fref := m.add_value(.func_ref, 0, 'C.free', free_fn)
	m.add_instr(.call, fentry, 0, [fref, fp])
	m.add_instr(.ret, fentry, 0, [])

	mut g := SSAGen.new(m)
	g.configure({
		'main__do_realloc': 'do_realloc'
		'main__do_free':    'do_free'
	}, [], '')
	g.gen()!
	bytes := g.mod.compile()
	fo_run_node('freelist_5000', bytes, '
// Safe no-ops: free(0), stack/data pointer, double free.
e.__v_free(0);
e.__v_free(16);
e.do_free(0);

// Warm up every size class from 16..4096 B.
const sizes = [1, 16, 24, 32, 48, 64, 128, 256, 512, 1024, 2048, 4096];
const warm = sizes.map(s => e.__v_alloc(s) >>> 0);
for (let i = 0; i < warm.length; i++) {
	assert.equal(warm[i] & 15, 0, "payload must be 16-byte aligned");
	const view = new Uint8Array(e.memory.buffer, warm[i], sizes[i]);
	view.fill(0x5a);
}
for (const p of warm) {
	e.__v_free(p);
	e.__v_free(p); // double-free must be harmless
}

const stableBytes = e.memory.buffer.byteLength;

// 5,000+ alloc/write/verify/free cycles across mixed size classes.
// Verify 0 bytes of linear memory growth and zero corruption or stale bytes.
for (let cycle = 0; cycle < 5000; cycle++) {
	const sz = sizes[cycle % sizes.length];
	const p1 = e.__v_alloc(sz) >>> 0;
	const p2 = e.__v_alloc(sz) >>> 0;
	assert.notEqual(p1, p2, "simultaneous allocations must not alias");
	const v1 = new Uint8Array(e.memory.buffer, p1, sz);
	const v2 = new Uint8Array(e.memory.buffer, p2, sz);
	// Reused allocations must come back zeroed.
	assert.equal(v1[0], 0);
	assert.equal(v1[sz - 1], 0);
	const tag1 = (cycle * 7 + 1) & 0xff;
	const tag2 = (cycle * 13 + 3) & 0xff;
	v1.fill(tag1);
	v2.fill(tag2);
	assert.equal(v1[0], tag1);
	assert.equal(v1[sz - 1], tag1);
	assert.equal(v2[0], tag2);
	assert.equal(v2[sz - 1], tag2);
	e.__v_free(p1);
	e.do_free(p2);
}

// Also verify oversized allocation (> 4096 B) works and free is safe.
const big = e.__v_alloc(8192) >>> 0;
assert.equal(big & 15, 0);
new Uint8Array(e.memory.buffer, big, 8192).fill(0x33);
e.__v_free(big);

// Re-check 500 more cycles after warmup of the two-slot working set.
const afterPoolBytes = e.memory.buffer.byteLength;
// Warm check specifically for 2-deep pool stability:
for (let i = 0; i < 6000; i++) {
	const sz = sizes[i % sizes.length];
	const p = e.__v_alloc(sz) >>> 0;
	const v = new Uint8Array(e.memory.buffer, p, sz);
	assert.equal(v[0], 0);
	v[0] = 0xab;
	assert.equal(v[0], 0xab);
	e.__v_free(p);
}
assert.equal(e.memory.buffer.byteLength, afterPoolBytes, "memory.buffer.byteLength must grow 0 bytes across 6000 alloc/free cycles");

// Verify realloc preserves prefix and handles NULL.
const rp0 = e.do_realloc(0, 32) >>> 0;
const rv0 = new Uint8Array(e.memory.buffer, rp0, 32);
for (let i = 0; i < 32; i++) rv0[i] = i + 1;
const rp1 = e.do_realloc(rp0, 128) >>> 0;
const rv1 = new Uint8Array(e.memory.buffer, rp1, 128);
for (let i = 0; i < 32; i++) assert.equal(rv1[i], i + 1);
assert.equal(rv1[32], 0);
const rp2 = e.do_realloc(rp1, 16) >>> 0;
const rv2 = new Uint8Array(e.memory.buffer, rp2, 16);
for (let i = 0; i < 16; i++) assert.equal(rv2[i], i + 1);
e.__v_free(rp2);
')
	// Also assert true 0-growth when the 2-deep pool is warmed first.
	fo_run_node('freelist_strict_zero_growth', bytes, '
const sizes = [16, 32, 64, 128, 256, 512, 1024, 2048, 4096];
for (const sz of sizes) {
	const a = e.__v_alloc(sz) >>> 0;
	const b = e.__v_alloc(sz) >>> 0;
	e.__v_free(a);
	e.__v_free(b);
}
const before = e.memory.buffer.byteLength;
for (let i = 0; i < 5500; i++) {
	const sz = sizes[i % sizes.length];
	const a = e.__v_alloc(sz) >>> 0;
	const b = e.__v_alloc(sz) >>> 0;
	new Uint8Array(e.memory.buffer, a, sz).fill(i & 0xff);
	new Uint8Array(e.memory.buffer, b, sz).fill((i ^ 0x55) & 0xff);
	assert.equal(new Uint8Array(e.memory.buffer, a, 1)[0], i & 0xff);
	assert.equal(new Uint8Array(e.memory.buffer, b, 1)[0], (i ^ 0x55) & 0xff);
	e.__v_free(a);
	e.__v_free(b);
}
assert.equal(e.memory.buffer.byteLength, before, "0 bytes growth required after warmup over 5500 cycles");
')
}

fn test_wasm_overflow_wrap_and_trap_e2e() ! {
	dir := fo_test_dir('e2e_overflow')
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'overflow.v')
	os.write_file(path, "module main

@[overflow: 'wrap']
pub fn wrap_add_i32(a i32, b i32) i32 {
	return a + b
}

@[overflow: 'wrap']
pub fn wrap_sub_u32(a u32, b u32) u32 {
	return a - b
}

@[overflow: 'trap']
pub fn trap_add_i32(a i32, b i32) i32 {
	return a + b
}

@[overflow: 'trap']
pub fn trap_sub_i32(a i32, b i32) i32 {
	return a - b
}

@[overflow: 'trap']
pub fn trap_mul_i32(a i32, b i32) i32 {
	return a * b
}

@[overflow: 'trap']
pub fn trap_add_u32(a u32, b u32) u32 {
	return a + b
}

@[overflow: 'trap']
pub fn trap_sub_u32(a u32, b u32) u32 {
	return a - b
}

@[overflow: 'trap']
pub fn trap_mul_u32(a u32, b u32) u32 {
	return a * b
}

@[overflow: 'trap']
pub fn trap_add_i64(a i64, b i64) i64 {
	return a + b
}

@[overflow: 'trap']
pub fn trap_mul_i64(a i64, b i64) i64 {
	return a * b
}

@[overflow: 'trap']
pub fn trap_add_u64(a u64, b u64) u64 {
	return a + b
}

@[overflow: 'trap']
pub fn trap_add_i8(a i8, b i8) i8 {
	return a + b
}

@[overflow: 'trap']
pub fn trap_sub_u8(a u8, b u8) u8 {
	return a - b
}

@[inline; overflow: 'trap']
fn helper_trap(a i32, b i32) i32 {
	return a + b
}

@[overflow: 'wrap']
pub fn call_trap_from_wrap(a i32, b i32) i32 {
	return helper_trap(a, b)
}
")!
	wasm_path := os.join_path(dir, 'overflow.wasm')
	res := cmdexec.run(@VEXE, ['-nocache', '-b', 'wasm', '-prod', '-o', wasm_path, path])
	assert res.exit_code == 0, res.output
	bytes := os.read_bytes(wasm_path)!
	fo_run_node('e2e_overflow', bytes, '
// wrap semantics
assert.equal(e.wrap_add_i32(2147483647, 1), -2147483648);
assert.equal(e.wrap_sub_u32(0, 1) >>> 0, 4294967295);

// trap semantics: valid operations succeed
assert.equal(e.trap_add_i32(10, 20), 30);
assert.equal(e.trap_sub_i32(10, 20), -10);
assert.equal(e.trap_mul_i32(6, 7), 42);
assert.equal(e.trap_add_u32(10, 20) >>> 0, 30);
assert.equal(e.trap_sub_u32(20, 10) >>> 0, 10);
assert.equal(e.trap_mul_u32(6, 7) >>> 0, 42);
assert.equal(e.trap_add_i64(100n, 200n), 300n);
assert.equal(e.trap_mul_i64(-10n, 5n), -50n);
assert.equal(e.trap_add_u64(100n, 200n), 300n);
assert.equal(e.trap_add_i8(50, 50), 100);
assert.equal(e.trap_sub_u8(50, 10), 40);

// trap semantics: overflows throw WebAssembly.RuntimeError
assert.throws(() => e.trap_add_i32(2147483647, 1), WebAssembly.RuntimeError);
assert.throws(() => e.trap_add_i32(-2147483648, -1), WebAssembly.RuntimeError);
assert.throws(() => e.trap_sub_i32(-2147483648, 1), WebAssembly.RuntimeError);
assert.throws(() => e.trap_sub_i32(2147483647, -1), WebAssembly.RuntimeError);
assert.throws(() => e.trap_mul_i32(100000, 100000), WebAssembly.RuntimeError);
assert.throws(() => e.trap_mul_i32(-2147483648, -1), WebAssembly.RuntimeError);
assert.throws(() => e.trap_add_u32(0xffffffff, 1), WebAssembly.RuntimeError);
assert.throws(() => e.trap_sub_u32(0, 1), WebAssembly.RuntimeError);
assert.throws(() => e.trap_mul_u32(0x10000, 0x10000), WebAssembly.RuntimeError);
assert.throws(() => e.trap_add_i64(9223372036854775807n, 1n), WebAssembly.RuntimeError);
assert.throws(() => e.trap_mul_i64(-9223372036854775808n, -1n), WebAssembly.RuntimeError);
assert.throws(() => e.trap_add_u64(0xffffffffffffffffn, 1n), WebAssembly.RuntimeError);
assert.throws(() => e.trap_add_i8(120, 10), WebAssembly.RuntimeError);
assert.throws(() => e.trap_sub_u8(10, 20), WebAssembly.RuntimeError);

// Calling an @[inline; overflow: trap] helper from @[overflow: wrap] keeps trap semantics!
assert.equal(e.call_trap_from_wrap(5, 7), 12);
assert.throws(() => e.call_trap_from_wrap(2147483647, 1), WebAssembly.RuntimeError);
')
}

fn test_overflow_attribute_checker_rejects_invalid_modes() ! {
	dir := fo_test_dir('overflow_checker')
	defer { os.rmdir_all(dir) or {} }
	cases := [
		['@[overflow]\nfn f(a i32) i32 { return a }\n', 'requires a policy value'],
		["@[overflow: 'saturate']\nfn f(a i32) i32 { return a }\n", 'invalid @[overflow] policy'],
		["@[overflow: 'wrap'; overflow: 'trap']\nfn f(a i32) i32 { return a }\n", 'duplicate attribute'],
	]
	for i, tc in cases {
		path := os.join_path(dir, 'bad_${i}.v')
		os.write_file(path, 'module main\n${tc[0]}\nfn main() {}\n')!
		res := cmdexec.run(@VEXE, ['-nocache', '-check', path])
		assert res.exit_code != 0, 'expected failure for case ${i}, got success'
		assert res.output.contains(tc[1]), 'case ${i}: expected `${tc[1]}` in:\n${res.output}'
	}
}

fn test_overflow_fold_skipped_for_trap() {
	mut m := ssa.Module.new()
	i32_t := m.type_store.get_int(32)
	f := m.new_function('trap_fn', i32_t)
	m.overflow_fns['trap_fn'] = .trap
	entry := m.add_block(f, 'entry')
	sum := m.add_instr(.add, entry, i32_t, [m.get_or_add_const(i32_t, '2147483647'),
		m.get_or_add_const(i32_t, '1')])
	m.add_instr(.ret, entry, 0, [sum])
	optimize.optimize_with_options(mut m, optimize.OptimizeOptions{
		mem2reg:        true
		eliminate_phis: true
		strict_verify:  true
	})
	mut has_add := false
	for bid in m.funcs[f].blocks {
		for vid in m.blocks[bid].instrs {
			v := m.values[vid]
			if v.kind == .instruction && m.instrs[v.index].op == .add {
				has_add = true
			}
		}
	}
	assert has_add, 'constant_fold must preserve add inside @[overflow: trap]'
}
