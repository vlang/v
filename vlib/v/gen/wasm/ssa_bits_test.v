module wasm

import os
import v.cmdexec
import v.parser
import v.pref
import v.ssa
import v.transform
import v.types
import wasm.runtime

fn bits_test_dir(name string) string {
	dir := os.join_path(os.vtmp_dir(), 'wasm_bits_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	return dir
}

// bits_wasm_code_has_opcode reports whether a function other than the allocator has `target`.
fn bits_wasm_code_has_opcode(bytes []u8, target u8) bool {
	mut pos := 8
	for pos + 2 <= bytes.len {
		sid := bytes[pos]
		pos++
		mut sz := 0
		mut shift := 0
		for {
			b := bytes[pos]
			pos++
			sz |= (int(b) & 0x7f) << shift
			shift += 7
			if b & 0x80 == 0 {
				break
			}
		}
		sec_end := pos + sz
		if sid == 10 {
			mut count := 0
			shift = 0
			for {
				b := bytes[pos]
				pos++
				count |= (int(b) & 0x7f) << shift
				shift += 7
				if b & 0x80 == 0 {
					break
				}
			}
			for _ in 0 .. count {
				mut bsz := 0
				shift = 0
				for {
					b := bytes[pos]
					pos++
					bsz |= (int(b) & 0x7f) << shift
					shift += 7
					if b & 0x80 == 0 {
						break
					}
				}
				bend := pos + bsz
				mut nloc := 0
				shift = 0
				for {
					b := bytes[pos]
					pos++
					nloc |= (int(b) & 0x7f) << shift
					shift += 7
					if b & 0x80 == 0 {
						break
					}
				}
				for _ in 0 .. nloc {
					for {
						b := bytes[pos]
						pos++
						if b & 0x80 == 0 {
							break
						}
					}
					pos++
				}
				mut in_body := false
				mut is_allocator := false
				for pos < bend {
					op := bytes[pos]
					pos++
					if op == target {
						in_body = true
					}
					if op == 0x40 {
						// Only the allocator grows the memory. Its size classes use `i32.clz`.
						is_allocator = true
					}
					if op in [u8(0x02), 0x03, 0x04] {
						pos++
					} else if op in [u8(0x0c), 0x0d, 0x10, 0x20, 0x21, 0x22, 0x23, 0x24, 0x3f,
						0x40] {
						for {
							b := bytes[pos]
							pos++
							if b & 0x80 == 0 {
								break
							}
						}
					} else if op == 0x0e {
						mut n := 0
						shift = 0
						for {
							b := bytes[pos]
							pos++
							n |= (int(b) & 0x7f) << shift
							shift += 7
							if b & 0x80 == 0 {
								break
							}
						}
						for _ in 0 .. n + 1 {
							for {
								b := bytes[pos]
								pos++
								if b & 0x80 == 0 {
									break
								}
							}
						}
					} else if op == 0x11 || (op >= 0x28 && op <= 0x3e) {
						for _ in 0 .. 2 {
							for {
								b := bytes[pos]
								pos++
								if b & 0x80 == 0 {
									break
								}
							}
						}
					} else if op in [u8(0x41), 0x42] {
						for {
							b := bytes[pos]
							pos++
							if b & 0x80 == 0 {
								break
							}
						}
					} else if op == 0x43 {
						pos += 4
					} else if op == 0x44 {
						pos += 8
					} else if op == 0xfc {
						mut sub := 0
						shift = 0
						for {
							b := bytes[pos]
							pos++
							sub |= (int(b) & 0x7f) << shift
							shift += 7
							if b & 0x80 == 0 {
								break
							}
						}
						imms := if sub <= 7 {
							0
						} else if sub == 10 {
							2
						} else {
							1
						}
						for _ in 0 .. imms {
							for {
								b := bytes[pos]
								pos++
								if b & 0x80 == 0 {
									break
								}
							}
						}
					}
				}
				if in_body && !is_allocator {
					return true
				}
			}
		}
		pos = sec_end
	}
	return false
}

fn test_ssa_wasm_math_bits_intrinsics_debug_and_prod() ! {
	dir := bits_test_dir('bits_intr')
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'bits_intr.v')
	os.write_file(path, 'module main

import math.bits

pub fn p64(x u64) int { return bits.ones_count_64(x) }
pub fn p32(x u32) int { return bits.ones_count_32(x) }
pub fn lz64(x u64) int { return bits.leading_zeros_64(x) }
pub fn lz32(x u32) int { return bits.leading_zeros_32(x) }
pub fn tz64(x u64) int { return bits.trailing_zeros_64(x) }
pub fn tz32(x u32) int { return bits.trailing_zeros_32(x) }
')!
	for production in [false, true] {
		wasm_path := os.join_path(dir, 'bits_${production}.wasm')
		mut args := ['-nocache', '-b', 'wasm']
		if production {
			args << '-prod'
		}
		args << ['-o', wasm_path, path]
		res := cmdexec.run(@VEXE, args)
		assert res.exit_code == 0, res.output
		bytes := os.read_bytes(wasm_path)!
		for op in [u8(0x7b), 0x69, 0x79, 0x67, 0x7a, 0x68] {
			assert bits_wasm_code_has_opcode(bytes, op), 'production=${production}: missing opcode 0x${op:02x}'
		}
		mod := runtime.load(bytes)!
		mut inst := runtime.instantiate(mod, [], runtime.Config{})!
		assert inst.call('p64', [runtime.Value.i64(0)])![0].as_i32() == 0
		assert inst.call('p64', [runtime.Value.i64(-1)])![0].as_i32() == 64
		assert inst.call('p64', [runtime.Value.i64(i64(u64(0x8000_0000_0000_0001)))])![0].as_i32() == 2
		assert inst.call('p32', [runtime.Value.i32(0)])![0].as_i32() == 0
		assert inst.call('p32', [runtime.Value.i32(-1)])![0].as_i32() == 32
		assert inst.call('p32', [runtime.Value.i32(i32(u32(0x8000_0001)))])![0].as_i32() == 2
		assert inst.call('lz64', [runtime.Value.i64(0)])![0].as_i32() == 64
		assert inst.call('lz64', [runtime.Value.i64(1)])![0].as_i32() == 63
		assert inst.call('lz64', [runtime.Value.i64(i64(u64(0x8000_0000_0000_0000)))])![0].as_i32() == 0
		assert inst.call('lz32', [runtime.Value.i32(0)])![0].as_i32() == 32
		assert inst.call('lz32', [runtime.Value.i32(1)])![0].as_i32() == 31
		assert inst.call('lz32', [runtime.Value.i32(i32(u32(0x8000_0000)))])![0].as_i32() == 0
		assert inst.call('tz64', [runtime.Value.i64(0)])![0].as_i32() == 64
		assert inst.call('tz64', [runtime.Value.i64(1)])![0].as_i32() == 0
		assert inst.call('tz64', [runtime.Value.i64(i64(u64(0x8000_0000_0000_0000)))])![0].as_i32() == 63
		assert inst.call('tz32', [runtime.Value.i32(0)])![0].as_i32() == 32
		assert inst.call('tz32', [runtime.Value.i32(1)])![0].as_i32() == 0
		assert inst.call('tz32', [runtime.Value.i32(i32(u32(0x8000_0000)))])![0].as_i32() == 31
	}
}

fn test_ssa_wasm_user_bits_module_not_hijacked() ! {
	dir := bits_test_dir('user_bits_mod')
	defer { os.rmdir_all(dir) or {} }
	os.mkdir_all(os.join_path(dir, 'bits'))!
	os.write_file(os.join_path(dir, 'bits', 'bits.v'), 'module bits

pub fn leading_zeros_32(x u32) int {
	if x == 0 {
		return -1
	}
	return int(x + 10)
}

pub fn ones_count_64(x u64) int {
	return int(x + 777)
}
')!
	main_path := os.join_path(dir, 'main.v')
	os.write_file(main_path, 'module main

import bits

pub fn user_lz(x u32) int {
	return bits.leading_zeros_32(x)
}

pub fn user_pop(x u64) int {
	return bits.ones_count_64(x)
}
')!
	for production in [false, true] {
		wasm_path := os.join_path(dir, 'user_bits_${production}.wasm')
		mut args := ['-nocache', '-b', 'wasm', '-path', '${dir}|@vlib|@vmodules']
		if production {
			args << '-prod'
		}
		args << ['-o', wasm_path, main_path]
		res := cmdexec.run(@VEXE, args)
		assert res.exit_code == 0, res.output
		bytes := os.read_bytes(wasm_path)!
		assert !bits_wasm_code_has_opcode(bytes, 0x67), 'user module bits must not be hijacked to i32.clz'
		assert !bits_wasm_code_has_opcode(bytes, 0x7b), 'user module bits must not be hijacked to i64.popcnt'
		mod := runtime.load(bytes)!
		mut inst := runtime.instantiate(mod, [], runtime.Config{})!
		assert inst.call('user_lz', [runtime.Value.i32(0)])![0].as_i32() == -1
		assert inst.call('user_lz', [runtime.Value.i32(5)])![0].as_i32() == 15
		assert inst.call('user_pop', [runtime.Value.i64(0)])![0].as_i32() == 777
	}
	both_path := os.join_path(dir, 'both.v')
	os.write_file(both_path, 'module main

import bits
import math.bits as mb

pub fn user_lz(x u32) int {
	return bits.leading_zeros_32(x)
}

pub fn std_lz(x u32) int {
	return mb.leading_zeros_32(x)
}
')!
	for production in [false, true] {
		wasm_path := os.join_path(dir, 'both_bits_${production}.wasm')
		mut args := ['-nocache', '-b', 'wasm', '-path', '${dir}|@vlib|@vmodules']
		if production {
			args << '-prod'
		}
		args << ['-o', wasm_path, both_path]
		res := cmdexec.run(@VEXE, args)
		assert res.exit_code == 0, res.output
		bytes := os.read_bytes(wasm_path)!
		assert bits_wasm_code_has_opcode(bytes, 0x67), 'stdlib math.bits must emit i32.clz even alongside user module bits'
		mod := runtime.load(bytes)!
		mut inst := runtime.instantiate(mod, [], runtime.Config{})!
		assert inst.call('user_lz', [runtime.Value.i32(0)])![0].as_i32() == -1
		assert inst.call('std_lz', [runtime.Value.i32(0)])![0].as_i32() == 32
	}
}

fn test_ssa_wasm_bits_intrinsic_requires_vroot_and_module() ! {
	dir := bits_test_dir('fake_bits_dir')
	defer { os.rmdir_all(dir) or {} }
	fake_dir := os.join_path(dir, 'vlib', 'math', 'bits')
	os.mkdir_all(fake_dir)!

	// 1. A file in <vroot>/vlib/math/bits declaring `module main` must be rejected
	// even when `vroot` matches `dir` (isolates the module-name check).
	fake_path := os.join_path(fake_dir, 'fake.v')
	os.write_file(fake_path, 'module main

pub fn ones_count_32(x u32) int {
	return int(x) + 100
}

pub fn run_case() int {
	return ones_count_32(5)
}
')!
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(fake_path)
	defer { a.free_parents() }
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	assert tc.errors.len == 0, tc.errors.str()
	tc.annotate_types()
	transform.transform(mut a, &tc)
	mut meta_mod := Gen.new(a, &tc, map[string]bool{})
	meta_mod.set_vroot(dir)
	cfg_mod := meta_mod.ssa_configuration()!
	assert cfg_mod.bits_intrinsics.len == 0, 'module main must not match: ${cfg_mod.bits_intrinsics}'
	mut m_mod := ssa.build_with_options(a, cfg_mod.used_fns, &tc, ssa.BuildOptions{
		target:         ssa.TargetData{ ptr_size: 4 }
		exact_used_fns: true
		source_modules: cfg_mod.source_modules
		source_imports: cfg_mod.source_imports
	})
	mut g_mod := SSAGen.new(m_mod)
	g_mod.configure(cfg_mod.exports, cfg_mod.init_fns, cfg_mod.main_fn)
	g_mod.declare_bits_intrinsics(cfg_mod.bits_intrinsics)
	g_mod.gen()!
	bytes_mod := g_mod.mod.compile()
	assert !bits_wasm_code_has_opcode(bytes_mod, 0x69), 'must not emit i32.popcnt for module main'
	mod_m := runtime.load(bytes_mod)!
	mut inst_m := runtime.instantiate(mod_m, [], runtime.Config{})!
	assert inst_m.call('run_case', [])![0].as_i32() == 105

	// 2. A genuine `module bits` file in <dir>/vlib/math/bits must be rejected
	// when `vroot` is empty, and lowered when `vroot == dir` (isolates the vroot check).
	real_mod_path := os.join_path(fake_dir, 'real_mod.v')
	os.write_file(real_mod_path, "module bits

pub fn ones_count_32(x u32) int {
	return int(x) + 100
}

@[export: 'run_bits']
pub fn run_bits() int {
	return ones_count_32(5)
}
")!
	mut p2 := parser.Parser.new(pref.new_preferences())
	mut a2 := p2.parse_file(real_mod_path)
	defer { a2.free_parents() }
	assert p2.diagnostics.len == 0, p2.diagnostics.str()
	mut tc2 := types.TypeChecker.new(a2)
	tc2.collect(a2)
	_ = tc2.check_semantics_opt(false)
	assert tc2.errors.len == 0, tc2.errors.str()
	tc2.annotate_types()
	transform.transform(mut a2, &tc2)
	old_cwd := os.getwd()
	os.chdir(dir)!
	defer {
		os.chdir(old_cwd) or {}
	}
	for vr in ['', dir] {
		mut meta := Gen.new(a2, &tc2, map[string]bool{})
		if vr.len > 0 {
			meta.set_vroot(vr)
		}
		cfg := meta.ssa_configuration()!
		mut m := ssa.build_with_options(a2, cfg.used_fns, &tc2, ssa.BuildOptions{
			target:         ssa.TargetData{ ptr_size: 4 }
			exact_used_fns: true
			source_modules: cfg.source_modules
			source_imports: cfg.source_imports
		})
		mut g := SSAGen.new(m)
		g.configure(cfg.exports, cfg.init_fns, cfg.main_fn)
		g.declare_bits_intrinsics(cfg.bits_intrinsics)
		g.gen()!
		bytes := g.mod.compile()
		mod := runtime.load(bytes)!
		mut inst := runtime.instantiate(mod, [], runtime.Config{})!
		if vr.len == 0 {
			assert cfg.bits_intrinsics.len == 0, 'empty vroot must not match: ${cfg.bits_intrinsics}'
			assert !bits_wasm_code_has_opcode(bytes, 0x69), 'empty vroot must not emit i32.popcnt'
			assert inst.call('run_bits', [])![0].as_i32() == 105
		} else {
			assert cfg.bits_intrinsics.len == 1, 'matching vroot must register intrinsic: ${cfg.bits_intrinsics}'
			assert bits_wasm_code_has_opcode(bytes, 0x69), 'matching vroot must emit i32.popcnt'
			assert inst.call('run_bits', [])![0].as_i32() == 2
		}
	}
}

fn test_ssa_wasm_bits_intrinsic_rejects_wrong_signature() ! {
	dir := bits_test_dir('wrong_sig_bits')
	defer { os.rmdir_all(dir) or {} }
	bits_dir := os.join_path(dir, 'vlib', 'math', 'bits')
	os.mkdir_all(bits_dir)!
	src_path := os.join_path(bits_dir, 'bits.v')
	os.write_file(src_path, "module bits

type Word64 = u64

pub fn ones_count_32(x u32) i64 {
	return i64(x) + 100
}

pub fn trailing_zeros_64(x i64) int {
	return int(x) + 50
}

pub fn leading_zeros_32(x rune) int {
	return int(x) + 7
}

pub fn trailing_zeros_32(x u32) isize {
	return isize(x) + 13
}

pub fn ones_count_64(x u64) i32 {
	return i32(x) + 19
}

pub fn leading_zeros_64(x Word64) int {
	return int(x) + 23
}

@[export: 'run_wrong_ret_i64']
pub fn run_wrong_ret_i64() i64 {
	return ones_count_32(5)
}

@[export: 'run_signed_param']
pub fn run_signed_param() int {
	return trailing_zeros_64(5)
}

@[export: 'run_rune_param']
pub fn run_rune_param() int {
	return leading_zeros_32(rune(5))
}

@[export: 'run_isize_ret']
pub fn run_isize_ret() isize {
	return trailing_zeros_32(5)
}

@[export: 'run_i32_ret']
pub fn run_i32_ret() i32 {
	return ones_count_64(5)
}

@[export: 'run_alias_param']
pub fn run_alias_param() int {
	return leading_zeros_64(Word64(5))
}
")!
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(src_path)
	defer { a.free_parents() }
	assert !p.diagnostics.any(it.severity == 'error:'), p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	assert tc.errors.len == 0, tc.errors.str()
	tc.annotate_types()
	transform.transform(mut a, &tc)
	mut meta := Gen.new(a, &tc, map[string]bool{})
	meta.set_vroot(dir)
	cfg := meta.ssa_configuration()!
	assert cfg.bits_intrinsics.len == 0, 'wrong-signature helpers must be rejected by frontend: ${cfg.bits_intrinsics}'
	mut m := ssa.build_with_options(a, cfg.used_fns, &tc, ssa.BuildOptions{
		target:         ssa.TargetData{ ptr_size: 4 }
		exact_used_fns: true
		source_modules: cfg.source_modules
		source_imports: cfg.source_imports
	})
	for fn_name in ['bits.ones_count_32', 'bits.trailing_zeros_64', 'bits.leading_zeros_32',
		'bits.trailing_zeros_32', 'bits.ones_count_64', 'bits.leading_zeros_64'] {
		assert m.funcs.any(it.name == fn_name), 'expected compiled helper ${fn_name}'
	}
	mark_noinline_intrinsics(mut m, cfg.bits_intrinsics)
	assert m.noinline_fns.len == 0, 'wrong-signature helpers must not be marked noinline: ${m.noinline_fns}'
	mut g := SSAGen.new(m)
	g.configure(cfg.exports, cfg.init_fns, cfg.main_fn)
	g.declare_bits_intrinsics(cfg.bits_intrinsics)
	g.gen()!
	bytes := g.mod.compile()
	for op in [u8(0x7b), 0x69, 0x79, 0x67, 0x7a, 0x68] {
		assert !bits_wasm_code_has_opcode(bytes, op), 'wrong signature must not emit opcode 0x${op:02x}'
	}
	mod := runtime.load(bytes)!
	mut inst := runtime.instantiate(mod, [], runtime.Config{})!
	assert inst.call('run_wrong_ret_i64', [])![0].as_i64() == 105
	assert inst.call('run_signed_param', [])![0].as_i32() == 55
	assert inst.call('run_rune_param', [])![0].as_i32() == 12
	assert inst.call('run_isize_ret', [])![0].as_i32() == 18
	assert inst.call('run_i32_ret', [])![0].as_i32() == 24
	assert inst.call('run_alias_param', [])![0].as_i32() == 28

	// Defense-in-depth: even if wrong-signature names are supplied directly to
	// the SSA layer, mark_noinline_intrinsics and SSAGen must still reject
	// both wrong return width (u32 -> i64) and signed parameters (i64 -> int).
	forced := {
		'bits.ones_count_32':     u8(0x69)
		'bits.trailing_zeros_64': u8(0x7a)
	}
	mark_noinline_intrinsics(mut m, forced)
	assert m.noinline_fns.len == 0, 'SSA guard must reject wrong-signature helpers: ${m.noinline_fns}'
	mut g2 := SSAGen.new(m)
	g2.configure(cfg.exports, cfg.init_fns, cfg.main_fn)
	g2.declare_bits_intrinsics(forced)
	g2.gen()!
	bytes2 := g2.mod.compile()
	assert !bits_wasm_code_has_opcode(bytes2, 0x69), 'SSA guard must not emit i32.popcnt for i64 return'
	assert !bits_wasm_code_has_opcode(bytes2, 0x7a), 'SSA guard must not emit i64.ctz for signed param'
	mod2 := runtime.load(bytes2)!
	mut inst2 := runtime.instantiate(mod2, [], runtime.Config{})!
	assert inst2.call('run_wrong_ret_i64', [])![0].as_i64() == 105
	assert inst2.call('run_signed_param', [])![0].as_i32() == 55
}

fn test_ssa_wasm_sqrt_intrinsic_requires_stdlib_source_and_exact_types() ! {
	dir := bits_test_dir('sqrt_source')
	defer { os.rmdir_all(dir) or {} }
	math_dir := os.join_path(dir, 'vlib', 'math')
	os.mkdir_all(math_dir)!
	src_path := os.join_path(math_dir, 'sqrt.v')
	for param in ['f64', 'Real'] {
		os.write_file(src_path, "module math

type Real = f64

@[export: 'sqrt']
pub fn sqrt(x ${param}) f64 {
	return f64(x)
}

@[export: 'sqrtf']
pub fn sqrtf(x f32) f64 {
	return f64(x)
}
")!
		mut p := parser.Parser.new(pref.new_preferences())
		mut a := p.parse_file(src_path)
		defer { a.free_parents() }
		assert !p.diagnostics.any(it.severity == 'error:'), p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		_ = tc.check_semantics_opt(false)
		assert tc.errors.len == 0, tc.errors.str()
		tc.annotate_types()
		transform.transform(mut a, &tc)
		mut meta := Gen.new(a, &tc, map[string]bool{})
		for root in ['', math_dir, dir] {
			meta.set_vroot(root)
			cfg := meta.ssa_configuration()!
			if root == dir && param == 'f64' {
				assert cfg.bits_intrinsics == {
					'math.sqrt': u8(0x9f)
				}
			} else {
				assert cfg.bits_intrinsics.len == 0
			}
		}
	}
}
