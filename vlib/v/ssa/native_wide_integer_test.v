module ssa

import os
import v.cmdexec
import v.parser
import v.pref
import v.transform
import v.types

fn test_wide_integer_lowering_keeps_scalar_instructions_on_limbs() {
	source := 'module main
fn probe(signed i64, unsigned u64) {
    value := i128(signed)
    other := u128(unsigned)
    above_u64 := u128(0x10000000000000000)
    same := above_u64 == u128(18446744073709551616)
    arithmetic := value >> 65
    logical := value >>> 65
    combined := (value + i128(1)) ^ i128(other)
    quotient := other / u128(3)
    remainder := other % u128(3)
    narrowed := u64(other)
    pointer := &value
    equal := value == i128(other)
    less := value < i128(-1)
    at_least := other >= u128(1)
    same_pointer := pointer == pointer
    copy := unsafe { *pointer }
    mut compound := value
    compound += i128(other)
    compound -= signed
    compound *= value
    compound |= i128(other)
    compound <<= signed
    compound >>= unsigned
    wide := u128(0x10000000000000000)
    mut unsigned_compound := wide
    unsigned_compound ^= u128(18446744073709551617)
    unsigned_compound >>>= signed
}
fn main() {}
'
	path := os.join_path(os.vtmp_dir(), 'ssa_wide_limbs_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	os.write_file(path, source) or { panic(err) }
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, tc)
	m := build_with_used(a, map[string]bool{}, tc)
	mut functions := 0
	mut arithmetic_shifts := 0
	mut logical_shifts := 0
	mut pointer_comparisons := 0
	for function in m.funcs {
		if function.name != 'probe' { continue }
		functions++
		for block in function.blocks {
			for id in m.blocks[block].instrs {
				instruction := m.instrs[m.values[id].index]
				if instruction.op in [.add, .sub, .mul, .sdiv, .udiv, .srem, .urem, .shl, .ashr,
					.lshr, .and_, .or_, .xor, .eq, .ne, .lt, .le, .gt, .ge, .ult, .ule, .ugt, .uge] {
					for operand in instruction.operands {
						typ := m.type_store.types[m.values[operand].typ]
						assert typ.kind != .struct_t, '${instruction.op} consumed an aggregate'
					}
				}
				if instruction.op == .ashr { arithmetic_shifts++ }
				if instruction.op == .lshr { logical_shifts++ }
				if instruction.op == .eq
					&& m.type_store.types[m.values[instruction.operands[0]].typ].kind == .ptr_t {
					pointer_comparisons++
				}
			}
		}
	}
	assert functions == 1
	assert arithmetic_shifts >= 3
	assert logical_shifts >= 1
	assert pointer_comparisons == 1
}

fn test_wide_integer_comparisons_lower_to_limb_instructions() {
	source := 'module main
fn compare_u_eq(a u128, b u128) bool { return a == b }
fn compare_u_ne(a u128, b u128) bool { return a != b }
fn compare_u_lt(a u128, b u128) bool { return a < b }
fn compare_u_le(a u128, b u128) bool { return a <= b }
fn compare_u_gt(a u128, b u128) bool { return a > b }
fn compare_u_ge(a u128, b u128) bool { return a >= b }
fn compare_i_eq(a i128, b i128) bool { return a == b }
fn compare_i_ne(a i128, b i128) bool { return a != b }
fn compare_i_lt(a i128, b i128) bool { return a < b }
fn compare_i_le(a i128, b i128) bool { return a <= b }
fn compare_i_gt(a i128, b i128) bool { return a > b }
fn compare_i_ge(a i128, b i128) bool { return a >= b }
fn main() {}
'
	path := os.join_path(os.vtmp_dir(), 'ssa_wide_comparisons_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	os.write_file(path, source) or { panic(err) }
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, tc)
	m := build_with_used(a, map[string]bool{}, tc)
	mut eq_count := 0
	mut unsigned_low_comparisons := 0
	mut signed_high_comparisons := 0
	mut selects := 0
	for function in m.funcs {
		if !function.name.starts_with('compare_') { continue }
		for block in function.blocks {
			for id in m.blocks[block].instrs {
				instruction := m.instrs[m.values[id].index]
				if instruction.op == .eq { eq_count++ }
				if instruction.op in [.ult, .ule, .ugt, .uge] {
					unsigned_low_comparisons++
				}
				if instruction.op in [.lt, .le, .gt, .ge] {
					signed_high_comparisons++
				}
				if instruction.op == .select { selects++ }
				if instruction.op in [.eq, .ne, .lt, .le, .gt, .ge, .ult, .ule, .ugt, .uge] {
					for operand in instruction.operands {
						typ := m.type_store.types[m.values[operand].typ]
						assert typ.kind != .struct_t, '${instruction.op} consumed an aggregate'
					}
				}
			}
		}
	}
	assert eq_count >= 10
	assert unsigned_low_comparisons >= 12
	assert signed_high_comparisons >= 4
	assert selects == 0
}

fn test_unsupported_wide_integer_operations_fail_before_scalar_lowering() {
	// Build one small source-pipeline driver, then isolate each expected panic in
	// its own process. Every fixture must pass parsing and type checking first.
	dir := os.join_path(os.vtmp_dir(), 'ssa_wide_diagnostics_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	driver_source := os.join_path(dir, 'driver.v')
	driver := os.join_path(dir, 'driver')
	os.write_file(driver_source, r'module main
import os
import v.parser
import v.pref
import v.ssa
import v.transform
import v.types
fn main() {
    mut p := parser.Parser.new(pref.new_preferences())
    mut a := p.parse_file(os.args[1])
    assert p.diagnostics.len == 0, p.diagnostics.str()
    mut tc := types.TypeChecker.new(a)
    tc.collect(a)
    tc.annotate_types()
    assert tc.errors.len == 0, tc.errors.str()
    transform.transform(mut a, tc)
    m := ssa.build_with_used(a, map[string]bool{}, tc)
    assert m.funcs.any(it.name == "probe")
}
') or { panic(err) }
	built := cmdexec.run(@VEXE, ['-gc', 'none', '-o', driver, driver_source])
	assert built.exit_code == 0, built.output
	cases := [
		// Negation, complement, multiplication, division, shifts, ++/--, compound
		// assignments, float and pointer conversions, ranges and literals wider than
		// 64 bits are lowered; gen/arm64/native_wide_integer_test.v runs them.
		'fn probe() u128 { return u128(0x1_0000_0000_0000_0000_0000_0000_0000_0000) }',
		'fn probe(i u128) int { a := [1, 2, 3]!\nreturn a[i] }',
		'fn probe(i u128) int { a := [1, 2, 3]\nreturn a[i] }',
		'fn probe(i u128) u8 { return "abc"[i] }',
		'fn probe(i u128) []int { a := [1, 2, 3]!\nreturn a[i..] }',
		'fn probe(i u128) []int { a := [1, 2, 3]\nreturn a[..i] }',
		'fn probe(i u128) string { return "abc"[i..] }',
		'fn probe(i u128) { mut a := [1, 2, 3]!\na[i] = 4 }',
		'fn probe(i u128) int { a := [1, 2, 3]!\nreturn unsafe { &a[0] }[i] }',
	]
	for index, source in cases {
		path := os.join_path(dir, 'case_${index}.v')
		os.write_file(path, 'module main\n${source}\nfn main() {}\n') or { panic(err) }
		result := os.exec([driver, path])
		assert result.exit_code != 0, source
		assert result.output.contains('ssa: unsupported 128-bit'), '${source}\n${result.output}'
	}
}

fn wide_division_module(arch string) &Module {
	source := 'module main
fn divide(a u128, b u128) u128 { return a / b }
fn modulo(a u128, b u128) u128 { return a % b }
fn main() {}
'
	path := os.join_path(os.vtmp_dir(), 'ssa_wide_division_${arch}_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	os.write_file(path, source) or { panic(err) }
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, tc)
	return build_with_options(a, map[string]bool{}, tc, BuildOptions{
		target: TargetData{
			arch: arch
		}
	})
}

fn wide_division_shape(m &Module) (int, int) {
	mut helper_calls := 0
	mut loop_blocks := 0
	for function in m.funcs {
		if function.name !in ['divide', 'modulo'] {
			continue
		}
		for block in function.blocks {
			if m.blocks[block].name.starts_with('wide_div_') {
				loop_blocks++
			}
			for id in m.blocks[block].instrs {
				instruction := m.instrs[m.values[id].index]
				if instruction.op == .call
					&& m.values[instruction.operands[0]].name in ['__udivti3', '__umodti3'] {
					helper_calls++
				}
			}
		}
	}
	return helper_calls, loop_blocks
}

fn test_unsigned_wide_division_is_inline_only_on_amd64() {
	amd64_calls, amd64_loops := wide_division_shape(wide_division_module('amd64'))
	assert amd64_calls == 0
	assert amd64_loops > 0
	arm64_calls, arm64_loops := wide_division_shape(wide_division_module('arm64'))
	assert arm64_calls == 2
	assert arm64_loops == 0
}
