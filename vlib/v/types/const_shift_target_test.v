module types

import os
import v.parser
import v.pref

fn const_shift_target_check(source string) ([]TypeError, []TypeError) {
	path := os.join_path(os.vtmp_dir(), 'const_shift_target_${os.getpid()}.v')
	os.write_file(path, source) or { panic(err) }
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	assert p.diagnostics.filter(it.severity == 'error:').len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.diagnostic_files[path] = true
	tc.check_semantics()
	return tc.errors.clone(), tc.notices.clone()
}

fn test_constant_shift_counts_preserve_platform_unsigned_wrapping() {
	saved_bits := platform_int_bits()
	defer { set_platform_int_bits(saved_bits) }
	for bits in [32, 64] {
		set_platform_int_bits(bits)
		for typ in ['uint', 'usize'] {
			errors, _ := const_shift_target_check('type Count = ${typ}
const count = Count(4294967295) + 1
fn main() { _ = u64(1) << count }')
			assert errors.len == if bits == 32 { 0 } else { 1 }, '${bits}: ${errors}'
			if bits == 64 {
				assert errors[0].msg == 'shift count for type `u64` too large (maximum: 63 bits)'
			}
		}
	}
}

fn test_const_shift_generic_work_survives_deep_and_repeated_calls() {
	mut source := ''
	for name in ['deep', 'repeated'] {
		source += 'fn ${name}0[T]() T { return T(1) << 8 }\n'
		for depth in 1 .. 41 {
			source += 'fn ${name}${depth}[T]() T { return ${name}${depth - 1}[T]() }\n'
		}
	}
	source += 'fn main() { _ = deep40[u8]()\n _ = repeated40[u8]()\n _ = repeated2[u8]() }'
	errors, notices := const_shift_target_check(source)
	assert errors.filter(it.msg.starts_with('shift count for type ')).len == 2, errors.str()
	assert notices.len == 0, notices.str()
}

fn test_const_shift_generic_chain_without_candidate_operations() {
	mut source := 'fn level0[T]() T { return T(1) }\n'
	for depth in 1 .. 601 {
		source += 'fn level${depth}[T]() T { return level${depth - 1}[T]() }\n'
	}
	source += 'fn main() {\n'
	for depth in 0 .. 601 {
		source += '_ = level${depth}[u8]()\n'
	}
	source += '}\n'
	errors, notices := const_shift_target_check(source)
	assert errors.len == 0, errors.str()
	assert notices.len == 0, notices.str()
}

struct EnumShiftProbe {
	name string
	expr string
}

fn test_wide_enum_shift_counts_match_c() {
	$if windows || x32 {
		return
	}
	os.find_abs_path_of_executable('clang') or { return }
	vexe := os.getenv('VEXE')
	path := os.join_path(os.vtmp_dir(), 'wide_enum_shift_probe_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	probes := [
		EnumShiftProbe{'first', '0'},
		EnumShiftProbe{'shadow', 'first + 1'},
		EnumShiftProbe{'shadow_underflow', 'first - 1'},
		EnumShiftProbe{'cast', 'u8(u64(318) + 1)'},
		EnumShiftProbe{'narrow', 'i64(u8(1) - u8(2)) + i64(2)'},
		EnumShiftProbe{'qualified', 'i64(ProbeCount.cast) + 1'},
		EnumShiftProbe{'other_enum', 'i64(OtherProbeAlias.start) + 1'},
		EnumShiftProbe{'helper', 'probe_shift_count(1)'},
		EnumShiftProbe{'power', 'i64(2) ** i64(6)'},
		EnumShiftProbe{'negative_power', 'i64(3) ** i64(-1)'},
		EnumShiftProbe{'division', 'i64(130) / i64(2)'},
		EnumShiftProbe{'remainder', 'i64(129) % i64(65)'},
		// A C expression can contain zero divisors in a branch that it never evaluates.
		EnumShiftProbe{'zero_division', 'if 0 < 1 { 0 } else { 42 / (i64(3) ** i64(-1)) }'},
		EnumShiftProbe{'zero_remainder', 'if 0 < 1 { 0 } else { 42 % (i64(3) ** i64(-1)) }'},
		EnumShiftProbe{'shift63', '((u128(0) << 63) | 63)'},
		EnumShiftProbe{'shift64', 'u128(1) << 64'},
		// The enum evaluator folds the power before testing the negative shift count.
		EnumShiftProbe{'shift_negative', 'u128(1) << (i64(3) ** i64(-1) - 1)'},
		EnumShiftProbe{'min_i64', '((i64(first) >> 6) ^ 1) << 63'},
	]
	mut enum_source := 'const first = 64
enum OtherProbe { start = 63 }
type OtherProbeAlias = OtherProbe
@[comptime]
fn probe_shift_count(n i64) i64 { return n + 63 }
@[_allow_multiple_values]
enum ProbeCount as u128 {
'
	mut members := []string{}
	for probe in probes {
		enum_source += '${probe.name} = ${probe.expr}\nafter_${probe.name}\n'
		members << probe.name
		members << 'after_${probe.name}'
	}
	enum_source += '}\nfn main() {\n'
	mut c_source := enum_source
	mut check_source := enum_source
	for name in members {
		c_source += "println('probe ' + u64(ProbeCount.${name}).str())\n"
		check_source += 'println(u64(1) << u64(ProbeCount.${name}))\n'
	}
	os.write_file(path, c_source + '}\n')!
	run := os.exec([vexe, '-cc', 'clang', '-check-overflow', 'run', path])
	assert run.exit_code == 0, run.output
	values := run.output.split_into_lines().filter(it.starts_with('probe ')).map(it.all_after('probe ').u64())
	assert values.len == members.len, run.output

	os.write_file(path, check_source + '}\n')!
	check := os.exec([vexe, '-check', path])
	assert check.exit_code != 0, check.output
	errors := check.output.split_into_lines().filter(it.contains(': error: '))
	first_shift_line := enum_source.count('\n') + 1
	mut expected_count := 0
	println('Initializer | C value as u64 | Checker reported')
	for i, value in values {
		line := first_shift_line + i
		reported := errors.any(it.contains(':${line}:') && it.ends_with('shift count for type `u64` too large (maximum: 63 bits)'))
		assert reported == (value >= 64), '${members[i]} = ${value}\n${check.output}'
		if reported {
			expected_count++
		}
		form := if i % 2 == 0 { probes[i / 2].expr } else { 'implicit after ${probes[i / 2].name}' }
		println('${form} | ${value} | ${if reported { 'yes' } else { 'no' }}')
	}
	assert errors.len == expected_count, check.output

	// A reachable division or remainder by zero has no C value to compare.
	errors_with_zero_divisors, _ := const_shift_target_check('enum ZeroCount as u128 {
	div_zero = 42 / (i64(3) ** i64(-1))
	after_div
	mod_zero = 42 % (i64(3) ** i64(-1))
	after_mod
}
fn main() {
	_ = u64(1) << u64(ZeroCount.div_zero)
	_ = u64(1) << u64(ZeroCount.after_div)
	_ = u64(1) << u64(ZeroCount.mod_zero)
	_ = u64(1) << u64(ZeroCount.after_mod)
}')
	assert errors_with_zero_divisors.len == 0, errors_with_zero_divisors.str()
}

struct EnumOperandProbe {
	form string
	name string
	expr string
	want u64 // the value the C backend gives the member (dev 2942558e35 and this change alike)
}

const enum_operand_lib = 'module lib

pub type Wide = u64

pub const top = u64(0xffffffffffffffff)
pub const neg8 = i8(-1)
pub const max32 = u32(0xffffffff)
pub const wide = Wide(0xffffffffffffffff)
pub const from_top = top
pub const flip = u64(0xffffffffffffffff)

@[_allow_multiple_values]
pub enum LibProbe as u128 {
'

const enum_operand_main = 'module main

import lib
import lib as l

type Wide = u64
type Narrow = i8

const top = u64(0xffffffffffffffff)
const neg64 = i64(-1)
const max32 = u32(0xffffffff)
const neg32 = i32(-1)
const top32 = i32(0x7fffffff)
const max16 = u16(0xffff)
const neg16 = i16(-1)
const top16 = i16(0x7fff)
const neg8 = i8(-1)
const top8 = i8(127)
const max8 = u8(0xff)
const negsize = isize(-1)
const maxsize = usize(0xffffffffffffffff)
const wide = Wide(0xffffffffffffffff)
const narrow = Narrow(-1)
const from_top = top
const from_from = from_top
const letter = `a`
const plain = -1
const halved = top >> 1
const masked32 = max32 & 0xffffffff
const first = u8(7)
const shift8 = u8(58)
const half = f64(7)
const flip = i64(-1)

@[comptime]
fn probe_helper() i64 {
	return i64((top >> 58) & 127)
}

@[_allow_multiple_values]
enum Probe as u128 {
	first = 300
	half = 128
'

// enum_operand_c_folded reports whether C generation emits the member as an integer.
fn enum_operand_c_folded(c_code string, c_name string) bool {
	prefix := '#define ${c_name} (('
	for line in c_code.split_into_lines() {
		if line.starts_with(prefix) {
			value := line.all_after(')(').all_before_last('))').trim_left('-')
			return value.len > 0 && value.bytes().all(it.is_digit())
		}
	}
	return false
}

// Each operand form must have the type C generation folds it in: a count is reported exactly
// where C folds a value that is negative or 64 or more, and a member that C generation leaves
// to the C compiler is not reported.
fn test_wide_enum_operand_types_match_c() {
	$if windows || x32 {
		return
	}
	os.find_abs_path_of_executable('clang') or { return }
	vexe := os.getenv('VEXE')
	dir := os.join_path(os.vtmp_dir(), 'wide_enum_operand_probe_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(os.join_path(dir, 'lib'))!
	defer { os.rmdir_all(dir) or {} }
	probes := [
		EnumOperandProbe{'u64 constant', 'u64_shr', '(top >> 58) & 127', 63},
		EnumOperandProbe{'u64 constant', 'u64_shr_x', '((top >> 58) & 127) ^ 127', 64},
		EnumOperandProbe{'u64 constant', 'u64_ushr', '(top >>> 58) & 127', 63},
		EnumOperandProbe{'u64 constant', 'u64_div', 'top / 0x200000000000000', 127},
		EnumOperandProbe{'u64 constant', 'u64_mod', '(top % 100) & 127', 15},
		EnumOperandProbe{'i64 constant', 'i64_shr', '(neg64 >> 58) & 127', 127},
		EnumOperandProbe{'i64 constant', 'i64_ushr', '(neg64 >>> 58) & 127', 63},
		EnumOperandProbe{'i64 constant', 'i64_div', 'neg64 / 0x200000000000000', 0},
		EnumOperandProbe{'i64 constant', 'i64_mod', '(neg64 % 100) & 127', 127},
		EnumOperandProbe{'u32 constant', 'u32_shr', '(max32 >> 26) & 127', 63},
		EnumOperandProbe{'u32 constant', 'u32_ushr', '(max32 >>> 26) & 127', 63},
		EnumOperandProbe{'u32 constant', 'u32_div', '(max32 + 1) / 67108864', 0},
		EnumOperandProbe{'u32 constant', 'u32_mod', '(max32 % 100) & 127', 95},
		EnumOperandProbe{'i32 constant', 'i32_shr', '(neg32 >> 26) & 127', 127},
		EnumOperandProbe{'i32 constant', 'i32_ushr', '(neg32 >>> 26) & 127', 63},
		EnumOperandProbe{'i32 constant', 'i32_ushr_x', '((neg32 >>> 26) & 127) ^ 127', 64},
		EnumOperandProbe{'i32 constant', 'i32_div', '(top32 + 1) / 67108864', 18446744073709551584},
		EnumOperandProbe{'i32 constant', 'i32_mod', '(neg32 % 100) & 127', 127},
		EnumOperandProbe{'u16 constant', 'u16_shr', '(max16 >> 10) & 127', 63},
		EnumOperandProbe{'u16 constant', 'u16_ushr', '(max16 >>> 10) & 127', 63},
		EnumOperandProbe{'u16 constant', 'u16_div', '(max16 + 1) / 1024', 0},
		EnumOperandProbe{'u16 constant', 'u16_mod', '(max16 % 100) & 127', 35},
		EnumOperandProbe{'i16 constant', 'i16_ushr', '(neg16 >>> 10) & 127', 63},
		EnumOperandProbe{'i16 constant', 'i16_div', '(top16 + 1) / 1024', 18446744073709551584},
		EnumOperandProbe{'i8 constant', 'i8_shr', '(neg8 >> 2) & 127', 127},
		EnumOperandProbe{'i8 constant', 'i8_ushr', '(neg8 >>> 2) & 127', 63},
		EnumOperandProbe{'i8 constant', 'i8_ushr_x', '((neg8 >>> 2) & 127) ^ 127', 64},
		EnumOperandProbe{'i8 constant', 'i8_div', '(top8 + 1) / 4', 18446744073709551584},
		EnumOperandProbe{'i8 constant', 'i8_mod', '(top8 + 1) % 100', 18446744073709551588},
		EnumOperandProbe{'u8 constant', 'u8_shr', '(max8 >> 2) & 127', 63},
		EnumOperandProbe{'u8 constant', 'u8_ushr', '(max8 >>> 2) & 127', 63},
		EnumOperandProbe{'u8 constant', 'u8_div', '(max8 + 1) / 4', 0},
		EnumOperandProbe{'u8 constant', 'u8_mod', '(max8 + 65) % 100', 64},
		EnumOperandProbe{'isize constant', 'isize_shr', '(negsize >> 58) & 127', 127},
		EnumOperandProbe{'isize constant', 'isize_ushr', '(negsize >>> 58) & 127', 63},
		EnumOperandProbe{'isize constant', 'isize_div', 'negsize / 0x200000000000000', 0},
		EnumOperandProbe{'isize constant', 'isize_mod', '(negsize % 100) & 127', 127},
		EnumOperandProbe{'usize constant', 'usize_shr', '(maxsize >> 58) & 127', 63},
		EnumOperandProbe{'usize constant', 'usize_shr_x', '((maxsize >> 58) & 127) ^ 127', 64},
		EnumOperandProbe{'usize constant', 'usize_ushr', '(maxsize >>> 58) & 127', 63},
		EnumOperandProbe{'usize constant', 'usize_div', 'maxsize / 0x200000000000000', 127},
		EnumOperandProbe{'usize constant', 'usize_mod', '(maxsize % 100) & 127', 15},
		EnumOperandProbe{'u64 alias constant', 'alias_shr', '(wide >> 58) & 127', 63},
		EnumOperandProbe{'u64 alias constant', 'alias_shr_x', '((wide >> 58) & 127) ^ 127', 64},
		EnumOperandProbe{'u64 alias constant', 'alias_ushr', '(wide >>> 58) & 127', 63},
		EnumOperandProbe{'u64 alias constant', 'alias_div', 'wide / 0x200000000000000', 127},
		EnumOperandProbe{'u64 alias constant', 'alias_mod', '(wide % 100) & 127', 15},
		EnumOperandProbe{'i8 alias constant', 'narrow_ushr', '(narrow >>> 2) & 127', 63},
		EnumOperandProbe{'i8 alias constant', 'narrow_ushr_x', '((narrow >>> 2) & 127) ^ 127', 64},
		EnumOperandProbe{'i8 alias constant', 'narrow_div', '(narrow & 127) / 2', 63},
		EnumOperandProbe{'constant from a constant', 'from_shr', '(from_top >> 58) & 127', 63},
		EnumOperandProbe{'constant from a constant', 'from_ushr', '(from_top >>> 58) & 127', 63},
		EnumOperandProbe{'constant from a constant', 'from_mod', '(from_top % 100) & 127', 15},
		EnumOperandProbe{'constant from a constant chain', 'from_from_shr_x', '((from_from >> 58) & 127) ^ 127', 64},
		EnumOperandProbe{'constant from a constant chain', 'from_from_div', 'from_from / 0x200000000000000', 127},
		EnumOperandProbe{'rune literal constant', 'letter_shr', 'letter >> 1', 48},
		EnumOperandProbe{'rune literal constant', 'letter_ushr', 'letter >>> 1', 48},
		EnumOperandProbe{'rune literal constant', 'letter_div', 'letter / 2', 48},
		EnumOperandProbe{'rune literal constant', 'letter_mod', 'letter % 64', 33},
		EnumOperandProbe{'int literal constant', 'plain_shr', '(plain >> 58) & 127', 127},
		EnumOperandProbe{'int literal constant', 'plain_ushr', '(plain >>> 58) & 127', 63},
		EnumOperandProbe{'int literal constant', 'plain_div', 'plain / 0x200000000000000', 0},
		EnumOperandProbe{'int literal constant', 'plain_mod', '(plain % 100) & 127', 127},
		EnumOperandProbe{'u64 expression constant', 'halved_shr', '(halved >> 57) & 127', 127},
		EnumOperandProbe{'u64 expression constant', 'halved_div', 'halved / 0x200000000000000', 127},
		EnumOperandProbe{'u32 expression constant', 'masked_ushr', '(masked32 >>> 26) & 127', 63},
		EnumOperandProbe{'u32 expression constant', 'masked_mod', '(masked32 % 100) & 127', 95},
		EnumOperandProbe{'constant shadowed by a member', 'shadow_shr', 'first >> 2', 75},
		EnumOperandProbe{'constant shadowed by a member', 'shadow_ushr', '(first >>> 2) & 127', 11},
		EnumOperandProbe{'constant shadowed by a member', 'shadow_div', 'first / 2', 22},
		EnumOperandProbe{'constant shadowed by a member', 'shadow_mod', 'first % 7', 2},
		EnumOperandProbe{'nested parentheses', 'paren_shr', '(((top)) >> 58) & 127', 63},
		EnumOperandProbe{'nested parentheses', 'paren_div', '((top)) / 0x200000000000000', 127},
		EnumOperandProbe{'nested casts', 'cast_shr', '((u64((neg64))) >> 58) & 127', 63},
		EnumOperandProbe{'nested casts', 'cast_ushr', '((u32((top))) >>> 26) & 127', 63},
		EnumOperandProbe{'nested casts', 'cast_div', '(u8((top)) + 1) / 4', 0},
		EnumOperandProbe{'nested casts', 'cast_mod', '(i64(u32(top)) % 100) & 127', 95},
		EnumOperandProbe{'nested i32 constant', 'nested_i32_ushr', '(((neg32)) >>> 26) & 127', 63},
		EnumOperandProbe{'nested i32 constant', 'nested_i32_cast_ushr', '(i32((neg32)) >>> 26) & 127', 63},
		EnumOperandProbe{'nested i8 constant', 'nested_i8_ushr_x', '((((neg8)) >>> 2) & 127) ^ 127', 64},
		EnumOperandProbe{'nested i8 constant', 'nested_i8_cast_div', '((i8((top8)) + 1) / 4) & 127', 96},
		EnumOperandProbe{'nested u8 constant', 'nested_u8_mod', '(((max8)) + 65) % 100', 64},
		EnumOperandProbe{'nested usize constant', 'nested_usize_div', '((maxsize)) / 0x200000000000000', 127},
		EnumOperandProbe{'nested usize constant', 'nested_usize_cast_mod', '(usize((maxsize)) % 100) & 127', 15},
		EnumOperandProbe{'nested alias constant', 'nested_alias_mod', '(((wide)) % 100) & 127', 15},
		EnumOperandProbe{'nested alias constant', 'nested_alias_cast_shr', '(Wide((wide)) >> 58) & 127', 63},
		EnumOperandProbe{'nested constant chain', 'nested_from_mod', '(((from_from)) % 100) & 127', 15},
		EnumOperandProbe{'nested constant chain', 'nested_from_cast_shr_x', '((u64((from_from)) >> 58) & 127) ^ 127', 64},
		EnumOperandProbe{'nested literal constant', 'nested_plain_shr', '(((plain)) >> 58) & 127', 127},
		EnumOperandProbe{'nested literal constant', 'nested_letter_cast_div', 'rune((letter)) / 2', 48},
		EnumOperandProbe{'nested expression constant', 'nested_halved_shr', '(((halved)) >> 57) & 127', 127},
		EnumOperandProbe{'nested shadowed constant', 'nested_shadow_div', '((first)) / 2', 22},
		EnumOperandProbe{'nested shadowed constant', 'nested_shadow_cast_ushr', '(u8((first)) >>> 2) & 127', 11},
		EnumOperandProbe{'float constant shadowed by a member', 'shadow_float_div', 'u64(half / 2)', 64},
		EnumOperandProbe{'float constant shadowed by a member', 'shadow_float_div_small', 'u64(half / 4)', 32},
		EnumOperandProbe{'nested right operand', 'nested_right_div', '((100 / ((top))) & 127) + 36', 36},
		EnumOperandProbe{'nested right operand', 'nested_right_mod', '(1000 % u64((neg64))) & 127', 104},
		EnumOperandProbe{'nested right operand', 'nested_right_narrow_mod', '((300 % ((max8))) + 19)', 64},
		EnumOperandProbe{'nested right operand', 'nested_right_shr', '(top >> ((shift8))) & 127', 63},
		EnumOperandProbe{'cast to an alias', 'alias_cast_shr', '(Wide(neg64) >> 58) & 127', 63},
		EnumOperandProbe{'cast to an alias', 'alias_cast_ushr', '(Narrow(top) >>> 2) & 127', 63},
		EnumOperandProbe{'cast to another module alias', 'module_cast_shr', '(lib.Wide(neg64) >> 58) & 127', 63},
		EnumOperandProbe{'cast to an import alias', 'import_cast_shr', '(l.Wide(neg64) >> 58) & 127', 63},
		EnumOperandProbe{'cast to an import alias', 'import_cast_div', 'l.Wide(neg64) / 0x200000000000000', 127},
		EnumOperandProbe{'member shorthand', 'member_shr', '.first >> 2', 75},
		EnumOperandProbe{'member shorthand', 'member_ushr', '.first >>> 3', 37},
		EnumOperandProbe{'member shorthand', 'member_div', '.first / 4', 75},
		EnumOperandProbe{'member shorthand', 'member_mod', '.first % 7', 6},
		EnumOperandProbe{'right operand', 'right_div', '((100 / top) & 127) + 36', 36},
		EnumOperandProbe{'right operand', 'right_mod', '(1000 % top) & 127', 104},
		EnumOperandProbe{'right operand', 'right_shr', '(top >> shift8) & 127', 63},
		EnumOperandProbe{'right operand', 'right_ushr', '(neg64 >>> shift8) & 127', 63},
		EnumOperandProbe{'right operand', 'right_cast_shr', '(top >> u8(i64(314))) & 127', 63},
		EnumOperandProbe{'right operand', 'right_narrow_mod', '300 % max8', 45},
		EnumOperandProbe{'both operands', 'both_div', 'top / from_top', 1},
		EnumOperandProbe{'both operands', 'both_mod', '(top % (wide - 1)) + 63', 64},
		EnumOperandProbe{'other module constant', 'selector_shr', '(lib.top >> 58) & 127', 63},
		EnumOperandProbe{'other module constant', 'selector_div', 'lib.top / 0x200000000000000', 127},
		EnumOperandProbe{'import alias constant', 'import_shr_x', '((l.top >> 58) & 127) ^ 127', 64},
		EnumOperandProbe{'import alias constant', 'import_mod', '(l.max32 % 100) & 127', 95},
		EnumOperandProbe{'compile-time helper', 'helper', 'probe_helper()', 127},
	]
	lib_probes := [
		EnumOperandProbe{'enum of another module', 'lib_shr', '(top >> 58) & 127', 63},
		EnumOperandProbe{'enum of another module', 'lib_shr_x', '((top >> 58) & 127) ^ 127', 64},
		EnumOperandProbe{'enum of another module', 'lib_ushr', '(neg8 >>> 2) & 127', 63},
		EnumOperandProbe{'enum of another module', 'lib_ushr_x', '((neg8 >>> 2) & 127) ^ 127', 64},
		EnumOperandProbe{'enum of another module', 'lib_div', 'wide / 0x200000000000000', 127},
		EnumOperandProbe{'enum of another module', 'lib_mod', '(from_top % 100) & 127', 15},
		EnumOperandProbe{'enum of another module', 'lib_nested_shr_x', '(((((top)) >> 58) & 127) ^ 127)', 64},
		EnumOperandProbe{'enum of another module', 'lib_nested_cast_shr', '(u64((neg8)) >> 58) & 127', 63},
		EnumOperandProbe{'enum of another module', 'lib_right_mod', '(1000 % ((wide))) & 127', 104},
		EnumOperandProbe{'enum of another module', 'lib_u32_div', '(max32 + 1) / 67108864', 0},
		EnumOperandProbe{'enum of another module, constant named like one of main', 'lib_flip_shr', '(flip >> 58) & 127', 63},
		EnumOperandProbe{'enum of another module, constant named like one of main', 'lib_flip_shr_x', '((flip >> 58) & 127) ^ 127', 64},
	]
	mut lib_source := enum_operand_lib
	for probe in lib_probes {
		lib_source += '\t${probe.name} = ${probe.expr}\n'
	}
	os.write_file(os.join_path(dir, 'lib', 'lib.v'), lib_source + '}\n')!
	mut enum_source := enum_operand_main
	mut members := []EnumOperandProbe{}
	mut refs := []string{}
	mut c_names := []string{}
	for probe in probes {
		enum_source += '\t${probe.name} = ${probe.expr}\n'
		members << probe
		refs << 'Probe.${probe.name}'
		c_names << 'Probe__${probe.name}'
	}
	for probe in lib_probes {
		members << probe
		refs << 'lib.LibProbe.${probe.name}'
		c_names << 'lib__LibProbe__${probe.name}'
	}
	enum_source += '}\n\nfn main() {\n'
	mut c_source := enum_source
	mut check_source := enum_source
	for ref in refs {
		c_source += "\tprintln('probe ' + u64(${ref}).str())\n"
		check_source += '\tprintln(u64(1) << u64(${ref}))\n'
	}
	main_path := os.join_path(dir, 'main.v')
	os.write_file(main_path, c_source + '}\n')!
	run := os.exec([vexe, '-nocache', '-cc', 'clang', '-check-overflow', 'run', dir])
	assert run.exit_code == 0, run.output
	values := run.output.split_into_lines().filter(it.starts_with('probe ')).map(it.all_after('probe ').u64())
	assert values.len == members.len, run.output
	c_path := os.join_path(dir, 'probe.c')
	generated := os.exec([vexe, '-nocache', '-cc', 'clang', '-check-overflow', '-o', c_path, dir])
	assert generated.exit_code == 0, generated.output
	c_code := os.read_file(c_path)!

	os.write_file(main_path, check_source + '}\n')!
	check := os.exec([vexe, '-nocache', '-message-limit', '1000', '-check', dir])
	errors := check.output.split_into_lines().filter(it.contains(': error: '))
	first_shift_line := enum_source.count('\n') + 1
	mut expected_count := 0
	mut mismatches := []string{}
	println('Form | Initializer | C value as u64 | C folds | Checker reported')
	for i, value in values {
		folded := enum_operand_c_folded(c_code, c_names[i])
		if value != members[i].want {
			mismatches << '${refs[i]} = ${members[i].expr}: C ${value}, recorded ${members[i].want}'
		}
		reported := errors.any(it.contains('main.v:${first_shift_line + i}:')
			&& it.ends_with('shift count for type `u64` too large (maximum: 63 bits)'))
		if reported != (folded && value >= 64) {
			mismatches << '${refs[i]} = ${members[i].expr}: C ${value}, folded: ${folded}, reported: ${reported}'
		}
		if reported {
			expected_count++
		}
		println('${members[i].form} | `${members[i].expr}` | ${value} | ${if folded {
			'yes'
		} else {
			'no'
		}} | ${if reported { 'yes' } else { 'no' }}')
	}
	assert mismatches.len == 0, mismatches.join('\n') + '\n' + check.output
	assert errors.len == expected_count, check.output
}
