module main

import os

fn run_translated_scalar_compiler(args []string) os.Result {
	mut command := [@VEXE]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		if job in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			command << ['-gc', 'none']
			$if glibc ? {
				if job == 'sanitize-memory-clang' {
					command << ['-d', 'glibc']
				} else {
					command << '-glibc'
				}
			}
		}
	}
	return os.exec([...command, ...args])
}

fn test_translated_static_globals_use_c_int_width() {
	root := os.join_path(os.vtmp_dir(), 'v3_translated_static_globals_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'translated_static_globals' }")!
	os.mkdir_all(os.join_path(root, 'values'))!
	os.write_file(os.join_path(root, 'values', 'values.v'), 'module values\npub const unsigned = u32(0xffff_ffff)\n')!
	os.mkdir_all(os.join_path(root, 'other'))!
	os.write_file(os.join_path(root, 'other', 'other.v'), 'module other\npub const unsigned = u64(0x1_ffff_ffff)\n')!
	os.write_file(os.join_path(root, 'translated.v'), '@[translated]
module main
import values as data
type StaticInt = int
type StaticRow = [2]StaticInt
struct StaticHolder { value int }
const static_unsigned = u32(0xffff_ffff)
__global (
	translated_static int = u32(0xffff_ffff)
	translated_static_alias StaticInt = static_unsigned
	translated_static_parens int = (u32(0xffff_ffff))
	translated_static_float int = f64(-1.5)
	translated_static_wide i64 = u32(0xffff_ffff)
	translated_static_array [2]int = [u32(0xffff_ffff), u32(0x8000_0000)]!
	translated_static_nested [1][2]int = [[u32(0xffff_ffff), u32(0x8000_0000)]!]!
	translated_static_row StaticRow = [u32(0xffff_ffff), u32(0x8000_0000)]!
	translated_static_wide_array [1]i64 = [u32(0xffff_ffff)]!
	translated_static_struct StaticHolder = StaticHolder{value: u32(0xffff_ffff)}
)
@[cinit]
__global (
	translated_static_constant StaticHolder = StaticHolder{value: static_unsigned}
	translated_static_qualified StaticHolder = StaticHolder{value: data.unsigned}
)
')!
	os.write_file(os.join_path(root, 'main.v'), 'module main
import other as data
__global ordinary_static int = int(u32(0xffff_ffff))
__global ordinary_static_array [1]int = [int(u32(0xffff_ffff))]!
const ordinary_static_unsigned = int(u32(0xffff_ffff))
const ordinary_static_qualified_unsigned = int(data.unsigned)
@[cinit]
__global ordinary_static_struct = StaticHolder{value: ordinary_static_unsigned}
@[cinit]
__global ordinary_static_qualified = StaticHolder{value: ordinary_static_qualified_unsigned}
fn main() {
	assert i64(translated_static) == -1
	assert i64(translated_static_alias) == -1
	assert i64(translated_static_parens) == -1
	assert i64(translated_static_float) == -1
	assert translated_static_wide == i64(4294967295)
	assert i64(translated_static_array[0]) == -1
	assert i64(translated_static_array[1]) == -2147483648
	assert i64(translated_static_nested[0][0]) == -1
	assert i64(translated_static_nested[0][1]) == -2147483648
	assert i64(translated_static_row[0]) == -1
	assert i64(translated_static_row[1]) == -2147483648
	assert translated_static_wide_array[0] == i64(4294967295)
	assert i64(translated_static_struct.value) == -1
	assert i64(translated_static_constant.value) == -1
	assert i64(translated_static_qualified.value) == -1
	if sizeof(int) == 8 {
		assert i64(ordinary_static) == 4294967295
		assert i64(ordinary_static_array[0]) == 4294967295
		assert i64(ordinary_static_struct.value) == 4294967295
		assert i64(ordinary_static_qualified.value) == 8589934591
	}
}
')!
	for flags in [[]string{}, ['-no-parallel']] {
		result := run_translated_scalar_compiler([...flags, '-enable-globals', 'run', root])
		assert result.exit_code == 0, result.output
	}
}

struct ScalarDiagnosticCase {
	location string
	message  string
	source   string
}

fn write_scalar_diagnostic_cases(root string, file string, header string, cases [][]string) ![]ScalarDiagnosticCase {
	mut lines := header.split_into_lines()
	mut expected := []ScalarDiagnosticCase{cap: cases.len}
	for i, test_case in cases {
		lines << 'fn check_${file}_${i}() { ${test_case[0]} }'
		expected << ScalarDiagnosticCase{
			location: '${file}.v:${lines.len}:'
			message:  test_case[1]
			source:   test_case[0]
		}
	}
	os.write_file(os.join_path(root, '${file}.v'), lines.join('\n') + '\n')!
	return expected
}

fn test_translated_and_ordinary_operands_keep_scalar_diagnostics() {
	root := os.join_path(os.vtmp_dir(), 'v3_translated_promotions_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	ordinary := [
		['values := [11,22]!; _ = values[true]', 'non-integer index `bool`'],
		['value := u64(0); _ = value == -1', 'cannot be compared with negative value'],
		['mut value := u64(0); value = -1', 'cannot assign negative value'],
		['value := u16(2); _ = value << 16', 'shift count for type `u16` too large'],
		['flag := false; _ = if flag { flag } else { 42 }', 'mismatched types'],
		['value := 1; mut p := &value; p += true', 'invalid right operand'],
		['callback := fn () {}; _ = callback == 0', 'infix expr:'],
		['value := 0x8000_0000_0000_0000; _ = value', 'overflow in implicit type'],
		['value := 9223372036854775808; _ = value', 'overflow in implicit type'],
	]
	translated := [
		['values := [11,22]!; _ = values[1.5]', 'non-integer index'],
		['value := u16(2); _ = value << 32', 'shift count'],
		['value := int(1); _ = value << 40', 'shift count'],
		['value := f64(2.5); _ = value << 1', 'invalid operation: shift'],
		['value := f64(2.5); _ = ~value', 'can only be used with integer types'],
		['flag := false; _ = if flag { true } else { "text" }', 'mismatched types'],
	]
	expected := [
		...write_scalar_diagnostic_cases(root, 'main', 'module main\nfn main() { translated() }', ordinary)!,
		...write_scalar_diagnostic_cases(root, 'translated', '@[translated]\nmodule main\nfn translated() {}', translated)!,
	]
	for flags in [[]string{}, ['-no-parallel']] {
		result := run_translated_scalar_compiler([...flags, '-check', root])
		assert result.exit_code != 0, result.output
		diagnostics := result.output.split_into_lines().filter(it.contains(': error: '))
		for case in expected {
			assert diagnostics.any(it.contains(case.location) && it.contains(case.message)), '${case.source}\n${result.output}'
		}
	}
}

fn test_ordinary_int_casts_and_literal_shifts_keep_their_width() {
	root := os.join_path(os.vtmp_dir(), 'v3_ordinary_int_cast_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'translated.v'), '@[translated]\nmodule main\nfn translated() {}\n')!
	os.write_file(os.join_path(root, 'main.v'), 'module main
type IntAlias = int
const wide = 1 << 40
fn main() {
 translated()
 shifted := 1 << 40
 assert shifted == u64(1099511627776)
 assert wide == u64(1099511627776)
 if sizeof(int) == 8 {
  value := u32(0xffff_ffff)
  assert i64(int(value)) == 4294967295
  assert i64(IntAlias(value)) == 4294967295
 }
}
')!
	result := run_translated_scalar_compiler(['run', root])
	assert result.exit_code == 0, result.output
}

fn build_translated_overflow_cases(root string, compound []string, postfix []string) !string {
	exe := os.join_path(root, 'cases' + $if windows { '.exe' } $else { '' })
	mut lines := ['@[translated]', 'module main', 'import os', 'enum OverflowEnum as u32 { zero = 0 }',
		'type IntAlias = int', 'struct Holder { mut: number int }', 'fn main() {', '\tmatch os.args[1] {']
	for i, body in compound {
		lines << '\t\t"compound_${i}" { ${body} }'
	}
	for i, body in postfix {
		lines << '\t\t"postfix_${i}" { ${body} }'
	}
	lines << '\t\t"postfix_success" { translated_postfix(); ordinary_postfix() }'
	lines << '\t\telse { panic("unknown test case") }'
	lines << '\t}'
	lines << '}'
	lines << 'fn translated_postfix() {
 mut wide := i64(2147483647)
 wide++
 assert wide == i64(2147483648)
 mut low := int(-2147483647)
 low--
 assert low == -2147483648
 mut high := int(2147483646)
 high++
 assert high == 2147483647
}'
	os.write_file(os.join_path(root, 'main.v'), lines.join('\n') + '\n')!
	os.write_file(os.join_path(root, 'ordinary.v'), 'module main
fn ordinary_postfix() {
 if sizeof(int) == 8 {
  mut value := int(2147483647)
  value++
  assert i64(value) == 2147483648
 }
}
')!
	result := run_translated_scalar_compiler(['-check-overflow', '-o', exe, root])
	assert result.exit_code == 0, result.output
	return exe
}

fn test_translated_compound_and_postfix_arithmetic_respects_overflow_checks() {
	root := os.join_path(os.vtmp_dir(), 'v3_translated_overflow_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	compound := [
		'mut value := i64(9223372036854775807); value += i64(1)',
		'mut value := i64(-9223372036854775807); value -= i64(2)',
		'mut value := i64(9223372036854775807); value *= i64(2)',
		'mut value := int(2147483647); value += int(1)',
		'mut values := [i64(9223372036854775807)]!; values[0] += i64(1)',
	]
	non_overflowing := 'mut value := int(-1); value += u32(0); assert value == -1; mut narrow := u8(255); narrow += u8(1); assert narrow == 0; assert (int(-1) + OverflowEnum.zero) > i64(0); assert (OverflowEnum.zero + int(-1)) > i64(0)'
	postfix := [
		'mut value := int(2147483647); value++',
		'mut value := IntAlias(-2147483648); value--',
		'mut value := Holder{2147483647}; value.number++',
		'mut values := [int(-2147483648)]!; values[0]--',
		'mut values := {"a": int(2147483647)}; values["a"]++',
	]
	exe := build_translated_overflow_cases(root, [
		...compound,
		non_overflowing,
	], postfix)!
	for i, body in compound {
		result := os.exec([exe, 'compound_${i}'])
		assert result.exit_code != 0, body + '\n' + result.output
		assert result.output.contains('with overflow('), body + '\n' + result.output
	}
	result := os.exec([exe, 'compound_${compound.len}'])
	assert result.exit_code == 0, result.output
	for i, body in postfix {
		overflow := os.exec([exe, 'postfix_${i}'])
		assert overflow.exit_code != 0, body + '\n' + overflow.output
		assert overflow.output.contains('overflow(i32('), body + '\n' + overflow.output
	}
	success := os.exec([exe, 'postfix_success'])
	assert success.exit_code == 0, success.output
}
