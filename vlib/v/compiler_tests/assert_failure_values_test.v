module v3tests

import os

fn run_assert_failure_source(name string, flags ...string) os.Result {
	source := os.join_path(os.dir(@FILE), 'testdata', 'assert_failure', name)
	bin := os.join_path(assert_cases_dir, name.all_before_last('.'))
	return os.exec([@VEXE, '-no-memory-limit', ...flags, '-o', bin, 'run', source])
}

// test_failed_assert_reports_operand_values checks the report of a failed assert
// outside of test files, see https://github.com/vlang/v/issues/28901 .
fn test_failed_assert_reports_operand_values() {
	result := run_assert_failure_source('main.v')
	assert result.exit_code == 1, result.output
	lines := result.output.trim_space().split_into_lines()
	assert lines.len == 4, result.output
	assert lines[0].ends_with("main.v:6: FAIL: fn main.main: assert foo() == 'www'"), result.output
	assert lines[1] == '   left value: foo() = zzz', result.output
	assert lines[2] == "  right value: 'www' = www", result.output
	assert lines[3] == 'V panic: Assertion failed...', result.output
}

fn test_failed_assert_reports_operands_with_hidden_calls_once() {
	result := run_operator_assert_case('hidden')
	assert result.exit_code == 0, result.output
	output := result.output
	assert output.contains('   left value: Outer{}.inner.id = 1\n'), output
	assert output.contains('   left value: Gen[int]{}.id = 2\n'), output
	assert output.contains('   left value: Embed{}.id = 3\n'), output
	assert output.contains('   left value: g[0] = 401\n'), output
	assert output.contains('calls: 4\n'), output
}

const assert_cases_dir = os.join_path(os.vtmp_dir(), 'v_assert_cases_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir(assert_cases_dir) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(assert_cases_dir) or {}
}

// Compile each fixture once and run each case in a separate process.
fn run_assert_case(fixture string, name string, flags ...string) os.Result {
	bin := os.join_path(assert_cases_dir, fixture + $if windows { '.exe' } $else { '' })
	if os.is_file(bin) {
		return os.exec([bin, name])
	}
	source := os.join_path(os.dir(@FILE), 'testdata', '${fixture}.v')
	return os.exec([@VEXE, '-no-memory-limit', ...flags, '-o', bin, 'run', source, name])
}

fn run_operator_assert_case(name string) os.Result {
	return run_assert_case('assert_operator_values', name, '-enable-globals')
}

// test_failed_assert_reports_operands_compared_by_operator_methods checks that a failed
// assert reports the values that were compared, also when the `==` or `<` method that
// compared them changes what the operands read.
fn test_failed_assert_reports_operands_compared_by_operator_methods() {
	result := run_operator_assert_case('values')
	assert result.exit_code == 0, result.output
	output := result.output
	assert output.contains(': assert current == Item{}\n   left value: current = Item{\n    n: 0\n}\n'), output
	assert output.contains(': assert Item{} == current\n   left value: Item{} = Item{\n    n: 0\n}\n  right value: current = Item{\n    n: 1\n}\n'), output
	assert output.contains(': assert current > Item{}\n   left value: current = Item{\n    n: 2\n}\n'), output
	assert output.contains(': assert outer == Outer{}\n   left value: outer = Outer{\n    inner: Item{\n        n: 2\n    }\n}\n'), output
	// The elements are compared before the operands could be copied; report no values then.
	assert output.contains(': assert items == [Item{}]\ncurrent: 14, outer: 4, items: 4\n'), output
}

// test_failed_assert_reports_no_shared_operands_changed_by_operator_methods checks that a
// failed assert reports no values, when the `==` method, that compared them, could change
// storage that a copy of an operand still shares, like the elements of an array field.
fn test_failed_assert_reports_no_shared_operands_changed_by_operator_methods() {
	result := run_operator_assert_case('shared')
	assert result.exit_code == 0, result.output
	output := result.output
	assert output.contains(': assert bag == Bag{'), output
	assert !output.contains('left value:'), output
	assert !output.contains('right value:'), output
	assert output.contains('items: 1\n'), output
}

// test_failed_assert_reports_wide_integer_operands checks that an operand of a
// failed assert prints its value when it is 128-bit. Those types have no `(u)64`
// spelling to fall back on, so they came out as the `<value>` placeholder.
fn test_failed_assert_reports_wide_integer_operands() {
	// Keep the unsigned assertion on line 4 of wide_integer.v.
	result := run_assert_case('wide_integer', 'unsigned')
	assert result.exit_code == 1, result.output
	lines := result.output.trim_space().split_into_lines()
	assert lines.len == 4, result.output
	assert lines[0].ends_with('wide_integer.v:4: FAIL: fn main.main: assert a == b'), result.output
	assert lines[1] == '   left value: a = 18446744073709551616', result.output
	assert lines[2] == '  right value: b = 340282366920938463463374607431768211455', result.output
	assert lines[3] == 'V panic: Assertion failed...', result.output
}

// test_failed_assert_reports_signed_wide_integer_operands covers the same report
// for `i128`, where a value can be negative.
fn test_failed_assert_reports_signed_wide_integer_operands() {
	result := run_assert_case('wide_integer', 'signed')
	assert result.exit_code == 1, result.output
	lines := result.output.trim_space().split_into_lines()
	assert lines.len == 4, result.output
	assert lines[1] == '   left value: a = -170141183460469231731687303715884105728', result.output
	assert lines[2] == '  right value: b = 7', result.output
}

// test_failed_assert_reports_f32_operands_with_f32_digits checks that an `f32`
// operand prints the shortest digits of its own precision. Widened to `f64`, it
// printed the rounding error of the `f32` value (`1.2000000476837158`).
fn test_failed_assert_reports_f32_operands_with_f32_digits() {
	result := run_assert_case('wide_integer', 'f32')
	lines := result.output.trim_space().split_into_lines()
	assert lines.len >= 12, result.output
	assert lines[1] == '   left value: p = 1.2', result.output
	assert lines[4] == '   left value: s.x = -0.1', result.output
	assert lines[7] == '   left value: arr[0] = 2.2', result.output
	assert lines[10] == '   left value: p = 1.2', result.output
	assert lines[11] == '  right value: q = 1.2', result.output
}

fn assert_failure_reports(output string) map[string]string {
	mut reports := map[string]string{}
	mut name := ''
	for line in output.split_into_lines() {
		if line.contains('assert_reports_test.v:') && line.contains(': fn ') {
			name = line.all_after(': fn ')
		}
		if name != '' {
			reports[name] += line + '\n'
		}
	}
	return reports
}

fn test_failed_asserts_in_test_files_report_case_values() {
	// The outer test's VTEST_ONLY_FN filter must not skip the child assertions.
	result := run_assert_failure_source('assert_reports_test.v', '-run-only', '*')
	assert result.exit_code == 1, result.output
	output := result.output.replace('\r\n', '\n')
	reports := assert_failure_reports(output)

	// Report the operands without evaluating them again.
	assert reports['test_call_operand'].contains("     Left value (len: 6): `call 1`\n    Right value (len: 6): `call 2`\n        Message: calls: ['next']\n"), output
	assert reports['test_struct_operands'].contains('     Left value (len: 26): `Point{\n    x: 1\n    y: 2\n}`\n    Right value (len: 26): `Point{\n    x: 1\n    y: 3\n}`\n'), output
	assert reports['test_string_order'].contains('     Left value (len: 3): `abc`\n    Right value (len: 3): `xyz`\n'), output
	assert reports['test_array_operands'].contains('     Left value (len: 3): `[3]`\n    Right value (len: 6): `[1, 2]`\n'), output
	assert reports['test_message_without_values'].contains("    assert ok, 'ok is false'\n        Message: ok is false\n"), output
	assert reports['check_answer'].contains(': fn check_answer\n   > assert x == 42\n     Left value (len: 1): `1`\n'), output

	// Read the left operand before evaluating a mutating right operand.
	assert reports['test_int_operands'].contains('     Left value (len: 1): `0`\n    Right value (len: 1): `1`\n'), output
	assert reports['test_string_operands'].contains('     Left value (len: 1): `a`\n    Right value (len: 2): `ab`\n'), output

	// Use the shortest digits at f32 precision.
	assert reports['test_f32'].contains('     Left value (len: 3): `2.2`\n'), output
	assert !reports['test_f32'].contains('2.200000047683716'), output

	// Keep the slice operands and evaluate the bounds once.
	assert reports['test_slice_equal'].contains('     Left value (len: 3): `his`\n    Right value (len: 6): `abcdef`\n        Message: calls: 1\n'), output
	assert reports['test_slice_equal_reversed'].contains('     Left value (len: 6): `abcdef`\n    Right value (len: 3): `his`\n'), output
	for name in ['test_slice_unequal', 'test_slice_unequal_reversed'] {
		assert reports[name].contains('     Left value (len: 3): `his`\n    Right value (len: 3): `his`\n'), output
	}
	assert !output.contains('V panic'), output
}

const literal_operand_reports = "assert b == [u8(1), last]
   left value: b = [1, 2]
  right value: [u8(1), last] = [1, 5]
assert [u8(1), last] == b
   left value: [u8(1), last] = [1, 5]
  right value: b = [1, 2]
assert bytes() == [u8(1), last]
   left value: bytes() = [1, 2]
  right value: [u8(1), last] = [1, 5]
assert [u8(1), last] == bytes()
   left value: [u8(1), last] = [1, 5]
  right value: bytes() = [1, 2]
assert b.clone() == [u8(1), last]
   left value: b.clone() = [1, 2]
  right value: [u8(1), last] = [1, 5]
assert b == [u8(1), last], 'message \${last}'
   left value: b = [1, 2]
  right value: [u8(1), last] = [1, 5]
      message: message 5
assert bytes() == [u8(1), last], 'message \${last}'
   left value: bytes() = [1, 2]
  right value: [u8(1), last] = [1, 5]
      message: message 5
assert (b == [u8(1), 2]) == (b == [u8(1), last])
   left value: (b == [u8(1), 2]) = true
  right value: (b == [u8(1), last]) = false
assert b != [u8(1), last]
   left value: b = [1, 2]
  right value: [u8(1), last] = [1, 2]
assert [u8(1), last] != b
   left value: [u8(1), last] = [1, 2]
  right value: b = [1, 2]
assert bytes() != [u8(1), last]
   left value: bytes() = [1, 2]
  right value: [u8(1), last] = [1, 2]
assert [u8(1), last] != bytes()
   left value: [u8(1), last] = [1, 2]
  right value: bytes() = [1, 2]
assert f == [1.0, last]
   left value: f = [1.0, 2.5]
  right value: [1.0, last] = [1.0, 5.0]
assert floats() == [1.0, last]
   left value: floats() = [1.0, 2.5]
  right value: [1.0, last] = [1.0, 5.0]
assert [1.0, last] == floats()
   left value: [1.0, last] = [1.0, 5.0]
  right value: floats() = [1.0, 2.5]
assert f == [f64(1), last]
   left value: f = [1.0, 2.5]
  right value: [f64(1), last] = [1.0, 5.0]"

fn output_region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

// unfreed_allocations counts the traced allocations minus the traced frees.
fn unfreed_allocations(output string) int {
	return output.split_into_lines().filter(it.starts_with('_v_malloc')
		|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len - output.count('free ptr:')
}

// test_failed_assert_reports_array_literal_operands checks that -autofree frees a literal
// operand of an assert, but not before a failed assert has printed it.
fn test_failed_assert_reports_array_literal_operands() {
	name := 'array_literal_operands.v'
	for flags in [[]string{}, ['-autofree', '-gc', 'none']] {
		result := run_assert_failure_source(name, ...flags)
		assert result.exit_code == 1, result.output
		output := result.output.replace('\r\n', '\n')
		assert output_region(output, 'pass') == '', output
		mut reports := []string{}
		for line in output_region(output, 'fail').split_into_lines() {
			reports << if line.contains(': FAIL: fn ') {
				'assert ' + line.all_after(': assert ')
			} else {
				line
			}
		}
		assert reports.join('\n') == literal_operand_reports, '${flags}'
		assert output.all_after('BEGIN panic\n').contains('   left value: b = [1, 2]\n  right value: [u8(1), 5] = [1, 5]\n'), output
	}
	traced := run_assert_failure_source(name, '-nocache', '-autofree', '-gc', 'none', '-d',
		'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc')
	output := traced.output.replace('\r\n', '\n')
	for last in ['2', '5'] {
		variables := output_region(output, 'variables ${last}')
		literals := output_region(output, 'literals ${last}')
		assert literals.count('free ptr:') == variables.count('free ptr:') + 7, output
		// Formatted values and results of calls leak in both; the literals must add nothing.
		assert unfreed_allocations(literals) == unfreed_allocations(variables), output
	}
}
