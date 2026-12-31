module verify

import os

fn width_solver() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	executable := os.getenv(if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' })
	if executable != '' { return SolverConfig{ kind: kind, executable: executable } }
	path := os.find_abs_path_of_executable(kind.str()) or { return none }
	return SolverConfig{ kind: kind, executable: path }
}

fn width_results(source string, bits int, config SolverConfig) ![]CheckResult {
	program := generate('integer_widths.v', source, bits)!
	mut results := []CheckResult{}
	for obligation in program.obligations { results << check(obligation, config)! }
	return results
}

fn test_all_integer_widths_use_signedness_and_range_safety() ! {
	config := width_solver() or { return }
	for typ in ['i8', 'i16', 'i32', 'i64', 'u8', 'u16', 'u32', 'u64', 'int', 'uint', 'isize'] {
		for bits in [32, 64] {
			bounded := width_results('fn bounded(value ${typ}) ${typ}
				requires value >= ${typ}(0) && value <= ${typ}(10)
				ensures result == value + ${typ}(1)
				{ return value + ${typ}(1) }', bits, config)!
			assert bounded.all(it.status == .proved), '${typ}/${bits}: ${bounded}'
			overflow := width_results('fn overflow(value ${typ}) ${typ} { return value + ${typ}(1) }', bits, config)!
			assert overflow.any(it.status == .disproved && it.obligation.description.contains('addition')), '${typ}/${bits}'
		}
	}
}

fn test_narrow_integer_operations_wrap_like_the_c_backend() ! {
	config := width_solver() or { return }
	results := width_results('fn promotion() {
		a := u8(255)
		b := u8(1)
		assert a + b == 0
		ordinary := ((a + b) | u8(0)) != 0
		assert ordinary == false
		assert ((a + b) | u8(0)) == 0
		assert (((a + b) | u8(0)) == 0)
		assert true && ((a + b) | u8(0)) == 0
		assert u32(a + b) == u32(0)
		assert ~a == 0
		assert i64(~a) == i64(0)
		assert ~a < u16(1)
		assert i64((~a) | u16(1)) == i64(1)
		assert (~a) == (u8(0) + u8(0))
		assert (a + b) >> 1 == 0
		assert (a + b) / b == 0
		assert u8(i16(a) + i16(b)) == u8(0)
		stored := ~u8(0)
		assert stored == u8(255)
		x := i8(-128)
		assert -x < 0
		assert i64(-x) == i64(-128)
		assert i8(-x) == i8(-128)
	}', 64, config)!
	assert results.filter(it.obligation.description.starts_with('assertion:')).all(it.status == .proved), '${results}'
	assert results.any(it.status == .disproved && it.obligation.description.contains('addition'))
	assert results.any(it.status == .disproved && it.obligation.description.contains('negation'))
	assert results.any(it.status == .disproved && it.obligation.description.contains('cast to u8'))
}

fn test_native_execution_agrees_with_narrow_wrapping_regressions() {
	// Exercise the compiler as well as the matching SMT cases above. A codegen
	// change at these boundaries must update the verifier's expression model.
	// Since #34768, narrow `+`, `-`, `*`, `<<`, negation and complement wrap.
	a := u8(255)
	b := u8(1)
	assert a + b == 0
	ordinary := ((a + b) | u8(0)) != 0
	assert ordinary == false
	assert ((a + b) | u8(0)) == 0
	assert true && ((a + b) | u8(0)) == 0
	assert u32(a + b) == u32(0)
	assert ~a == 0
	assert i64(~a) == i64(0)
	assert ~a < u16(1)
	assert i64((~a) | u16(1)) == i64(1)
	assert (~a) == (u8(0) + u8(0))
	assert (a + b) >> 1 == 0
	assert (a + b) / b == 0
	assert u8(i16(a) + i16(b)) == u8(0)
	stored := ~u8(0)
	assert stored == u8(255)
	x := i8(-128)
	assert -x < 0
	assert i64(-x) == i64(-128)
	assert i8(-x) == i8(-128)
	assert i8(-1) >>> 1 == u8(127)
	large_count := 8
	negative_count := -1
	assert i8(-1) >> large_count == 0
	assert i8(-1) >> negative_count == 0
	assert native_wrapping_contract(a) == a
}

fn native_wrapping_contract(value u8) u8
	ensures
		(~value | u8(0)) == u8(255) - value
{
	return value
}

fn test_assertion_capture_and_contract_expressions_use_their_runtime_boundaries() ! {
	config := width_solver() or { return }
	// The wrapped complement is the same in an assertion capture and a contract.
	ordinary := width_results('fn f(value u8) { assert (~value | u8(0)) < 0 }', 64, config)!
	assert ordinary.filter(it.obligation.description.starts_with('assertion:')).all(it.status == .disproved)
	contract := width_results('fn f(value u8) u8
		ensures (~value | u8(0)) == u8(255) - value
		{ return value }', 64, config)!
	assert contract.all(it.status == .proved), '${contract}'
	ordinary_valid := width_results('fn f(value u8) { assert (~value | u8(0)) == u8(255) - value }',
		64, config)!
	assert ordinary_valid.all(it.status == .proved), '${ordinary_valid}'
}

fn test_wide_comparisons_use_the_c_integer_conversions() ! {
	config := width_solver() or { return }
	source := 'fn main() {
	byte_value := u8(255)
	assert byte_value < 0b10000000000000000000000000000000
	small := i8(-1)
	assert 0o37777777777 == small
	medium := i32(-1)
	assert medium == 0xffff_ffff
	assert medium < 0x100000000
	large := i64(-1)
	assert large < 0xffffffff
	assert large == 0xffffffffffffffff
	assert 0x8000000000000000 < large
}'
	for bits in [32, 64] {
		results := width_results(source, bits, config)!
		assert results.count(it.obligation.description.starts_with('assertion:')) == 7
		assert results.all(it.status == .proved), '${bits}: ${results}'
		width := width_results('fn check() {
			x := int(-1)
			assert x == 0xffffffff
		}', bits, config)!.filter(it.obligation.description.starts_with('assertion:'))
		assert width.len == 1
		assert width[0].status == if bits == 32 { Status.proved } else { Status.disproved }
	}
}

fn test_float_casts_keep_the_magnitude_of_wide_integer_literals() ! {
	config := width_solver() or { return }
	source := 'fn exact() {
		x := f64(0xffff_ffff_ffff_ffff)
		assert x == 18446744073709551616.0
		assert f64((+4294967295)) == 4294967295.0
		assert f64(0o37777777777) == 4294967295.0
		assert f64(0b100000000000000000000000000000000) == 4294967296.0
		assert f64(f32(0xffffffff)) == 4294967296.0
	}
	fn wrong() {
		mut a := []f64{}
		a << [f64(18446744073709551615), 0.25]
		assert a[0] < 1.0e19
	}
	fn narrow() {
		x := f32(0xffffffffffffffff)
		assert f64(x) < 1.0e19
	}'
	for bits in [32, 64] {
		results := width_results(source, bits, config)!
		assert results.count(it.obligation.description.starts_with('assertion:')) == 7
		for result in results {
			goal := result.obligation
			expected := if goal.function_name in ['wrong', 'narrow']
				&& goal.description.starts_with('assertion:') {
				Status.disproved
			} else {
				Status.proved
			}
			assert result.status == expected, '${bits}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_large_integer_to_f32_allows_both_native_rounding_paths() ! {
	config := width_solver() or { return }
	// This integer lies one unit above the midpoint. Rounding to f64 first
	// loses that unit, leaving a tie that rounds down to the even f32.
	source := 'fn rounded() {
		x := f64(f32(9223372586610589697))
		assert x == 9223372036854775808.0 || x == 9223373136366403584.0
		assert x == 9223372036854775808.0
		assert x == 9223373136366403584.0
	}'
	for bits in [32, 64] {
		results := width_results(source, bits, config)!
		assert results.map(it.status) == [Status.proved, .disproved, .disproved], results.str()
	}
	// A bare literal that fits a 64-bit int rounds at the array element's width.
	appended := width_results('fn append_literal() {
		mut a := []f32{}
		a << [2305843146652647425]
		x := f64(a[0])
		assert x == 2305843009213693952.0 || x == 2305843284091600896.0
		assert x == 2305843284091600896.0
	}', 64, config)!
	assert appended.map(it.status) == [Status.proved, .proved, .proved, .disproved], appended.str()
}

fn test_typed_integer_constants_can_round_through_f64_before_f32() ! {
	config := width_solver() or { return }
	// One above an f32 midpoint. Rounding through f64 first loses that unit.
	source := 'fn folded() {
		x := f64(f32(i64(2305843146652647425)))
		assert x == 2305843009213693952.0 || x == 2305843284091600896.0
		assert x == 2305843009213693952.0
		assert x == 2305843284091600896.0
	}
	fn stored() {
		n := i64(2305843146652647425)
		assert f64(f32(n)) == 2305843284091600896.0
		assert f64(f32(f64(n))) == 2305843009213693952.0
		assert f32(n) == f32(i64(2305843146652647425))
		assert f64(f32(i64(2305843146652647424) + (i64(1) << u8(0)))) == 2305843284091600896.0
	}'
	for bits in [32, 64] {
		results := width_results(source, bits, config)!
		checks := results.filter(it.obligation.description.starts_with('assertion:'))
		assert checks.map(it.status) == [Status.proved, .disproved, .disproved, .proved, .proved,
			.disproved, .proved], checks.str()
		casts := results.filter(it.obligation.description.starts_with('cast to i64'))
		assert casts.len == 5 && casts.all(it.status == .proved), casts.str()
	}
}

fn test_folded_integer_rounding_in_arithmetic_and_implicit_conversions() ! {
	config := width_solver() or { return }
	source := 'const large = i64(2305843146652647425)
	fn folded() {
		assert f64(f32(-large)) == -2305843284091600896.0
		assert f64(f32(i64(2305843146652647424) + 1)) == 2305843284091600896.0
		assert f64(f32(i64(2305843146652647424) + i64(+u8(1)))) == 2305843284091600896.0
		assert f64(f32(i64(2305843146652647424) + i64(sizeof(u8)))) == 2305843284091600896.0
		assert f64(f32(i64(2305843146652647424) + i64(2 > 1))) == 2305843284091600896.0
		assert f64(f32(i64(2305843146652647424) + i64(1.0))) == 2305843284091600896.0
		assert f64(f32(i64(2305843146652647424) + (i64(1) << 0))) == 2305843284091600896.0
		assert f64(f32(u64(0x8000008000000001))) == 9223373136366403584.0
		assert f64(f32(0) + u64(9223372586610589697)) == 9223373136366403584.0
		assert f64(i64(2305843146652647425) + f32(0)) == 2305843284091600896.0
	}'
	for bits in [32, 64] {
		program := generate_partial('integer_widths.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 10
		for obligation in program.obligations {
			result := check(obligation, config)!
			desc := obligation.description
			expected := if desc.starts_with('assertion:') {
				Status.disproved
			} else {
				Status.proved
			}
			assert result.status == expected, '${bits}: ${desc}: ${result.detail}'
		}
	}
}

fn test_negating_a_wide_literal_does_not_bound_the_float_by_int() ! {
	config := width_solver() or { return }
	results := width_results('fn negative() {
		x := f64(-(0x100000000))
		assert x >= -2147483648.0
	}', 32, config)!
	assert results.filter(it.obligation.description.starts_with('assertion:')).map(it.status) == [
		Status.disproved,
	]
}

fn test_negated_wide_literals_use_the_c_operand_width_before_float_conversion() ! {
	config := width_solver() or { return }
	source := 'fn negative() {
		assert f64(-2147483648) == -2147483648.0
		assert f64(-((0xffff_ffff))) == -4294967295.0
		assert f64(+(-0o37777777777)) == -4294967295.0
		assert f64(f32(-0xffffffff)) == -4294967296.0
		assert f64(-0x7fff_ffff_ffff_ffff) == -9223372036854775808.0
		assert f64(-(+0xffffffff)) == 1.0
		assert f64(-0x8000000000000000) == 9223372036854775808.0
		assert f64(-(0xffff_ffff_ffff_ffff)) == 1.0
		assert f64(-18446744073709551615) == 1.0
	}
	fn wrong_signed() { assert f64(-0xffffffff) == 1.0 }
	fn wrong_unsigned() { assert f64(-0xffffffffffffffff) < 0.0 }'
	for bits in [32, 64] {
		results := width_results(source, bits, config)!
		assert results.len == 11
		for result in results {
			expected := if result.obligation.function_name == 'negative' {
				Status.proved
			} else {
				Status.disproved
			}
			assert result.status == expected, '${bits}: ${result.obligation.description}: ${result.detail}'
		}
	}
}

fn test_negative_float_cast_keeps_rounding_and_unsuffixed_decimal_uncertainty() ! {
	config := width_solver() or { return }
	source := 'fn negative() {
		x := f64(f32(-2305843146652647425))
		assert x == -2305843009213693952.0 || x == -2305843284091600896.0
		assert x == -2305843009213693952.0
		assert x == -2305843284091600896.0
	}
	fn unsuffixed_negative() { assert f64(-9223372036854775808) < 0.0 }
	fn unsuffixed_positive() { assert f64(-9223372036854775808) > 0.0 }
	fn inner_plus() { assert f64(-(+4294967295)) < 0.0 }'
	for bits in [32, 64] {
		checks := width_results(source, bits, config)!.filter(it.obligation.description.starts_with('assertion:'))
		assert checks.map(it.status) == [Status.proved, .disproved, .disproved, .disproved, .disproved,
			.disproved], checks.str()
	}
}

fn test_negated_float_literal_uses_the_constant_declaration_file() ! {
	config := width_solver() or { return }
	sources := [
		SourceFile{
			file:        'translated.v'
			module_name: 'main'
			source:      '@[translated]
module main
const wrapped = f64(-0xffffffff)
const decimal = f64(-4294967295)'
		},
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			source:      'module main
fn main() {
	assert wrapped == 1.0
	assert decimal == -4294967295.0
	assert f64(-0xffffffff) == -4294967295.0
	assert wrapped == f64(-0xffffffff)
}'
		},
	]
	for bits in [32, 64] {
		program := generate_sources(sources, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut statuses := []Status{}
		for goal in program.obligations { statuses << check(goal, config)!.status }
		assert statuses == [Status.proved, .proved, .proved, .disproved], statuses.str()
	}
}

fn test_promoted_narrow_values_beside_hoisted_branches_require_storage() {
	cases := [
		'fn f(value u8, flag bool) bool { return (value | u8(0)) < if flag { u8(1) } else { u8(2) } }',
		'fn helper(a u16, b u8) u16 {return a}\nfn f(value u8, flag bool) u16 {return helper(value | u8(1), if flag {u8(1)} else {u8(2)})}',
		'fn f(value u8, flag bool) {values := [u16(0), value | u8(1), if flag {u8(1)} else {u8(2)}]; assert values.len == 3}',
	]
	for source in cases {
		if _ := generate('narrow_branch.v', source, 64) {
			assert false, source
		}
	}
}

fn test_shifts_preserve_totalized_machine_results_and_check_counts() ! {
	config := width_solver() or { return }
	for typ in ['i8', 'i16', 'i32', 'i64', 'u8', 'u16', 'u32', 'u64', 'int', 'uint'] {
		width := match typ {
			'i8', 'u8' { 8 }
			'i16', 'u16' { 16 }
			'i32', 'u32' { 32 }
			else { 64 }
		}
		valid := width_results('fn guarded(value ${typ}, count int) ${typ}
			requires count >= 0 && count < ${width}
			{ return value << count }', 64, config)!
		assert valid.all(it.status == .proved), '${typ}: ${valid}'
		invalid := width_results('fn shifts(value ${typ}, count int) {
			if count < 0 || count >= ${width} { assert value >> count == ${typ}(0) }
		}', 64, config)!
		assert invalid.any(it.status == .disproved && it.obligation.description.contains('shift count'))
		assert invalid.filter(it.obligation.description.starts_with('assertion:')).all(it.status == .proved)
	}
	logical := width_results('fn f(value i8) {
		assert value >>> 1 <= u8(127)
		mut shifted := value
		shifted >>= 1
		assert shifted == value >> 1
	}', 64, config)!
	assert logical.all(it.status == .proved), '${logical}'
}

fn test_widening_and_narrowing_casts_keep_values_and_report_lost_bits() ! {
	config := width_solver() or { return }
	results := width_results('fn widen(value u8) u64 ensures result == u64(value) { return u64(value) }
		fn signed(value i8) i64 ensures result == i64(value) { return i64(value) }
		fn narrow(value u64) u16 { return u16(value) }
		fn literals() {
			assert u64(18446744073709551615) > u64(9223372036854775807)
			assert i64(-9223372036854775808) < i64(0)
		}', 64, config)!
	assert results.filter(it.obligation.function_name != 'narrow').all(it.status == .proved), '${results}'
	assert results.any(it.status == .disproved && it.obligation.function_name == 'narrow')
}

fn test_sizeof_comparisons_use_the_wrapped_narrow_value() ! {
	config := width_solver() or { return }
	for bits in [32, 64] {
		valid := width_results('fn f() {
			value := u8(254)
			assert ~value == sizeof(u8)
			assert sizeof(u8) == ~value
			stored := ~value
			assert stored == sizeof(u8)
		}', bits, config)!
		assert valid.filter(it.obligation.description.starts_with('assertion:')).len == 3
		assert valid.all(it.status == .proved), '${valid}'
		invalid := width_results('fn f() {
			value := u8(254)
			assert ~value != sizeof(u8)
		}', bits, config)!
		failed := invalid.filter(it.obligation.description.starts_with('assertion:'))
		assert failed.len == 1
		assert failed[0].status == .disproved, '${invalid}'
	}
}

fn test_native_sizeof_comparisons_use_the_wrapped_narrow_value() {
	// The complement wraps in u8 like the stored result (#34768).
	value := u8(254)
	assert ~value == sizeof(u8)
	assert sizeof(u8) == ~value
	stored := ~value
	assert stored == sizeof(u8)
}
