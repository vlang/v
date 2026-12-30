module optimize

import v.ssa

fn assert_comparison_preserved(mut m ssa.Module, op ssa.OpCode, lhs ssa.ValueID, rhs ssa.ValueID) {
	bool_type := m.type_store.get_int(1)
	func_id := m.new_function('compare', bool_type)
	entry := m.add_block(func_id, 'entry')
	comparison := m.add_instr(op, entry, bool_type, [lhs, rhs])
	ret := m.add_instr(.ret, entry, ssa.TypeID(0), [comparison])

	optimize_with_options(mut m, OptimizeOptions{
		mem2reg:        true
		eliminate_phis: true
		strict_verify:  true
	})

	assert m.blocks[entry].instrs == [comparison, ret]
	assert m.instrs[m.values[comparison].index].op == op
	assert m.instrs[m.values[comparison].index].operands == [lhs, rhs]
	assert m.instrs[m.values[ret].index].operands == [comparison]
}

fn test_constant_fold_preserves_float_comparisons() {
	for width in [32, 64] {
		for op in [ssa.OpCode.eq, .ne, .lt, .gt, .le, .ge] {
			mut m := ssa.Module.new()
			float_type := m.type_store.get_float(width)
			lhs := m.get_or_add_const(float_type, '1.25')
			rhs := m.get_or_add_const(float_type, '1.5')
			assert_comparison_preserved(mut m, op, lhs, rhs)
		}
	}
}

fn test_reduce_unsigned_div_rem_by_high_bit() {
	for i, op in [ssa.OpCode.udiv, .urem] {
		mut m := ssa.Module.new()
		typ := m.type_store.get_uint(64)
		func_id := m.new_function('high_bit_divisor', typ)
		entry := m.add_block(func_id, 'entry')
		value := m.add_value(.argument, typ, 'value', 0)
		m.func_add_param(func_id, value)
		divisor := m.get_or_add_const(typ, '9223372036854775808')
		operation := m.add_instr(op, entry, typ, [value, divisor])
		ret := m.add_instr(.ret, entry, ssa.TypeID(0), [operation])

		optimize_with_options(mut m, OptimizeOptions{
			strict_verify: true
		})

		assert m.blocks[entry].instrs == [operation, ret]
		instr := m.instrs[m.values[operation].index]
		assert instr.op == [ssa.OpCode.lshr, .and_][i]
		assert instr.operands[0] == value
		constant := m.values[instr.operands[1]]
		assert constant.kind == .constant
		assert constant.typ == typ
		assert constant.name == ['63', '9223372036854775807'][i]
	}
}

fn test_constant_fold_preserves_float_precision() {
	// These differ as f64 values but round to the same f32 value.
	for width in [32, 64] {
		mut m := ssa.Module.new()
		float_type := m.type_store.get_float(width)
		lhs := m.get_or_add_const(float_type, '16777216')
		rhs := m.get_or_add_const(float_type, '16777217')
		assert_comparison_preserved(mut m, .eq, lhs, rhs)
	}
}

fn test_constant_fold_preserves_mixed_float_integer_comparisons() {
	for float_on_left in [false, true] {
		mut m := ssa.Module.new()
		float_type := m.type_store.get_float(64)
		int_type := m.type_store.get_int(64)
		float_value := m.get_or_add_const(float_type, '1.5')
		int_value := m.get_or_add_const(int_type, '1')
		lhs := if float_on_left { float_value } else { int_value }
		rhs := if float_on_left { int_value } else { float_value }
		assert_comparison_preserved(mut m, .eq, lhs, rhs)
	}
}

fn test_constant_fold_still_folds_integer_comparisons() {
	ops := [ssa.OpCode.eq, .ne, .lt, .gt, .le, .ge, .ult, .ugt, .ule, .uge]
	expected := ['0', '1', '1', '0', '1', '0', '0', '1', '0', '1']
	for i, op in ops {
		mut m := ssa.Module.new()
		bool_type := m.type_store.get_int(1)
		int_type := m.type_store.get_int(64)
		func_id := m.new_function('compare', bool_type)
		entry := m.add_block(func_id, 'entry')
		lhs := m.get_or_add_const(int_type, '-1')
		rhs := m.get_or_add_const(int_type, '0')
		comparison := m.add_instr(op, entry, bool_type, [lhs, rhs])
		ret := m.add_instr(.ret, entry, ssa.TypeID(0), [comparison])

		optimize(mut m)

		assert m.blocks[entry].instrs == [ret]
		ret_operand := m.values[m.instrs[m.values[ret].index].operands[0]]
		assert ret_operand.kind == .constant
		assert ret_operand.typ == bool_type
		assert ret_operand.name == expected[i]
	}
}

fn assert_integer_fold(op ssa.OpCode, lhs_name string, rhs_name string, expected string, unsigned bool) {
	mut m := ssa.Module.new()
	int_type := if unsigned { m.type_store.get_uint(64) } else { m.type_store.get_int(64) }
	result_type := if op in [.eq, .ne, .lt, .gt, .le, .ge, .ult, .ugt, .ule, .uge] {
		m.type_store.get_int(1)
	} else {
		int_type
	}
	func_id := m.new_function('fold', result_type)
	entry := m.add_block(func_id, 'entry')
	lhs := m.get_or_add_const(int_type, lhs_name)
	rhs := m.get_or_add_const(int_type, rhs_name)
	operation := m.add_instr(op, entry, result_type, [lhs, rhs])
	ret := m.add_instr(.ret, entry, ssa.TypeID(0), [operation])

	optimize_with_options(mut m, OptimizeOptions{
		strict_verify: true
	})

	assert m.blocks[entry].instrs == [ret]
	result := m.values[m.instrs[m.values[ret].index].operands[0]]
	assert result.kind == .constant
	assert result.typ == result_type
	assert result.name == expected, '${op}: ${lhs_name}, ${rhs_name}'
}

fn test_constant_fold_preserves_full_width_integer_bits() {
	for unsigned in [false, true] {
		assert_integer_fold(.eq, '9223372036854775808', '9223372036854775809', '0', unsigned)
		assert_integer_fold(.ne, '9223372036854775808', '9223372036854775809', '1', unsigned)
		assert_integer_fold(.eq, '18446744073709551615', '-1', '1', unsigned)
		assert_integer_fold(.add, '18446744073709551615', '3', '2', unsigned)
		assert_integer_fold(.sub, '18446744073709551615', '2', '-3', unsigned)
		assert_integer_fold(.mul, '18446744073709551615', '3', '-3', unsigned)
		assert_integer_fold(.and_, '18446744073709551615', '0xff', '255', unsigned)
	}
	assert_integer_fold(.lt, '9223372036854775807', '9223372036854775808', '0', false)
	assert_integer_fold(.lt, '9223372036854775808', '9223372036854775809', '1', false)
	assert_integer_fold(.ult, '9223372036854775807', '9223372036854775808', '1', true)
	assert_integer_fold(.ugt, '18446744073709551615', '9223372036854775808', '1', true)
	assert_integer_fold(.udiv, '18446744073709551615', '3', '6148914691236517205', true)
	assert_integer_fold(.urem, '18446744073709551615', '2', '1', true)
	assert_integer_fold(.sdiv, '-9223372036854775808', '2', '-4611686018427387904', false)
}

fn test_constant_fold_parses_integer_radices_and_separators() {
	for name in ['0xffffffffffffffff', '0xFFFF_FFFF_FFFF_FFFF', '0o1777777777777777777777',
		'0b' + '1'.repeat(64), '18_446_744_073_709_551_615'] {
		assert_integer_fold(.eq, name, '18446744073709551615', '1', true)
		assert_integer_fold(.add, name, '3', '2', true)
	}
	assert_integer_fold(.ne, '0x8000000000000000', '0x8000000000000001', '1', false)
	assert_integer_fold(.eq, '+9223372036854775808', '-9223372036854775808', '1', false)
	assert_integer_fold(.add, '010', '5', '15', false)
}

fn test_integer_constant_values_use_operand_width_and_boolean_representation() {
	mut m := ssa.Module.new()
	i8_type := m.type_store.get_int(8)
	u8_type := m.type_store.get_uint(8)
	bool_type := m.type_store.get_int(1)
	for name in ['128', '0x80', '-128'] {
		value := m.get_or_add_const(i8_type, name)
		assert integer_constant_value(m, m.values[value])? == -128
	}
	value := m.get_or_add_const(u8_type, '256')
	assert integer_constant_value(m, m.values[value])? == 0
	true_value := m.get_or_add_const(bool_type, '1')
	assert integer_constant_value(m, m.values[true_value])? == 1
	false_value := m.get_or_add_const(bool_type, '0')
	assert integer_constant_value(m, m.values[false_value])? == 0
}

fn test_constant_fold_observes_narrow_result_width() {
	for unsigned in [false, true] {
		mut m := ssa.Module.new()
		int_type := if unsigned { m.type_store.get_uint(8) } else { m.type_store.get_int(8) }
		bool_type := m.type_store.get_int(1)
		func_id := m.new_function('overflow', bool_type)
		entry := m.add_block(func_id, 'entry')
		lhs := m.get_or_add_const(int_type, if unsigned { '255' } else { '127' })
		one := m.get_or_add_const(int_type, '1')
		zero := m.get_or_add_const(int_type, '0')
		sum := m.add_instr(.add, entry, int_type, [lhs, one])
		comparison := m.add_instr(if unsigned { ssa.OpCode.eq } else { ssa.OpCode.lt },
			entry, bool_type, [sum, zero])
		ret := m.add_instr(.ret, entry, ssa.TypeID(0), [comparison])

		optimize_with_options(mut m, OptimizeOptions{
			strict_verify: true
		})

		assert m.blocks[entry].instrs == [ret]
		result := m.values[m.instrs[m.values[ret].index].operands[0]]
		assert result.kind == .constant
		assert result.name == '1'
	}
}

fn test_constant_fold_logical_right_shift_uses_operand_width() {
	expected := ['127', '32767', '2147483647', '9223372036854775807']
	for i, width in [8, 16, 32, 64] {
		mut m := ssa.Module.new()
		int_type := m.type_store.get_int(width)
		func_id := m.new_function('logical_shift', int_type)
		entry := m.add_block(func_id, 'entry')
		lhs := m.get_or_add_const(int_type, '-1')
		one := m.get_or_add_const(int_type, '1')
		shift := m.add_instr(.lshr, entry, int_type, [lhs, one])
		ret := m.add_instr(.ret, entry, ssa.TypeID(0), [shift])

		optimize_with_options(mut m, OptimizeOptions{
			strict_verify: true
		})

		assert m.blocks[entry].instrs == [ret]
		result := m.values[m.instrs[m.values[ret].index].operands[0]]
		assert result.kind == .constant
		assert result.name == expected[i]
	}
}

fn test_constant_fold_logical_shift_after_narrow_overflow() {
	maximums := ['127', '32767', '2147483647']
	expected := ['64', '16384', '1073741824']
	for i, width in [8, 16, 32] {
		mut m := ssa.Module.new()
		int_type := m.type_store.get_int(width)
		func_id := m.new_function('logical_shift', int_type)
		entry := m.add_block(func_id, 'entry')
		lhs := m.get_or_add_const(int_type, maximums[i])
		one := m.get_or_add_const(int_type, '1')
		sum := m.add_instr(.add, entry, int_type, [lhs, one])
		shift := m.add_instr(.lshr, entry, int_type, [sum, one])
		ret := m.add_instr(.ret, entry, ssa.TypeID(0), [shift])

		optimize_with_options(mut m, OptimizeOptions{
			strict_verify: true
		})

		assert m.blocks[entry].instrs == [ret]
		result := m.values[m.instrs[m.values[ret].index].operands[0]]
		assert result.kind == .constant
		assert result.name == expected[i]
	}
}

fn test_constant_fold_preserves_oversized_shifts() {
	for width in [8, 16, 32, 64] {
		for count in [width, width + 1] {
			for op in [ssa.OpCode.shl, .ashr, .lshr] {
				mut m := ssa.Module.new()
				int_type := m.type_store.get_int(width)
				count_type := m.type_store.get_int(64)
				func_id := m.new_function('oversized_shift', int_type)
				entry := m.add_block(func_id, 'entry')
				lhs := m.get_or_add_const(int_type, '-1')
				rhs := m.get_or_add_const(count_type, count.str())
				shift := m.add_instr(op, entry, int_type, [lhs, rhs])
				ret := m.add_instr(.ret, entry, ssa.TypeID(0), [shift])

				optimize_with_options(mut m, OptimizeOptions{
					strict_verify: true
				})

				assert m.blocks[entry].instrs == [shift, ret]
				assert m.instrs[m.values[ret].index].operands == [shift]
			}
		}
	}
}

fn test_constant_fold_declines_invalid_and_wider_constants() {
	for name in ['18446744073709551616', '0x10000000000000000', 'not_an_integer', 'undef'] {
		mut m := ssa.Module.new()
		int_type := m.type_store.get_int(64)
		lhs := m.get_or_add_const(int_type, name)
		rhs := m.get_or_add_const(int_type, '1')
		assert_comparison_preserved(mut m, .eq, lhs, rhs)
	}
}

fn test_constant_fold_declines_signed_division_overflow() {
	minimums := ['-128', '-32768', '-2147483648', '-9223372036854775808']
	for i, width in [8, 16, 32, 64] {
		for op in [ssa.OpCode.sdiv, .srem] {
			mut m := ssa.Module.new()
			int_type := m.type_store.get_int(width)
			func_id := m.new_function('overflow', int_type)
			entry := m.add_block(func_id, 'entry')
			lhs := m.get_or_add_const(int_type, minimums[i])
			rhs := m.get_or_add_const(int_type, '-1')
			operation := m.add_instr(op, entry, int_type, [lhs, rhs])
			ret := m.add_instr(.ret, entry, ssa.TypeID(0), [operation])

			optimize_with_options(mut m, OptimizeOptions{
				strict_verify: true
			})

			assert m.blocks[entry].instrs == [operation, ret]
			assert m.instrs[m.values[ret].index].operands == [operation]
		}
	}
}

fn test_algebraic_simplification_parses_full_width_constants() {
	for name in ['18446744073709551615', '0xffffffffffffffff'] {
		mut m := ssa.Module.new()
		int_type := m.type_store.get_uint(64)
		value := m.get_or_add_const(int_type, name)
		other := m.add_value(.argument, int_type, 'value', 0)
		instr := ssa.Instruction{
			op:       .mul
			operands: [other, value]
		}
		replacement, needs_zero := try_algebraic_simplify(m, 0, instr, m.values[other],
			m.values[value])
		assert replacement == -1
		assert !needs_zero
	}
	mut m := ssa.Module.new()
	int_type := m.type_store.get_int(64)
	one := m.get_or_add_const(int_type, '0x1')
	other := m.add_value(.argument, int_type, 'value', 0)
	instr := ssa.Instruction{
		op:       .mul
		operands: [other, one]
	}
	replacement, needs_zero := try_algebraic_simplify(m, 0, instr, m.values[other], m.values[one])
	assert replacement == other
	assert !needs_zero
}

fn test_constant_fold_canonicalizes_narrow_results() {
	for i, width in [8, 16, 32] {
		for unsigned in [false, true] {
			mut m := ssa.Module.new()
			typ := if unsigned { m.type_store.get_uint(width) } else { m.type_store.get_int(width) }
			maximum := if unsigned {
				['255', '65535', '4294967295'][i]
			} else {
				['127', '32767', '2147483647'][i]
			}
			expected := if unsigned { '0' } else { ['-128', '-32768', '-2147483648'][i] }
			function := m.new_function('wrap', typ)
			entry := m.add_block(function, 'entry')
			left := m.get_or_add_const(typ, maximum)
			right := m.get_or_add_const(typ, '1')
			sum := m.add_instr(.add, entry, typ, [left, right])
			ret := m.add_instr(.ret, entry, 0, [sum])

			optimize_with_options(mut m, OptimizeOptions{ strict_verify: true })

			value := m.values[m.instrs[m.values[ret].index].operands[0]]
			assert value.kind == .constant
			assert value.typ == typ
			assert value.name == expected
		}
	}
}

fn test_constant_fold_truncates_integer_constants() {
	for unsigned in [false, true] {
		mut m := ssa.Module.new()
		typ := if unsigned { m.type_store.get_uint(8) } else { m.type_store.get_int(8) }
		wide := m.type_store.get_int(64)
		function := m.new_function('truncate', typ)
		entry := m.add_block(function, 'entry')
		initial := m.get_or_add_const(wide, '511')
		converted := m.add_instr(.trunc, entry, typ, [initial])
		ret := m.add_instr(.ret, entry, 0, [converted])

		optimize_with_options(mut m, OptimizeOptions{ strict_verify: true })

		assert m.blocks[entry].instrs == [ret]
		value := m.values[m.instrs[m.values[ret].index].operands[0]]
		assert value.kind == .constant
		assert value.typ == typ
		assert value.name == if unsigned { '255' } else { '-1' }
	}
}

// repeated_check builds `if c { x = 1 } else { x = 2 }; if c { ... }` with
// the second test of `c` after the join, and `in_then` moves it into the
// first `then` block instead. Returns the module and the second branch.
fn repeated_check(in_then bool) (&ssa.Module, ssa.ValueID) {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: 'arm64'
	}
	word := m.type_store.get_int(64)
	f := m.new_function('twice', word)
	x := m.add_value(.argument, word, 'x', 0)
	m.func_add_param(f, x)
	entry := m.add_block(f, 'entry')
	then_b := m.add_block(f, 'then')
	join := m.add_block(f, 'join')
	yes := m.add_block(f, 'yes')
	no := m.add_block(f, 'no')
	c := m.add_instr(.lt, entry, m.type_store.get_int(1), [x, m.get_or_add_const(word, '10')])
	m.add_instr(.br, entry, 0, [c, ssa.ValueID(then_b), ssa.ValueID(join)])
	second := if in_then {
		m.add_instr(.br, then_b, 0, [c, ssa.ValueID(yes), ssa.ValueID(no)])
	} else {
		m.add_instr(.jmp, then_b, 0, [ssa.ValueID(join)])
		ssa.ValueID(0)
	}
	join_br := m.add_instr(.br, join, 0, [c, ssa.ValueID(yes), ssa.ValueID(no)])
	m.add_instr(.ret, yes, 0, [m.get_or_add_const(word, '1')])
	m.add_instr(.ret, no, 0, [m.get_or_add_const(word, '2')])
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)
	return m, if in_then { second } else { join_br }
}

// A block entered only through the true edge of `br c` knows `c`.
fn test_arm64_dominated_branch_on_the_same_condition_folds() {
	mut m, br := repeated_check(true)
	assert fold_dominated_branches(mut m)
	cond := m.values[m.instrs[m.values[br].index].operands[0]]
	assert cond.kind == .constant
	assert cond.name == '1'
}

// After the join both outcomes reach the block, so the test stays.
fn test_arm64_branch_after_a_join_keeps_its_condition() {
	mut m, br := repeated_check(false)
	assert !fold_dominated_branches(mut m)
	assert m.values[m.instrs[m.values[br].index].operands[0]].kind == .instruction
}

// implied_check builds `if a < b { if <second>(lhs, rhs) {..} }` over integer
// or float operands and returns the module and the inner branch.
fn implied_check(float bool, second ssa.OpCode, swap bool) (&ssa.Module, ssa.ValueID) {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: 'arm64'
	}
	word := m.type_store.get_int(64)
	typ := if float { m.type_store.get_float(64) } else { word }
	bool_t := m.type_store.get_int(1)
	f := m.new_function('implied', word)
	a := m.add_value(.argument, typ, 'a', 0)
	b := m.add_value(.argument, typ, 'b', 1)
	m.func_add_param(f, a)
	m.func_add_param(f, b)
	entry := m.add_block(f, 'entry')
	inner := m.add_block(f, 'inner')
	yes := m.add_block(f, 'yes')
	no := m.add_block(f, 'no')
	c := m.add_instr(.lt, entry, bool_t, [a, b])
	m.add_instr(.br, entry, 0, [c, ssa.ValueID(inner), ssa.ValueID(no)])
	d := m.add_instr(second, inner, bool_t, if swap { [b, a] } else { [a, b] })
	br := m.add_instr(.br, inner, 0, [d, ssa.ValueID(yes), ssa.ValueID(no)])
	m.add_instr(.ret, yes, 0, [m.get_or_add_const(word, '1')])
	m.add_instr(.ret, no, 0, [m.get_or_add_const(word, '2')])
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)
	return m, br
}

fn implied_condition(float bool, second ssa.OpCode, swap bool) ?string {
	mut m, br := implied_check(float, second, swap)
	fold_dominated_branches(mut m)
	cond := m.values[m.instrs[m.values[br].index].operands[0]]
	if cond.kind != .constant {
		return none
	}
	return cond.name
}

// `a < b` decides `a >= b`, `b > a` and `b <= a` on integers.
fn test_arm64_dominating_compare_decides_its_inverse_and_swap() {
	assert implied_condition(false, .ge, false)? == '0'
	assert implied_condition(false, .gt, true)? == '1'
	assert implied_condition(false, .le, true)? == '0'
	assert implied_condition(false, .le, false) == none
}

// With NaN, `!(a < b)` does not imply `a >= b`.
fn test_arm64_dominating_float_compare_decides_only_itself() {
	assert implied_condition(true, .ge, false) == none
}

fn test_arm64_fold_boolean_select_after_sign_test() {
	for condition in ['negative', 'nonnegative', 'dynamic', 'undef'] {
		mut m := ssa.Module.new()
		m.target = ssa.TargetData{
			arch: 'arm64'
		}
		boolean := m.type_store.get_int(1)
		integer := m.type_store.get_int(32)
		func_id := m.new_function('select_sign', boolean)
		entry := m.add_block(func_id, 'entry')
		value := m.add_value(.argument, boolean, 'comparison', 0)
		m.func_add_param(func_id, value)
		zero := m.get_or_add_const(integer, '0')
		cond := match condition {
			'dynamic' { value }
			'undef' { m.get_or_add_const(boolean, 'undef') }
			else {
				n := m.get_or_add_const(integer, if condition == 'negative' { '-1' } else { '42' })
				m.add_instr(.lt, entry, boolean, [n, zero])
			}
		}
		no := m.get_or_add_const(boolean, '0')
		select_id := m.add_instr(.select, entry, boolean, [cond, no, value])
		ret := m.add_instr(.ret, entry, ssa.TypeID(0), [select_id])

		constant_fold(mut m)
		expected := match condition {
			'negative' { no }
			'nonnegative' { value }
			else { select_id }
		}
		assert m.instrs[m.values[ret].index].operands == [expected]
	}
}

fn test_arm64_integer_select_folds_only_a_known_result() {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{ arch: 'arm64' }
	bit := m.type_store.get_int(1)
	byte := m.type_store.get_int(8)
	word := m.type_store.get_int(64)
	f := m.new_function('choose', word)
	block := m.add_block(f, 'entry')
	flag := m.add_value(.argument, bit, 'flag', 0)
	m.func_add_param(f, flag)
	yes := m.get_or_add_const(bit, '1')
	no := m.get_or_add_const(bit, '0')
	a := m.get_or_add_const(byte, '1')
	b := m.get_or_add_const(byte, '0')
	zero := m.get_or_add_const(word, '0')
	one := m.get_or_add_const(word, '1')
	left := m.add_instr(.select, block, byte, [yes, a, b])
	right := m.add_instr(.select, block, byte, [no, a, b])
	same := m.add_instr(.select, block, word, [flag, zero, zero])
	different := m.add_instr(.select, block, word, [flag, zero, one])
	callee := m.add_value(.func_ref, word, 'consume', m.new_function('consume', word))
	call := m.add_instr(.call, block, word, [callee, left, right, same, different])
	constant_fold(mut m)
	assert m.instrs[m.values[call].index].operands == [callee, a, b, zero, different]
}
