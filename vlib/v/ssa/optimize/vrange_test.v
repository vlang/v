module optimize

import v.ssa

fn vrange_test_setup(mut m ssa.Module) {
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)
}

fn vrange_test_valid(m &ssa.Module) {
	for err in verify(m) {
		if err.msg == 'function has no blocks' && err.func_id >= 0 && err.func_id < m.funcs.len
			&& (m.funcs[err.func_id].is_c_extern || m.funcs[err.func_id].is_prototype) {
			continue
		}
		eprintln('VRANGE VERIFY ${m.funcs[0].name}: ${err}')
		assert false, 'verify failed'
	}
}

fn vrange_test_expect_target(mut m ssa.Module, entry int, target int) {
	assert vrange_simplify(mut m), 'expected range simplification'
	term := m.instrs[m.values[m.blocks[entry].instrs.last()].index]
	assert term.op == .jmp, 'expected jmp in block ${entry}, got ${term.op} ${term.operands}'
	assert term.operands == [ssa.ValueID(target)]
	vrange_test_valid(m)
	assert !vrange_simplify(mut m), 'vrange_simplify should be idempotent'
}

// One-bit SSA integers are booleans (0/1), not signed -1/0. Treating them as
// signed used to fold `b < true` to false and materialize `true` as `-1`.
fn test_vrange_boolean_one_bit_semantics() {
	assert vrange_signed_value(1, 1) == 1
	assert vrange_cmp(.lt, vrange_const(1, 1), vrange_const(0, 1), 1) == .always_false
	assert vrange_cmp(.gt, vrange_const(1, 1), vrange_const(0, 1), 1) == .always_true
	assert vrange_cmp(.lt, vrange_full(), vrange_const(1, 1), 1) == .unknown
	assert vrange_cmp(.ge, vrange_full(), vrange_const(0, 1), 1) == .always_true

	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bool_t := m.type_store.get_int(1)
	f := m.new_function('main.bool_range', word)
	b := m.add_value(.argument, bool_t, 'b', 0)
	m.func_add_param(f, b)
	entry := m.add_block(f, 'entry')
	then_b := m.add_block(f, 'then')
	else_b := m.add_block(f, 'else')
	cmp := m.add_instr(.lt, entry, bool_t, [b, m.get_or_add_const(bool_t, '1')])
	m.add_instr(.br, entry, 0, [cmp, ssa.ValueID(then_b), ssa.ValueID(else_b)])
	m.add_instr(.ret, then_b, 0, [m.get_or_add_const(word, '1')])
	m.add_instr(.ret, else_b, 0, [m.get_or_add_const(word, '2')])
	vrange_test_setup(mut m)
	assert !vrange_simplify(mut m)
	assert m.instrs[m.values[cmp].index].op == .lt
	vrange_test_valid(m)

	// A decided boolean comparison must materialize `1`, never `-1`.
	mut m2 := ssa.Module.new()
	word2 := m2.type_store.get_int(64)
	bool_t2 := m2.type_store.get_int(1)
	f2 := m2.new_function('main.bool_true', word2)
	entry2 := m2.add_block(f2, 'entry')
	then2 := m2.add_block(f2, 'then')
	else2 := m2.add_block(f2, 'else')
	z := m2.add_instr(.zext, entry2, word2, [m2.add_value(.argument, bool_t2, 'b', 0)])
	cmp2 := m2.add_instr(.ge, entry2, bool_t2, [z, m2.get_or_add_const(word2, '0')])
	m2.add_instr(.br, entry2, 0, [cmp2, ssa.ValueID(then2), ssa.ValueID(else2)])
	m2.add_instr(.ret, then2, 0, [m2.get_or_add_const(word2, '1')])
	m2.add_instr(.ret, else2, 0, [m2.get_or_add_const(word2, '2')])
	vrange_test_setup(mut m2)
	vrange_test_expect_target(mut m2, entry2, then2)
	term := m2.instrs[m2.values[m2.blocks[entry2].instrs.last()].index]
	assert term.op == .jmp
	assert m2.values[cmp2].uses.len == 0
	for val in m2.values {
		if val.kind == .constant && val.typ == bool_t2 {
			assert val.name != '-1', 'boolean true must not be materialized as -1'
		}
	}
}

fn test_vrange_satisfying_matches_singleton_comparison() {
	ops := [ssa.OpCode.eq, .ne, .lt, .le, .gt, .ge, .ult, .ule, .ugt, .uge]
	for op in ops {
		for c in 0 .. 256 {
			sat := vrange_satisfying(op, u64(c), 8)
			for x in 0 .. 256 {
				expected := vrange_cmp(op, vrange_const(u64(x), 8), vrange_const(u64(c), 8),
					8) == .always_true
				contained := vrange_contains(sat, u64(x), 8)
				// satisfying sets may over-approximate, but must never omit a value.
				assert !expected || contained, 'op=${op} c=${c} x=${x} sat=${sat}'
			}
		}
	}
}

fn test_vrange_meet_and_join_soundness() {
	mut arcs := []Vrange{}
	arcs << vrange_full()
	arcs << vrange_empty()
	for lo in [0, 1, 7, 16, 64, 127, 128, 200, 248, 255] {
		for hi in [0, 1, 7, 16, 64, 127, 128, 200, 248, 255] {
			arcs << Vrange{
				lo: u64(lo)
				hi: u64(hi)
			}
		}
	}
	for a in arcs {
		for b in arcs {
			meet := vrange_meet(a, b, 8)
			join := vrange_join(a, b, 8)
			for x in 0 .. 256 {
				xa := vrange_contains(a, u64(x), 8)
				xb := vrange_contains(b, u64(x), 8)
				if xa && xb {
					assert vrange_contains(meet, u64(x), 8), 'meet missed x=${x}: a=${a} b=${b} meet=${meet}'
				}
				if xa || xb {
					assert vrange_contains(join, u64(x), 8), 'join missed x=${x}: a=${a} b=${b} join=${join}'
				}
			}
		}
	}
}

fn test_vrange_arithmetic_transfers_are_sound() {
	mut arcs := []Vrange{}
	arcs << vrange_full()
	for lo in [0, 1, 7, 16, 64, 127, 128, 200, 248, 255] {
		for hi in [0, 1, 7, 16, 64, 127, 128, 200, 248, 255] {
			arcs << Vrange{
				lo: u64(lo)
				hi: u64(hi)
			}
		}
	}
	for a in arcs {
		for b in arcs {
			add := vrange_add(a, b, 8)
			sub := vrange_sub(a, b, 8)
			for x in 0 .. 256 {
				if !vrange_contains(a, u64(x), 8) {
					continue
				}
				for y in 0 .. 256 {
					if !vrange_contains(b, u64(y), 8) {
						continue
					}
					assert vrange_contains(add, u64((x + y) & 255), 8), 'add x=${x} y=${y}'
					assert vrange_contains(sub, u64((x - y) & 255), 8), 'sub x=${x} y=${y}'
				}
			}
		}
		for c in [0, 1, 2, 3, 7, 128, 255] {
			mul := vrange_mul_const(a, u64(c), 8)
			shl := vrange_shl_const(a, u64(c % 8), 8)
			lshr := vrange_lshr_const(a, u64(c % 8), 8)
			trunc := vrange_trunc(a, 16, 8)
			zext := vrange_zext(a, 8, 16)
			sext := vrange_sext(a, 8, 16)
			for x in 0 .. 256 {
				if !vrange_contains(a, u64(x), 8) {
					continue
				}
				assert vrange_contains(mul, u64((x * c) & 255), 8), 'mul x=${x} c=${c}'
				s := c % 8
				assert vrange_contains(shl, u64((x << s) & 255), 8), 'shl x=${x} s=${s}'
				assert vrange_contains(lshr, u64(x >> s), 8), 'lshr x=${x} s=${s}'
				hi := vrange_trunc(vrange_const(u64(x), 16), 16, 8)
				assert vrange_contains(trunc, hi.lo, 8), 'trunc x=${x}'
				assert vrange_contains(zext, u64(x), 16), 'zext x=${x}'
				sext_expected := if x >= 128 { x - 256 } else { x }
				assert vrange_contains(sext, u64(sext_expected & 0xffff), 16), 'sext x=${x}'
			}
		}
	}
}

// A wrapped 8-bit range refined by `x >= -8` contains both 0xf8..0xff and
// 0..0x7f. Widening it must keep the low segment, otherwise `zext(x) < 200`
// would be wrongly folded to false (x = 0 is possible).
fn test_vrange_wrapped_zext_does_not_drop_low_segment() {
	mut m := ssa.Module.new()
	byte := m.type_store.get_int(8)
	word := m.type_store.get_int(64)
	bool_t := m.type_store.get_int(1)
	f := m.new_function('main.wrapped_zext', word)
	x := m.add_value(.argument, byte, 'x', 0)
	m.func_add_param(f, x)
	entry := m.add_block(f, 'entry')
	inner := m.add_block(f, 'inner')
	yes := m.add_block(f, 'yes')
	no := m.add_block(f, 'no')
	end := m.add_block(f, 'end')
	outer := m.add_instr(.ge, entry, bool_t, [x, m.get_or_add_const(byte, '-8')])
	m.add_instr(.br, entry, 0, [outer, ssa.ValueID(inner), ssa.ValueID(end)])
	z := m.add_instr(.zext, inner, word, [x])
	inner_cmp := m.add_instr(.ult, inner, bool_t, [z, m.get_or_add_const(word, '200')])
	m.add_instr(.br, inner, 0, [inner_cmp, ssa.ValueID(yes), ssa.ValueID(no)])
	m.add_instr(.ret, yes, 0, [m.get_or_add_const(word, '1')])
	m.add_instr(.ret, no, 0, [m.get_or_add_const(word, '2')])
	m.add_instr(.ret, end, 0, [m.get_or_add_const(word, '3')])
	vrange_test_setup(mut m)

	assert !vrange_simplify(mut m)
	assert m.instrs[m.values[m.blocks[inner].instrs.last()].index].op == .br
	vrange_test_valid(m)
	assert vrange_contains(vrange_zext(vrange_from_lo_size(0xf8, 136, 8), 8, 64), 0, 64)
}

fn test_vrange_cmp_decisions_are_sound() {
	ops := [ssa.OpCode.eq, .ne, .lt, .le, .gt, .ge, .ult, .ule, .ugt, .uge]
	mut arcs := []Vrange{}
	arcs << vrange_full()
	arcs << vrange_empty()
	for lo in [0, 1, 7, 16, 64, 127, 128, 200, 248, 255] {
		for hi in [0, 1, 7, 16, 64, 127, 128, 200, 248, 255] {
			arcs << Vrange{
				lo: u64(lo)
				hi: u64(hi)
			}
		}
	}
	for a in arcs {
		for b in arcs {
			for op in ops {
				decision := vrange_cmp(op, a, b, 8)
				for x in 0 .. 256 {
					if !vrange_contains(a, u64(x), 8) {
						continue
					}
					for y in 0 .. 256 {
						if !vrange_contains(b, u64(y), 8) {
							continue
						}
						sx := vrange_signed_value(u64(x), 8)
						sy := vrange_signed_value(u64(y), 8)
						actual := match op {
							.eq { x == y }
							.ne { x != y }
							.lt { sx < sy }
							.le { sx <= sy }
							.gt { sx > sy }
							.ge { sx >= sy }
							.ult { x < y }
							.ule { x <= y }
							.ugt { x > y }
							else { x >= y }
						}
						if decision == .always_true {
							assert actual, 'false always_true: op=${op} x=${x} y=${y} a=${a} b=${b}'
						}
						if decision == .always_false {
							assert !actual, 'false always_false: op=${op} x=${x} y=${y} a=${a} b=${b}'
						}
					}
				}
			}
		}
	}
}

fn test_vrange_domain_soundness_edge_cases() {
	word := 64
	full := vrange_full()
	zero := vrange_const(0, word)
	min_signed := vrange_const(0x8000000000000000, word)
	max_signed := vrange_const(0x7fffffffffffffff, word)
	// A full signed range must not decide any bound against zero.
	assert vrange_cmp(.ge, full, zero, word) == .unknown
	assert vrange_cmp(.lt, full, zero, word) == .unknown
	assert vrange_cmp(.ge, full, min_signed, word) == .always_true
	assert vrange_cmp(.le, full, max_signed, word) == .always_true
	assert vrange_cmp(.lt, full, min_signed, word) == .always_false
	assert vrange_cmp(.gt, full, max_signed, word) == .always_false
	// zext and sext bounds.
	z32 := vrange_zext(full, 32, 64)
	assert vrange_cmp(.lt, z32, zero, word) == .always_false
	assert vrange_cmp(.ult, z32, vrange_const(0x100000000, word), word) == .always_true
	s8 := vrange_sext(full, 8, 64)
	assert vrange_cmp(.ge, s8, vrange_const(u64(-128), word), word) == .always_true
	assert vrange_cmp(.le, s8, vrange_const(127, word), word) == .always_true
	assert vrange_cmp(.ge, s8, zero, word) == .unknown
	// Wrapping arithmetic and wrap-around arcs with hi == 0.
	sum := vrange_add(vrange_const(u64(-1), word), vrange_const(1, word), word)
	assert vrange_cmp(.ult, sum, vrange_const(2, word), word) == .always_true
	ge_zero := vrange_satisfying(.uge, 10, word)
	assert vrange_cmp(.uge, ge_zero, vrange_const(10, word), word) == .always_true
	meet := vrange_meet(ge_zero, vrange_from_lo_size(0, 20, word), word)
	assert vrange_cmp(.uge, meet, vrange_const(10, word), word) == .always_true
	assert vrange_cmp(.ult, meet, vrange_const(20, word), word) == .always_true
}

fn test_vrange_zext_proves_nonnegative_and_upper_bound() {
	for i, op in [ssa.OpCode.lt, .uge, .ult] {
		mut m := ssa.Module.new()
		i32_t := m.type_store.get_int(32)
		word := m.type_store.get_int(64)
		bool_t := m.type_store.get_int(1)
		f := m.new_function('main.zext', word)
		x := m.add_value(.argument, i32_t, 'x', 0)
		m.func_add_param(f, x)
		entry := m.add_block(f, 'entry')
		then_b := m.add_block(f, 'then')
		else_b := m.add_block(f, 'else')
		z := m.add_instr(.zext, entry, word, [x])
		rhs := m.get_or_add_const(word, if i == 0 { '0' } else { '4294967296' })
		cmp := m.add_instr(op, entry, bool_t, [z, rhs])
		m.add_instr(.br, entry, 0, [cmp, ssa.ValueID(then_b), ssa.ValueID(else_b)])
		m.add_instr(.ret, then_b, 0, [m.get_or_add_const(word, '1')])
		m.add_instr(.ret, else_b, 0, [m.get_or_add_const(word, '2')])
		vrange_test_setup(mut m)
		expected := if i == 2 { then_b } else { else_b }
		vrange_test_expect_target(mut m, entry, expected)
	}
}

fn vrange_phi_diamond() (&ssa.Module, int, int, int, ssa.ValueID) {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bool_t := m.type_store.get_int(1)
	f := m.new_function('main.phi', word)
	cond := m.add_value(.argument, bool_t, 'cond', 0)
	m.func_add_param(f, cond)
	entry := m.add_block(f, 'entry')
	then_b := m.add_block(f, 'then')
	else_b := m.add_block(f, 'else')
	join := m.add_block(f, 'join')
	yes := m.add_block(f, 'yes')
	no := m.add_block(f, 'no')
	m.add_instr(.br, entry, 0, [cond, ssa.ValueID(then_b), ssa.ValueID(else_b)])
	m.add_instr(.jmp, then_b, 0, [ssa.ValueID(join)])
	m.add_instr(.jmp, else_b, 0, [ssa.ValueID(join)])
	phi := m.add_instr(.phi, join, word, [m.get_or_add_const(word, '3'), ssa.ValueID(then_b),
		m.get_or_add_const(word, '7'), ssa.ValueID(else_b)])
	sum := m.add_instr(.add, join, word, [phi, m.get_or_add_const(word, '5')])
	cmp := m.add_instr(.lt, join, bool_t, [sum, m.get_or_add_const(word, '20')])
	m.add_instr(.br, join, 0, [cmp, ssa.ValueID(yes), ssa.ValueID(no)])
	m.add_instr(.ret, yes, 0, [m.get_or_add_const(word, '1')])
	m.add_instr(.ret, no, 0, [m.get_or_add_const(word, '2')])
	vrange_test_setup(mut m)
	return m, join, yes, no, sum
}

fn test_vrange_phi_bounds_and_arithmetic_fold_branch() {
	mut m, join, yes, _, sum := vrange_phi_diamond()
	vrange_test_expect_target(mut m, join, yes)
	_ = sum
}

fn test_vrange_sext_signed_bounds() {
	for i, op in [ssa.OpCode.gt, .lt, .ge] {
		mut m := ssa.Module.new()
		i8_t := m.type_store.get_int(8)
		word := m.type_store.get_int(64)
		bool_t := m.type_store.get_int(1)
		f := m.new_function('main.sext', word)
		x := m.add_value(.argument, i8_t, 'x', 0)
		m.func_add_param(f, x)
		entry := m.add_block(f, 'entry')
		then_b := m.add_block(f, 'then')
		else_b := m.add_block(f, 'else')
		s := m.add_instr(.sext, entry, word, [x])
		rhs := m.get_or_add_const(word, match i {
			0 { '127' }
			1 { '-128' }
			else { '-128' }
		})
		cmp := m.add_instr(op, entry, bool_t, [s, rhs])
		m.add_instr(.br, entry, 0, [cmp, ssa.ValueID(then_b), ssa.ValueID(else_b)])
		m.add_instr(.ret, then_b, 0, [m.get_or_add_const(word, '1')])
		m.add_instr(.ret, else_b, 0, [m.get_or_add_const(word, '2')])
		vrange_test_setup(mut m)
		expected := if i == 2 { then_b } else { else_b }
		vrange_test_expect_target(mut m, entry, expected)
	}
}

fn test_vrange_trunc_is_conservative_on_narrow_comparisons() {
	for i, op in [ssa.OpCode.ult, .ult] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		byte := m.type_store.get_uint(8)
		bool_t := m.type_store.get_int(1)
		f := m.new_function('main.trunc', word)
		x := m.add_value(.argument, word, 'x', 0)
		m.func_add_param(f, x)
		entry := m.add_block(f, 'entry')
		then_b := m.add_block(f, 'then')
		else_b := m.add_block(f, 'else')
		t := m.add_instr(.trunc, entry, byte, [x])
		z := m.add_instr(.zext, entry, word, [t])
		rhs := m.get_or_add_const(word, if i == 0 { '256' } else { '100' })
		cmp := m.add_instr(op, entry, bool_t, [z, rhs])
		m.add_instr(.br, entry, 0, [cmp, ssa.ValueID(then_b), ssa.ValueID(else_b)])
		m.add_instr(.ret, then_b, 0, [m.get_or_add_const(word, '1')])
		m.add_instr(.ret, else_b, 0, [m.get_or_add_const(word, '2')])
		vrange_test_setup(mut m)
		if i == 0 {
			vrange_test_expect_target(mut m, entry, then_b)
		} else {
			assert !vrange_simplify(mut m)
			assert m.instrs[m.values[m.blocks[entry].instrs.last()].index].op == .br
			vrange_test_valid(m)
		}
	}
}

fn vrange_wrap_diamond() (&ssa.Module, int, int, int, ssa.ValueID, ssa.ValueID) {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bool_t := m.type_store.get_int(1)
	f := m.new_function('main.wrap', word)
	cond := m.add_value(.argument, bool_t, 'cond', 0)
	m.func_add_param(f, cond)
	entry := m.add_block(f, 'entry')
	then_b := m.add_block(f, 'then')
	else_b := m.add_block(f, 'else')
	join := m.add_block(f, 'join')
	yes := m.add_block(f, 'yes')
	no := m.add_block(f, 'no')
	max_minus_one := m.get_or_add_const(word, '9223372036854775806')
	m.add_instr(.br, entry, 0, [cond, ssa.ValueID(then_b), ssa.ValueID(else_b)])
	m.add_instr(.jmp, then_b, 0, [ssa.ValueID(join)])
	m.add_instr(.jmp, else_b, 0, [ssa.ValueID(join)])
	phi := m.add_instr(.phi, join, word, [max_minus_one, ssa.ValueID(then_b),
		m.get_or_add_const(word, '9223372036854775807'), ssa.ValueID(else_b)])
	one := m.get_or_add_const(word, '1')
	sum := m.add_instr(.add, join, word, [phi, one])
	cmp := m.add_instr(.ge, join, bool_t, [sum, m.get_or_add_const(word, '0')])
	m.add_instr(.br, join, 0, [cmp, ssa.ValueID(yes), ssa.ValueID(no)])
	m.add_instr(.ret, yes, 0, [m.get_or_add_const(word, '1')])
	m.add_instr(.ret, no, 0, [m.get_or_add_const(word, '2')])
	vrange_test_setup(mut m)
	return m, join, yes, no, sum, phi
}

fn test_vrange_signed_add_overflow_stays_dynamic() {
	mut m, join, _, _, sum, phi := vrange_wrap_diamond()
	assert !vrange_simplify(mut m)
	assert m.instrs[m.values[m.blocks[join].instrs.last()].index].op == .br
	_ = sum
	_ = phi
	vrange_test_valid(m)
}

fn test_vrange_unsigned_add_wrap_bounds_fold() {
	mut m := ssa.Module.new()
	u64_t := m.type_store.get_uint(64)
	bool_t := m.type_store.get_int(1)
	f := m.new_function('main.uwrap', u64_t)
	cond := m.add_value(.argument, bool_t, 'cond', 0)
	m.func_add_param(f, cond)
	entry := m.add_block(f, 'entry')
	then_b := m.add_block(f, 'then')
	else_b := m.add_block(f, 'else')
	join := m.add_block(f, 'join')
	yes := m.add_block(f, 'yes')
	no := m.add_block(f, 'no')
	hi := m.get_or_add_const(u64_t, '18446744073709551615')
	m.add_instr(.br, entry, 0, [cond, ssa.ValueID(then_b), ssa.ValueID(else_b)])
	m.add_instr(.jmp, then_b, 0, [ssa.ValueID(join)])
	m.add_instr(.jmp, else_b, 0, [ssa.ValueID(join)])
	phi := m.add_instr(.phi, join, u64_t, [hi, ssa.ValueID(then_b), m.get_or_add_const(u64_t, '0'),
		ssa.ValueID(else_b)])
	sum := m.add_instr(.add, join, u64_t, [phi, m.get_or_add_const(u64_t, '1')])
	cmp := m.add_instr(.ult, join, bool_t, [sum, m.get_or_add_const(u64_t, '2')])
	m.add_instr(.br, join, 0, [cmp, ssa.ValueID(yes), ssa.ValueID(no)])
	m.add_instr(.ret, yes, 0, [m.get_or_add_const(u64_t, '1')])
	m.add_instr(.ret, no, 0, [m.get_or_add_const(u64_t, '2')])
	vrange_test_setup(mut m)
	vrange_test_expect_target(mut m, join, yes)
	_ = sum
}

// Edge refinement intentionally stops at the branch condition and infeasible
// edges: rewriting comparison operands from a dominating condition proved
// fragile under native codegen, so dominated checks stay dynamic.
fn test_vrange_edge_refinement_stays_conservative_across_dominated_check() {
	for on_true in [true, false] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		bool_t := m.type_store.get_int(1)
		f := m.new_function('main.refine', word)
		x := m.add_value(.argument, word, 'x', 0)
		m.func_add_param(f, x)
		entry := m.add_block(f, 'entry')
		inner := m.add_block(f, 'inner')
		yes := m.add_block(f, 'yes')
		no := m.add_block(f, 'no')
		end := m.add_block(f, 'end')
		outer := m.add_instr(.ult, entry, bool_t, [x, m.get_or_add_const(word, '10')])
		m.add_instr(.br, entry, 0, [outer, ssa.ValueID(if on_true { inner } else { end }),
			ssa.ValueID(if on_true { end } else { inner })])
		inner_cmp := m.add_instr(if on_true { .ule } else { .uge }, inner, bool_t, [x,
			m.get_or_add_const(word, if on_true { '9' } else { '10' })])
		m.add_instr(.br, inner, 0, [inner_cmp, ssa.ValueID(yes), ssa.ValueID(no)])
		m.add_instr(.ret, yes, 0, [m.get_or_add_const(word, '1')])
		m.add_instr(.ret, no, 0, [m.get_or_add_const(word, '2')])
		m.add_instr(.ret, end, 0, [m.get_or_add_const(word, '3')])
		vrange_test_setup(mut m)
		assert !vrange_simplify(mut m)
		assert m.instrs[m.values[m.blocks[inner].instrs.last()].index].op == .br
		assert m.instrs[m.values[m.blocks[entry].instrs.last()].index].op == .br
		vrange_test_valid(m)
	}
}

fn test_vrange_folds_bounds_check_like_branch() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bool_t := m.type_store.get_int(1)
	f := m.new_function('main.index', word)
	cond := m.add_value(.argument, bool_t, 'cond', 0)
	m.func_add_param(f, cond)
	entry := m.add_block(f, 'entry')
	then_b := m.add_block(f, 'then')
	else_b := m.add_block(f, 'else')
	join := m.add_block(f, 'join')
	ok := m.add_block(f, 'ok')
	panic_b := m.add_block(f, 'bounds_fail')
	m.add_instr(.br, entry, 0, [cond, ssa.ValueID(then_b), ssa.ValueID(else_b)])
	m.add_instr(.jmp, then_b, 0, [ssa.ValueID(join)])
	m.add_instr(.jmp, else_b, 0, [ssa.ValueID(join)])
	idx := m.add_instr(.phi, join, word, [m.get_or_add_const(word, '0'), ssa.ValueID(then_b),
		m.get_or_add_const(word, '2'), ssa.ValueID(else_b)])
	len := m.get_or_add_const(word, '10')
	failed := m.add_instr(.uge, join, bool_t, [idx, len])
	m.add_instr(.br, join, 0, [failed, ssa.ValueID(panic_b), ssa.ValueID(ok)])
	panic_fn := m.new_function('__ssa_bounds_panic', 0)
	m.func_set_prototype(panic_fn, true)
	ref := m.add_value(.func_ref, 0, '__ssa_bounds_panic', panic_fn)
	m.add_instr(.call, panic_b, 0, [ref])
	m.add_instr(.unreachable, panic_b, 0, [])
	m.add_instr(.ret, ok, 0, [idx])
	vrange_test_setup(mut m)

	vrange_test_expect_target(mut m, join, ok)
	for blk in m.funcs[f].blocks {
		assert blk != panic_b
	}
}

fn test_vrange_is_conservative_on_calls_and_memory() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bool_t := m.type_store.get_int(1)
	f := m.new_function('main.call', word)
	x := m.add_value(.argument, word, 'x', 0)
	m.func_add_param(f, x)
	callee := m.new_function('opaque', word)
	m.func_set_prototype(callee, true)
	ref := m.add_value(.func_ref, word, 'opaque', callee)
	entry := m.add_block(f, 'entry')
	then_b := m.add_block(f, 'then')
	else_b := m.add_block(f, 'else')
	y := m.add_instr(.call, entry, word, [ref, x])
	cmp := m.add_instr(.ge, entry, bool_t, [y, m.get_or_add_const(word, '0')])
	m.add_instr(.br, entry, 0, [cmp, ssa.ValueID(then_b), ssa.ValueID(else_b)])
	m.add_instr(.ret, then_b, 0, [m.get_or_add_const(word, '1')])
	m.add_instr(.ret, else_b, 0, [m.get_or_add_const(word, '2')])
	vrange_test_setup(mut m)

	assert !vrange_simplify(mut m)
	assert m.instrs[m.values[m.blocks[entry].instrs.last()].index].op == .br
	vrange_test_valid(m)
}

fn test_vrange_folds_decided_comparison_and_and_zero() {
	mut m := ssa.Module.new()
	i32_t := m.type_store.get_int(32)
	word := m.type_store.get_int(64)
	bool_t := m.type_store.get_int(1)
	f := m.new_function('main.fold', word)
	x := m.add_value(.argument, i32_t, 'x', 0)
	m.func_add_param(f, x)
	entry := m.add_block(f, 'entry')
	z := m.add_instr(.zext, entry, word, [x])
	cmp := m.add_instr(.lt, entry, bool_t, [z, m.get_or_add_const(word, '0')])
	masked := m.add_instr(.and_, entry, word, [x, m.get_or_add_const(i32_t, '0')])
	_ = masked
	ret := m.add_instr(.ret, entry, 0, [cmp])
	vrange_test_setup(mut m)

	assert vrange_simplify(mut m)
	wrapped := m.values[m.instrs[m.values[ret].index].operands[0]]
	assert wrapped.kind == .constant
	assert wrapped.name == '0'
	vrange_test_valid(m)
}

fn test_vrange_loop_phi_widens_and_terminates() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bool_t := m.type_store.get_int(1)
	f := m.new_function('main.loop', word)
	entry := m.add_block(f, 'entry')
	header := m.add_block(f, 'header')
	body := m.add_block(f, 'body')
	exit := m.add_block(f, 'exit')
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(header)])
	phi := m.add_instr(.phi, header, word, [m.get_or_add_const(word, '0'), ssa.ValueID(entry),
		ssa.ValueID(0), ssa.ValueID(body)])
	cmp := m.add_instr(.ult, header, bool_t, [phi, m.get_or_add_const(word, '100')])
	m.add_instr(.br, header, 0, [cmp, ssa.ValueID(body), ssa.ValueID(exit)])
	inc := m.add_instr(.add, body, word, [phi, m.get_or_add_const(word, '1')])
	m.add_instr(.jmp, body, 0, [ssa.ValueID(header)])
	m.add_instr(.ret, exit, 0, [phi])
	m.instrs[m.values[phi].index].operands[2] = inc
	vrange_test_setup(mut m)

	_ = vrange_simplify(mut m)
	assert m.instrs[m.values[m.blocks[header].instrs.last()].index].op == .br
	vrange_test_valid(m)
}

// Joining a constrained predecessor with an unconstrained one must drop the
// constraint instead of keeping the single predecessor's range.
fn test_vrange_env_join_with_unconstrained_predecessor() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	f := m.new_function('main.join_unconstrained', word)
	x := m.add_value(.argument, word, 'x', 0)
	m.func_add_param(f, x)
	entry := m.add_block(f, 'entry')
	m.add_instr(.ret, entry, 0, [x])
	mut dest := map[ssa.ValueID]Vrange{
		x: vrange_const(0, 64)
	}
	mut src := map[ssa.ValueID]Vrange{}
	vrange_env_join(mut src, dest, m)
	assert vrange_get(m, src, x).full
	vrange_env_join(mut dest, src, m)
	assert vrange_get(m, dest, x).full
}
