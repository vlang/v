module optimize

import math.bits as mathbits
import v.ssa

// constant_fold supports constant fold handling for optimize.
fn constant_fold(mut m ssa.Module) bool {
	mut changed := false
	for fi in 0 .. m.funcs.len {
		trap_overflow := m.overflow_fns[m.funcs[fi].name] == .trap
		for blk_id in m.funcs[fi].blocks {
			for val_id in m.blocks[blk_id].instrs {
				if m.values[val_id].kind != .instruction {
					continue
				}
				instr := m.instrs[m.values[val_id].index]
				if trap_overflow && instr.op in [.add, .sub, .mul]
					&& m.type_store.types[instr.typ].kind == .int_t {
					continue
				}
				if instr.operands.len == 1 && (instr.op == .trunc
					|| (instr.op in [.zext, .sext, .bitcast] && m.target.uses_ssa_backend())) {
					if fold_integer_cast(mut m, val_id, instr.operands[0], instr.op) {
						changed = true
					}
					continue
				}
				// Inlining a map constructor can expose a constant key-kind test
				// or identical callback values on both sides of a select.
				if instr.op == .select && instr.operands.len == 3 && m.target.uses_ssa_backend() {
					result := m.values[val_id].typ
					if m.type_store.types[result].kind != .int_t { continue }
					mut selected := instr.operands[1]
					if selected != instr.operands[2] {
						cond := m.values[instr.operands[0]]
						if cond.kind != .constant || cond.name !in ['0', '1'] { continue }
						typ := m.type_store.types[cond.typ]
						if typ.kind != .int_t || typ.width != 1 { continue }
						if cond.name == '0' { selected = instr.operands[2] }
					}
					if m.values[selected].typ == result {
						m.replace_uses(val_id, selected)
						changed = true
					}
					continue
				}
				if instr.operands.len != 2 {
					continue
				}
				lhs := m.values[instr.operands[0]]
				rhs := m.values[instr.operands[1]]

				// Native GEP indices are byte displacements. Expose the combined
				// field offset to native load/store addressing modes.
				if m.target.uses_ssa_backend() && instr.op == .get_element_ptr && lhs.kind == .instruction
					&& rhs.kind == .constant {
					parent := m.instrs[lhs.index]
					if parent.op == .get_element_ptr && parent.operands.len == 2 {
						if m.values[parent.operands[1]].kind != .constant { continue }
						a := integer_constant_value(m, m.values[parent.operands[1]]) or { continue }
						b := integer_constant_value(m, rhs) or { continue }
						if a >= 0 && b >= 0 && a <= 32767 && b <= 32767 - a
							&& m.type_store.types[rhs.typ].width >= 32 {
							offset := m.get_or_add_const(rhs.typ, (a + b).str())
							m.rewrite_instruction(val_id, .get_element_ptr, [
								parent.operands[0],
								offset,
							])
							changed = true
						}
					}
					continue
				}
				// Skip undef values - can't fold/simplify with undefined.
				if lhs.kind == .constant && lhs.name == 'undef' {
					continue
				}
				if rhs.kind == .constant && rhs.name == 'undef' {
					continue
				}
				// These folds use integer identities and parse constants as i64.
				// Comparisons share opcodes with floats, which must retain their
				// precision and IEEE semantics when evaluated by the backend.
				if m.type_store.types[lhs.typ].kind != .int_t
					|| m.type_store.types[rhs.typ].kind != .int_t {
					continue
				}

				if m.target.arch == 'arm64' && rhs.kind == .constant && lhs.kind != .constant
					&& rewrite_arm64_bound(mut m, val_id, instr, rhs) {
					changed = true
					continue
				}
				if rewrite_power_of_two(mut m, val_id, instr, lhs, rhs) {
					changed = true
					continue
				}
				// Algebraic simplifications first (work even with non-constant operands):
				// x+0, x*1, x*0, x-x, x^x, x&x, x|x, x<<0, x*2 -> x<<1, etc.
				repl, needs_zero := try_algebraic_simplify(m, val_id, instr, lhs, rhs)
				if repl >= 0 || repl == -2 {
					if repl == -2 {
						// x * 2 -> x << 1
						other_id := if lhs.kind == .constant {
							instr.operands[1]
						} else {
							instr.operands[0]
						}
						typ := m.values[val_id].typ
						one_val := m.get_or_add_const(typ, '1')
						m.rewrite_instruction(val_id, .shl, [other_id, one_val])
						changed = true
						continue
					} else if needs_zero {
						// x * 0, x & 0, x - x, x ^ x -> 0
						typ := m.values[val_id].typ
						zero_val := m.get_or_add_const(typ, '0')
						m.replace_uses(val_id, zero_val)
					} else {
						m.replace_uses(val_id, repl)
					}
					changed = true
					continue
				}

				if lhs.kind != .constant || rhs.kind != .constant {
					continue
				}
				l_int := integer_constant_value(m, lhs) or { continue }
				r_int := integer_constant_value(m, rhs) or { continue }
				if instr.op in [.shl, .ashr, .lshr]
					&& r_int >= m.type_store.types[lhs.typ].width {
					// Oversized shifts have target-specific behavior; preserve runtime evaluation.
					continue
				}
				if instr.op in [.sdiv, .srem] && r_int == -1 {
					width := m.type_store.types[lhs.typ].width
					minimum := if width == 64 { min_i64 } else { -i64(u64(1) << (width - 1)) }
					// Preserve the target's overflow behavior and avoid trapping the compiler.
					if l_int == minimum {
						continue
					}
				}

				mut result := i64(0)
				mut folded := false

				match instr.op {
					.add {
						result = i64(u64(l_int) + u64(r_int))
						folded = true
					}
					.sub {
						result = i64(u64(l_int) - u64(r_int))
						folded = true
					}
					.mul {
						result = i64(u64(l_int) * u64(r_int))
						folded = true
					}
					.umulh {
						if m.type_store.types[lhs.typ].width == 64
							&& m.type_store.types[rhs.typ].width == 64 {
							high, _ := mathbits.mul_64(u64(l_int), u64(r_int))
							result = i64(high)
							folded = true
						}
					}
					.sdiv {
						if r_int != 0 {
							result = l_int / r_int
							folded = true
						}
					}
					.srem {
						if r_int != 0 {
							result = l_int % r_int
							folded = true
						}
					}
					.udiv {
						if r_int != 0 {
							result = i64(u64(l_int) / u64(r_int))
							folded = true
						}
					}
					.urem {
						if r_int != 0 {
							result = i64(u64(l_int) % u64(r_int))
							folded = true
						}
					}
					.and_ {
						result = l_int & r_int
						folded = true
					}
					.or_ {
						result = l_int | r_int
						folded = true
					}
					.xor {
						result = l_int ^ r_int
						folded = true
					}
					.shl {
						if r_int >= 0 && r_int < 64 {
							result = i64(u64(l_int) << u64(r_int))
							folded = true
						}
					}
					.ashr {
						if r_int >= 0 && r_int < 64 {
							result = l_int >> u64(r_int)
							folded = true
						}
					}
					.lshr {
						if r_int >= 0 && r_int < 64 {
							width := m.type_store.types[lhs.typ].width
							bits := if width == 64 {
								u64(l_int)
							} else {
								u64(l_int) & ((u64(1) << width) - 1)
							}
							result = i64(bits >> u64(r_int))
							folded = true
						}
					}
					.eq {
						result = if l_int == r_int { 1 } else { 0 }
						folded = true
					}
					.ne {
						result = if l_int != r_int { 1 } else { 0 }
						folded = true
					}
					.lt {
						result = if l_int < r_int { 1 } else { 0 }
						folded = true
					}
					.gt {
						result = if l_int > r_int { 1 } else { 0 }
						folded = true
					}
					.le {
						result = if l_int <= r_int { 1 } else { 0 }
						folded = true
					}
					.ge {
						result = if l_int >= r_int { 1 } else { 0 }
						folded = true
					}
					.ult {
						result = if u64(l_int) < u64(r_int) { 1 } else { 0 }
						folded = true
					}
					.ugt {
						result = if u64(l_int) > u64(r_int) { 1 } else { 0 }
						folded = true
					}
					.ule {
						result = if u64(l_int) <= u64(r_int) { 1 } else { 0 }
						folded = true
					}
					.uge {
						result = if u64(l_int) >= u64(r_int) { 1 } else { 0 }
						folded = true
					}
					else {}
				}

				if folded {
					typ := m.values[val_id].typ
					bits := canonical_integer_bits(u64(result), m.type_store.types[typ])
					const_val := m.get_or_add_const(typ, bits.str())
					m.replace_uses(val_id, const_val)
					changed = true
				}
			}
		}
	}
	return changed
}

fn fold_integer_cast(mut m ssa.Module, val_id ssa.ValueID, operand_id ssa.ValueID, op ssa.OpCode) bool {
	operand := m.values[operand_id]
	if operand.kind != .constant {
		return false
	}
	typ_id := m.values[val_id].typ
	typ := m.type_store.types[typ_id]
	if typ.kind != .int_t || typ.width <= 0 || typ.width > 64 || (op == .trunc && typ.width == 64) {
		return false
	}
	value := integer_constant_value(m, operand) or { return false }
	mut raw := u64(value)
	if op == .bitcast {
		// Same-width integer casts preserve the low bits. Canonicalize them
		// below using the destination signedness, just like ARM64 codegen.
		if typ.width !in [8, 16, 32, 64] || m.type_store.types[operand.typ].width != typ.width {
			return false
		}
	} else if op != .trunc {
		// The extension opcode selects how to fill the high bits, independent
		// of the signedness attached to the source constant.
		width := m.type_store.types[operand.typ].width
		if width !in [8, 16, 32] || width >= typ.width { return false }
		mask := (u64(1) << width) - 1
		raw &= mask
		if op == .sext && raw & (u64(1) << (width - 1)) != 0 { raw |= ~mask }
	}
	bits := canonical_integer_bits(raw, typ)
	const_val := m.get_or_add_const(typ_id, bits.str())
	m.replace_uses(val_id, const_val)
	return true
}

// integer_constant_value preserves the full integer bit pattern, including
// literals above max_i64, then interprets it using the operand's SSA type.
fn integer_constant_value(m &ssa.Module, value ssa.Value) ?i64 {
	typ := m.type_store.types[value.typ]
	if typ.kind != .int_t || typ.width <= 0 || typ.width > 64 {
		return none
	}
	mut literal := value.name.replace('_', '')
	mut negative := false
	if literal.starts_with('-') || literal.starts_with('+') {
		negative = literal[0] == `-`
		literal = literal[1..]
	}
	mut base := 10
	if literal.starts_with('0x') || literal.starts_with('0X') {
		base = 16
		literal = literal[2..]
	} else if literal.starts_with('0o') || literal.starts_with('0O') {
		base = 8
		literal = literal[2..]
	} else if literal.starts_with('0b') || literal.starts_with('0B') {
		base = 2
		literal = literal[2..]
	}
	parsed := literal.parse_uint(base, 64) or { return none }
	bits := if negative { u64(0) - parsed } else { parsed }
	return canonical_integer_bits(bits, typ)
}

@[inline]
fn canonical_integer_bits(bits u64, typ ssa.Type) i64 {
	if typ.kind != .int_t || typ.width <= 0 || typ.width >= 64 {
		return i64(bits)
	}
	mask := (u64(1) << typ.width) - 1
	// The one-bit integer type stores boolean values.
	if !typ.is_unsigned && typ.width > 1 && bits & (u64(1) << (typ.width - 1)) != 0 {
		return i64(bits | ~mask)
	}
	return i64(bits & mask)
}

// try_algebraic_simplify implements identity/strength-reduction simplifications:
// x+0=x, x*1=x, x*0=0, x-x=0, x^x=0, x&x=x, x|x=x, x<<0=x, x*2=x<<1, x/1=x.
// Returns (replacement_id, needs_zero):
//   repl >= 0          -> replace all uses of val_id with `repl`
//   repl == -2         -> rewrite as `x << 1` (caller builds the shift)
//   needs_zero == true -> replace all uses with a fresh zero constant
//   repl == -1         -> no simplification
fn try_algebraic_simplify(m &ssa.Module, val_id int, instr ssa.Instruction, lhs ssa.Value, rhs ssa.Value) (int, bool) {
	lhs_id := instr.operands[0]
	rhs_id := instr.operands[1]

	// Same-operand simplifications (x op x). Integer ops only.
	if lhs_id == rhs_id {
		match instr.op {
			.sub, .xor {
				return val_id, true // x - x = 0, x ^ x = 0
			}
			.and_, .or_ {
				return lhs_id, false // x & x = x, x | x = x
			}
			else {}
		}
	}

	mut const_val := i64(0)
	mut const_is_rhs := false
	mut other_id := 0
	if lhs.kind == .constant && lhs.name != 'undef' {
		const_val = integer_constant_value(m, lhs) or { return -1, false }
		const_is_rhs = false
		other_id = instr.operands[1]
	} else if rhs.kind == .constant && rhs.name != 'undef' {
		const_val = integer_constant_value(m, rhs) or { return -1, false }
		const_is_rhs = true
		other_id = instr.operands[0]
	} else {
		return -1, false
	}

	match instr.op {
		.add {
			if const_val == 0 {
				return other_id, false // x + 0 = x
			}
		}
		.sub {
			if const_is_rhs && const_val == 0 {
				return other_id, false // x - 0 = x
			}
		}
		.mul {
			if const_val == 0 {
				return val_id, true // x * 0 = 0
			}
			if const_val == 1 {
				return other_id, false // x * 1 = x
			}
			if const_val == 2 {
				return -2, false // x * 2 = x << 1
			}
		}
		.sdiv, .udiv {
			if const_is_rhs && const_val == 1 {
				return other_id, false // x / 1 = x
			}
		}
		.and_ {
			if const_val == 0 {
				return val_id, true // x & 0 = 0
			}
		}
		.or_ {
			if const_val == 0 {
				return other_id, false // x | 0 = x
			}
		}
		.xor {
			if const_val == 0 {
				return other_id, false // x ^ 0 = x
			}
		}
		.shl, .ashr, .lshr {
			if const_is_rhs && const_val == 0 {
				return other_id, false // x << 0 = x, x >> 0 = x
			}
		}
		else {}
	}

	return -1, false
}

// branch_fold supports branch fold handling for optimize.
fn branch_fold(mut m ssa.Module) bool {
	mut changed := false
	for fi in 0 .. m.funcs.len {
		for blk_id in m.funcs[fi].blocks {
			if m.blocks[blk_id].instrs.len == 0 {
				continue
			}
			term_val_id := m.blocks[blk_id].instrs.last()
			term := m.instrs[m.values[term_val_id].index]
			if term.op == .br && term.operands.len >= 3 {
				cond_val := m.values[term.operands[0]]
				if m.target.uses_ssa_backend() && cond_val.kind == .instruction {
					// Branch on the original boolean. A comparison with false
					// only changes which successor is taken.
					cmp := m.instrs[cond_val.index]
					if cmp.op in [.eq, .ne] && cmp.operands.len == 2 {
						value := cmp.operands[0]
						typ := m.type_store.types[m.values[value].typ]
						rhs := m.values[cmp.operands[1]]
						if typ.kind == .int_t && typ.width == 1 && rhs.kind == .constant && rhs.name == '0' {
							yes := if cmp.op == .eq { 2 } else { 1 }
							m.rewrite_instruction(term_val_id, .br, [value, term.operands[yes],
								term.operands[3 - yes]])
							changed = true
						}
					}
				}
				if cond_val.kind == .constant {
					cond_int := cond_val.name.i64()
					target := if cond_int != 0 { term.operands[1] } else { term.operands[2] }
					m.rewrite_instruction(term_val_id, .jmp, [target])
					changed = true
				}
			}
		}
	}
	return changed
}

// Select an equivalent bound that fits CMP's shifted 12-bit immediate.
// Zero comparisons also expose CBZ and sign-bit branches to the backend.
fn rewrite_arm64_bound(mut m ssa.Module, id ssa.ValueID, instr ssa.Instruction, rhs ssa.Value) bool {
	if instr.op !in [.lt, .ge, .le, .gt, .ult, .uge, .ule, .ugt] { return false }
	n := integer_constant_value(m, rhs) or { return false }
	mut bound := i64(0)
	mut op := instr.op
	if (n == 0 && op in [.ule, .ugt]) || (n == 1 && op in [.ult, .uge]) {
		op = if op in [.ule, .ult] { ssa.OpCode.eq } else { ssa.OpCode.ne }
	} else if n == -1 && op in [.le, .gt] {
		op = if op == .le { ssa.OpCode.lt } else { ssa.OpCode.ge }
	} else {
		// x <= 65535 becomes x < 65536. Move strict bounds the other way.
		if n <= 4096 || n > 0xfff001 { return false }
		bound = if op in [.le, .gt, .ule, .ugt] { n + 1 } else { n - 1 }
		if bound & 4095 != 0 || bound > 0xfff000
			|| canonical_integer_bits(u64(bound), m.type_store.types[rhs.typ]) != bound {
			return false
		}
		op = match op {
			.lt { ssa.OpCode.le }
			.ge { ssa.OpCode.gt }
			.le { ssa.OpCode.lt }
			.gt { ssa.OpCode.ge }
			.ult { ssa.OpCode.ule }
			.uge { ssa.OpCode.ugt }
			.ule { ssa.OpCode.ult }
			else { ssa.OpCode.uge }
		}
	}
	m.rewrite_instruction(id, op, [instr.operands[0], m.get_or_add_const(rhs.typ, bound.str())])
	return true
}

// rewrite_power_of_two applies the strength reductions of Go's generic rules
// (_gen/generic.rules): `x * 2^k` to a shift, and unsigned `x / 2^k` and
// `x % 2^k` to a shift and a mask.
fn rewrite_power_of_two(mut m ssa.Module, val_id ssa.ValueID, instr ssa.Instruction, lhs ssa.Value, rhs ssa.Value) bool {
	if instr.op !in [.mul, .udiv, .urem] || (lhs.kind == .constant && rhs.kind == .constant) {
		return false
	}
	mut constant := rhs
	mut operand := instr.operands[0]
	if instr.op == .mul && lhs.kind == .constant {
		constant = lhs
		operand = instr.operands[1]
	}
	if constant.kind != .constant || constant.name == 'undef' {
		return false
	}
	value := u64(integer_constant_value(m, constant) or { return false })
	if value <= 1 || value & (value - 1) != 0 {
		return false
	}
	mut shift := 0
	for (u64(1) << shift) != value {
		shift++
	}
	typ := m.values[val_id].typ
	match instr.op {
		.mul {
			m.rewrite_instruction(val_id, .shl, [operand, m.get_or_add_const(typ, shift.str())])
		}
		.udiv {
			m.rewrite_instruction(val_id, .lshr, [operand, m.get_or_add_const(typ, shift.str())])
		}
		else {
			m.rewrite_instruction(val_id, .and_, [operand, m.get_or_add_const(typ, (value - 1).str())])
		}
	}
	return true
}

struct DomCondFrame {
	block int
mut:
	child    int
	undo_len int
}

// fold_dominated_branches replaces the condition of a native branch with a
// constant when a dominating branch already decided it: a block entered only
// through the true edge of `br c` knows `c` is true in every block it
// dominates (GCC's and LLVM's "dominating condition" simplification). Inlined
// helpers repeat the same bounds and option checks after a join, and memory
// forwarding plus CSE make those conditions the same value. branch_fold then
// turns the branch into a jump. Expects dominators for the current CFG.
fn fold_dominated_branches(mut m ssa.Module) bool {
	if !m.target.uses_ssa_backend() {
		return false
	}
	bool_t := m.type_store.get_int(1)
	yes := m.get_or_add_const(bool_t, '1')
	no := m.get_or_add_const(bool_t, '0')
	mut known := map[u64]bool{}
	mut undo := []u64{}
	mut changed := false
	for fi in 0 .. m.funcs.len {
		if m.funcs[fi].blocks.len == 0 {
			continue
		}
		known.clear()
		undo.clear()
		mut stack := [DomCondFrame{
			block: m.funcs[fi].blocks[0]
		}]
		for stack.len > 0 {
			top := stack.len - 1
			blk := stack[top].block
			if stack[top].child == 0 && dom_cond_fold(mut m, blk, known, yes, no) {
				changed = true
			}
			children := m.blocks[blk].dom_tree
			if stack[top].child < children.len {
				child := int(children[stack[top].child])
				stack[top].child++
				mark := undo.len
				dom_cond_learn(m, blk, child, mut known, mut undo)
				stack << DomCondFrame{
					block:    child
					undo_len: mark
				}
				continue
			}
			for undo.len > stack[top].undo_len {
				known.delete(undo.pop())
			}
			stack.delete_last()
		}
	}
	return changed
}

// dom_cond_fold rewrites the condition of `blk`'s branch when it is known.
fn dom_cond_fold(mut m ssa.Module, blk int, known map[u64]bool, yes ssa.ValueID, no ssa.ValueID) bool {
	if m.blocks[blk].instrs.len == 0 || known.len == 0 {
		return false
	}
	term_id := m.blocks[blk].instrs.last()
	term := m.instrs[m.values[term_id].index]
	if term.op != .br || term.operands.len < 3 {
		return false
	}
	value := dom_cond_lookup(m, known, term.operands[0]) or { return false }
	m.rewrite_instruction(term_id, .br, [if value { yes } else { no }, term.operands[1],
		term.operands[2]])
	return true
}

// dom_cond_learn records what `child` knows when it is entered only through
// one edge of `parent`'s conditional branch.
fn dom_cond_learn(m &ssa.Module, parent int, child int, mut known map[u64]bool, mut undo []u64) {
	if m.blocks[child].preds.len != 1 || m.blocks[parent].instrs.len == 0 {
		return
	}
	term := m.instrs[m.values[m.blocks[parent].instrs.last()].index]
	if term.op != .br || term.operands.len < 3 || term.operands[1] == term.operands[2] {
		return
	}
	cond := term.operands[0]
	if m.values[cond].kind != .instruction {
		return
	}
	value := if int(term.operands[1]) == child {
		true
	} else if int(term.operands[2]) == child {
		false
	} else {
		return
	}
	dom_cond_note(mut known, mut undo, u64(cond), value)
	cmp := m.instrs[m.values[cond].index]
	if key := dom_cmp_key(m, cmp.op, cmp.operands) {
		// `a < b` also decides `a >= b`, `b > a` and `b <= a`.
		a, b := cmp.operands[0], cmp.operands[1]
		dom_cond_note(mut known, mut undo, key, value)
		inv := dom_cmp_inverse(cmp.op)
		swapped := dom_cmp_swapped(cmp.op)
		if k := dom_cmp_key(m, inv, [a, b]) {
			dom_cond_note(mut known, mut undo, k, !value)
		}
		if k := dom_cmp_key(m, swapped, [b, a]) {
			dom_cond_note(mut known, mut undo, k, value)
		}
		if k := dom_cmp_key(m, dom_cmp_inverse(swapped), [b, a]) {
			dom_cond_note(mut known, mut undo, k, !value)
		}
	}
	// `x == 0` and `x != 0` on a bool also decide `x`, which branch_fold may
	// branch on directly.
	if cmp.op in [.eq, .ne] && cmp.operands.len == 2 {
		typ := m.type_store.types[m.values[cmp.operands[0]].typ]
		rhs := m.values[cmp.operands[1]]
		if typ.kind == .int_t && typ.width == 1 && rhs.kind == .constant && rhs.name == '0'
			&& m.values[cmp.operands[0]].kind == .instruction {
			dom_cond_note(mut known, mut undo, u64(cmp.operands[0]), if cmp.op == .eq {
				!value
			} else {
				value
			})
		}
	}
}

fn dom_cond_note(mut known map[u64]bool, mut undo []u64, cond u64, value bool) {
	if cond in known {
		return
	}
	known[cond] = value
	undo << cond
}

// dom_cond_lookup finds a known condition: the value itself, or an integer
// compare of the same operands that a known compare decides.
fn dom_cond_lookup(m &ssa.Module, known map[u64]bool, cond ssa.ValueID) ?bool {
	if value := known[u64(cond)] {
		return value
	}
	if m.values[cond].kind != .instruction {
		return none
	}
	cmp := m.instrs[m.values[cond].index]
	key := dom_cmp_key(m, cmp.op, cmp.operands) or { return none }
	return known[key] or { return none }
}

// dom_cmp_key packs an integer or pointer compare into a key that cannot
// collide with a value id (those use the low bits only). Float compares are
// left out: with NaN, `!(a < b)` is not `a >= b`.
fn dom_cmp_key(m &ssa.Module, op ssa.OpCode, operands []ssa.ValueID) ?u64 {
	if op !in [.eq, .ne, .lt, .gt, .le, .ge, .ult, .ugt, .ule, .uge] || operands.len != 2 {
		return none
	}
	kind := m.type_store.types[m.values[operands[0]].typ].kind
	if kind != .int_t && kind != .ptr_t {
		return none
	}
	a := u64(operands[0])
	b := u64(operands[1])
	if a >= u64(1) << 28 || b >= u64(1) << 28 {
		return none
	}
	return (u64(1) << 63) | (u64(int(op)) << 56) | (a << 28) | b
}

fn dom_cmp_inverse(op ssa.OpCode) ssa.OpCode {
	return match op {
		.eq { .ne }
		.ne { .eq }
		.lt { .ge }
		.ge { .lt }
		.gt { .le }
		.le { .gt }
		.ult { .uge }
		.uge { .ult }
		.ugt { .ule }
		else { .ugt }
	}
}

fn dom_cmp_swapped(op ssa.OpCode) ssa.OpCode {
	return match op {
		.lt { .gt }
		.gt { .lt }
		.le { .ge }
		.ge { .le }
		.ult { .ugt }
		.ugt { .ult }
		.ule { .uge }
		.uge { .ule }
		else { op }
	}
}

// Threading a short-circuit boolean can expose a second check directly
// below the first. Reuse the existing CSE memory rules on just that edge.
// The old dominator tree predates threading, so require a sole predecessor.
fn fold_threaded_guards(mut m ssa.Module, targets []ssa.BlockID) bool {
	mut available := map[u64]ssa.ValueID{}
	mut known := map[u64]bool{}
	mut undo := []u64{}
	mut changed := false
	for target in targets {
		child := m.blocks[target]
		if child.preds.len != 1 || child.succs.len != 2 || child.instrs.len == 0
			|| target == m.funcs[child.parent].blocks[0] {
			continue
		}
		parent := child.preds[0]
		if parent == target || m.blocks[parent].succs.len != 2 { continue }
		end := child.instrs.last()
		if m.instrs[m.values[end].index].op != .br { continue }
		available.clear()
		known.clear()
		undo.clear()
		memory := cse_block(mut m, parent, true, 0, mut available, mut undo)
		cse_block(mut m, target, true, memory, mut available, mut undo)
		dom_cond_learn(m, parent, target, mut known, mut undo)
		br := m.instrs[m.values[end].index]
		taken := dom_cond_lookup(m, known, br.operands[0]) or { continue }
		dest := br.operands[if taken { 1 } else { 2 }]
		m.rewrite_instruction(end, .jmp, [dest])
		m.blocks[target].succs = [ssa.BlockID(dest)]
		changed = true
	}
	return changed
}
