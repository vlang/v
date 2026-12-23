module arm64

import v.ssa

// The first word replaces the normal pointer argument. Remaining words use
// spare argument registers after the last parameter, without moving scalars
// or disturbing x8 (the indirect result pointer).
struct DescriptorArg {
	index int
	extra int
	words int
}

fn (a DescriptorArg) reg(word int) int {
	return if word == 0 { a.index } else { a.extra + word - 1 }
}

fn (g &Gen) descriptor_words(typ ssa.TypeID) int {
	if !g.is_large_struct_type(typ) { return 0 }
	layout := g.m.type_store.types[typ]
	size := g.m.type_size(typ)
	if size == 24 && layout.field_names == ['str', 'len', 'is_lit'] { return 3 }
	if size == 48 && layout.field_names == ['data', 'offset', 'len', 'cap', 'flags', 'element_size'] {
		return 6
	}
	return 0
}

// At least three registers per descriptor leaves room for at most two in x0-x7.
struct DescriptorPlan {
mut:
	args  [2]DescriptorArg
	count int
}

fn (plan &DescriptorPlan) for_param(index int) DescriptorArg {
	for i in 0 .. plan.count {
		if plan.args[i].index == index { return plan.args[i] }
	}
	return DescriptorArg{}
}

fn (g &Gen) descriptor_plan(f &ssa.Function) DescriptorPlan {
	n := f.params.len
	if !g.descriptor_args || n == 0 || n > 6 || g.freestanding || f.is_c_extern || f.is_prototype
		|| f.is_variadic || f.blocks.len == 0 || f.name == 'main' || f.name in g.m.export_aliases {
		return DescriptorPlan{}
	}
	mut plan := DescriptorPlan{}
	mut extra := n
	for i, id in f.params {
		typ := g.m.values[id].typ
		if g.regalloc_scalar(id) && !g.is_float_type(typ) { continue }
		words := g.descriptor_words(typ)
		if words == 0 || extra + words - 1 > 8 { return DescriptorPlan{} }
		plan.args[plan.count] = DescriptorArg{ index: i, extra: extra, words: words }
		plan.count++
		extra += words - 1
	}
	return plan
}

fn descriptor_entry(index int) string {
	return 'l_v_descriptor_${index}'
}

// Load high words first so the pointer may also be the first destination.
fn (mut g Gen) unpack_descriptor(base int, arg DescriptorArg) {
	if arg.words == 3 {
		g.emit32(asm_ldr_imm(Reg(arg.reg(2)), Reg(base), 2))
	}
	for i := arg.words / 2 - 1; i >= 0; i-- {
		g.emit32(asm_ldp_offset(Reg(arg.reg(2 * i)), Reg(arg.reg(2 * i + 1)), Reg(base), i32(2 * i)))
	}
}

fn (g &Gen) direct_descriptor_plan(call ssa.Instruction) DescriptorPlan {
	if !g.descriptor_args || call.op != .call || call.operands.len < 2 || call.operands.len > 7 {
		return DescriptorPlan{}
	}
	ref := g.m.values[call.operands[0]]
	if ref.kind != .func_ref || ref.index < 0 || ref.index >= g.m.funcs.len {
		return DescriptorPlan{}
	}
	f := g.m.funcs[ref.index]
	if f.name != ref.name || f.params.len + 1 != call.operands.len || f.name in g.m.export_c_names {
		return DescriptorPlan{}
	}
	plan := g.descriptor_plan(f)
	if plan.count == 0 { return plan }
	for i, param in f.params {
		param_typ := g.m.values[param].typ
		arg_typ := g.m.values[call.operands[i + 1]].typ
		// A large parameter read in place has the pointer type the ABI passes.
		if param_typ != arg_typ && (g.m.type_store.types[param_typ].kind != .ptr_t
			|| g.m.type_store.types[param_typ].elem_type != arg_typ || !g.is_large_struct_type(arg_typ)) {
			return DescriptorPlan{}
		}
	}
	for i in 0 .. plan.count {
		id := call.operands[plan.args[i].index + 1]
		if g.value_home_reg(id) !in [literal_home, indirect_arg_home] {
			_ := g.stack_slot(id) or { return DescriptorPlan{} }
		}
	}
	return plan
}

fn (mut g Gen) pass_descriptor(id int, arg DescriptorArg) {
	if g.value_home_reg(id) == literal_home {
		init := g.m.instrs[g.m.values[id].index]
		g.emit_string_address(init.operands[0], arg.index)
		g.load_val(init.operands[1], arg.reg(1))
		g.load_val(init.operands[2], arg.reg(2))
		return
	}
	if g.value_home_reg(id) == indirect_arg_home {
		src := g.m.instrs[g.m.values[id].index].operands[0]
		base := g.load_val(src, 9)
		// Keep a pointer in an extra destination register alive until the last pair.
		if base >= arg.extra && base < arg.extra + arg.words - 1 {
			g.emit32(asm_mov_reg(Reg(9), Reg(base)))
			g.unpack_descriptor(9, arg)
		} else {
			g.unpack_descriptor(base, arg)
		}
		return
	}
	off := g.stack_slot(id) or { panic('missing descriptor slot') }
	// When no pair fits, one address calculation and three LDPs beat six
	// scalar array loads. A string only benefits beyond the scaled LDR range.
	from_sp := g.stack_size + g.transient_stack_size + off
	if off < -512 - (arg.words - 2) * 8 && from_sp >= 512 && from_sp < 0x1000000
		&& (arg.words == 6 || from_sp >= 32768) {
		g.emit_lea_fp(9, off)
		g.unpack_descriptor(9, arg)
		return
	}
	for i := 0; i + 1 < arg.words; i += 2 {
		if base, index := g.pair_slot(off + 8 * i) {
			g.emit32(asm_ldp_offset(Reg(arg.reg(i)), Reg(arg.reg(i + 1)), base, index))
		} else {
			g.emit_load_fp(arg.reg(i), off + 8 * i)
			g.emit_load_fp(arg.reg(i + 1), off + 8 * (i + 1))
		}
	}
	if arg.words == 3 { g.emit_load_fp(arg.reg(2), off + 16) }
}

// A descriptor sometimes initializes a local for field reads and is also
// forwarded by value. The local can share the incoming spill if neither its
// address nor a field pointer escapes, and all other argument uses are reads.
fn (g &Gen) read_only_descriptor(f &ssa.Function, arg int, local int, init int) bool {
	for bid in f.blocks {
		for id in g.m.blocks[bid].instrs {
			if id == init { continue }
			v := g.m.values[id]
			if v.kind != .instruction { continue }
			ins := g.m.instrs[v.index]
			for i, op in ins.operands {
				if !regalloc_operand_is_value(ins.op, i) { continue }
				if op == arg {
					if ins.op != .call || i == 0 { return false }
					ref := g.m.values[ins.operands[0]]
					if ref.kind != .func_ref || ref.index < 0 || ref.index >= g.m.funcs.len {
						return false
					}
					callee := g.m.funcs[ref.index]
					if callee.name != ref.name || callee.is_c_extern || callee.is_variadic || callee.is_prototype
						|| callee.blocks.len == 0 || i > callee.params.len
						|| g.m.values[callee.params[i - 1]].typ != g.m.values[arg].typ {
						return false
					}
				}
				if op == local {
					if i != 0 || ins.op != .get_element_ptr || g.value_home_reg(id) != folded_address_home {
						return false
					}
				}
			}
			if ins.op == .store && ins.operands.len == 2 {
				addr := g.m.values[ins.operands[1]]
				if addr.kind == .instruction {
					gep := g.m.instrs[addr.index]
					if gep.op == .get_element_ptr && gep.operands[0] == local { return false }
				}
			}
		}
	}
	return true
}
