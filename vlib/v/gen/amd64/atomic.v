module amd64

import v.ssa

// Aligned loads use MOV. XCHG with memory is implicitly locked, which also
// provides the store-load barrier for sequentially consistent stores.
fn (mut g Gen) gen_atomic(val_id int, instr ssa.Instruction) {
	if instr.op == .fence {
		g.emit(0x0f)
		g.emit(0xae)
		g.emit(0xf0)
		return
	}
	store := instr.op == .atomic_store
	ptr := instr.operands[if store { 1 } else { 0 }]
	value := instr.operands[if store { 0 } else { 1 }]
	typ := if store {
		g.m.type_store.types[g.m.values[ptr].typ].elem_type
	} else {
		g.m.values[val_id].typ
	}
	size := g.type_size(typ)
	g.load_val_to_reg(int(rcx), ptr)
	g.load_val_to_reg(int(rax), value)
	if instr.op == .cmpxchg {
		g.load_val_to_reg(int(rdx), instr.operands[2])
	} else if instr.op == .atomic_sub {
		asm_neg_rax(mut g)
	}
	if !store && instr.op != .atomic_xchg {
		g.emit(0xf0)
	}
	if size == 2 {
		g.emit(0x66)
	} else if size == 8 {
		g.emit(0x48)
	}
	match instr.op {
		.cmpxchg {
			// cmpxchg [rcx], rdx
			g.emit(0x0f)
			g.emit(if size == 1 { 0xb0 } else { 0xb1 })
			g.emit(0x11)
		}
		.atomic_add, .atomic_sub {
			// xadd [rcx], rax
			g.emit(0x0f)
			g.emit(if size == 1 { 0xc0 } else { 0xc1 })
			g.emit(0x01)
		}
		else {
			// xchg [rcx], rax
			g.emit(if size == 1 { 0x86 } else { 0x87 })
			g.emit(0x01)
		}
	}
	if !store {
		if size < 8 {
			g.canonicalize_narrow_int(g.m.type_store.types[typ])
		}
		g.store_reg_to_val(int(rax), val_id)
	}
}
