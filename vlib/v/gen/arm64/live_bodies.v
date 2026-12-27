module arm64

import crypto.sha256
import strings
import v.ssa

// prepare_live selects original bodies before code generation. Each patch
// is relative to the executable, so edits from earlier saves are preserved
// and a reverted function can return to its original body. When all bodies
// match, return a complete restore request so the driver can skip generation.
pub fn (mut g Gen) prepare_live(manifest []string) []u8 {
	mut restore := false
	g.live_image = true
	mut slots := map[string]bool{}
	mut known := map[string]bool{}
	for line in manifest {
		if line == '@restore1' {
			restore = true
		} else if line == '@sparse1' {
			g.live_sparse = true
		} else if line.starts_with('@slot1:') {
			slots[line[7..]] = true
		} else if line.starts_with('@body1:') {
			known[line[7..]] = true
		} else {
			g.live_host_imports << line
		}
	}
	if known.len == 0 && slots.len == 0 { return []u8{} }
	if slots.len > 0 {
		g.live_local = []bool{len: g.m.funcs.len}
	}
	mut entries := []LiveEntry{}
	for fi, f in g.m.funcs {
		if !f.is_c_extern && f.blocks.len > 0 {
			// Keep the host signature graph and slot numbering unchanged. Missing
			// host functions still change the ABI digest and reject the image.
			if slots.len > 0 && f.name !in slots {
				g.live_local[fi] = true
				continue
			}
			entries << LiveEntry{f.name, fi, 0}
		}
	}
	entries.sort(a.name < b.name)
	g.live_reuse = []bool{len: g.m.funcs.len}
	mut abi := strings.new_builder(1024)
	// Host imports already appear in the sorted order used by live_program.
	if restore {
		for name in g.live_host_imports { abi.writeln(name) }
	}
	mut types := g.live_layout(entries.map(it.fi), mut abi)
	mut values := LiveValues{ ids: []int{len: g.m.values.len} }
	for entry in entries {
		key := g.live_body_key(entry.fi, mut types, mut values)
		g.live_reuse[entry.fi] = key != '' && key in known
		if !g.live_reuse[entry.fi] { restore = false }
	}
	if !restore || entries.len == 0 { return []u8{} }
	// A zero image size requests the executable's original dispatch table.
	mut image := []u8{len: 68}
	copy(mut image, sha256.hexhash(abi.str()).bytes())
	return image
}

@[inline]
fn live_int(mut b strings.Builder, n int) {
	b.write_u8(u8(n))
	b.write_u8(u8(n >> 8))
	b.write_u8(u8(n >> 16))
	b.write_u8(u8(n >> 24))
}

fn live_string(mut b strings.Builder, s string) {
	live_int(mut b, s.len)
	b.write_string(s)
}

// Number results and forward references by first encounter. Adding a literal
// can shift SSA IDs even within unrelated functions. Keep one scratch array
// per module and start a fresh numbering range for each body.
struct LiveValues {
mut:
	ids  []int
	base int
	last int
}

fn (mut values LiveValues) number(id ssa.ValueID) int {
	if values.ids[id] <= values.base {
		values.last++
		values.ids[id] = values.last
	}
	return values.ids[id] - values.base
}

// Types in the signature graph are covered by the ABI check. Serialize extra
// local types separately so they cannot affect the next function's numbering.
fn (g &Gen) live_body_key(fi int, mut types LiveTypes, mut values LiveValues) string {
	f := g.m.funcs[fi]
	base := types.order.len
	defer {
		for i in base .. types.order.len { types.ids[types.order[i]] = 0 }
		types.order.trim(base)
	}
	mut b := strings.new_builder(256)
	live_string(mut b, f.name)
	live_int(mut b, f.blocks.len)
	first := int(f.blocks[0])
	values.base = values.last
	for bid in f.blocks {
		block := g.m.blocks[bid]
		live_int(mut b, int(bid) - first)
		live_int(mut b, block.instrs.len)
		for id in block.instrs {
			result := g.m.values[id]
			if result.kind != .instruction { return '' }
			ins := g.m.instrs[result.index]
			if ins.op in [.inline_asm, .switch_] { return '' }
			live_int(mut b, values.number(id))
			b.write_u8(u8(ins.op))
			b.write_u8(u8(ins.atomic_ord))
			live_int(mut b, types.number(ins.typ))
			live_int(mut b, types.number(result.typ))
			live_int(mut b, ins.operands.len)
			for i, operand in ins.operands {
				if ins.op == .jmp || (ins.op == .br && i > 0) || (ins.op == .phi && i % 2 == 1) {
					live_int(mut b, int(operand) - first)
					continue
				}
				if operand < 0 || operand >= g.m.values.len { return '' }
				v := g.m.values[operand]
				b.write_u8(u8(v.kind))
				live_int(mut b, types.number(v.typ))
				match v.kind {
					.instruction, .phi_result { live_int(mut b, values.number(operand)) }
					.argument { live_int(mut b, v.index) }
					.constant, .global, .string_literal, .c_string_literal {
						live_string(mut b, v.name)
					}
					.func_ref {
						if v.index < 0 || v.index >= g.m.funcs.len { return '' }
						target := g.m.funcs[v.index]
						live_string(mut b, target.name)
						live_string(mut b, v.name)
						b.write_u8(u8(target.is_c_extern))
						if target.is_c_extern {
							b.write_u8(u8(target.is_variadic))
							live_int(mut b, target.variadic_start)
							live_string(mut b, g.c_symbol_name(v.name.trim_string_left('C.'), true))
						}
					}
					else { return '' }
				}
			}
		}
	}
	g.live_type_layout(base, mut types, mut b)
	return sha256.hexhash(b.str())
}
