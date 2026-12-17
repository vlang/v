module ssa

import v.types

// ssa_c_type_from_checker_type preserves C integer widths inside callback signatures.
fn (mut b Builder) ssa_c_type_from_checker_type(typ types.Type) TypeID {
	if typ is types.FnType {
		mut params := []TypeID{cap: typ.params.len}
		for param in typ.params {
			params << b.ssa_c_type_from_checker_type(param.typ)
		}
		return b.m.type_store.register(Type{
			kind:     .func_t
			params:   params
			ret_type: b.ssa_c_type_from_checker_type(typ.return_type)
		})
	}
	if typ is types.Pointer {
		return b.m.type_store.get_ptr(b.ssa_c_type_from_checker_type(typ.base_type))
	}
	if typ is types.Alias { return b.ssa_c_type_from_checker_type(typ.base_type) }
	if typ is types.Primitive { return b.resolve_c_decl_type(primitive_type_name(typ)) }
	return b.ssa_type_from_checker_type(typ)
}

// block_load_native_int reads builtin integer fields using their declared storage width.
fn (mut b Builder) block_load_native_int(block BlockID, address ValueID) ValueID {
	return b.block_instr1(.load, block, b.deref_type(address), address)
}

// materialize_native_string_literals gives widened string literals ordinary aggregate storage.
// The ARM64 literal shortcut packs two i32 fields into one register. A native string
// instead contains two platform-width integers and follows the large-aggregate ABI.
fn (mut b Builder) materialize_native_string_literals() {
	for function_index, function in b.m.funcs {
		if function_index >= b.materialized_functions.len || !b.materialized_functions[function_index] {
			b.materialize_function_string_literals(function)
		}
	}
}

struct StringLiteralInit {
	value ValueID
	start int
	end   int
mut:
	block BlockID
}

// A backward jump in layout order often just joins two arms of an if.
// Only edges to active DFS ancestors close loops. Use an explicit stack
// because a generated match can have thousands of chained blocks.
fn (b &Builder) literal_loop_headers(entry BlockID) map[BlockID]bool {
	mut headers := map[BlockID]bool{}
	mut active := map[BlockID]bool{}
	mut pending := [int(entry)]
	for pending.len > 0 {
		id := pending.pop()
		if id < 0 {
			active[BlockID(~id)] = false
			continue
		}
		block := BlockID(id)
		if visiting := active[block] {
			if visiting { headers[block] = true }
			continue
		}
		active[block] = true
		pending << ~id
		ids := b.m.blocks[block].instrs
		if ids.len == 0 { continue }
		last := b.m.values[ids.last()]
		if last.kind != .instruction { continue }
		term := b.m.instrs[last.index]
		for i, operand in term.operands {
			if term.is_successor_operand(i) && operand >= 0 && operand < b.m.blocks.len {
				pending << int(operand)
			}
		}
	}
	return headers
}

fn (mut b Builder) materialize_function_string_literals(function Function) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	if function.blocks.len == 0 {
		return
	}
	entry := function.blocks[0]
	original_entry := b.m.blocks[entry].instrs.clone()
	mut replacements := map[ValueID]int{}
	mut initializers := []StringLiteralInit{}
	for block in function.blocks {
		original := if block == entry { original_entry } else { b.m.blocks[block].instrs }
		for instruction_id in original {
			value := b.m.values[instruction_id]
			if value.kind != .instruction { continue }
			instruction := b.m.instrs[value.index]
			mut operands := []ValueID{}
			mut changed := false
			for index, operand in instruction.operands {
				if !instruction.is_value_operand(index) {
					continue
				}
				if operand <= 0 { continue }
				literal := b.m.values[operand]
				if literal.kind != .string_literal || literal.typ != b.str_type { continue }
				// A phi reads its inputs on predecessor edges, before its block runs.
				site := if instruction.op == .phi {
					if b.m.target.arch == 'arm64' && index + 1 < instruction.operands.len {
						BlockID(instruction.operands[index + 1])
					} else {
						entry
					}
				} else {
					block
				}
				mut slot := replacements[operand] or { -1 }
				if slot < 0 {
					data := b.m.add_value(.string_literal, ptr_i8, literal.name, 0)
					length := b.m.get_or_add_const(b.i64_type, literal.name.len.str())
					start := b.m.blocks[entry].instrs.len
					replacement := b.emit_make_string(entry, data, length, 1)
					slot = initializers.len
					replacements[operand] = slot
					initializers << StringLiteralInit{
						value: replacement
						start: start
						end:   b.m.blocks[entry].instrs.len
						block: site
					}
				} else if initializers[slot].block != site {
					initializers[slot].block = entry
				}
				if !changed { operands = instruction.operands.clone() }
				operands[index] = initializers[slot].value
				changed = true
			}
			if changed {
				if b.m.track_uses {
					b.m.rewrite_instruction(instruction_id, instruction.op, operands)
				} else {
					b.m.instrs[value.index].operands = operands
				}
			}
		}
	}
	if initializers.len == 0 { return }
	// Restore the original terminator before walking the control-flow graph.
	with_initializers := b.m.blocks[entry].instrs
	b.m.blocks[entry].instrs = original_entry
	headers := if b.m.target.arch == 'arm64' {
		b.literal_loop_headers(entry)
	} else {
		map[BlockID]bool{}
	}
	mut prefixes := map[BlockID][]ValueID{}
	for init in initializers {
		mut target := init.block
		// Sink the constant descriptor to its use, even on a conditional
		// path inside a loop. Avoid loop headers and never insert before phis.
		if target < 0 || target >= b.m.blocks.len || b.m.blocks[target].instrs.len == 0 {
			target = entry
		} else if target != entry {
			first := b.m.values[b.m.blocks[target].instrs[0]]
			if b.m.target.arch != 'arm64' || target in headers
				|| (first.kind == .instruction && b.m.instrs[first.index].op == .phi) {
				target = entry
			}
		}
		for id in with_initializers[init.start..init.end] {
			b.m.instrs[b.m.values[id].index].block = target
			prefixes[target] << id
		}
	}
	for target, prefix in prefixes {
		b.m.blocks[target].instrs.prepend(prefix)
	}
}

// resolve_c_struct_storage_type keeps C integer array members inline and fixed-width.
// Member types and array lengths resolve in `module_name`, the module that
// declares the C struct, so `[max_iconimages]ImageDesc` in `sokol.sapp` uses
// that module's constant and type.
fn (mut b Builder) resolve_c_struct_storage_type(name u32, module_name string) TypeID {
	previous_module := b.cur_module
	b.cur_module = module_name
	defer {
		b.cur_module = previous_module
	}
	if b.is_fixed_array_type_name(name) {
		element := b.resolve_c_struct_storage_type(b.fixed_array_elem_type_name(name), module_name)
		return b.m.type_store.get_array(element, b.fixed_array_len_text(name).int())
	}
	return b.resolve_c_decl_type(name)
}
