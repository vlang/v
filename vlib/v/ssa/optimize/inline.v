module optimize

import v.ssa

// Inlining of small direct calls.
//
// Candidates follow Go's rule (cmd/compile/internal/inline/inl.go): a function is
// inlined when its cost fits a budget, calls cost more than other nodes, and
// callees are processed before their callers, so a small wrapper of a small
// function can itself be inlined. Zig's Sema expands `inline` calls the same way
// on its own IR (analyzeInlineBody in src/Sema.zig).
//
// Go counts AST nodes against a budget of 80; here the unit is the SSA
// instruction of unoptimized code, which is about three times denser.

const inline_budget = 40
// Allow more room for annotated accessors while still bounding each caller.
const native_inline_budget = 75
const native_hinted_budget = 200
// A native array descriptor fits in six words.
const native_inline_struct_limit = 48
const inline_call_cost = 12
const inline_caller_growth_limit = 4000
// A callee this cheap costs about as much as the call it replaces, so the
// caller growth limit does not apply to it.
const native_inline_tiny_cost = 75

fn inline_functions(mut m ssa.Module) {
	inline_functions_with_pgo(mut m, none)
}

fn inline_functions_with_pgo(mut m ssa.Module, pgo ?PgoData) {
	mut state := []u8{len: m.funcs.len}
	mut order := []int{cap: m.funcs.len}
	for fi in 0 .. m.funcs.len {
		inline_post_order(m, fi, mut state, mut order)
	}
	mut costs := []int{len: m.funcs.len, init: -1}
	for fi in order {
		inline_calls_in(mut m, fi, costs)
		cost, reason := inline_function_cost_with_pgo(m, fi, pgo)
		if cost < 0 {
			m.fallbacks.record('inline', reason, m.funcs[fi].name, '', 0)
		}
		costs[fi] = cost
	}
}

// inline_post_order visits callees first; a cycle stops at the first function
// already on the path, and such calls are simply not inlined.
fn inline_post_order(m &ssa.Module, fi int, mut state []u8, mut order []int) {
	if state[fi] != 0 {
		return
	}
	state[fi] = 1
	for blk_id in m.funcs[fi].blocks {
		for val_id in m.blocks[blk_id].instrs {
			if callee := direct_callee(m, val_id) {
				inline_post_order(m, callee, mut state, mut order)
			}
		}
	}
	order << fi
}

// direct_callee returns the function a `call` instruction names, when its body
// is available.
fn direct_callee(m &ssa.Module, val_id ssa.ValueID) ?int {
	val := m.values[val_id]
	if val.kind != .instruction {
		return none
	}
	instr := m.instrs[val.index]
	if instr.op != .call || instr.operands.len == 0 {
		return none
	}
	callee := m.values[instr.operands[0]]
	if callee.kind != .func_ref || callee.index < 0 || callee.index >= m.funcs.len {
		return none
	}
	target := m.funcs[callee.index]
	if target.is_c_extern || target.is_prototype || target.blocks.len == 0 {
		return none
	}
	return callee.index
}

fn is_inline_scalar(m &ssa.Module, typ ssa.TypeID) bool {
	if typ <= 0 || int(typ) >= m.type_store.types.len {
		return false
	}
	return m.type_store.types[typ].kind !in [.struct_t, .array_t] && m.type_size(typ) <= 8
}

// inline_function_cost returns the function's cost, or -1 when it cannot be
// copied into a caller. The second result is the short reason for a -1.
fn inline_function_cost(m &ssa.Module, fi int) (int, string) {
	return inline_function_cost_with_pgo(m, fi, none)
}

fn inline_function_cost_with_pgo(m &ssa.Module, fi int, pgo ?PgoData) (int, string) {
	func := m.funcs[fi]
	if func.name == 'main' || func.is_variadic || func.is_c_extern || func.blocks.len == 0
		|| func.name in m.noinline_fns {
		return -1, 'not inlinable'
	}
	hinted := m.target.uses_native_ssa() && func.name in m.inline_fns
	struct_limit := if hinted { 2 * native_inline_struct_limit } else { native_inline_struct_limit }
	struct_result := func.typ != 0 && !is_inline_scalar(m, func.typ) && m.type_store.types[func.typ].kind != .void_t
	if struct_result && (!m.target.uses_native_ssa() || m.type_store.types[func.typ].kind != .struct_t
		|| m.type_size(func.typ) > struct_limit) {
		return -1, 'non-scalar return type'
	}
	mut returned := false
	mut budget := if hinted {
		native_hinted_budget
	} else if m.target.uses_native_ssa() {
		native_inline_budget
	} else {
		inline_budget
	}
	// Profile-guided inlining: hot callees may spend twice the budget.
	if pgo != none && pgo_is_hot(&pgo, func.name, func.is_main_module) {
		budget *= 2
	}
	// Leave operations with dedicated ARM64 lowering visible to codegen.
	if m.target.arch == 'arm64' && func.name in ['array_get', 'string__eq', 'fast_string_eq',
		'string_bytes_equal'] {
		return -1, 'dedicated arm64 lowering'
	}
	mut cost := 0
	for param in func.params {
		typ := m.values[param].typ
		if is_inline_scalar(m, typ) { continue }
		// Small by-value structs can be substituted directly when the
		// argument type matches. Account for the possible copy in words.
		if !m.target.uses_native_ssa() || typ <= 0 || typ >= m.type_store.types.len
			|| m.type_store.types[typ].kind != .struct_t || m.type_size(typ) > struct_limit {
			return -1, 'non-scalar parameter'
		}
		cost += (m.type_size(typ) + 7) / 8
	}
	for blk_id in func.blocks {
		for val_id in m.blocks[blk_id].instrs {
			val := m.values[val_id]
			if val.kind != .instruction {
				continue
			}
			instr := m.instrs[val.index]
			match instr.op {
				.ret {
					// Each incoming value must have the exact layout of the aggregate phi.
					if struct_result && (instr.operands.len != 1
						|| m.values[instr.operands[0]].kind !in [.argument, .instruction]
						|| m.values[instr.operands[0]].typ != func.typ) {
						return -1, 'struct return mismatch'
					}
					returned = true
					cost++
				}
				.inline_asm, .call_sret {
					return -1, 'unsupported instruction'
				}
				.switch_ {
					if !m.target.uses_native_ssa() {
						return -1, 'unsupported instruction'
					}
					cost++
				}
				.alloca {
					if instr.operands.len > 0 && m.values[instr.operands[0]].kind != .constant {
						return -1, 'dynamic alloca'
					}
				}
				.call, .call_indirect {
					cost += inline_call_cost
				}
				.store {
					// Spilling a parameter to its slot disappears with mem2reg.
					if m.values[instr.operands[0]].kind != .argument {
						cost++
					}
				}
				else {
					cost++
				}
			}
			if cost > budget {
				return -1, 'budget'
			}
		}
	}
	if struct_result && !returned {
		return -1, 'struct return mismatch'
	}
	return cost, ''
}

fn inline_calls_in(mut m ssa.Module, caller int, costs []int) {
	mut queue := m.funcs[caller].blocks.clone()
	mut grown := 0
	mut growth_recorded := false
	mut head := 0
	for head < queue.len {
		blk_id := queue[head]
		head++
		mut at := 0
		for at < m.blocks[blk_id].instrs.len {
			val_id := m.blocks[blk_id].instrs[at]
			callee := direct_callee(m, val_id) or {
				at++
				continue
			}
			tiny := m.target.uses_native_ssa() && costs[callee] <= native_inline_tiny_cost
			if callee == caller || costs[callee] < 0 {
				at++
				continue
			}
			if grown > inline_caller_growth_limit && !tiny {
				if !growth_recorded {
					m.fallbacks.record('inline', 'caller growth budget', m.funcs[caller].name,
						'', 0)
					growth_recorded = true
				}
				at++
				continue
			}
			if !inline_arguments_match(m, val_id, callee) {
				at++
				continue
			}
			cont := inline_call(mut m, caller, blk_id, at, callee) or {
				at++
				continue
			}
			grown += costs[callee]
			queue << int(cont)
			break
		}
	}
}

fn inline_arguments_match(m &ssa.Module, call_id ssa.ValueID, callee int) bool {
	instr := m.instrs[m.values[call_id].index]
	result := m.funcs[callee].typ
	if result != 0 && m.type_store.types[result].kind == .struct_t && m.values[call_id].typ != result {
		return false
	}
	params := m.funcs[callee].params
	if instr.operands.len - 1 != params.len {
		return false
	}
	for i, param in params {
		arg := m.values[instr.operands[i + 1]]
		target := m.values[param].typ
		if arg.typ == target { continue }
		// Both native ABIs pass typed pointers and void pointers alike.
		// Preserve the formal pointee type inside the cloned body.
		if !m.target.uses_native_ssa() || arg.typ <= 0 || target <= 0
			|| m.type_store.types[arg.typ].kind != .ptr_t || m.type_store.types[target].kind != .ptr_t {
			return false
		}
	}
	return true
}

// inline_call replaces the call at position `at` of `blk_id` with a copy of the
// callee and returns the block holding the instructions that followed it.
fn inline_call(mut m ssa.Module, caller int, blk_id int, at int, callee int) ?int {
	call_id := m.blocks[blk_id].instrs[at]
	if at + 1 >= m.blocks[blk_id].instrs.len {
		return none
	}
	call := m.instrs[m.values[call_id].index]
	call_type := m.values[call_id].typ

	cont := int(m.add_block(caller, 'inline_cont'))
	tail := m.blocks[blk_id].instrs[at + 1..].clone()
	m.blocks[cont].instrs = tail
	for moved in tail {
		if m.values[moved].kind == .instruction {
			mut instr := m.instrs[m.values[moved].index]
			instr.block = ssa.BlockID(cont)
			m.instrs[m.values[moved].index] = instr
		}
	}
	mut remaining := m.blocks[blk_id].instrs.clone()
	remaining.trim(at)
	m.blocks[blk_id].instrs = remaining
	retarget_phi_predecessors(mut m, blk_id, cont)

	mut block_map := map[int]int{}
	mut new_blocks := []ssa.BlockID{cap: m.funcs[callee].blocks.len + 1}
	for old_block in m.funcs[callee].blocks {
		duplicate := int(m.add_block(caller, 'inlined'))
		block_map[old_block] = duplicate
		new_blocks << ssa.BlockID(duplicate)
	}
	mut value_map := map[int]ssa.ValueID{}
	for i, param in m.funcs[callee].params {
		arg := call.operands[i + 1]
		target := m.values[param].typ
		value_map[int(param)] = if m.values[arg].typ == target {
			arg
		} else {
			m.add_instr(.bitcast, ssa.BlockID(blk_id), target, [arg])
		}
	}
	entry := m.funcs[caller].blocks[0]
	mut copied := [][]ssa.ValueID{}
	mut originals := [][]ssa.ValueID{}
	for old_block in m.funcs[callee].blocks {
		mut blk_copied := []ssa.ValueID{}
		mut blk_originals := []ssa.ValueID{}
		for old_id in m.blocks[old_block].instrs {
			old := m.values[old_id]
			if old.kind != .instruction {
				continue
			}
			instr := m.instrs[old.index]
			mapped_ops := []ssa.ValueID{len: instr.operands.len}
			new_id := if instr.op == .alloca {
				// A slot of the callee belongs to the caller's frame once, not
				// once per iteration of a loop around the call.
				m.add_instr_front(.alloca, entry, instr.typ, mapped_ops)
			} else {
				m.add_instr(instr.op, ssa.BlockID(block_map[old_block]), instr.typ, mapped_ops)
			}
			mut fresh := m.instrs[m.values[new_id].index]
			fresh.pos = instr.pos
			fresh.atomic_ord = instr.atomic_ord
			fresh.inline = instr.inline
			fresh.asm_id = instr.asm_id
			m.instrs[m.values[new_id].index] = fresh
			value_map[int(old_id)] = new_id
			blk_copied << new_id
			blk_originals << old_id
			// Code after a block's terminator never runs. It exists after `$if`
			// branches that end in `return`; copied, a second `ret` would give
			// the phi a second value from the same block.
			if instr.op in [.ret, .br, .jmp, .switch_, .unreachable] {
				break
			}
		}
		copied << blk_copied
		originals << blk_originals
	}
	mut returns := []ssa.ValueID{}
	mut return_blocks := []ssa.BlockID{}
	for bi, old_block in m.funcs[callee].blocks {
		for vi, new_id in copied[bi] {
			instr := m.instrs[m.values[originals[bi][vi]].index]
			mut fresh := m.instrs[m.values[new_id].index]
			for oi, operand in instr.operands {
				if !instr.is_value_operand(oi) {
					fresh.operands[oi] = ssa.ValueID(block_map[int(operand)] or { int(operand) })
					continue
				}
				mapped := value_map[int(operand)] or { operand }
				fresh.operands[oi] = mapped
				// A caller argument can be the result of a call in a queued
				// continuation. Its replacement must see this new use before
				// the pass rebuilds all use lists. Returns become jumps below.
				if instr.op != .ret && m.values[operand].kind == .argument {
					m.add_value_user(mapped, new_id)
				}
			}
			if instr.op == .ret {
				if fresh.operands.len > 0 {
					returns << fresh.operands[0]
					return_blocks << ssa.BlockID(block_map[old_block])
				}
				fresh.op = .jmp
				fresh.operands = [ssa.ValueID(cont)]
			}
			m.instrs[m.values[new_id].index] = fresh
		}
	}
	m.add_instr(.jmp, ssa.BlockID(blk_id), 0, [ssa.ValueID(new_blocks[0])])

	if m.type_store.types[call_type].kind != .void_t && call_type != 0 {
		result := if returns.len == 1 {
			returns[0]
		} else if returns.len == 0 {
			m.get_or_add_const(call_type, '0')
		} else {
			mut phi_ops := []ssa.ValueID{cap: returns.len * 2}
			for i, value in returns {
				phi_ops << value
				phi_ops << ssa.ValueID(return_blocks[i])
			}
			m.add_instr_front(.phi, ssa.BlockID(cont), call_type, phi_ops)
		}
		m.replace_uses(call_id, result)
	}
	m.detach_instruction_uses(call_id)
	// add_block appended the continuation and all copied blocks. Move that
	// suffix next to the call, reusing the caller's existing capacity.
	new_blocks << ssa.BlockID(cont)
	m.funcs[caller].blocks.trim(m.funcs[caller].blocks.len - new_blocks.len)
	at_block := m.funcs[caller].blocks.index(ssa.BlockID(blk_id))
	m.funcs[caller].blocks.insert(at_block + 1, new_blocks)
	return cont
}

// retarget_phi_predecessors renames `from` to `to` in the phis of the blocks the
// moved terminator reaches.
fn retarget_phi_predecessors(mut m ssa.Module, from int, to int) {
	instrs := m.blocks[to].instrs
	if instrs.len == 0 {
		return
	}
	last := m.values[instrs.last()]
	if last.kind != .instruction {
		return
	}
	terminator := m.instrs[last.index]
	targets := match terminator.op {
		.br { [int(terminator.operands[1]), int(terminator.operands[2])] }
		.jmp { [int(terminator.operands[0])] }
		else { []int{} }
	}
	for target in targets {
		for val_id in m.blocks[target].instrs {
			val := m.values[val_id]
			if val.kind != .instruction || m.instrs[val.index].op != .phi {
				continue
			}
			mut phi := m.instrs[val.index]
			for i := 1; i < phi.operands.len; i += 2 {
				if int(phi.operands[i]) == from {
					phi.operands[i] = ssa.ValueID(to)
				}
			}
			m.instrs[val.index] = phi
		}
	}
}
