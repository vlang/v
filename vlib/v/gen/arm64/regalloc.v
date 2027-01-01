module arm64

import v.ssa

// Register allocation for the arm64 backend.
//
// Every SSA value used to live in its own stack slot, so each use was a load and
// each result a store. This pass gives scalar integer and pointer results a home
// in the callee-saved registers x19-x28, and floats in d8-d15. Those survive
// calls, so no spill code is needed around them, and the generator keeps using
// x8-x13 and d0-d7 as scratch. Intervals can also use x14-x17
// between instructions that clobber those caller-saved registers.
//
// It is a linear scan over live intervals: the shape of Go's allocator
// (cmd/compile/internal/ssa/regalloc.go), which also evicts the value used
// furthest away when it runs out of registers, without Go's per-block register
// state and edge shuffles. Values that get no register keep their stack slot, as
// before. Like Zig's RegisterManager (src/register_manager.zig) it records the
// registers a function allocated, and only those are saved in the prologue.
//
// A value's slot is replaced by its register, so code that reads a slot
// directly (aggregates) only ever sees values this pass leaves alone.

const first_allocatable_reg = 19
const last_allocatable_reg = 28
const first_float_reg = 8
const last_float_reg = 15

// A comparison consumed only by the following branch can live in NZCV.
// Values 32..47 encode the ARM condition, above the integer register numbers.
const flags_home_base = 32

// An address consumed by the next load or store needs no register or spill.
const folded_address_home = 48

// The next instruction consumes a shifted register or uses MADD directly.
const folded_product_home = 49

// A single-use aggregate load can fold into the following store.
const folded_copy_home = 50

// An aggregate passed from a local without an intervening write.
const local_copy_home = 51

// An aggregate consumed only by the initialization of a new local.
const init_copy_home = 52

// Constant string descriptors materialized at their uses.
const literal_home = 53

// A by-value call argument whose original address survives to call setup.
const indirect_arg_home = 54

// A narrow load can perform the following integer extension itself.
const extended_load_home = 55

// A result already in the return registers or the caller's indirect buffer.
const return_buffer_home = 56

// An adjacent arithmetic instruction or comparison extends this operand.
const extended_operand_home = 57

// A local whose address may be replaced by the key's existing spill.
const lookup_key_home = 58

// A float value's home is d8-d15, recorded above the integer register numbers.
const float_home_base = 64

@[inline]
fn is_float_home(home int) bool {
	return home >= float_home_base
}

@[inline]
fn float_home_reg(home int) int {
	return home - float_home_base
}

// RegallocStats summarises the register allocation of one function.
pub struct RegallocStats {
pub mut:
	name       string
	intervals  int
	int_regs   int
	float_regs int
	stack      int
	evictions  int
	folded     int
	pairs      int
}

// stats_line formats a statistics row. The plain key=value layout keeps the
// output easy to parse for the benchmark harness.
fn (stats &RegallocStats) stats_line(backend string) string {
	return '${backend} regalloc ${stats.name} intervals=${stats.intervals} int_regs=${stats.int_regs} float_regs=${stats.float_regs} stack=${stats.stack} evictions=${stats.evictions} folded=${stats.folded} pairs=${stats.pairs}'
}

// enable_regalloc_stats turns on per-function register allocation statistics.
// The table is indexed by function number: parallel workers write distinct
// entries of the same slice, so no locking is needed. `detailed` also prints a
// row per function; otherwise only the total is printed.
pub fn (mut g Gen) enable_regalloc_stats(detailed bool) {
	g.regalloc_stats_enabled = true
	g.regalloc_stats_detailed = detailed
	if g.regalloc_stats.len == 0 {
		g.regalloc_stats = []RegallocStats{len: g.m.funcs.len}
	}
}

// print_regalloc_stats writes the total line, and one line per function in
// detailed mode.
fn (g &Gen) print_regalloc_stats() {
	mut total := RegallocStats{
		name: 'total'
	}
	eprintln('arm64 register allocation:')
	for stats in g.regalloc_stats {
		if stats.name == '' {
			continue
		}
		if g.regalloc_stats_detailed {
			eprintln(stats.stats_line('arm64'))
		}
		total.intervals += stats.intervals
		total.int_regs += stats.int_regs
		total.float_regs += stats.float_regs
		total.stack += stats.stack
		total.evictions += stats.evictions
		total.folded += stats.folded
		total.pairs += stats.pairs
	}
	eprintln(total.stats_line('arm64'))
}

// record_regalloc_stats stores the result of one function's allocation.
fn (mut g Gen) record_regalloc_stats(func &ssa.Function, pairs int) {
	index := g.cur_func_index
	g.regalloc_stats[index].name = func.name
	g.regalloc_stats[index].intervals = g.ra_integers.len + g.ra_floats.len
	g.regalloc_stats[index].pairs = pairs + g.saved_float_pairs
	for iv in g.ra_integers {
		if g.value_home_reg(iv.value) == 0 {
			g.regalloc_stats[index].stack++
		} else {
			g.regalloc_stats[index].int_regs++
		}
	}
	for iv in g.ra_floats {
		if g.value_home_reg(iv.value) == 0 {
			g.regalloc_stats[index].stack++
		} else {
			g.regalloc_stats[index].float_regs++
		}
	}
	mut seen := []bool{len: g.value_homes.len}
	for home_index in g.value_home_ids {
		if seen[home_index] {
			continue
		}
		seen[home_index] = true
		home := int(g.value_homes[home_index])
		if home > last_allocatable_reg && home < float_home_base {
			g.regalloc_stats[index].folded++
		}
	}
}

struct LiveInterval {
	value int
mut:
	uses int
	// Eviction cost used by linear_scan: loop-weighted when computed, else 0.
	spill_cost    int
	start         int
	end           int
	crosses       bool
	clobber_free  bool
	branch_use    bool
	after_clobber bool
	folded_home   u8
}

struct ParamUse {
mut:
	count      int
	needs_slot bool
	stored     bool
}

// RaLink is a node of the per-interval lists of use and definition blocks.
struct RaLink {
	pos   int
	next  int
	block int
}

// CopyLink is a node of the per-destination lists of lowered phi copies.
struct CopyLink {
	next   int
	source int
}

// value_home_reg returns the register a value lives in, or 0. The table covers
// the current function's value ids (see reset_value_slots).
@[inline]
fn (g &Gen) value_home_reg(val_id int) int {
	index := val_id - g.slot_value_base
	if val_id <= 0 || index < 0 || index >= g.value_homes.len {
		return 0
	}
	return int(g.value_homes[index])
}

fn (mut g Gen) clear_value_homes() {
	for index in g.value_home_ids {
		g.value_homes[index] = 0
	}
	g.value_home_ids.clear()
}

// copy_table_index returns the position of a value in copy_heads, or -1 for a
// value outside the current function's table.
@[inline]
fn (g &Gen) copy_table_index(val_id int) int {
	index := val_id - g.slot_value_base
	if val_id <= 0 || index < 0 || index >= g.slot_value_count || index >= g.copy_heads.len {
		return -1
	}
	return index
}

// is_dead_copy_dest says whether a value is a lowered phi that nothing reads
// (see mark_dead_copies). A copy into it emits no code, and the value gets
// neither a register nor a stack slot.
@[inline]
fn (g &Gen) is_dead_copy_dest(val_id int) bool {
	index := g.copy_table_index(val_id)
	return index >= 0 && g.copy_heads[index] > 0
}

// is_dead_copy says whether an instruction is a copy into such a phi. A phi is
// only dead when every copy into it has two operands, so the destination alone
// decides.
@[inline]
fn (g &Gen) is_dead_copy(instr ssa.Instruction) bool {
	if instr.op != .assign || instr.operands.len == 0 {
		return false
	}
	return g.is_dead_copy_dest(int(instr.operands[0]))
}

// clear_dead_copies forgets the lowered phi copies of the previous function.
fn (mut g Gen) clear_dead_copies() {
	for index in g.copy_dest_ids {
		g.copy_heads[index] = 0
	}
	g.copy_dest_ids.clear()
	g.copy_links.clear()
}

// mark_copy_read records that a lowered phi is read, and queues it so that the
// sources of its copies become read as well.
@[inline]
fn (mut g Gen) mark_copy_read(val_id int) {
	index := g.copy_table_index(val_id)
	if index >= 0 && g.copy_heads[index] > 0 {
		g.copy_heads[index] = -g.copy_heads[index]
		g.ra_worklist << index
	}
}

// mark_dead_copies finds the lowered phis of a function that nothing reads.
//
// Phi elimination leaves a phi as a value defined by one `assign` copy per
// predecessor. A variable assigned in the body of a loop gets a phi in the
// header of every enclosing loop, and with two nested loops those phis feed
// each other: the inner one is copied to the outer one on the way out, and back
// on the way in. Each has a user, so counting uses never removes the pair. Its
// copies ran on every iteration, and its values held registers over both loops
// that the values the loops do read then had to do without.
//
// A lowered phi is read when an instruction other than a copy has it as a
// value operand, or when it is the source of a copy into a phi that is read. No
// emitted instruction loads any other phi, so the copies into it are dropped.
//
// Only an `assign` with two operands into a phi_result can be dropped. For
// other instructions, skip block targets because their IDs can coincide with
// value IDs. Functions with inline assembly keep all of their copies.
//
// copy_heads holds, for each such phi, the position + 1 in copy_links of its
// last copy, negated once the phi is known to be read. What is left positive is
// dead.
fn (mut g Gen) mark_dead_copies(func &ssa.Function) {
	if !g.has_phi_copies {
		// reset_value_slots saw no copy in this function.
		return
	}
	for blk_id in func.blocks {
		for val_id in g.m.blocks[blk_id].instrs {
			val := g.m.values[val_id]
			if val.kind != .instruction {
				continue
			}
			instr := g.m.instrs[val.index]
			if instr.op == .inline_asm {
				g.clear_dead_copies()
				return
			}
			if instr.op != .assign || instr.operands.len != 2 {
				continue
			}
			dest := int(instr.operands[0])
			index := g.copy_table_index(dest)
			if index < 0 || g.m.values[dest].kind != .phi_result {
				continue
			}
			if g.copy_heads[index] == 0 {
				g.copy_dest_ids << index
			}
			g.copy_links << CopyLink{
				next:   g.copy_heads[index]
				source: int(instr.operands[1])
			}
			g.copy_heads[index] = g.copy_links.len
		}
	}
	if g.copy_dest_ids.len == 0 {
		return
	}
	g.ra_worklist.clear()
	for blk_id in func.blocks {
		for val_id in g.m.blocks[blk_id].instrs {
			val := g.m.values[val_id]
			if val.kind != .instruction {
				continue
			}
			instr := g.m.instrs[val.index]
			if instr.op == .assign && instr.operands.len == 2 {
				index := g.copy_table_index(int(instr.operands[0]))
				if index >= 0 && g.copy_heads[index] != 0 {
					// The source is read only if the destination is.
					continue
				}
			}
			for i, operand in instr.operands {
				if !instr.is_block_operand(i) {
					g.mark_copy_read(int(operand))
				}
			}
		}
	}
	for g.ra_worklist.len > 0 {
		index := g.ra_worklist.pop()
		mut link_at := -g.copy_heads[index]
		for link_at > 0 {
			link := g.copy_links[link_at - 1]
			g.mark_copy_read(link.source)
			link_at = link.next
		}
	}
}

fn (g &Gen) regalloc_eligible(val_id int, instr ssa.Instruction) bool {
	if instr.op in [.alloca, .phi, .inline_asm] || instr.typ == 0 {
		return false
	}
	return g.regalloc_scalar(val_id)
}

fn (g &Gen) regalloc_scalar(val_id int) bool {
	val := g.m.values[val_id]
	if val.typ <= 0 || val.typ >= g.m.type_store.types.len || g.is_aggregate_type(val.typ)
		|| g.is_value_aggregate_type(val.typ) {
		return false
	}
	return g.m.type_size(val.typ) <= 8
}

// regalloc_successors returns the blocks a terminator can reach, -1 for none.
fn (g &Gen) regalloc_successors(blk_id int) (int, int) {
	instrs := g.m.blocks[blk_id].instrs
	if instrs.len == 0 {
		return -1, -1
	}
	last := g.m.values[instrs.last()]
	if last.kind != .instruction {
		return -1, -1
	}
	instr := g.m.instrs[last.index]
	if instr.op == .br {
		return int(instr.operands[1]), int(instr.operands[2])
	}
	if instr.op == .jmp {
		return int(instr.operands[0]), -1
	}
	return -1, -1
}

// regalloc_flow_is_modeled says whether this pass understands a block's
// terminator.
fn (g &Gen) regalloc_flow_is_modeled(blk_id int) bool {
	instrs := g.m.blocks[blk_id].instrs
	if instrs.len == 0 {
		return true
	}
	last := g.m.values[instrs.last()]
	return last.kind != .instruction || g.m.instrs[last.index].op != .switch_
}

// regalloc_block_index returns a block's position in the current function, or
// -1 for a block outside it. The table covers the function's block ids (see
// reset_block_offsets) and holds position + 1.
@[inline]
fn (g &Gen) regalloc_block_index(blk_id int) int {
	index := blk_id - g.block_offset_base
	if index < 0 || index >= g.block_offset_count {
		return -1
	}
	return g.ra_block_index[index] - 1
}

// regalloc_interval_index returns the interval of a value in the current
// function, or -1. The table covers the function's value ids and holds index + 1.
@[inline]
fn (g &Gen) regalloc_interval_index(val_id int) int {
	index := val_id - g.slot_value_base
	if val_id <= 0 || index < 0 || index >= g.slot_value_count {
		return -1
	}
	return g.ra_interval[index] - 1
}

// An AND used only for its zero flag can use TST without a result register.
fn (g &Gen) can_test_mask(instr ssa.Instruction) bool {
	if instr.op != .and_ || instr.operands.len != 2 { return false }
	mask := g.m.values[instr.operands[1]]
	if mask.kind != .constant || g.is_float_type(mask.typ) { return false }
	if _ := logical_imm_bits(u64(parse_arm64_int(mask.name))) { return true }
	return false
}

// branch_condition matches the CSET conditions in gen_instr, including
// the ordered float comparisons where NaN must fail both LT and LE.
fn (g &Gen) branch_condition(id int) ?u32 {
	value := g.m.values[id]
	if value.kind != .instruction {
		return none
	}
	instr := g.m.instrs[value.index]
	if g.can_test_mask(instr) { return cond_ne }
	if _ := g.empty_string_operand(instr) { return cond_eq }
	return match instr.op {
		.eq { cond_eq }
		.ne { cond_ne }
		.lt {
			if g.is_float_type(g.m.values[instr.operands[0]].typ) { cond_lo } else { cond_lt }
		}
		.gt { cond_gt }
		.le {
			if g.is_float_type(g.m.values[instr.operands[0]].typ) { cond_ls } else { cond_le }
		}
		.ge { cond_ge }
		.ult { cond_lo }
		.ugt { cond_hi }
		.ule { cond_ls }
		.uge { cond_hs }
		else { return none }
	}
}

// regalloc_add_interval starts the interval of a value at `pos`.
fn (mut g Gen) regalloc_add_interval(val_id int, pos int) {
	g.ra_interval[val_id - g.slot_value_base] = g.ra_list.len + 1
	g.ra_list << LiveInterval{
		value: val_id
		start: pos
		end:   pos
	}
	g.ra_use_heads << 0
	g.ra_def_heads << 0
}

// regalloc_mark_crossing records that an interval's value is live outside the
// block that defines it.
@[inline]
fn (mut g Gen) regalloc_mark_crossing(index int) {
	if !g.ra_list[index].crosses {
		g.ra_list[index].crosses = true
		g.ra_crossing << index
	}
}

// A lookup borrows its key only for the duration of the call. Only the
// key qualifies since map__get may return the fallback pointer.
fn (g &Gen) lookup_key_local(ids []ssa.ValueID, i int) bool {
	if i + 2 >= ids.len { return false }
	local := ids[i]
	v := g.m.values[ids[i + 2]]
	if v.kind != .instruction { return false }
	call := g.m.instrs[v.index]
	if call.op != .call || call.operands.len < 3 || call.operands[2] != local {
		return false
	}
	ref := g.m.values[call.operands[0]]
	return ref.kind == .func_ref && ref.name in ['map__get', 'map__get_check', 'map__get_key_check',
		'map__exists', 'v_map_find']
}

// regalloc_function assigns registers for one function and returns how many
// callee-saved pairs its prologue must save. The per-value and per-block tables
// are arrays reused across functions: this runs once per function of the
// program, and map lookups here were the generator's hot spot.
fn (mut g Gen) regalloc_function(func &ssa.Function) int {
	g.clear_value_homes()
	g.param_uses.clear()
	g.clear_dead_copies()
	g.saved_float_pairs = 0
	g.ensure_regalloc_tables(func)
	g.mark_dead_copies(func)
	g.ra_list.clear()
	g.ra_clobbers.clear()
	g.ra_crossing.clear()
	g.ra_use_heads.clear()
	g.ra_def_heads.clear()
	g.ra_links.clear()
	defer {
		g.reset_regalloc_tables(func)
	}
	mut has_unmodeled_flow := false
	mut entry_has_predecessor := false
	for bi, blk_id in func.blocks {
		g.ra_block_index[int(blk_id) - g.block_offset_base] = bi + 1
	}
	mut pos := 0
	// Definitions first: a use can precede its definition in layout order.
	for bi, blk_id in func.blocks {
		g.ra_block_first[bi] = pos
		g.ra_clobber_start[bi] = g.ra_clobbers.len
		for vi, val_id in g.m.blocks[blk_id].instrs {
			val := g.m.values[val_id]
			if val.kind != .instruction {
				pos++
				continue
			}
			instr := g.m.instrs[val.index]
			if instr.op == .inline_asm {
				g.clear_value_homes()
				g.frameless = false
				return 0
			}
			// Even positions separate operand reads from result writes. Calls
			// clobber x14-x17 only between those events. Atomic retry loops
			// also need their operands intact while using x14-x16 as scratch.
			if instr.op in [.call, .call_indirect, .call_sret] && !g.call_is_inline(instr) {
				g.ra_clobbers << 2 * pos
			} else if instr.op in [.atomic_xchg, .atomic_add, .atomic_sub, .cmpxchg] {
				g.ra_clobbers << 2 * pos - 1
				g.ra_clobbers << 2 * pos + 1
			}
			if instr.op == .assign && instr.operands.len >= 2 && !g.is_dead_copy(instr) {
				// A phi lowered to copies: the destination has one definition per
				// predecessor, so it is live across the blocks between them.
				dest := int(instr.operands[0])
				if g.m.values[dest].kind == .phi_result && g.regalloc_scalar(dest) {
					mut index := g.regalloc_interval_index(dest)
					if index >= 0 {
						g.ra_list[index].start = arm64_min_int(g.ra_list[index].start, pos)
						g.ra_list[index].end = arm64_max_int(g.ra_list[index].end, pos)
					} else {
						index = g.ra_list.len
						g.regalloc_add_interval(dest, pos)
					}
					g.ra_links << RaLink{
						pos:   pos
						next:  g.ra_def_heads[index]
						block: bi
					}
					g.ra_def_heads[index] = g.ra_links.len
					// A phi is live across blocks whether or not anything reads it
					// outside the blocks that assign it.
					g.regalloc_mark_crossing(index)
				}
			}
			if !g.freestanding && ((instr.op == .call && g.is_aggregate_type(val.typ))
				|| (instr.op == .inline_string_init && g.is_large_struct_type(val.typ)))
				&& vi + 2 < g.m.blocks[blk_id].instrs.len && g.initializes_local(val_id, g.m.blocks[blk_id].instrs, vi) {
				g.ra_value_block[int(val_id) - g.slot_value_base] = bi
				g.regalloc_add_interval(val_id, pos)
				g.ra_list[g.ra_list.len - 1].folded_home = init_copy_home
			} else if instr.op in [.call, .inline_string_init] && !g.freestanding
				&& g.is_aggregate_type(func.typ)
				&& (val.typ == func.typ || (instr.op == .inline_string_init && g.m.type_size(func.typ) == 24
					&& g.m.type_store.types[func.typ].field_names == ['str', 'len', 'is_lit']))
				&& g.can_forward_return(val_id, instr, g.m.blocks[blk_id].instrs, vi) {
				g.ra_value_block[int(val_id) - g.slot_value_base] = bi
				g.regalloc_add_interval(val_id, pos)
				g.ra_list[g.ra_list.len - 1].folded_home = return_buffer_home
			} else if instr.op == .inline_string_init && instr.operands.len == 3 && !g.freestanding
				&& g.m.values[instr.operands[0]].kind == .string_literal
				&& g.m.values[instr.operands[1]].kind == .constant && g.m.values[instr.operands[2]].kind == .constant {
				g.regalloc_assign_home(val_id, literal_home, 0)
			} else if instr.op == .load && !g.freestanding && g.is_aggregate_type(val.typ)
				&& vi + 1 < g.m.blocks[blk_id].instrs.len
				&& instr.operands.len == 1 {
				g.ra_value_block[int(val_id) - g.slot_value_base] = bi
				g.regalloc_add_interval(val_id, pos)
				g.ra_list[g.ra_list.len - 1].folded_home = folded_copy_home
			} else if instr.op == .alloca && instr.operands.len == 0
				&& g.lookup_key_local(g.m.blocks[blk_id].instrs, vi) {
				// SSA use lists are released before emission. Count references during
				// the normal operand scan without allocating a register for the address.
				g.regalloc_add_interval(val_id, pos)
				g.ra_list[g.ra_list.len - 1].folded_home = lookup_key_home
			} else if g.regalloc_eligible(val_id, instr) {
				g.ra_value_block[int(val_id) - g.slot_value_base] = bi
				g.regalloc_add_interval(val_id, pos)
			}
			pos++
		}
		g.ra_block_last[bi] = pos - 1
		if func.params.len > 0 {
			left, right := g.regalloc_successors(blk_id)
			if left == func.blocks[0] || right == func.blocks[0] {
				entry_has_predecessor = true
			}
		}
		if !g.regalloc_flow_is_modeled(blk_id) {
			has_unmodeled_flow = true
		}
	}
	g.ra_clobber_start[func.blocks.len] = g.ra_clobbers.len
	if g.ra_list.len == 0 {
		g.clear_value_homes()
		return 0
	}
	// A branch back into the prologue's first block would need to restore
	// the original parameter values on each visit.
	if !entry_has_predecessor && !has_unmodeled_flow {
		for _ in func.params {
			g.param_uses << ParamUse{}
		}
	}
	g.ra_stamp++
	if g.param_uses.len > 0 && g.ra_clobbers.len > 0 {
		g.mark_clobbered_entries(func)
	}
	pos = 0
	for bi, blk_id in func.blocks {
		first := g.ra_clobber_start[bi]
		entry_prefix := if g.ra_live_stamp[bi] == g.ra_stamp {
			-1
		} else if first < g.ra_clobber_start[bi + 1] {
			g.ra_clobbers[first] / 2
		} else {
			g.ra_block_last[bi] + 1
		}
		g.ra_incoming_end[bi] = entry_prefix
		for val_id in g.m.blocks[blk_id].instrs {
			val := g.m.values[val_id]
			if val.kind == .instruction {
				instr := g.m.instrs[val.index]
				mut incoming := pos < entry_prefix
				// Forward an unchanged scalar argument prefix to the first
				// call. No earlier argument move can overwrite its source.
				if bi == 0 && pos == entry_prefix && instr.op == .call && instr.operands.len > 1
					&& instr.operands.len <= 9 && instr.operands.len <= func.params.len + 1 {
					incoming = true
					for i in 1 .. instr.operands.len {
						id := instr.operands[i]
						if id != func.params[i - 1] || !g.regalloc_scalar(id) || g.is_float_type(g.m.values[id].typ) {
							incoming = false
							break
						}
					}
				}
				g.regalloc_scan_operands(instr, pos, bi, incoming)
			}
			pos++
		}
	}
	if !has_unmodeled_flow && g.ra_crossing.len > 0 {
		g.extend_cross_block_intervals(func)
	}
	// Uses inside loops run repeatedly, so weigh them higher before the
	// intervals are copied into the linear-scan lists. An unmodeled terminator
	// leaves the CFG incomplete, so skip loop analysis in that case.
	if !has_unmodeled_flow {
		g.regalloc_weight_loop_intervals(g.regalloc_loop_depths(func))
	}
	// Resolve copies before allocating registers. Forwarding a pointer
	// makes it live through the argument computations up to the call.
	for iv in g.ra_list {
		if iv.folded_home == folded_address_home {
			// Rematerialize a field offset at each use. A parameter may need
			// to survive calls even if the original address did not.
			src := g.m.instrs[g.m.values[iv.value].index].operands[0]
			base := g.m.values[src]
			if base.kind == .argument && base.index >= 0 && base.index < g.param_uses.len
				&& func.params[base.index] == src && g.regalloc_scalar(src) {
				g.param_uses[base.index].needs_slot = g.param_uses[base.index].needs_slot || iv.after_clobber
				g.param_uses[base.index].count += iv.uses - 1
			} else if base.kind == .instruction && g.m.instrs[base.index].op == .alloca {
				// A local base is always available, even across calls and joins.
			} else {
				if iv.end <= iv.start + 1 { continue }
				index := g.regalloc_interval_index(src)
				if index < 0 { continue }
				// Across a call, fold only into a base that crosses calls
				// already: it stays in the same register class, and the
				// address needs no saved register of its own.
				if iv.crosses && !g.ra_list[index].crosses { continue }
				g.ra_list[index].clobber_free = false
				g.ra_list[index].end = arm64_max_int(g.ra_list[index].end, iv.end)
			}
			g.regalloc_assign_home(iv.value, folded_address_home, 0)
			continue
		}
		if iv.crosses || iv.end <= iv.start { continue }
		if iv.folded_home != folded_copy_home { continue }
		bi := g.ra_value_block[iv.value - g.slot_value_base]
		first := g.ra_block_first[bi]
		ids := g.m.blocks[func.blocks[bi]].instrs
		home := g.copy_home(iv.value, ids, iv.start - first, iv.end - first) or { continue }
		if (home == indirect_arg_home || (home == folded_copy_home
			&& g.m.instrs[g.m.values[ids[iv.end - first]].index].op == .ret))
			&& g.m.type_size(g.m.values[iv.value].typ) == 16 {
			g.fold_pair_address(iv, home == indirect_arg_home)
		}
		if home == indirect_arg_home {
			src := g.m.instrs[g.m.values[iv.value].index].operands[0]
			sv := g.m.values[src]
			if sv.kind == .argument {
				// Argument setup can overwrite the incoming register before
				// the address is read: keep the pointer in a slot or a saved
				// register instead.
				if sv.index < 0 || sv.index >= func.params.len || func.params[sv.index] != src {
					continue
				}
				if sv.index < g.param_uses.len {
					g.param_uses[sv.index].needs_slot = true
				}
			} else if sv.kind != .global {
				index := g.regalloc_interval_index(src)
				if index < 0 { continue }
				g.ra_list[index].end = arm64_max_int(g.ra_list[index].end, iv.end)
			}
		}
		g.regalloc_assign_home(iv.value, home, 0)
	}
	g.ra_integers.clear()
	// Frequently read parameters compete for saved registers with the
	// same spill cost as ordinary values. Keep them live on every edge.
	for pi, use in g.param_uses {
		id := func.params[pi]
		if pi >= 8 || !g.regalloc_scalar(id) || g.is_float_type(g.m.values[id].typ) { break }
		if use.needs_slot && use.count >= 4 && g.m.values[id].index == pi {
			g.ra_integers << LiveInterval{ value: id, uses: use.count, start: 0, end: pos }
		}
	}
	g.ra_floats.clear()
	g.ra_live.clear()
	for iv in g.ra_list {
		// Keep an unused scalar return in x0 instead of reserving a slot
		// and spilling it. Inline operations preserve the incoming x0.
		if iv.uses == 0 && !iv.crosses && iv.folded_home == 0 {
			value := g.m.values[iv.value]
			if value.kind == .instruction && !g.is_float_type(value.typ) {
				call := g.m.instrs[value.index]
				if call.op in [.call, .call_indirect] && !g.call_is_inline(call) {
					g.regalloc_assign_home(iv.value, 1, 0)
					continue
				}
			}
		}
		if iv.end > iv.start && !(has_unmodeled_flow && iv.crosses) {
			if iv.folded_home == return_buffer_home {
				if !iv.crosses && iv.uses == 1 && iv.end == iv.start + 1 {
					g.regalloc_assign_home(iv.value, return_buffer_home, 0)
				}
				continue
			}
			if iv.folded_home == init_copy_home {
				if !iv.crosses && iv.end == iv.start + 2 {
					g.regalloc_assign_home(iv.value, init_copy_home, 0)
				}
				continue
			}
			if iv.folded_home == folded_copy_home || g.value_home_reg(iv.value) == folded_address_home {
				continue
			}
			if iv.folded_home != 0 && !iv.crosses && iv.end == iv.start + 1 {
				g.regalloc_assign_home(iv.value, iv.folded_home, 0)
				continue
			}
			if !iv.crosses && iv.uses == 1 && iv.end == iv.start + 1
				&& g.can_fold_extension(func, iv) {
				g.regalloc_assign_home(iv.value, extended_operand_home, 0)
				continue
			}
			if iv.branch_use && !iv.crosses && iv.end == iv.start + 1 {
				if cond := g.branch_condition(iv.value) {
					g.regalloc_assign_home(iv.value, int(cond), flags_home_base)
					continue
				}
			}
			g.ra_live << iv
		}
	}
	g.ra_live.sort(a.start < b.start)
	// Prefer volatile registers for integers between clobbers. Both lists are
	// ordered by position, so a single cursor finds the next clobber.
	mut clobber := 0
	// Unused argument registers are also scratch until call setup begins.
	mut busy_until := [11]int{}
	mut first_free_arg := 1 // x0 also carries folded results.
	mut retained_x0 := false
	mut arg_reg := 0
	for pi, pid in func.params {
		typ := g.m.values[pid].typ
		if g.is_float_type(typ) { continue }
		arg_reg += if g.m.type_size(typ) > 8 && !g.is_large_struct_type(typ) { 2 } else { 1 }
		// Only scalars retained in the incoming register need it after
		// the prologue. Spilled and unused parameters release it.
		if pi < g.param_uses.len && g.param_uses[pi].count > 0
			&& !g.param_uses[pi].needs_slot && g.regalloc_scalar(pid) {
			retained_x0 = retained_x0 || arg_reg == 1
			first_free_arg = arg_reg
		}
	}
	for iv in g.ra_live {
		if g.is_float_type(g.m.values[iv.value].typ) {
			g.ra_floats << iv
			continue
		}
		for clobber < g.ra_clobbers.len && g.ra_clobbers[clobber] <= 2 * iv.start {
			clobber++
		}
		// A live-in value can already be live at the first instruction of a
		// block. Include both endpoints when testing a widened interval.
		starts_at_clobber := iv.crosses && clobber > 0
			&& g.ra_clobbers[clobber - 1] == 2 * iv.start
		last_read := 2 * iv.end + int(iv.crosses)
		range_clobber_free := !starts_at_clobber && (clobber == g.ra_clobbers.len || last_read <= g.ra_clobbers[clobber])
		if range_clobber_free || iv.clobber_free {
			// After a clobber, any parameter still needed must already have
			// a separate home. Only use the defining block's limit for local
			// intervals, since a widened interval may cover another path.
			bi := g.ra_value_block[iv.value - g.slot_value_base]
			released := !iv.crosses && iv.start >= g.ra_incoming_end[bi]
			first_arg := if released { 1 } else { first_free_arg }
			// A direct call reads scalar arguments in ABI order. Place the
			// last use in its destination if no earlier argument can overwrite it.
			if !iv.crosses && clobber < g.ra_clobbers.len && last_read == g.ra_clobbers[clobber] {
				ids := g.m.blocks[func.blocks[bi]].instrs
				call := g.m.instrs[g.m.values[ids[iv.end - g.ra_block_first[bi]]].index]
				arg := g.scalar_call_register(call, iv.value)
				// x0 is reserved between calls. An incoming parameter can
				// still own it until the last instruction before the call.
				if arg == 0 && (!retained_x0 || released || iv.start + 1 == iv.end) {
					g.regalloc_assign_home(iv.value, 1, 0)
					continue
				}
				if arg >= first_arg && busy_until[11 - arg] <= iv.start {
					g.regalloc_assign_home(iv.value, arg + 1, 0)
					busy_until[11 - arg] = iv.end
					continue
				}
			}
			mut assigned := false
			for i in 0 .. busy_until.len {
				// x7 down to x1, encoded as 8 down to 2. A last use at
				// a call can overlap an earlier argument register write.
				if i >= 4 && (!range_clobber_free || 11 - i < first_arg || (clobber < g.ra_clobbers.len
					&& 2 * iv.end == g.ra_clobbers[clobber])) {
					break
				}
				if busy_until[i] <= iv.start {
					g.regalloc_assign_home(iv.value, if i < 4 { 14 + i } else { 12 - i }, 0)
					busy_until[i] = iv.end
					assigned = true
					break
				}
			}
			if assigned {
				continue
			}
		}
		g.ra_integers << iv
	}
	g.saved_float_pairs = g.linear_scan(g.ra_floats, first_float_reg, last_float_reg, float_home_base)
	pairs := g.linear_scan(g.ra_integers, first_allocatable_reg, last_allocatable_reg, 0)
	g.coalesce_phi_chains(func)
	g.coalesce_copies(func)
	if g.regalloc_stats_enabled {
		g.record_regalloc_stats(func, pairs)
	}
	return pairs
}

// Folding into the next instruction keeps the source live until that
// instruction reads its operands. Leave load-extension pairs to the load.
fn (g &Gen) can_fold_extension(func &ssa.Function, iv LiveInterval) bool {
	v := g.m.values[iv.value]
	if v.kind != .instruction { return false }
	ext := g.m.instrs[v.index]
	if ext.op !in [.zext, .sext] || ext.operands.len != 1 || g.m.type_size(v.typ) != 8
		|| g.m.type_store.types[v.typ].kind != .int_t {
		return false
	}
	src := g.m.values[ext.operands[0]]
	if g.narrow_int_width(src.typ) == 0 || (src.kind == .instruction && g.m.instrs[src.index].op == .load) {
		return false
	}
	bi := g.ra_value_block[iv.value - g.slot_value_base]
	ids := g.m.blocks[func.blocks[bi]].instrs
	next := g.m.values[ids[iv.end - g.ra_block_first[bi]]]
	if next.kind != .instruction { return false }
	op := g.m.instrs[next.index]
	if op.operands.len != 2 || op.op !in [.add, .sub, .eq, .ne, .lt, .le, .gt, .ge, .ult, .ule,
		.ugt, .uge]
		|| g.is_float_type(op.typ) {
		return false
	}
	left := op.operands[0] == iv.value
	if left && op.op !in [.add, .eq, .ne] { return false }
	other := op.operands[if left { 1 } else { 0 }]
	if !g.regalloc_scalar(other) || g.is_float_type(g.m.values[other].typ) { return false }
	if left && g.m.values[other].kind == .constant {
		return op.op in [.eq, .ne] && g.narrow_int_width(src.typ) == 32 && g.is_zero_const(other)
	}
	return true
}

// A representation-preserving cast needs no move when the source
// register is already reserved for the entire lifetime of the result.
fn (mut g Gen) share_cast_register(func &ssa.Function, iv LiveInterval, src int) bool {
	home := g.value_home_reg(src)
	src_kind := g.m.values[src].kind
	if home < 14 || home > last_allocatable_reg || src_kind !in [.instruction, .phi_result] {
		return false
	}
	// A volatile register is safe only if the allocator also proved the
	// cast result survives without a call or atomic clobber.
	dest := g.value_home_reg(iv.value)
	if home < first_allocatable_reg && (dest < 14 || dest >= first_allocatable_reg) {
		return false
	}
	index := g.regalloc_interval_index(src)
	if index < 0 || g.ra_list[index].start >= iv.start || g.ra_list[index].end < iv.end {
		return false
	}
	// A phi is set again by copies in its predecessors, and coalescing can
	// compute other values into its register: none may run while the cast
	// result is live.
	if src_kind == .phi_result && g.register_written_within(func, home, iv.value, iv.start, iv.end) {
		return false
	}
	src_type := g.m.values[src].typ
	dst_type := g.m.values[iv.value].typ
	op := g.m.instrs[g.m.values[iv.value].index].op
	if op == .bitcast {
		if g.m.type_size(src_type) != 8 || g.m.type_size(dst_type) != 8
			|| g.m.type_store.types[src_type].kind !in [.ptr_t, .int_t]
			|| g.m.type_store.types[dst_type].kind !in [.ptr_t, .int_t] {
			return false
		}
	} else {
		if src_kind != .instruction { return false }
		// Typed loads and calls already extend to the full register width.
		// Only share when the requested extension preserves those high bits.
		if g.narrow_int_width(src_type) == 0 || g.is_signed_int_type(src_type) != (op == .sext)
			|| g.m.instrs[g.m.values[src].index].op !in [.load, .call, .call_indirect]
			|| g.m.type_store.types[dst_type].kind != .int_t || g.m.type_store.types[dst_type].width != 64 {
			return false
		}
	}
	if home != dest { g.regalloc_assign_home(iv.value, home, 0) }
	return true
}

// register_written_within reports whether an instruction at a position in
// (start, end], other than `except`, defines a value homed in `home` or
// copies into one.
fn (g &Gen) register_written_within(func &ssa.Function, home int, except int, start int, end int) bool {
	for bi, blk_id in func.blocks {
		first := g.ra_block_first[bi]
		ids := g.m.blocks[blk_id].instrs
		if first + ids.len <= start || first > end { continue }
		for k, id in ids {
			pos := first + k
			if pos <= start || pos > end || int(id) == except { continue }
			v := g.m.values[id]
			if v.kind != .instruction { continue }
			if g.value_home_reg(id) == home { return true }
			instr := g.m.instrs[v.index]
			if instr.op == .assign && instr.operands.len == 2
				&& g.value_home_reg(instr.operands[0]) == home {
				return true
			}
		}
	}
	return false
}

// coalesce_phi_chains gives a phi `p` read only by `q = p` the register of
// `q` when `q` is dead wherever `p` is set: on every path from a copy into
// `p` to `q = p`, nothing reads `q` or touches its register. A loop counter
// updated on some paths (`p = phi(q, q + 1)`, then `q = p` at the latch)
// then needs no moves at all.
fn (mut g Gen) coalesce_phi_chains(func &ssa.Function) {
	mut defs := map[int][]PhiCopySite{}
	mut reads := map[int]int{}
	mut read_site := map[int]PhiCopySite{}
	for bi, blk_id in func.blocks {
		for k, id in g.m.blocks[blk_id].instrs {
			v := g.m.values[id]
			if v.kind != .instruction { continue }
			instr := g.m.instrs[v.index]
			for oi, op in instr.operands {
				if op <= 0 || op >= g.m.values.len || g.m.values[op].kind != .phi_result {
					continue
				}
				if instr.op == .assign && oi == 0 {
					defs[int(op)] << PhiCopySite{bi, k}
				} else if instr.is_value_operand(oi) {
					reads[int(op)]++
					read_site[int(op)] = PhiCopySite{bi, k}
				}
			}
		}
	}
	for p, sites in defs {
		if reads[p] or { 0 } != 1 { continue }
		at := read_site[p] or { continue }
		use := g.m.values[g.m.blocks[func.blocks[at.block]].instrs[at.index]]
		copy := g.m.instrs[use.index]
		if copy.op != .assign || copy.operands.len != 2 || int(copy.operands[1]) != p { continue }
		q := int(copy.operands[0])
		if q == p || g.m.values[q].typ != g.m.values[p].typ { continue }
		home := g.value_home_reg(q)
		if home == 0 || home > last_allocatable_reg || home == g.value_home_reg(p) { continue }
		mut ok := true
		for site in sites {
			if !g.phi_dead_until_copy(func, site, at, q, p, home) {
				ok = false
				break
			}
		}
		if ok {
			g.regalloc_assign_home(p, home, 0)
		}
	}
}

struct PhiCopySite {
	block int
	index int
}

// phi_dead_until_copy walks every path from just after `from` to `to`
// (the copy `q = p`) and reports whether none of them reads `q`, sets it,
// reads or writes another value homed in `home`, leaves the function, or
// runs an instruction other than plain arithmetic, loads and copies.
fn (g &Gen) phi_dead_until_copy(func &ssa.Function, from PhiCopySite, to PhiCopySite, q int, p int, home int) bool {
	mut seen := map[int]bool{}
	mut work := [PhiCopySite{from.block, from.index + 1}]
	for work.len > 0 {
		site := work.pop()
		ids := g.m.blocks[func.blocks[site.block]].instrs
		mut reached := false
		for k in site.index .. ids.len {
			if site.block == to.block && k == to.index {
				reached = true
				break
			}
			v := g.m.values[ids[k]]
			if v.kind != .instruction { return false }
			instr := g.m.instrs[v.index]
			if k == ids.len - 1 && instr.op in [.br, .jmp] {
				if instr.op == .br && instr.operands.len > 0 && (int(instr.operands[0]) == q
					|| g.value_home_reg(instr.operands[0]) == home) {
					return false
				}
				break
			}
			if instr.op !in [.assign, .add, .sub, .and_, .or_, .xor, .shl, .lshr, .ashr, .mul,
				.zext, .sext, .trunc, .bitcast, .get_element_ptr, .load, .eq, .ne, .lt, .gt, .le,
				.ge, .ult, .ugt, .ule, .uge] {
				return false
			}
			if instr.op == .assign && instr.operands.len == 2 && int(instr.operands[0]) == p {
				// Another copy into `p` reads its source and writes the same
				// register.
				continue
			}
			if g.value_home_reg(ids[k]) == home { return false }
			for op in instr.operands {
				if int(op) == q || (op > 0 && op < g.m.values.len && g.value_home_reg(op) == home) {
					return false
				}
			}
		}
		if reached { continue }
		left, right := g.regalloc_successors(func.blocks[site.block])
		if left < 0 && right < 0 { return false }
		for succ in [left, right] {
			if succ < 0 { continue }
			bi := g.regalloc_block_index(succ)
			if bi < 0 { return false }
			if bi in seen { continue }
			seen[bi] = true
			work << PhiCopySite{bi, 0}
		}
	}
	return true
}

fn (mut g Gen) coalesce_copies(func &ssa.Function) {
	for iv in g.ra_live {
		value := g.m.values[iv.value]
		if value.kind == .instruction && g.m.instrs[value.index].op in [.bitcast, .sext, .zext] {
			cast := g.m.instrs[value.index]
			if cast.operands.len == 1 && g.share_cast_register(func, iv, cast.operands[0]) {
				continue
			}
		}
		// Write a loop update directly to its phi register when its only use
		// copies it there later in the block, and nothing in between reads or
		// writes that register (the other copies of a parallel phi copy, for
		// one). The phi's old value is dead by then: the copy overwrites it.
		if iv.crosses || iv.uses != 1 || iv.end <= iv.start { continue }
		bi := g.ra_value_block[iv.value - g.slot_value_base]
		ids := g.m.blocks[func.blocks[bi]].instrs
		first := g.ra_block_first[bi]
		if iv.end - first >= ids.len || iv.start < first { continue }
		use := g.m.values[ids[iv.end - first]]
		if use.kind != .instruction { continue }
		copy := g.m.instrs[use.index]
		if copy.op != .assign || copy.operands.len != 2 || copy.operands[1] != iv.value { continue }
		dest := copy.operands[0]
		home := g.value_home_reg(dest)
		if home == 0 || home > last_allocatable_reg || g.m.values[dest].typ != g.m.values[iv.value].typ {
			continue
		}
		if home == g.value_home_reg(iv.value) { continue }
		if iv.end > iv.start + 1 && g.register_touched_between(ids, iv.start - first + 1,
			iv.end - first, home) {
			continue
		}
		g.regalloc_assign_home(iv.value, home, 0)
	}
}

// register_touched_between reports whether an instruction in ids[from..to]
// defines or reads a value homed in register `home`, or is not a plain copy
// or arithmetic instruction (which could use the register implicitly).
fn (g &Gen) register_touched_between(ids []ssa.ValueID, from int, to int, home int) bool {
	for i in from .. to {
		v := g.m.values[ids[i]]
		if v.kind != .instruction { return true }
		instr := g.m.instrs[v.index]
		if instr.op !in [.assign, .add, .sub, .and_, .or_, .xor, .shl, .lshr, .ashr, .mul, .zext,
			.sext, .trunc, .bitcast, .get_element_ptr, .load] {
			return true
		}
		if g.value_home_reg(ids[i]) == home { return true }
		for op in instr.operands {
			if op > 0 && op < g.m.values.len && g.value_home_reg(op) == home { return true }
		}
	}
	return false
}

// Direct V calls pass large structs by address in one integer register.
// Stop before an argument whose ABI placement is ambiguous.
fn (g &Gen) scalar_call_register(call ssa.Instruction, id int) int {
	if call.op != .call || call.operands.len < 2 { return -1 }
	ref := g.m.values[call.operands[0]]
	if ref.kind != .func_ref || ref.index < 0 || ref.index >= g.m.funcs.len
		|| g.m.funcs[ref.index].is_variadic || ref.name in ['string__eq', 'fast_string_eq', 'array_get',
		'array_new', '__new_array_noscan'] {
		return -1
	}
	for i in 1 .. call.operands.len {
		arg := call.operands[i]
		if i > 8 { break }
		value := g.m.values[arg]
		if !g.m.funcs[ref.index].is_c_extern && value.kind != .string_literal
			&& g.is_large_struct_type(value.typ) {
			continue
		}
		if !g.regalloc_scalar(arg) || g.is_float_type(value.typ) { break }
		if arg == id { return i - 1 }
	}
	return -1
}

// A direct V callee with the same layout returns in x0/x1 or through x8.
// Exclude C calls, which can return homogeneous aggregates in SIMD registers.
fn (g &Gen) can_forward_return(id int, instr ssa.Instruction, ids []ssa.ValueID, i int) bool {
	if i + 1 >= ids.len || instr.operands.len == 0 { return false }
	next := g.m.values[ids[i + 1]]
	if next.kind != .instruction { return false }
	ret := g.m.instrs[next.index]
	if ret.op != .ret || ret.operands.len != 1 || ret.operands[0] != id { return false }
	if instr.op == .inline_string_init {
		return instr.operands.len == 3 && g.m.type_size(instr.typ) == 24
	}
	ref := g.m.values[instr.operands[0]]
	// SIMD intrinsics write a local vector slot instead of x0/x1.
	if _ := simd_intrinsic_op(ref.name) { return false }
	return ref.kind == .func_ref && ref.index >= 0 && ref.index < g.m.funcs.len
		&& !g.m.funcs[ref.index].is_c_extern && g.m.funcs[ref.index].typ == instr.typ
		&& ref.name !in g.m.export_c_names
}

// initializes_local recognizes a producer followed by alloca and store.
// The new slot can double as the temporary result when the store is its only use.
fn (g &Gen) initializes_local(id int, ids []ssa.ValueID, i int) bool {
	slot := g.m.values[ids[i + 1]]
	next := g.m.values[ids[i + 2]]
	if slot.kind != .instruction || next.kind != .instruction { return false }
	alloc := g.m.instrs[slot.index]
	store := g.m.instrs[next.index]
	typ := g.m.values[id].typ
	return alloc.op == .alloca && alloc.operands.len == 0 && store.op == .store && store.atomic_ord == .not_atomic
		&& store.operands.len == 2 && store.operands[0] == id && store.operands[1] == ids[i + 1]
		&& g.m.type_store.types[slot.typ].elem_type == typ && g.m.type_align(typ) <= 16
}

// copy_home selects a direct copy only when a single consumer sees the
// original bytes. Stop at calls, stores, atomics and any other unknown effect.
fn (g &Gen) copy_home(id int, ids []ssa.ValueID, start int, end int) ?int {
	load := g.m.instrs[g.m.values[id].index]
	src := g.m.values[load.operands[0]]
	user := g.m.values[ids[end]]
	if user.kind != .instruction || src.kind == .string_literal { return none }
	consumer := g.m.instrs[user.index]
	if consumer.op == .store && end == start + 2 && g.initializes_local(id, ids, start) {
		return init_copy_home
	}
	if consumer.op == .ret && end == start + 1 && load.typ == g.cur_func_ret_type
		&& load.atomic_ord == .not_atomic && !g.is_string_struct_type(load.typ) {
		size := g.m.type_size(load.typ)
		if size <= 256 && size % 8 == 0 { return folded_copy_home }
	}
	if consumer.op == .store && end == start + 1 && consumer.operands.len == 2
		&& consumer.operands[0] == id && consumer.operands[1] != id {
		size := g.m.type_size(load.typ)
		if size <= 256 && size % 8 == 0 { return folded_copy_home }
	}
	// A complete pair can load directly into the outgoing registers.
	// Keep the specialized string and SIMD argument paths slot-based.
	size := g.m.type_size(load.typ)
	if src.kind !in [.instruction, .argument, .global] || g.ptr_elem_type(load.operands[0]) != load.typ
		|| g.m.type_align(load.typ) > 16 || load.atomic_ord != .not_atomic {
		return none
	}
	local := src.kind == .instruction && g.m.instrs[src.index].op == .alloca
	if !local && (size % 8 != 0 || (src.kind == .global && size != 16)
		|| (size == 16 && g.is_string_struct_type(load.typ))) {
		return none
	}
	if consumer.op == .call && consumer.operands.len > 1 && id in consumer.operands[1..] {
		ref := g.m.values[consumer.operands[0]]
		if ref.kind != .func_ref || ref.index < 0 || ref.index >= g.m.funcs.len
			|| g.m.funcs[ref.index].is_c_extern {
			return none
		}
		if !local && size == 16 {
			if _ := simd_intrinsic_op(ref.name) { return none }
		}
	} else if consumer.op != .ret || !local {
		return none
	}
	for i in start + 1 .. end {
		v := g.m.values[ids[i]]
		if v.kind != .instruction { return none }
		op := g.m.instrs[v.index]
		if op.atomic_ord != .not_atomic || op.op !in [.alloca, .load, .get_element_ptr, .bitcast,
			.trunc, .sext, .zext, .inline_string_init, .add, .sub, .mul, .shl, .lshr, .ashr, .and_,
			.or_, .xor] || id in op.operands {
			return none
		}
	}
	return if local { local_copy_home } else { indirect_arg_home }
}

fn (g &Gen) single_pointer_def(id int, use_pos int) ?ssa.Instruction {
	index := g.regalloc_interval_index(id)
	if index < 0 || g.ra_list[index].uses != 1 || g.ra_list[index].crosses
		|| g.ra_list[index].start != use_pos - 1 || g.m.values[id].kind != .instruction {
		return none
	}
	instr := g.m.instrs[g.m.values[id].index]
	if g.m.type_store.types[instr.typ].kind != .ptr_t { return none }
	return instr
}

// A single-use field or array address feeding a forwarded pair can use
// LDP's signed, scaled offset. Keep the base live until the actual load.
fn (mut g Gen) fold_pair_address(iv LiveInterval, outgoing bool) {
	src := g.m.instrs[g.m.values[iv.value].index].operands[0]
	mut addr := g.single_pointer_def(src, iv.start) or { return }
	// Array indexing may cast a byte pointer to the element pointer type.
	mut ptr := src
	if addr.op == .bitcast && addr.operands.len == 1 {
		ptr = addr.operands[0]
		addr = g.single_pointer_def(ptr, iv.start - 1) or { return }
	}
	if addr.op !in [.get_element_ptr, .add] || addr.operands.len != 2 { return }
	field := g.m.values[addr.operands[1]]
	if field.kind != .constant || g.is_float_type(field.typ) { return }
	offset := parse_arm64_int(field.name)
	if offset < -512 || offset >= 512 || offset % 8 != 0 { return }
	base := addr.operands[0]
	value := g.m.values[base]
	if value.kind == .argument {
		// Earlier argument moves can overwrite an incoming register.
		if outgoing && (value.index < 0 || value.index >= g.param_uses.len
			|| !g.param_uses[value.index].needs_slot) {
			return
		}
	} else if value.kind != .global && !(value.kind == .instruction && g.m.instrs[value.index].op == .alloca) {
		bi := g.regalloc_interval_index(base)
		if bi < 0 || !g.regalloc_scalar(base) { return }
		// copy_home already ruled out clobbers before the consumer.
		g.ra_list[bi].end = arm64_max_int(g.ra_list[bi].end, iv.end)
	}
	if ptr != src { g.regalloc_assign_home(ptr, folded_address_home, 0) }
	g.regalloc_assign_home(src, folded_address_home, 0)
}

// can_fold_address requires a scaled unsigned offset and a scalar access.
// Forwarded pairs are handled separately once the copy is resolved.
fn (g &Gen) can_fold_address(id int, consumer ssa.Instruction) bool {
	value := g.m.values[id]
	if value.kind != .instruction {
		return false
	}
	addr := g.m.instrs[value.index]
	if addr.op != .get_element_ptr || addr.operands.len != 2 {
		return false
	}
	index := g.m.values[addr.operands[1]]
	if index.kind != .constant || g.is_float_type(index.typ) { return false }
	offset := parse_arm64_int(index.name)
	mut typ := consumer.typ
	if consumer.op == .store {
		src := g.m.values[consumer.operands[0]]
		if src.kind == .string_literal || g.is_aggregate_type(src.typ) {
			return false
		}
		typ = g.ptr_elem_type(id)
	}
	size := g.m.type_size(typ)
	// LDR and STR scale the unsigned 12-bit displacement by access width.
	return size in [1, 2, 4, 8] && offset >= 0 && offset < 4096 * size && offset % size == 0
}

// regalloc_scan_operands extends the intervals of an instruction's operands to
// `pos` and records the blocks that use a value outside its own block.
fn (mut g Gen) regalloc_scan_operands(instr ssa.Instruction, pos int, bi int, incoming_live bool) {
	if g.is_dead_copy(instr) {
		return
	}
	for i, operand_id in instr.operands {
		operand := int(operand_id)
		if !regalloc_operand_is_value(instr.op, i) || (instr.op == .assign && i == 0) {
			continue
		}
		index := g.regalloc_interval_index(operand)
		if index < 0 {
			if g.value_home_reg(operand) == literal_home && !(instr.op == .call && i > 0)
				&& !(instr.op == .assign && i == 1 && g.m.values[instr.operands[0]].typ == g.m.values[operand].typ)
				&& !(instr.op == .store && i == 0 && instr.operands.len == 2
					&& g.aggregate_store_size(instr.operands[1], g.m.values[operand].typ) == 24)
				&& !(instr.op == .ret && g.m.values[operand].typ == g.cur_func_ret_type
					&& g.is_large_struct_type(g.cur_func_ret_type)) {
				g.value_homes[operand - g.slot_value_base] = 0
			}
			if g.param_uses.len > 0 && operand > 0 && operand < g.m.values.len {
				arg := g.m.values[operand]
				if arg.kind == .argument && arg.index >= 0 && arg.index < g.param_uses.len {
					g.param_uses[arg.index].count++
					// A field cannot share the parameter spill like a whole
					// local can. Read the incoming register directly if still live.
					if instr.op == .store && i == 0 && instr.operands.len == 2
						&& !g.is_local_field(instr.operands[1]) {
						g.param_uses[arg.index].stored = true
					}
					if !incoming_live || instr.op == .phi || g.param_uses[arg.index].stored {
						g.param_uses[arg.index].needs_slot = true
					}
				}
			}
			continue
		}
		g.ra_list[index].uses++
		if g.ra_list[index].folded_home == lookup_key_home { continue }
		address_use := (instr.op == .load && i == 0) || (instr.op == .store && i == 1
			&& instr.operands[0] != operand_id)
		if address_use && !incoming_live { g.ra_list[index].after_clobber = true }
		if g.ra_list[index].folded_home == folded_address_home
			&& (!address_use || !g.can_fold_address(operand, instr)) {
			g.ra_list[index].folded_home = 0
		}
		if g.ra_list[index].folded_home !in [folded_copy_home, return_buffer_home] && g.ra_list[index].start == pos - 1
			&& instr.op in [.br, .ret, .load, .store, .get_element_ptr, .bitcast, .trunc, .zext,
				.sext, .add, .sub, .and_, .or_, .xor, .eq, .ne, .lt, .gt, .le, .ge, .ult, .ugt,
				.ule, .uge, .assign] {
			value := g.m.values[operand]
			if value.kind == .instruction && !g.is_float_type(value.typ)
				&& (instr.op == .ret || (g.m.instrs[value.index].op in [.call, .call_indirect]
					&& !g.call_is_inline(g.m.instrs[value.index]))) {
				// Leave converted call results available to coalesce_copies so
				// CSET and narrow extensions can write the phi register directly.
				if instr.op != .assign || (!g.is_bool_type(value.typ) && g.narrow_int_width(value.typ) == 0) {
					g.ra_list[index].folded_home = 1
				}
			}
		}
		if instr.op == .br || (instr.op == .select && i == 0 && g.scalar_select(instr)
			&& operand_id != instr.operands[1] && operand_id != instr.operands[2]) {
			g.ra_list[index].branch_use = true
		} else if g.ra_list[index].uses == 1 && address_use {
			if g.can_fold_address(operand, instr) {
				g.ra_list[index].folded_home = folded_address_home
			}
		} else if i == 0 && instr.op in [.eq, .ne] && g.ra_list[index].start == pos - 1
			&& g.is_zero_const(instr.operands[1]) {
			value := g.m.values[operand]
			if value.kind == .instruction && g.can_test_mask(g.m.instrs[value.index]) {
				g.ra_list[index].folded_home = flags_home_base + int(cond_ne)
			}
		} else if instr.op in [.zext, .sext] && g.ra_list[index].start == pos - 1 {
			src := g.m.values[operand]
			if src.kind == .instruction && g.m.instrs[src.index].op == .load
				&& g.narrow_int_width(src.typ) != 0
				&& g.m.instrs[src.index].operands.len == 1 {
				g.ra_list[index].folded_home = extended_load_home
			}
		} else if instr.op in [.add, .sub, .and_, .or_, .xor] && g.ra_list[index].start == pos - 1
			&& instr.operands[0] != instr.operands[1] && (i == 1 || instr.op != .sub)
			&& !g.is_float_type(instr.typ) {
			// Narrow results must wrap before a wider operation reads them.
			value := g.m.values[operand]
			if value.kind == .instruction {
				producer := g.m.instrs[value.index]
				typ := g.m.type_store.types[value.typ]
				// Narrow right shifts already use X registers without wrapping.
				// Keep their width-specific limit on the immediate count.
				if typ.kind == .int_t && typ.width in [8, 16, 32]
					&& producer.op in [.lshr, .ashr] && producer.operands.len == 2
					&& instr.op in [.and_, .or_, .xor]
					&& g.m.values[instr.operands[1 - i]].kind != .constant
					&& (g.unsigned_imm12(producer.operands[1]) or { 64 }) < u32(typ.width) {
					g.ra_list[index].folded_home = folded_product_home
				} else if typ.kind == .int_t && typ.width == 64 && producer.operands.len == 2
					&& ((producer.op == .mul && instr.op == .add && i == 1)
						|| (producer.op in [.shl, .lshr, .ashr]
							&& (g.unsigned_imm12(producer.operands[1]) or { 64 }) < 64
							&& (i == 1 || g.m.values[instr.operands[1]].kind != .constant
								|| (instr.op == .and_ && g.extract_width(producer, instr.operands[1]) > 0)))) {
					g.ra_list[index].folded_home = folded_product_home
				}
			}
		}
		if instr.op == .phi {
			// Used on the incoming edge, at the end of the predecessor.
			pred := g.regalloc_block_index(int(instr.operands[i + 1]))
			if pred >= 0 {
				g.ra_list[index].end = arm64_max_int(g.ra_list[index].end, g.ra_block_last[pred])
				g.regalloc_mark_crossing(index)
				g.regalloc_add_use(index, pred, g.ra_block_last[pred])
			}
			continue
		}
		g.ra_list[index].end = arm64_max_int(g.ra_list[index].end, pos)
		if g.ra_def_heads[index] != 0 || g.ra_value_block[operand - g.slot_value_base] != bi {
			g.regalloc_mark_crossing(index)
			g.regalloc_add_use(index, bi, pos)
		}
	}
}

@[inline]
fn (mut g Gen) regalloc_add_use(index int, bi int, pos int) {
	g.ra_links << RaLink{
		pos:   pos
		next:  g.ra_use_heads[index]
		block: bi
	}
	g.ra_use_heads[index] = g.ra_links.len
}

fn (mut g Gen) ensure_regalloc_tables(func &ssa.Function) {
	if g.value_homes.len < g.slot_value_count {
		new_len := arm64_max_int(g.slot_value_count, arm64_max_int(64, g.value_homes.len * 2))
		free_zeroed_table(g.value_homes.data, g.value_homes.len * 1)
		free_zeroed_table(g.ra_interval.data, g.ra_interval.len * int(sizeof(int)))
		free_zeroed_table(g.ra_value_block.data, g.ra_value_block.len * int(sizeof(int)))
		free_zeroed_table(g.copy_heads.data, g.copy_heads.len * int(sizeof(int)))
		g.value_homes = zeroed_u8_table(new_len)
		g.ra_interval = zeroed_int_table(new_len)
		g.ra_value_block = zeroed_int_table(new_len)
		g.copy_heads = zeroed_int_table(new_len)
	}
	if g.ra_block_index.len < g.block_offset_count {
		new_len := arm64_max_int(g.block_offset_count, arm64_max_int(16, g.ra_block_index.len * 2))
		free_zeroed_table(g.ra_block_index.data, g.ra_block_index.len * int(sizeof(int)))
		g.ra_block_index = zeroed_int_table(new_len)
	}
	if g.ra_block_first.len < func.blocks.len {
		new_len := arm64_max_int(func.blocks.len, arm64_max_int(16, g.ra_block_first.len * 2))
		g.ra_block_first = []int{len: new_len}
		g.ra_block_last = []int{len: new_len}
		g.ra_incoming_end = []int{len: new_len}
		g.ra_clobber_start = []int{len: new_len + 1}
		g.ra_pred_start = []int{len: new_len + 1}
		g.ra_live_stamp = []int{len: new_len}
		g.ra_def_stamp = []int{len: new_len}
	}
}

fn (mut g Gen) reset_regalloc_tables(func &ssa.Function) {
	for blk_id in func.blocks {
		g.ra_block_index[int(blk_id) - g.block_offset_base] = 0
	}
}

// regalloc_operand_is_value says whether operand `index` of an instruction is a
// value, as opposed to a block.
fn regalloc_operand_is_value(op ssa.OpCode, index int) bool {
	return match op {
		.br { index == 0 }
		.jmp { false }
		.phi { index % 2 == 0 }
		else { true }
	}
}

// regalloc_build_predecessors records the predecessors of every block of the
// function, by position, as one flat array indexed by ra_pred_start.
fn (mut g Gen) regalloc_build_predecessors(func &ssa.Function) {
	nblocks := func.blocks.len
	for i in 0 .. nblocks + 1 {
		g.ra_pred_start[i] = 0
	}
	for blk_id in func.blocks {
		first, second := g.regalloc_successors(blk_id)
		g.regalloc_count_edge(first)
		g.regalloc_count_edge(second)
	}
	for i in 0 .. nblocks {
		g.ra_pred_start[i + 1] += g.ra_pred_start[i]
	}
	edges := g.ra_pred_start[nblocks]
	if g.ra_preds.len < edges {
		g.ra_preds = []int{len: arm64_max_int(edges, g.ra_preds.len * 2)}
	}
	for bi := nblocks - 1; bi >= 0; bi-- {
		first, second := g.regalloc_successors(func.blocks[bi])
		g.regalloc_add_edge(first, bi)
		g.regalloc_add_edge(second, bi)
	}
	// The fill walked every start back by its own count; restore the bounds.
	for i in 0 .. nblocks {
		g.ra_pred_start[i] = g.ra_pred_start[i + 1]
	}
	g.ra_pred_start[nblocks] = edges
}

fn (mut g Gen) regalloc_count_edge(succ int) {
	si := if succ >= 0 { g.regalloc_block_index(succ) } else { -1 }
	if si >= 0 {
		g.ra_pred_start[si + 1]++
	}
}

fn (mut g Gen) regalloc_add_edge(succ int, pred int) {
	si := if succ >= 0 { g.regalloc_block_index(succ) } else { -1 }
	if si >= 0 {
		g.ra_pred_start[si + 1]--
		g.ra_preds[g.ra_pred_start[si + 1]] = pred
	}
}

// A parameter can stay in its incoming register until the first clobber
// on any path. Propagate clobbers to successors, including loop backedges.
fn (mut g Gen) mark_clobbered_entries(func &ssa.Function) {
	g.ra_worklist.clear()
	for bi in 0 .. func.blocks.len {
		if g.ra_clobber_start[bi] != g.ra_clobber_start[bi + 1] {
			g.ra_worklist << bi
		}
	}
	for g.ra_worklist.len > 0 {
		bi := g.ra_worklist.pop()
		left, right := g.regalloc_successors(func.blocks[bi])
		for successor in [left, right] {
			if successor < 0 { continue }
			target := g.regalloc_block_index(successor)
			if target < 0 || g.ra_live_stamp[target] == g.ra_stamp { continue }
			g.ra_live_stamp[target] = g.ra_stamp
			if g.ra_clobber_start[target] == g.ra_clobber_start[target + 1] {
				g.ra_worklist << target
			}
		}
	}
}

fn (g &Gen) clobber_after(bi int, pos int) bool {
	end := g.ra_clobber_start[bi + 1]
	return g.ra_clobber_start[bi] < end && g.ra_clobbers[end - 1] > 2 * pos
}

// extend_cross_block_intervals widens the interval of each value used outside
// its defining block over every block it is live through, loops included.
//
// Liveness is computed one value at a time, walking backward from its uses until
// its definitions, like the path exploration of Go's
// StackAllocState.computeLive (cmd/compile/internal/ssa/stackalloc.go). The work
// is proportional to the blocks each value is live in. Dense bitsets over all
// values and blocks, iterated to a fixed point, took most of the generator's
// time once inlining made functions large.
//
// A block is live-in for a value when it uses it, or when a successor is live-in
// and the block does not define the value. A block is live-out when a successor
// is live-in.
fn (mut g Gen) extend_cross_block_intervals(func &ssa.Function) {
	g.regalloc_build_predecessors(func)
	for index in g.ra_crossing {
		mut use_link := g.ra_use_heads[index]
		if use_link == 0 {
			continue
		}
		g.ra_stamp++
		stamp := g.ra_stamp
		// A call on a disjoint branch does not interfere. Check the suffix
		// after each definition, the prefix through each use and every
		// intervening live block. The interval still reserves its register
		// throughout the entire layout range.
		mut clobber_free := true
		mut def_link := g.ra_def_heads[index]
		if def_link == 0 {
			bi := g.ra_value_block[g.ra_list[index].value - g.slot_value_base]
			g.ra_def_stamp[bi] = stamp
			clobber_free = !g.clobber_after(bi, g.ra_list[index].start)
		}
		for def_link != 0 {
			link := g.ra_links[def_link - 1]
			g.ra_def_stamp[link.block] = stamp
			if g.clobber_after(link.block, link.pos) { clobber_free = false }
			def_link = link.next
		}
		g.ra_worklist.clear()
		for use_link != 0 {
			link := g.ra_links[use_link - 1]
			first := g.ra_clobber_start[link.block]
			if first < g.ra_clobber_start[link.block + 1] && g.ra_clobbers[first] < 2 * link.pos {
				clobber_free = false
			}
			if g.ra_live_stamp[link.block] != stamp {
				g.ra_live_stamp[link.block] = stamp
				g.ra_worklist << link.block
			}
			use_link = link.next
		}
		mut start := g.ra_list[index].start
		mut end := g.ra_list[index].end
		for g.ra_worklist.len > 0 {
			bi := g.ra_worklist.pop()
			start = arm64_min_int(start, g.ra_block_first[bi])
			end = arm64_max_int(end, g.ra_block_last[bi])
			for pred_at in g.ra_pred_start[bi] .. g.ra_pred_start[bi + 1] {
				pred := g.ra_preds[pred_at]
				end = arm64_max_int(end, g.ra_block_last[pred])
				if g.ra_def_stamp[pred] != stamp && g.ra_clobber_start[pred] != g.ra_clobber_start[pred + 1] {
					clobber_free = false
				}
				if g.ra_live_stamp[pred] != stamp && g.ra_def_stamp[pred] != stamp {
					g.ra_live_stamp[pred] = stamp
					g.ra_worklist << pred
				}
			}
		}
		g.ra_list[index].clobber_free = clobber_free
		g.ra_list[index].start = start
		g.ra_list[index].end = end
	}
}

// regalloc_loop_depths returns the loop nesting depth of every block by
// position. A CFG edge whose target is not after its source in layout order is
// treated as a loop back edge; the edge's natural loop (its header and every
// block that reaches the predecessor without passing through the header) gets
// +1, capped at 4. The reverse predecessor walk has a small step budget so an
// unusual CFG cannot make allocation quadratic.
fn (g &Gen) regalloc_loop_depths(func &ssa.Function) []int {
	nblocks := func.blocks.len
	mut depths := []int{len: nblocks}
	if nblocks <= 1 {
		return depths
	}
	g.regalloc_build_predecessors(func)
	mut visited := []int{len: nblocks}
	mut stamp := 0
	mut budget := 16 * nblocks
	for pred in 0 .. nblocks {
		if budget <= 0 {
			break
		}
		mut left, mut right := g.regalloc_successors(func.blocks[pred])
		if right == left {
			right = -1
		}
		for succ_id in [left, right] {
			if succ_id < 0 || budget <= 0 {
				continue
			}
			header := g.regalloc_block_index(succ_id)
			if header < 0 || header > pred {
				continue
			}
			stamp++
			visited[header] = stamp
			mut work := [header]
			if pred != header {
				visited[pred] = stamp
				work << pred
			}
			for work.len > 0 && budget > 0 {
				budget--
				bi := work.pop()
				if depths[bi] < 4 {
					depths[bi]++
				}
				if bi == header {
					continue
				}
				for pred_at in g.ra_pred_start[bi] .. g.ra_pred_start[bi + 1] {
					p := g.ra_preds[pred_at]
					if visited[p] != stamp {
						visited[p] = stamp
						work << p
					}
				}
			}
		}
	}
	return depths
}

// regalloc_use_weight returns the relative cost of one use at loop `depth`.
@[inline]
fn regalloc_use_weight(depth int) int {
	return 1 + 2 * arm64_min_int(depth, 3)
}

// regalloc_weight_loop_intervals sets each interval's spill cost by adding up
// the weights of its uses. Cross-block and phi uses have recorded use links;
// the remaining uses are in the defining block.
fn (mut g Gen) regalloc_weight_loop_intervals(depths []int) {
	for i in 0 .. g.ra_list.len {
		iv := g.ra_list[i]
		mut cost := 0
		mut linked := 0
		mut link := g.ra_use_heads[i]
		for link != 0 {
			use := g.ra_links[link - 1]
			depth := if use.block >= 0 && use.block < depths.len { depths[use.block] } else { 0 }
			cost += regalloc_use_weight(depth)
			linked++
			link = use.next
		}
		local_uses := iv.uses - linked
		if local_uses > 0 {
			bi := g.ra_value_block[iv.value - g.slot_value_base]
			depth := if bi >= 0 && bi < depths.len { depths[bi] } else { 0 }
			cost += local_uses * regalloc_use_weight(depth)
		}
		g.ra_list[i].spill_cost = cost
	}
}

// regalloc_assign_home makes `reg` the home of a value.
@[inline]
fn (mut g Gen) regalloc_assign_home(val_id int, reg int, home_base int) {
	index := val_id - g.slot_value_base
	g.value_homes[index] = u8(reg + home_base)
	g.value_home_ids << index
}

// iv_spill_cost returns the eviction cost of `iv`, falling back to its use
// count when no loop-weighted cost was computed.
@[inline]
fn iv_spill_cost(iv LiveInterval) int {
	return if iv.spill_cost > 0 { iv.spill_cost } else { iv.uses }
}

// linear_scan hands out x19-x28 by interval start, evicting the interval with
// the lowest spill cost first (loop-weighted when available). Constant
// rematerialization on eviction is intentionally skipped: SSA constants
// already materialize at each use in load_val and have no interval to evict,
// while recomputing an instruction-defined constant at its uses would need a
// new home handled by the generator, outside this pass.
fn (mut g Gen) linear_scan(intervals []LiveInterval, first_reg int, last_reg int, home_base int) int {
	mut scan := ssa.new_register_scan(last_reg - first_reg + 1)
	mut highest := 0
	for iv in intervals {
		slot, victim := scan.allocate(iv.value, iv.start, iv.end, iv_spill_cost(iv))
		if slot < 0 {
			continue
		}
		if victim >= 0 {
			if g.regalloc_stats_enabled {
				g.regalloc_stats[g.cur_func_index].evictions++
			}
			g.value_homes[victim - g.slot_value_base] = 0
		}
		reg := first_reg + slot
		g.regalloc_assign_home(iv.value, reg, home_base)
		highest = arm64_max_int(highest, reg)
	}
	if highest == 0 {
		return 0
	}
	return (highest - first_reg) / 2 + 1
}

// retarget_last_instruction makes the instruction that just computed scratch
// register `from` write `to` instead, so a result lands in its home register
// without a move. Only instructions of the current SSA instruction are touched:
// shapes whose bits 0-4 are a destination register.
fn (mut g Gen) retarget_last_instruction(from int, to int) bool {
	last := g.text_words.len - 1
	if last < g.current_instr_start || last < 0 {
		return false
	}
	word := g.text_words[last]
	if word & 0x1f != u32(from) || !instruction_writes_rd(word) {
		return false
	}
	g.text_words[last] = (word & 0xffffffe0) | u32(to)
	return true
}

// instruction_writes_rd covers the data-processing and load encodings the
// generator emits for results.
fn instruction_writes_rd(word u32) bool {
	top := word >> 24
	return match top {
		// add, sub, and, orr, eor, mul, variable shifts, div, csel/cset,
		// sign and zero extends
		0x8b, 0xcb, 0x0b, 0x4b, 0x8a, 0xaa, 0xca, 0x9b, 0x1b, 0x9a, 0x93, 0x53, 0xd3, 0x91, 0xd1,
		0x11, 0x51 {
			true
		}
		// MVN Wd, Wm (ORN Wd, WZR, Wm).
		0x2a { word & 0xffe0ffe0 == 0x2a2003e0 }
		// MOVZ and MOVN define all bits. MOVK (0xf2) needs its original destination.
		0x92, 0xb2, 0xd2 { true }
		// CLZ Wd/Wn or Xd/Xn and FMOV Wd, Sn finish scalar bit counts.
		0x5a, 0xda { word & 0x7ffffc00 == 0x5ac01000 }
		0x1e { word & 0xfffffc00 == 0x1e260000 }
		// LDR Wt, LDR Xt and LDRSW Xt literals
		0x18, 0x58, 0x98 { true }
		// LDAR writes its low five-bit destination.
		0x08, 0x48, 0x88, 0xc8 { word & 0x3ffffc00 == 0x08dffc00 }
		// ldr x, w, h, b (unsigned offset)
		0xf9 { word & (1 << 22) != 0 }
		// Integer register-offset loads and unscaled loads, excluding
		// writeback and prefetch encodings.
		0xf8, 0xb8, 0x78, 0x38 {
			opc := (word >> 22) & 3
			(word & 0x00200c00) in [u32(0), 0x00200800] && opc != 0 && (top != 0xf8 || opc == 1)
		}
		// Include sign-extending loads. Only opc=00 is a store here.
		0xb9, 0x79, 0x39 { word & (3 << 22) != 0 }
		else { false }
	}
}

// gen_float_binop_in_registers computes an f64 operation directly on the home
// registers of its operands and result. A float without a home, or an f32
// operand widened by the operation, takes the general path.
fn (mut g Gen) gen_float_binop_in_registers(fop ssa.OpCode, lhs_id int, rhs_id int, val_id int) bool {
	result_home := g.value_home_reg(val_id)
	if !is_float_home(result_home) || g.is_f32_type(g.m.values[lhs_id].typ)
		|| g.is_f32_type(g.m.values[rhs_id].typ) {
		return false
	}
	lhs_home := g.value_home_reg(lhs_id)
	rhs_home := g.value_home_reg(rhs_id)
	lhs_scratch, rhs_scratch := float_operand_regs(lhs_id, rhs_id)
	lhs_reg := if is_float_home(lhs_home) { float_home_reg(lhs_home) } else { lhs_scratch }
	rhs_reg := if is_float_home(rhs_home) { float_home_reg(rhs_home) } else { rhs_scratch }
	if !is_float_home(lhs_home) {
		g.load_float_operand(lhs_id, lhs_scratch)
	}
	if !is_float_home(rhs_home) && rhs_scratch != lhs_scratch {
		g.load_float_operand(rhs_id, rhs_scratch)
	}
	dest := float_home_reg(result_home)
	g.emit32(match fop {
		.fadd { asm_fadd_d(dest, lhs_reg, rhs_reg) }
		.fsub { asm_fsub_d(dest, lhs_reg, rhs_reg) }
		.fmul { asm_fmul_d(dest, lhs_reg, rhs_reg) }
		else { asm_fdiv_d(dest, lhs_reg, rhs_reg) }
	})
	return true
}

// If the lowest saved pair sits at SP, its store and load can adjust SP
// for the entire frame. Up to five integer pairs fit both signed offsets.
fn (g &Gen) pair_allocates_frame() bool {
	return g.saved_callee_pairs > 0 && g.stack_size == g.saved_callee_pairs * 16
}

// Keep the FP-relative locations required by frame-mode compact unwinding.
fn (mut g Gen) emit_save_callee_pairs() {
	pairs := g.saved_callee_pairs
	mut count := pairs
	if g.pair_allocates_frame() {
		count--
		g.emit32(asm_stp_pair_pre(Reg(20 + 2 * count), Reg(19 + 2 * count), i32(2 * pairs)))
	} else {
		g.emit_frame_allocation(g.stack_size)
	}
	for i in 0 .. count {
		g.emit32(asm_stp_offset(Reg(20 + 2 * i), Reg(19 + 2 * i), fp, i32(-2 * (i + 1))))
	}
	for i in 0 .. g.saved_float_pairs {
		g.emit32(asm_stp_d_offset(9 + 2 * i, 8 + 2 * i, fp, i32(-2 * (pairs + i + 1))))
	}
}

fn (mut g Gen) emit_restore_callee_pairs() {
	pairs := g.saved_callee_pairs
	post := g.pair_allocates_frame()
	count := pairs - int(post)
	for i in 0 .. count {
		g.emit32(asm_ldp_offset(Reg(20 + 2 * i), Reg(19 + 2 * i), fp, i32(-2 * (i + 1))))
	}
	for i in 0 .. g.saved_float_pairs {
		g.emit32(asm_ldp_d_offset(9 + 2 * i, 8 + 2 * i, fp, i32(-2 * (pairs + i + 1))))
	}
	if post {
		g.emit32(asm_ldp_pair_post(Reg(20 + 2 * count), Reg(19 + 2 * count), i32(2 * pairs)))
	} else if g.stack_size >= 4096 {
		// FP still points at the saved frame record. MOV SP, FP avoids
		// materializing the frame size on each return path.
		g.emit32(asm_add_imm(sp, fp, 0))
	} else if g.stack_size > 0 {
		g.emit_add_sp(g.stack_size)
	}
}

// emit_function_return is the epilogue of every return path.
fn (mut g Gen) emit_function_return() {
	g.emit_restore_callee_pairs()
	if !g.frameless { g.emit32(asm_ldp_fp_lr_post()) }
	g.emit32(asm_ret())
}
