module arm64

import math.bits as mathbits
import v.ssa

// Gen stores state for ARM64 code generation.
pub struct Gen {
mut:
	live_sparse       bool
	live_session      LiveLayout
	live_reuse        []bool
	live_local        []bool
	live_entries      []int
	live_functions    []int
	m                 &ssa.Module  = unsafe { nil }
	macho             &MachOObject = unsafe { nil }
	text_words        []u32
	fallthrough_block int = -1
	// The loop-continuing successor of each rotated loop test.
	rotated_body        map[int]int
	stack_offsets       []i32
	alloca_offsets      []i32
	alloca_sizes        []i32
	alloca_alignments   []i32
	slot_value_indices  []int
	slot_value_base     int
	slot_value_count    int
	stack_size          int
	literal_slot_base   int
	saved_callee_pairs  int
	frameless           bool
	saved_float_pairs   int
	current_instr_start int
	last_spill_end      int
	last_extension      int
	value_homes         []u8
	value_home_ids      []int
	// Register allocation tables, reused across functions (see regalloc.v).
	ra_interval      []int
	param_uses       []ParamUse
	ra_value_block   []int
	ra_block_index   []int
	ra_block_first   []int
	ra_block_last    []int
	ra_incoming_end  []int
	ra_pred_start    []int
	ra_preds         []int
	ra_live_stamp    []int
	ra_def_stamp     []int
	ra_loop_weight   []int
	ra_stamp         int
	ra_list          []LiveInterval
	ra_live          []LiveInterval
	ra_clobbers      []int
	ra_clobber_start []int
	ra_integers      []LiveInterval
	ra_floats        []LiveInterval
	ra_crossing      []int
	ra_use_heads     []int
	ra_def_heads     []int
	ra_links         []RaLink
	ra_worklist      []int
	copy_heads       []int
	copy_dest_ids    []int
	copy_links       []CopyLink
	has_phi_copies   bool
	// Register allocation statistics, collected with -show-regalloc-stats.
	regalloc_stats_enabled  bool
	regalloc_stats_detailed bool
	regalloc_stats          []RegallocStats
	cur_func_index          int
	transient_stack_size    int
	block_offsets           []i32
	block_offset_indices    []int
	block_offset_base       int
	block_offset_count      int
	pending_jmps            []PendingJmp
	long_branches           bool
	wide_bit_tests          bool
	collect_literals        bool
	literal_uses            []LiteralUse
	fn_offsets              map[string]int
	string_cache            map[string]int // string content -> its symbol
	chunk_strings           []string       // contents, in the order of their symbols
	global_index            map[string]int
	global_index_ready      bool
	cur_func_ret_type       ssa.TypeID
	cur_func_void           bool
	cur_func_sret_offset    int
	cur_func_sret_reg       int
	// export_entries holds the C names whose C-convention entry
	// gen_export_entries emitted (see export_abi.v).
	export_entries map[string]bool
pub mut:
	// Emit dispatch entries for macOS ARM64 live builds.
	live_image bool
	// The running host fixes the order of import veneers for every patch.
	live_host_imports []string
	// prune_unused emits only the functions reachable from main and exports
	// (freestanding objects register helpers the program may never call).
	prune_unused bool
	// Enable private register entries for direct calls in a closed executable.
	descriptor_args bool
	// Use 32-bit literal loads for constants that otherwise take two moves.
	pool_word_constants bool
	// freestanding links the program's own runtime definitions of libc-named
	// symbols (see Linker.freestanding).
	freestanding bool
	// gc_runtime sends libc allocation and thread calls to the Boehm helpers
	// (see arm64_gc_runtime_symbols); set when the collector is linked in.
	gc_runtime bool
}

// PendingJmp represents pending jmp data used by arm64.
struct PendingJmp {
	conditional bool
	text_pos    int
	block_id    int
}

struct Arm64HfaElement {
	typ    ssa.TypeID
	offset int
}

struct Arm64HfaLayout {
	elements []Arm64HfaElement
}

// new creates a Gen value for arm64.
pub fn Gen.new(m &ssa.Module) &Gen {
	return &Gen{
		m:                    m
		macho:                MachOObject.new()
		text_words:           []u32{}
		stack_offsets:        []i32{}
		alloca_offsets:       []i32{}
		alloca_sizes:         []i32{}
		alloca_alignments:    []i32{}
		slot_value_indices:   []int{}
		block_offsets:        []i32{}
		block_offset_indices: []int{}
		pending_jmps:         []PendingJmp{}
		fn_offsets:           map[string]int{}
		string_cache:         map[string]int{}
	}
}

// gen supports gen handling for Gen.
pub fn (mut g Gen) gen() {
	g.text_words = []u32{cap: g.m.instrs.len * arm64_words_per_instruction}
	g.gen_pre_pass()
	reachable := if g.prune_unused { g.reachable_functions() } else { []bool{} }
	for fi in 0 .. g.m.funcs.len {
		if reachable.len > 0 && !reachable[fi] {
			continue
		}
		g.gen_func(fi)
	}
	if g.regalloc_stats_enabled {
		g.print_regalloc_stats()
	}
	if g.live_reuse.len > 0 { g.emit_live_references() }
	g.export_entries = g.gen_export_entries()
	g.materialize_text()
	g.gen_post_pass()
}

fn (g &Gen) text_offset() int {
	return g.text_words.len * 4
}

fn (mut g Gen) materialize_text() {
	byte_len := g.text_offset()
	g.macho.text_data = []u8{len: byte_len}
	if byte_len > 0 {
		unsafe { vmemcpy(g.macho.text_data.data, g.text_words.data, byte_len) }
	}
}

// write_and_link writes and link output for arm64.
pub fn (mut g Gen) write_and_link(output string) {
	mut l := Linker.new(g.macho)
	l.freestanding = g.freestanding
	l.link(output, '_main')
}

// c_symbol_name returns the linker symbol for a call to `name`: the
// `@[c: 'symbol']` binding of a C extern, the collector's version of a libc
// allocation or thread function (see Gen.gc_runtime), or the name itself.
fn (g &Gen) c_symbol_name(name string, is_c_extern bool) string {
	if is_c_extern {
		if symbols := arm64_native_tls_symbols[name] {
			return if g.gc_runtime { symbols[1] } else { symbols[0] }
		}
		if symbol := g.m.c_extern_symbols[name] {
			return symbol
		}
		if g.gc_runtime {
			if symbol := arm64_gc_runtime_symbols[name] {
				return symbol
			}
		}
	}
	return name
}

// arm64_gc_runtime_symbols sends the generated runtime's libc allocation and
// thread calls to the Boehm helpers in vlib/builtin/gc_boehm_helpers.c, the
// way `#include <gc.h>` redirects them in C: blocks must come from the
// collector's heap, and threads must be registered with it.
const arm64_gc_runtime_symbols = {
	'malloc':          'v_native_gc_malloc'
	'calloc':          'v_native_gc_calloc'
	'realloc':         'v_native_gc_realloc'
	'free':            'v_native_gc_free'
	'aligned_alloc':   'v_native_gc_aligned_alloc'
	'posix_memalign':  'v_native_gc_posix_memalign'
	'pthread_create':  'v_gc_pthread_create'
	'pthread_join':    'v_gc_pthread_join'
	'pthread_detach':  'v_gc_pthread_detach'
	'pthread_cancel':  'v_gc_pthread_cancel'
	'pthread_exit':    'v_gc_pthread_exit'
	'pthread_sigmask': 'v_gc_pthread_sigmask'
	'dlopen':          'v_gc_dlopen'
}

// arm64_native_tls_symbols binds the allocator of the per-thread global slots
// (ssa/native_thread_local.v) to [libc, collector] symbols. With the collector,
// a slot is reachable only through its pthread key, which Boehm does not scan,
// so it must be an uncollectable block that the collector still scans.
const arm64_native_tls_symbols = {
	'v_native_tls_calloc': ['calloc', 'v_native_gc_tls_calloc']
	'v_native_tls_free':   ['free', 'v_native_gc_tls_free']
}

// text_exceeds_branch_range reports whether the code is too large for the `bl`
// relocations the built-in linker can resolve, which reach 128 MiB.
pub fn (g &Gen) text_exceeds_branch_range() bool {
	return g.text_offset() >= (1 << 27)
}

// write_object writes the generated code as a relocatable Mach-O object for
// the system linker (external linking).
pub fn (mut g Gen) write_object(output string) ! {
	mut exported := {
		'_main': true
	}
	for fn_name, cname in g.m.export_aliases {
		exported['_' + cname] = true
		exported['_' + fn_name] = cname == fn_name
	}
	if g.live_image {
		// The object keeps __text together (no MH_SUBSECTIONS_VIA_SYMBOLS).
		// The watcher can address every original body relative to its start.
		g.macho.add_symbol('_v_arm64_live_text', 0, true, 1)
		exported['_v_arm64_live_text'] = true
		// Keep the original V globals local even if they share a libc name.
		count := g.macho.symbols.len
		for i in 0 .. count {
			sym := g.macho.symbols[i]
			if sym.sect == 3 {
				name := '_v_arm64_live_data_${i}'
				g.macho.add_symbol(name, sym.value, true, 3)
				exported[name] = true
			}
		}
	}
	g.macho.write_object(output, MachOObjectOptions{
		freestanding: g.freestanding
		exported:     exported
	})!
}

// reset_value_slots updates reset value slots state for arm64.
fn (mut g Gen) reset_value_slots(func &ssa.Function) {
	// Keep intervals available through both emission passes. Clear their
	// indices before switching to the next function's value numbering.
	for iv in g.ra_list {
		g.ra_interval[iv.value - g.slot_value_base] = 0
	}
	g.ra_list.clear()
	for idx in g.slot_value_indices {
		g.stack_offsets[idx] = 0
		g.alloca_offsets[idx] = 0
		g.alloca_sizes[idx] = 0
		g.alloca_alignments[idx] = 0
	}
	g.slot_value_indices.clear()
	g.has_phi_copies = false
	mut min_id := g.m.values.len
	mut max_id := 0
	for _, val_id in func.params {
		min_id = arm64_min_int(min_id, int(val_id))
		max_id = arm64_max_int(max_id, int(val_id))
	}
	for blk_id in func.blocks {
		for val_id in g.m.blocks[blk_id].instrs {
			min_id = arm64_min_int(min_id, int(val_id))
			max_id = arm64_max_int(max_id, int(val_id))
			val := g.m.values[val_id]
			if val.kind == .instruction {
				instr := g.m.instrs[val.index]
				if instr.op == .assign && instr.operands.len > 0 {
					target := int(instr.operands[0])
					g.has_phi_copies = true
					min_id = arm64_min_int(min_id, target)
					max_id = arm64_max_int(max_id, target)
				}
			}
		}
	}
	if max_id <= 0 || min_id > max_id {
		g.slot_value_base = 0
		g.slot_value_count = 0
		return
	}
	g.slot_value_base = min_id
	g.slot_value_count = max_id - min_id + 1
	if g.stack_offsets.len < g.slot_value_count {
		new_len := arm64_max_int(g.slot_value_count, arm64_max_int(64, g.stack_offsets.len * 2))
		free_zeroed_table(g.stack_offsets.data, g.stack_offsets.len * 4)
		free_zeroed_table(g.alloca_offsets.data, g.alloca_offsets.len * 4)
		free_zeroed_table(g.alloca_sizes.data, g.alloca_sizes.len * 4)
		free_zeroed_table(g.alloca_alignments.data, g.alloca_alignments.len * 4)
		g.stack_offsets = zeroed_i32_table(new_len)
		g.alloca_offsets = zeroed_i32_table(new_len)
		g.alloca_sizes = zeroed_i32_table(new_len)
		g.alloca_alignments = zeroed_i32_table(new_len)
	}
}

fn (mut g Gen) reset_block_offsets(func &ssa.Function) {
	for idx in g.block_offset_indices {
		g.block_offsets[idx] = 0
	}
	g.block_offset_indices.clear()
	if func.blocks.len == 0 {
		g.block_offset_base = 0
		g.block_offset_count = 0
		return
	}
	mut min_id := int(func.blocks[0])
	mut max_id := min_id
	for blk_id in func.blocks[1..] {
		min_id = arm64_min_int(min_id, int(blk_id))
		max_id = arm64_max_int(max_id, int(blk_id))
	}
	g.block_offset_base = min_id
	g.block_offset_count = max_id - min_id + 1
	if g.block_offsets.len < g.block_offset_count {
		new_len := arm64_max_int(g.block_offset_count, arm64_max_int(16, g.block_offsets.len * 2))
		free_zeroed_table(g.block_offsets.data, g.block_offsets.len * 4)
		g.block_offsets = zeroed_i32_table(new_len)
	}
}

fn (g &Gen) value_slot_index(val_id int) ?int {
	idx := val_id - g.slot_value_base
	if idx >= 0 && idx < g.slot_value_count {
		return idx
	}
	return none
}

// set_stack_slot updates set stack slot state for arm64.
fn (mut g Gen) set_stack_slot(val_id int, off int) {
	idx := g.value_slot_index(val_id) or { return }
	if g.stack_offsets[idx] == 0 && g.alloca_offsets[idx] == 0 {
		g.slot_value_indices << idx
	}
	g.stack_offsets[idx] = i32(off)
}

// stack_slot supports stack slot handling for Gen.
fn (g &Gen) stack_slot(val_id int) ?int {
	idx := g.value_slot_index(val_id) or { return none }
	off := g.stack_offsets[idx]
	if off != 0 {
		return int(off)
	}
	return none
}

// set_alloca_slot updates set alloca slot state for arm64.
fn (mut g Gen) set_alloca_slot(val_id int, off int, size int, alignment int) {
	idx := g.value_slot_index(val_id) or { return }
	if g.stack_offsets[idx] == 0 && g.alloca_offsets[idx] == 0 {
		g.slot_value_indices << idx
	}
	g.alloca_offsets[idx] = i32(off)
	g.alloca_sizes[idx] = i32(size)
	g.alloca_alignments[idx] = i32(alignment)
}

// alloca_slot supports alloca slot handling for Gen.
fn (g &Gen) alloca_slot(val_id int) ?int {
	idx := g.value_slot_index(val_id) or { return none }
	off := g.alloca_offsets[idx]
	if off != 0 {
		return int(off)
	}
	return none
}

// alloca_byte_size supports alloca byte size handling for Gen.
fn (g &Gen) alloca_byte_size(val_id int) ?int {
	idx := g.value_slot_index(val_id) or { return none }
	size := g.alloca_sizes[idx]
	if size != 0 {
		return int(size)
	}
	return none
}

fn (g &Gen) alloca_alignment(val_id int) ?int {
	idx := g.value_slot_index(val_id) or { return none }
	alignment := g.alloca_alignments[idx]
	if alignment > 0 {
		return int(alignment)
	}
	return none
}

fn (mut g Gen) set_block_offset(blk_id int, offset int) {
	idx := blk_id - g.block_offset_base
	if idx < 0 || idx >= g.block_offset_count {
		return
	}
	if g.block_offsets[idx] == 0 {
		g.block_offset_indices << idx
	}
	g.block_offsets[idx] = i32(offset + 1)
}

fn (g &Gen) block_offset(blk_id int) ?int {
	idx := blk_id - g.block_offset_base
	if idx < 0 || idx >= g.block_offset_count {
		return none
	}
	encoded := g.block_offsets[idx]
	if encoded == 0 {
		return none
	}
	return int(encoded) - 1
}

fn arm64_min_int(a int, b int) int {
	return if a < b { a } else { b }
}

fn arm64_max_int(a int, b int) int {
	return if a > b { a } else { b }
}

// reachable_functions starts from main and exported functions, which linked C
// code can call, then follows function references in each reachable body.
fn (g &Gen) reachable_functions() []bool {
	mut reach := []bool{len: g.m.funcs.len}
	mut work := []int{}
	for i, f in g.m.funcs {
		if f.name == 'main' || f.name in g.m.export_aliases {
			reach[i] = true
			work << i
		}
	}
	for work.len > 0 {
		fi := work.pop()
		for bid in g.m.funcs[fi].blocks {
			for vid in g.m.blocks[bid].instrs {
				instr := g.m.instrs[g.m.values[vid].index]
				for op in instr.operands {
					if op <= 0 || op >= g.m.values.len {
						continue
					}
					v := g.m.values[op]
					if v.kind == .func_ref && v.index >= 0 && v.index < g.m.funcs.len
						&& !reach[v.index] {
						reach[v.index] = true
						work << v.index
					}
				}
			}
		}
	}
	return reach
}

// align_global_offset rounds a data offset up for the global's own alignment,
// at least eight bytes. A `u128` global needs sixteen when C reads it.
fn (g &Gen) align_global_offset(offset u64, global_index int) u64 {
	alignment := u64(if g.m.type_align(g.m.globals[global_index].typ) > 8 { 16 } else { 8 })
	return (offset + alignment - 1) & ~(alignment - 1)
}

const wyhash_secret_bytes = u64(32)

// gen_pre_pass emits pre pass output for arm64.
fn (mut g Gen) gen_pre_pass() {
	// `__wyp` comes first, so everything after it is zeros the object can keep
	// out of the file (see write_object).
	g.global_index_ready = true
	mut data_offset := wyhash_secret_bytes
	for gi in 0 .. g.m.globals.len {
		if g.m.globals[gi].name !in g.global_index {
			g.global_index[g.m.globals[gi].name] = gi
		}
		if g.m.globals[gi].linkage == .external {
			continue
		}
		data_offset = g.align_global_offset(data_offset, gi)
		g.macho.add_symbol('_' + g.m.globals[gi].name, data_offset, true, 3)
		size := g.m.type_size(g.m.globals[gi].typ)
		data_offset += u64(if size > 0 { size } else { 8 })
	}
}

// gen_post_pass emits post pass output for arm64.
fn (mut g Gen) gen_post_pass() {
	// `C._wyp` is a generated C constant that map hashing reads by name. It sits
	// at the start of the data, before the globals.
	g.macho.add_symbol('__wyp', 0, true, 3)
	secrets := [u64(0x2d358dccaa6c78a5), u64(0x8bb84b93962eacc9), u64(0x4b33a62ed433d4a3),
		u64(0x4d5a2da51de1aa47)]
	for secret in secrets {
		mut bytes := []u8{len: 8}
		for i in 0 .. 8 {
			bytes[i] = u8(secret >> (i * 8))
		}
		g.macho.data_data << bytes
	}
	mut globals_end := wyhash_secret_bytes
	for gi in 0 .. g.m.globals.len {
		if g.m.globals[gi].linkage == .external {
			continue
		}
		globals_end = g.align_global_offset(globals_end, gi)
		size := g.m.type_size(g.m.globals[gi].typ)
		globals_end += u64(if size > 0 { size } else { 8 })
	}
	for g.macho.data_data.len < int(globals_end) {
		g.macho.data_data << 0
	}

	// `@[export: 'name']` functions are also reachable under their C name, which
	// C code linked with the program calls (stb_image's allocator callbacks).
	// The ones C must call through a C-convention entry already have it.
	for fn_name, cname in g.m.export_aliases {
		if cname == fn_name || cname in g.export_entries
			|| ('_' + cname in force_external_syms && !g.freestanding) {
			continue
		}
		if idx := g.macho.sym_by_name['_' + fn_name] {
			sym := g.macho.symbols[idx]
			if sym.sect == 1 {
				g.macho.add_symbol('_' + cname, sym.value, true, 1)
				// Either name may end up carrying the `__compact_unwind`
				// entry of the shared address, so both describe its saves.
				if pairs := g.macho.unwind_saved_pairs['_' + fn_name] {
					g.macho.unwind_saved_pairs['_' + cname] = pairs
				}
			}
		}
	}

	cstring_base := u64(g.text_offset())
	data_base := (cstring_base + u64(g.macho.str_data.len) + 15) & ~u64(15)
	for i in 0 .. g.macho.symbols.len {
		if g.macho.symbols[i].sect == 2 {
			g.macho.symbols[i].value += cstring_base
		} else if g.macho.symbols[i].sect == 3 {
			g.macho.symbols[i].value += data_base
		}
	}
}

// Darwin preserves 128 bytes below SP across interrupts. A leaf can keep
// its locals there without moving SP or saving FP and LR. Stack arguments
// still require the normal frame record for their incoming offsets.
fn (g &Gen) can_use_red_zone(func &ssa.Function) bool {
	if g.stack_size > 128 || g.saved_callee_pairs != 0 || g.saved_float_pairs != 0
		|| g.freestanding || g.m.target.os != 'macos' || func.params.len > 8 {
		return false
	}
	mut words := 0
	for id in func.params {
		typ := g.m.values[id].typ
		if g.is_float_type(typ) { continue }
		words += if g.m.type_size(typ) > 8 && !g.is_large_struct_type(typ) { 2 } else { 1 }
	}
	return words <= 8
}

// Negative slot offsets are relative to the unchanged SP in a red-zone leaf.
fn (g &Gen) local_base() Reg {
	return if g.frameless { sp } else { fp }
}

// gen_func emits func output for arm64.
fn (mut g Gen) gen_func(func_idx int) {
	func := g.m.funcs[func_idx]
	g.cur_func_index = func_idx
	if func.is_c_extern {
		return
	}
	if func.blocks.len == 0 {
		fn_start := g.text_offset()
		sym_name := '_' + func.name
		g.macho.add_symbol(sym_name, u64(fn_start), true, 1)
		g.emit32(asm_ret())
		g.fn_offsets[func.name] = fn_start
		return
	}

	if g.live_reuse.len > 0 && g.live_reuse[func_idx] {
		return
	}
	g.reset_value_slots(&func)
	g.pending_jmps.clear()

	g.reset_block_offsets(&func)

	// Frame layout (all at negative offsets from fp):
	// fp + 0: saved fp
	// fp + 8: saved lr
	// fp - 8, fp - 16, ...: the callee-saved pairs this function uses
	// below them: local slots
	g.frameless = func.name != 'main'
	g.cur_func_ret_type = func.typ
	// Even a void main must supply the process exit status.
	g.cur_func_void = func.typ == 0 && func.name != 'main'
	g.saved_callee_pairs = g.regalloc_function(&func)
	spare := g.reuse_saved_pair(&func)
	mut slot_offset := (g.saved_callee_pairs + g.saved_float_pairs) * 16
	g.cur_func_sret_offset = 0
	g.cur_func_sret_reg = 0
	if g.is_large_struct_type(func.typ) {
		// x8 is scratch during emission. A leaf can keep its incoming
		// result pointer in a volatile register left free by allocation.
		if g.frameless && g.ra_clobbers.len == 0 {
			g.cur_func_sret_reg = g.free_leaf_register()
		}
		if g.cur_func_sret_reg == 0 { g.cur_func_sret_reg = spare }
		if g.cur_func_sret_reg == 0 {
			slot_offset += 8
			g.cur_func_sret_offset = -slot_offset
		}
	}

	// Leading scalar arguments retained in x0-x7 need no frame space.
	mut scalar_prefix := true
	for pi, pid in func.params {
		param_val := g.m.values[pid]
		scalar_prefix = scalar_prefix && pi < 8 && g.regalloc_scalar(pid)
			&& !g.is_float_type(param_val.typ)
		if scalar_prefix && pi < g.param_uses.len && param_val.index == pi
			&& (!g.param_uses[pi].needs_slot || g.value_home_reg(pid) != 0) {
			continue
		}
		param_size := g.m.type_size(param_val.typ)
		alloc_size := if param_size > 8 { (param_size + 7) & ~7 } else { 8 }
		slot_offset += alloc_size
		g.set_stack_slot(pid, -slot_offset)
	}

	mut direct_copies := []ssa.ValueID{}
	// Projection sizes can depend on allocas visited later in block order.
	mut indirect_args := []int{}
	mut literal_bytes := 0
	for blk_id in func.blocks {
		blk := g.m.blocks[blk_id]
		if g.cur_func_sret_reg != 0 || g.cur_func_sret_offset != 0 {
			g.forward_local_return(blk.instrs)
		}
		for vi, val_id in blk.instrs {
			val := g.m.values[val_id]
			if val.kind != .instruction {
				continue
			}
			instr := g.m.instrs[val.index]
			if instr.op == .call {
				literal_bytes = arm64_max_int(literal_bytes, g.call_literal_slots(instr, false))
			}
			if instr.op == .assign {
				if instr.operands.len > 0 && !g.is_dead_copy(instr)
					&& g.value_home_reg(instr.operands[0]) == 0 {
					slot_offset = g.reserve_value_stack_slot(instr.operands[0], slot_offset)
				}
				continue
			}
			if instr.op == .alloca {
				if g.value_home_reg(val_id) == return_buffer_home { continue }
				ptr_type := g.m.type_store.types[val.typ]
				elem_size := g.m.type_size(ptr_type.elem_type)
				alignment := g.m.type_align(ptr_type.elem_type)
				if instr.operands.len == 0 && elem_size > 0 && vi + 1 < blk.instrs.len {
					if off := g.initial_local_slot(&func, blk_id, vi, ptr_type.elem_type, alignment) {
						g.set_alloca_slot(val_id, off, (elem_size + 7) & ~7, alignment)
						continue
					}
				}
				mut count := 1
				if instr.operands.len > 0 {
					count_val := g.m.values[instr.operands[0]]
					if count_val.kind == .constant {
						n := parse_arm64_int(count_val.name)
						if n > 1 {
							count = int(n)
						} else {
							count = 1
						}
					} else {
						count = 1
					}
				}
				alloc_size := if elem_size > 0 { (elem_size * count + 7) & ~7 } else { 8 }
				storage_size := if alignment > 16 {
					alloc_size + alignment - 1
				} else {
					alloc_size
				}
				slot_offset = (slot_offset + 15) & ~0xF
				slot_offset += storage_size
				g.set_alloca_slot(val_id, -slot_offset, alloc_size, alignment)
			} else if g.value_home_reg(val_id) == folded_copy_home {
				direct_copies << val_id
				direct_copies << blk.instrs[vi + 1]
			} else if g.value_home_reg(val_id) == indirect_arg_home {
				indirect_args << int(val_id)
			} else if instr.op in [.call, .call_indirect] && instr.typ == 0 {
				// Void calls have no result to spill.
				continue
			} else if instr.op != .store && instr.op != .ret && instr.op != .br && instr.op != .jmp
				&& instr.op != .unreachable && g.value_home_reg(val_id) == 0 {
				slot_offset = g.reserve_value_stack_slot(val_id, slot_offset)
			}
		}
	}

	// Check projections after all local sizes are known. Only narrowed
	// copies need a temporary slot for padding or a partial store.
	for i := 0; i < direct_copies.len; i += 2 {
		id := direct_copies[i]
		if !g.can_copy_directly(id, direct_copies[i + 1]) {
			g.value_homes[id - g.slot_value_base] = 0
			slot_offset = g.reserve_value_stack_slot(id, slot_offset)
		}
	}
	for id in indirect_args {
		value := g.m.values[id]
		src := g.m.instrs[value.index].operands[0]
		// A narrower projection still needs a zero-padded temporary.
		if g.aggregate_load_size(src, value.typ) != g.m.type_size(value.typ) {
			g.value_homes[id - g.slot_value_base] = 0
			slot_offset = g.reserve_value_stack_slot(id, slot_offset)
		}
	}
	g.stack_size = (slot_offset + literal_bytes + 15) & ~0xF
	g.literal_slot_base = -g.stack_size

	fn_start := g.text_offset()
	mut sym_name := '_' + func.name
	g.macho.add_symbol(sym_name, u64(fn_start), true, 1)
	g.fn_offsets[func.name] = fn_start
	if g.live_image { g.emit_live_entry(func_idx) }

	if func_idx == g.m.array_push_id && !g.freestanding && 'memcpy' !in g.m.export_c_names
		&& g.emit_array_push_leaf(func) {
		// Keep the framed fallback in its own unwind range.
		g.macho.unwind_saved_pairs[sym_name] = unwind_frameless
		sym_name = 'l_v_array_push_fallback'
		g.macho.add_symbol(sym_name, u64(g.text_offset()), false, 1)
	}

	plan := g.descriptor_plan(func)
	if plan.count != 0 {
		// Indirect calls still enter with a pointer. Direct calls skip the loads.
		for i in 0 .. plan.count {
			descriptor := plan.args[i]
			g.unpack_descriptor(descriptor.index, descriptor)
		}
		g.macho.unwind_saved_pairs[sym_name] = unwind_frameless
		sym_name = descriptor_entry(func_idx)
		g.macho.add_symbol(sym_name, u64(g.text_offset()), false, 1)
	}

	// Prologue: stp fp, lr, [sp, -16]! ; mov fp, sp ; sub sp, sp, #frame
	g.frameless = g.frameless && g.ra_clobbers.len == 0
		&& (g.stack_size == 0 || g.can_use_red_zone(&func))
	if g.frameless {
		g.stack_size = 0
		g.macho.unwind_saved_pairs[sym_name] = unwind_frameless
	} else {
		g.emit32(asm_stp_fp_lr_pre())
		g.emit32(asm_mov_fp_sp())
	}
	g.emit_save_callee_pairs()
	if g.saved_callee_pairs + g.saved_float_pairs > 0 {
		g.macho.unwind_saved_pairs[sym_name] = g.saved_callee_pairs | (g.saved_float_pairs << 4)
	}
	if g.cur_func_sret_reg != 0 {
		g.emit32(asm_mov_reg(Reg(g.cur_func_sret_reg), Reg(8)))
	} else if g.cur_func_sret_offset != 0 {
		g.emit_store_fp(8, g.cur_func_sret_offset)
	}

	if func.name == 'main' {
		// argc is a C int: AAPCS64 leaves x0's upper half unspecified, and the
		// g_main_argc global is 8 bytes here, so argv indexing would read
		// whatever the caller left above w0. Widen it first.
		g.emit32(asm_sxtw(Reg(0), Reg(0)))
		g.store_entry_arg_to_global(0, 'g_main_argc')
		g.store_entry_arg_to_global(1, 'g_main_argv')
	}

	// Spill params from registers to stack. The AArch64 PCS allocates integer
	// (x0-x7) and float (d0-d7) argument registers from independent counters.
	mut reg_idx := 0
	mut float_reg_idx := 0
	mut stack_arg_off := 16
	for pi := 0; pi < func.params.len; pi++ {
		pid := func.params[pi]
		param_val := g.m.values[pid]
		param_size := g.m.type_size(param_val.typ)
		if g.is_float_type(param_val.typ) {
			off := g.stack_slot(pid) or { 0 }
			if float_reg_idx < 8 {
				// Float arg arrives in dN; move the bit pattern to x8 and spill.
				g.emit32(asm_fmov_x_d(Reg(8), float_reg_idx))
				g.emit_store_fp(8, off)
			} else {
				g.emit_load_fp(8, stack_arg_off)
				g.emit_store_fp(8, off)
				stack_arg_off += 8
			}
			float_reg_idx++
			continue
		}
		if g.is_large_struct_type(param_val.typ) {
			off := g.stack_slot(pid) or { 0 }
			descriptor := plan.for_param(pi)
			if descriptor.words != 0 {
				for i := 0; i + 1 < descriptor.words; i += 2 {
					g.emit_store_pair_fp(descriptor.reg(i), descriptor.reg(i + 1), off + i * 8)
				}
				if descriptor.words == 3 { g.emit_store_fp(descriptor.reg(2), off + 16) }
				reg_idx++
				continue
			}
			// The closure trampoline passes captured data in d17. Preserve it
			// across SIMD argument copies until the closure or method wrapper reads it.
			preserve_context := func.name.contains('__anon_fn_') || func.name.starts_with('__ssa_mvwrap_')
			if preserve_context {
				g.emit32(asm_fmov_x_d(Reg(15), 17))
			}
			if reg_idx < 8 {
				g.emit_aggregate_words(reg_idx, off, (param_size + 7) / 8, true)
				reg_idx++
			} else {
				g.emit_load_fp(8, stack_arg_off)
				g.emit_aggregate_words(8, off, (param_size + 7) / 8, true)
				stack_arg_off += 8
			}
			if preserve_context {
				g.emit32(asm_fmov_d_x(17, Reg(15)))
			}
			continue
		}
		if g.value_home_reg(pid) >= first_allocatable_reg && g.value_home_reg(pid) <= last_allocatable_reg {
			g.emit32(asm_mov_reg(Reg(g.value_home_reg(pid)), Reg(reg_idx)))
			reg_idx++
			continue
		}
		// Incoming integer registers remain intact until the first clobber.
		param_index := param_val.index
		if reg_idx < 8 && param_index >= 0 && param_index < g.param_uses.len
			&& func.params[param_index] == pid && !g.param_uses[param_index].needs_slot
			&& g.regalloc_scalar(pid) {
			// Encode x0-x7 as 1-8 since zero means no register home.
			g.regalloc_assign_home(pid, reg_idx, 1)
			// Slot-based consumers must not read an uninitialized spill.
			g.set_stack_slot(pid, 0)
			reg_idx++
			continue
		}
		n_words := if param_size > 8 { (param_size + 7) / 8 } else { 1 }
		off := g.stack_slot(pid) or { 0 }
		if n_words == 1 && reg_idx < 7 && pi + 1 < func.params.len {
			next := func.params[pi + 1]
			next_type := g.m.values[next].typ
			if !g.is_float_type(next_type) && g.m.type_size(next_type) <= 8
				&& (g.stack_slot(next) or { 0 }) == off - 8 {
				// Slots grow downwards, so the second argument goes at the lower address.
				g.emit_store_pair_fp(reg_idx + 1, reg_idx, off - 8)
				reg_idx += 2
				pi++
				continue
			}
		}
		if reg_idx + n_words <= 8 {
			if n_words == 2 {
				g.emit_store_pair_fp(reg_idx, reg_idx + 1, off)
			} else {
				for wi in 0 .. n_words {
					g.emit_store_fp(reg_idx + wi, off + wi * 8)
				}
			}
			reg_idx += n_words
		} else {
			for wi in 0 .. n_words {
				g.emit_load_fp(8, stack_arg_off + wi * 8)
				g.emit_store_fp(8, off + wi * 8)
			}
			stack_arg_off += n_words * 8
		}
	}

	// Retry just the body when a branch or literal load cannot reach.
	body_start := g.text_words.len
	reloc_start := g.macho.relocs.len
	g.long_branches = false
	g.wide_bit_tests = false
	for {
		// Freestanding targets may not permit data reads from code pages.
		g.collect_literals = !g.freestanding && !g.long_branches
		g.literal_uses.clear()
		g.gen_blocks(&func)
		g.collect_literals = false
		resolved := g.resolve_all_pending()
		if g.long_branches || (resolved && g.emit_literal_pool()) { break }
		// In a body that fits imm19, only TBZ/TBNZ can be out of range.
		// Keep the original comparison and B.cond before resorting to
		// inverted conditions and unconditional jumps throughout the function.
		g.wide_bit_tests = !resolved && !g.wide_bit_tests && g.text_words.len - body_start < 1 << 18
		g.long_branches = !g.wide_bit_tests
		g.text_words.trim(body_start)
		g.macho.relocs.trim(reloc_start)
		g.pending_jmps.clear()
		g.reset_block_offsets(&func)
	}
}

// The last saved pair can have an unused register. Prefer a repeatedly
// read scalar parameter, leaving the register for the result pointer otherwise.
fn (mut g Gen) reuse_saved_pair(func &ssa.Function) int {
	if g.saved_callee_pairs == 0 { return 0 }
	reg := first_allocatable_reg + 2 * g.saved_callee_pairs - 1
	for index in g.value_home_ids {
		if g.value_homes[index] == reg { return 0 }
	}
	mut best := 0
	// Prefer the result pointer to a single read. An initial store can
	// already share the parameter spill slot, so keep that slot intact.
	mut reads := int(g.is_large_struct_type(func.typ))
	for pi, use in g.param_uses {
		id := func.params[pi]
		if pi >= 8 || !g.regalloc_scalar(id) || g.is_float_type(g.m.values[id].typ) { break }
		if use.count == 1 && use.stored { continue }
		if use.needs_slot && use.count > reads && g.m.values[id].index == pi
			&& g.value_home_reg(id) == 0 {
			best = int(id)
			reads = use.count
		}
	}
	if best == 0 { return reg }
	g.regalloc_assign_home(best, reg, 0)
	return 0
}

fn (g &Gen) free_leaf_register() int {
	mut used := u32(0)
	for index in g.value_home_ids {
		reg := g.value_homes[index]
		if reg >= 14 && reg <= 17 { used |= u32(1) << reg }
	}
	for reg := 17; reg >= 14; reg-- {
		if used & (u32(1) << reg) == 0 { return reg }
	}
	return 0
}

fn (mut g Gen) result_pointer(scratch int) int {
	if g.cur_func_sret_reg != 0 { return g.cur_func_sret_reg }
	g.emit_load_fp(scratch, g.cur_func_sret_offset)
	return scratch
}

// Layout can follow control flow when every block ends explicitly.
// Leave the SSA order (and therefore the allocation intervals) untouched.
fn (g &Gen) can_chain_blocks(func &ssa.Function) bool {
	if func.blocks.len < 3 { return false }
	for id in func.blocks {
		ids := g.m.blocks[id].instrs
		if ids.len == 0 { return false }
		last := g.m.values[ids.last()]
		if last.kind != .instruction || g.m.instrs[last.index].op !in [.jmp, .br, .ret, .unreachable] {
			return false
		}
	}
	return true
}

// can_chain_blocks has already checked for explicit terminators.
fn (g &Gen) ends_in_trap(block int) bool {
	last := g.m.blocks[block].instrs.last()
	return g.m.instrs[g.m.values[last].index].op == .unreachable
}

// block_emission_order lays blocks out along control flow when every block
// ends explicitly, and keeps the SSA order otherwise.
fn (mut g Gen) block_emission_order(func &ssa.Function) []int {
	mut order := []int{cap: func.blocks.len}
	if !g.can_chain_blocks(func) {
		for b in func.blocks {
			order << int(b)
		}
		return order
	}
	mut placed := map[int]bool{}
	mut cursor := 0
	mut next := -1
	for _ in 0 .. func.blocks.len {
		if next < 0 {
			for int(func.blocks[cursor]) in placed { cursor++ }
			next = int(func.blocks[cursor])
		}
		blk_id := next
		placed[blk_id] = true
		order << blk_id
		// Follow an unplaced successor so jumps disappear and conditional
		// branches need only one target. Restart at the first gap on a join.
		left, right := g.regalloc_successors(blk_id)
		// SSA predecessor lists have been released. Reuse the allocator's
		// cleared block index to count edges until gen_blocks visits each block.
		if left >= 0 { g.ra_block_index[left - g.block_offset_base]++ }
		if right >= 0 { g.ra_block_index[right - g.block_offset_base]++ }
		left_free := left >= 0 && left !in placed
		right_free := right >= 0 && right !in placed
		// Prefer the continuation of a conditional guard over its body.
		// Keep a trapping successor out of line on either edge.
		next = if left_free && right_free && !g.ends_in_trap(right) {
			right
		} else if left_free {
			left
		} else if right_free {
			right
		} else {
			-1
		}
	}
	g.rotate_loops(mut order)
	return order
}

// rotate_loops moves a loop header that tests the loop condition after the
// first later block that jumps back to it, as LLVM's block placement rotates loops.
// The latch then falls into the test and the test branches back into the
// body: one taken branch per iteration instead of a test and a jump.
fn (mut g Gen) rotate_loops(mut order []int) {
	g.rotated_body.clear()
	// Only conditional headers move to the right. An unconditional jump
	// can only move left, so its original position remains an upper bound.
	mut last_jump := map[int]int{}
	for i, block in order {
		dest, other := g.regalloc_successors(block)
		if dest >= 0 && other < 0 {
			last_jump[dest] = i
		}
	}
	for h in 1 .. order.len {
		header := order[h]
		end := last_jump[header]
		if end <= h || header in g.rotated_body {
			continue
		}
		left, right := g.regalloc_successors(header)
		if right < 0 || left == right {
			continue
		}
		// Find the first latch in the current order. Later ones are
		// usually `continue` paths.
		mut latch_index := h + 1
		for ; latch_index <= end; latch_index++ {
			dest, other := g.regalloc_successors(order[latch_index])
			if dest == header && other < 0 {
				break
			}
		}
		if latch_index > end {
			continue
		}
		latch := order[latch_index]
		// Exactly one successor must continue the loop.
		left_loops := g.reaches_without(left, latch, header)
		if left_loops == g.reaches_without(right, latch, header) {
			continue
		}
		g.rotated_body[header] = if left_loops { left } else { right }
		for j in h .. latch_index {
			order[j] = order[j + 1]
		}
		order[latch_index] = header
	}
}

// arm64_join_copy_max limits the blocks other than loop tests that a jump
// is replaced with.
const arm64_join_copy_max = 4

// A phi copy immediately before a jump can decide the test at the join.
// Keep the copy itself since either successor can still read the value.
fn (g &Gen) constant_phi_target(from int, join int) ?int {
	ids := g.m.blocks[join].instrs
	if ids.len !in [1, 2] { return none }
	src := g.m.blocks[from].instrs
	if src.len < 2 { return none }
	last := g.m.values[src[src.len - 2]]
	if last.kind != .instruction { return none }
	assign := g.m.instrs[last.index]
	if assign.op != .assign || assign.operands.len != 2 { return none }
	dst := assign.operands[0]
	value := g.m.values[assign.operands[1]]
	if value.kind != .constant || value.name !in ['0', '1', '-1']
		|| g.m.values[dst].kind != .phi_result || value.typ != g.m.values[dst].typ
		|| g.m.type_store.types[value.typ].kind != .int_t {
		return none
	}
	end := g.m.values[ids.last()]
	if end.kind != .instruction { return none }
	br := g.m.instrs[end.index]
	if br.op != .br || br.operands.len != 3 { return none }
	mut take := value.name != '0'
	if ids.len == 1 {
		if br.operands[0] != dst { return none }
	} else {
		// Only skip a comparison whose result lives exclusively in the flags.
		home := g.value_home_reg(ids[0])
		if br.operands[0] != ids[0] || home < flags_home_base || home >= folded_address_home {
			return none
		}
		cmp := g.m.instrs[g.m.values[ids[0]].index]
		if cmp.operands.len != 2 || cmp.operands[0] != dst || !g.is_zero_const(cmp.operands[1]) {
			return none
		}
		take = match cmp.op {
			.eq { !take }
			.ne { take }
			.lt, .ge {
				if g.m.type_store.types[value.typ].width != 64 { return none }
				(value.name == '-1') == (cmp.op == .lt)
			}
			else { return none }
		}
	}
	return int(br.operands[if take { 1 } else { 2 }])
}

// can_copy_jump_target reports whether a jump to `header` can be replaced by a
// copy of its code: a rotated loop test of at most 12 instructions, or
// another block of at most `arm64_join_copy_max`, ending in a conditional
// branch with one successor placed next. Running the copy is the same as
// running the block, so its values end in the same registers and stack
// slots, and the jump disappears without adding one.
fn (g &Gen) can_copy_jump_target(header int) bool {
	ids := g.m.blocks[header].instrs
	limit := if header in g.rotated_body { 12 } else { arm64_join_copy_max }
	if ids.len == 0 || ids.len > limit {
		return false
	}
	left, right := g.regalloc_successors(header)
	if g.fallthrough_block != left && g.fallthrough_block != right {
		return false
	}
	for i, id in ids {
		val := g.m.values[id]
		if val.kind != .instruction {
			return false
		}
		op := g.m.instrs[val.index].op
		if i == ids.len - 1 {
			return op == .br
		}
		if op in [.alloca, .inline_asm, .phi] {
			return false
		}
	}
	return false
}

// reaches_without reports whether `to` is reachable from `from` on paths
// that avoid `avoid`.
fn (g &Gen) reaches_without(from int, to int, avoid int) bool {
	if from == avoid {
		return false
	}
	mut seen := map[int]bool{}
	mut work := [from]
	for work.len > 0 {
		b := work.pop()
		if b == to {
			return true
		}
		if b in seen || b == avoid {
			continue
		}
		seen[b] = true
		l, r := g.regalloc_successors(b)
		if l >= 0 { work << l }
		if r >= 0 { work << r }
	}
	return false
}

// A balanced match tests x < pivot, then x == pivot in the right leaf.
// B.cond preserves NZCV. Both comparisons must feed only their branch,
// and neither a join nor a jump bypassing a zero test can inherit flags.
fn (g &Gen) can_reuse_pivot_flags(prev int, block int) bool {
	ids := g.m.blocks[block].instrs
	if ids.len != 2 || g.value_home_reg(ids[0]) != flags_home_base + int(cond_eq)
		|| g.text_words.len == 0 || g.text_words.last() & 0xfffffff0 != asm_b_cond(0, 0) {
		return false
	}
	before := g.m.blocks[prev].instrs
	if before.len < 2 { return false }
	test := before[before.len - 2]
	br := g.m.instrs[g.m.values[before.last()].index]
	if br.op != .br || br.operands[0] != test || br.operands[2] != block
		|| g.value_home_reg(test) !in [flags_home_base + int(cond_lt), flags_home_base + int(cond_lo)] {
		return false
	}
	cmp := g.m.instrs[g.m.values[test].index]
	eq := g.m.instrs[g.m.values[ids[0]].index]
	next := g.m.instrs[g.m.values[ids[1]].index]
	return next.op == .br && next.operands[0] == ids[0] && eq.op == .eq
		&& cmp.op in [.lt, .ult] && cmp.operands == eq.operands
		&& g.m.values[cmp.operands[1]].kind == .constant && !g.is_zero_const(cmp.operands[1])
		&& !g.is_float_type(g.m.values[cmp.operands[0]].typ)
}

fn (mut g Gen) gen_blocks(func &ssa.Function) {
	order := g.block_emission_order(func)
	for bi, blk_id in order {
		g.set_block_offset(blk_id, g.text_offset())
		g.fallthrough_block = order[bi + 1] or { -1 }
		index := blk_id - g.block_offset_base
		incoming := g.ra_block_index[index]
		g.ra_block_index[index] = 0
		// Jump tables have already dispatched around these comparisons.
		if incoming == -1 { continue }
		if g.fallthrough_block >= 0 && g.ra_block_index[g.fallthrough_block - g.block_offset_base] == -1 {
			g.fallthrough_block = -1
		}
		if bi > 0 && incoming == 1
			&& g.can_reuse_pivot_flags(order[bi - 1], blk_id) {
			g.gen_instr(g.m.blocks[blk_id].instrs.last())
			continue
		}
		g.gen_block_body(blk_id)
	}
}

// gen_block_body emits the instructions of block `blk_id` at the current
// position, including its terminator.
fn (mut g Gen) gen_block_body(blk_id int) {
	blk := g.m.blocks[blk_id]
	block_start := g.text_words.len
	g.current_instr_start = block_start
	g.last_spill_end = 0
	g.last_extension = 0
	mut producer := 0
	for i := 0; i < blk.instrs.len; i++ {
		id := blk.instrs[i]
		// A field offset folded into the memory access emits no code.
		if g.value_home_reg(id) == folded_address_home { continue }
		previous := producer
		producer = 0
		if g.value_home_reg(id) in [literal_home, extended_operand_home] { continue }
		if g.value_home_reg(id) == extended_load_home {
			g.current_instr_start = g.text_words.len
			load := g.m.instrs[g.m.values[id].index]
			extended := blk.instrs[i + 1]
			ext := g.m.instrs[g.m.values[extended].index]
			size := g.m.type_size(load.typ)
			base, offset := g.memory_address(load.operands[0], size)
			g.emit_integer_load(8, base, size, offset, ext.op == .sext)
			if ext.op == .sext && !g.is_signed_int_type(ext.typ) {
				g.emit_wrap_to_width(8, ext.typ)
			}
			g.store_val(8, extended)
			g.fold_adjacent_memory(block_start, previous, id)
			i++
			continue
		}
		if g.value_home_reg(id) == init_copy_home {
			if off := g.alloca_slot(blk.instrs[i + 1]) {
				g.set_stack_slot(id, off)
				g.gen_instr(id)
				i += 2
				continue
			}
		}
		if g.value_home_reg(id) == indirect_arg_home { continue }
		if g.value_home_reg(id) == local_copy_home {
			src := g.m.instrs[g.m.values[id].index].operands[0]
			if off := g.alloca_slot(src) {
				g.set_stack_slot(id, off)
				continue
			}
		}
		if g.value_home_reg(id) == folded_copy_home {
			g.emit_direct_copy(id, blk.instrs[i + 1])
			i++
			continue
		}
		if i + 1 < blk.instrs.len && g.gen_product_pair(id, blk.instrs[i + 1]) {
			i++
			continue
		}
		if i == blk.instrs.len - 2 && !g.long_branches
			&& g.value_home_reg(id) == flags_home_base + int(cond_lt)
			&& g.emit_jump_table(blk_id, block_start) {
			return
		}
		g.gen_instr(id)
		if g.m.values[id].kind == .instruction {
			op := g.m.instrs[g.m.values[id].index].op
			match op {
				.load, .store { g.fold_adjacent_memory(block_start, previous, id) }
				.eq, .ne { g.fold_pair_equality(block_start, blk.instrs, i) }
				.trunc, .bitcast, .sext, .zext {
					// A coalesced cast can emit nothing and leave another value's
					// extension at the end of the block.
					if g.text_words.len > g.current_instr_start
						&& g.text_words.last() & 0xbfff0000 == 0x93400000 {
						g.last_extension = int(id)
					}
					g.fold_adjacent_extension(block_start)
					g.fold_cast_move(block_start, id)
				}
				else {}
			}
			// A coalesced cast can share a live register without emitting a move.
			if op in [.add, .sub, .mul, .and_, .or_, .xor, .get_element_ptr, .bitcast, .trunc,
				.sext, .zext, .call, .call_indirect] && g.text_words.len > g.current_instr_start {
				producer = int(id)
			}
		}
	}
}

// A cast that emits only MOV can use the preceding scalar producer's
// destination field when the cast is its only user.
fn (mut g Gen) fold_cast_move(block_start int, id int) {
	i := g.current_instr_start
	if i <= block_start || g.text_words.len != i + 1 { return }
	mov := g.text_words[i]
	if mov & 0xffe0ffe0 != 0xaa0003e0 { return }
	prev := g.text_words[i - 1]
	if prev & 31 != (mov >> 16) & 31 || !instruction_writes_rd(prev) { return }
	cast := g.m.instrs[g.m.values[id].index]
	if cast.operands.len != 1 { return }
	src := cast.operands[0]
	index := g.regalloc_interval_index(src)
	if index < 0 { return }
	iv := g.ra_list[index]
	if iv.crosses || iv.uses != 1 || iv.end != iv.start + 1 { return }
	value := g.m.values[src]
	if value.kind != .instruction || g.m.instrs[value.index].op !in [.add, .sub, .mul, .and_, .or_,
		.xor, .load, .get_element_ptr] {
		return
	}
	home := g.value_home_reg(src)
	if home == 0 || home > last_allocatable_reg { return }
	// Argument registers x0..x7 are encoded as homes 1..8.
	reg := if home <= 8 { home - 1 } else { home }
	if int(prev & 31) != reg { return }
	g.text_words[i - 1] = (prev & ~u32(31)) | (mov & 31)
	g.text_words.delete_last()
}

// A zero test of (a ^ b) | (c ^ d) only needs the Z flag from two
// comparisons. Keep the original operations if any result is shared.
fn (mut g Gen) fold_pair_equality(block_start int, ids []ssa.ValueID, i int) {
	end := g.text_words.len
	if i < 3 || end - block_start < 4 || g.current_instr_start != end - 1 { return }
	cmp := g.text_words[end - 1]
	if cmp & 0xfffffc1f != 0xf100001f { return } // CMP Xn, #0
	first := g.text_words[end - 4]
	second := g.text_words[end - 3]
	combined := g.text_words[end - 2]
	// Only unshifted 64-bit EOR and ORR. A shifted result could discard bits.
	if first & 0xffe0fc00 != 0xca000000 || second & 0xffe0fc00 != 0xca000000
		|| combined != asm_orr(Reg((cmp >> 5) & 31), Reg(first & 31), Reg(second & 31)) {
		return
	}
	test := g.m.instrs[g.m.values[ids[i]].index]
	if test.operands[0] != ids[i - 1] { return }
	for j in i - 3 .. i {
		value := g.m.values[ids[j]]
		if value.kind != .instruction { return }
		op := g.m.instrs[value.index]
		if j == i - 1 {
			if op.op != .or_ || op.operands[0] != ids[i - 3] || op.operands[1] != ids[i - 2] {
				return
			}
		} else if op.op != .xor {
			return
		}
		index := g.regalloc_interval_index(ids[j])
		if index < 0 || g.ra_list[index].uses != 1 || g.ra_list[index].crosses { return }
	}
	// CCMP Xn, Xm, #0, EQ leaves Z clear if the first pair differed.
	g.text_words[end - 4] = asm_cmp_reg(Reg((first >> 5) & 31), Reg((first >> 16) & 31))
	g.text_words[end - 3] = u32(0xfa400000) | (second & 0x001f03e0)
	g.text_words.trim(end - 2)
}

// Zero-extending a load of the same width can use LDRB/H/W.
// Keep the base and unsigned offset, and require an in-place extension.
fn (mut g Gen) fold_unsigned_load(pos int, ext u32) bool {
	load := g.text_words[pos]
	reg := load & 31
	if reg == 31 || (ext & 31) != reg || (ext >> 5) & 31 != reg { return false }
	width := match load & 0xffc00000 {
		0x39400000, 0x39800000 { u32(8) }
		0x79400000, 0x79800000 { u32(16) }
		0xb9400000, 0xb9800000 { u32(32) }
		else { return false }
	}
	if ext != asm_ubfx_lower(Reg(reg), Reg(reg), width) { return false }
	g.text_words[pos] = (load & ~u32(0x00c00000)) | 0x00400000
	return true
}

// Fold byte, halfword and word extensions into a producer whose result is overwritten.
// Scratch x8 can also be consumed within the same SSA instruction.
fn (mut g Gen) fold_adjacent_extension(block_start int) {
	last := g.text_words.len - 1
	if last <= block_start || last < g.current_instr_start { return }
	ext := g.text_words[last]
	op := ext & 0xfffffc00
	if op !in [u32(0x93401c00), 0xd3401c00, 0x93403c00, 0xd3403c00, 0x93407c00, 0xd3407c00] {
		return
	}
	src := (ext >> 5) & 31
	dst := ext & 31
	if src == 31 || (src != dst && (src != 8 || last == g.current_instr_start)) { return }
	prev := g.text_words[last - 1]
	if prev & 31 != src { return }
	if prev & 0xffe0ffe0 == 0xaa0003e0 {
		// Extend the original MOV source directly.
		direct := op | (((prev >> 16) & 31) << 5) | dst
		if last - 1 > block_start && g.fold_unsigned_load(last - 2, direct) {
			g.text_words.trim(last - 1)
			return
		}
		if last - 1 > block_start && (direct >> 5) & 31 == dst {
			// A move through scratch can hide an extension of the same width.
			field := g.text_words[last - 2]
			if field & 0xbffffc1f == ((op & 0xbffffc00) | dst) {
				g.text_words[last - 2] = op | (field & 0x3ff)
				g.text_words.trim(last - 1)
				return
			}
		}
		g.text_words[last - 1] = direct
	} else if prev & 0xbfc00000 == 0x93400000 {
		// A non-wrapping SBFM/UBFM extracts bits immr..imms. If the
		// extension reads only those bits, it determines the signedness.
		start := (prev >> 16) & 63
		end := (prev >> 10) & 63
		last_bit := start + ((op >> 10) & 63)
		if last_bit <= end {
			g.text_words[last - 1] = (op & 0xffc00000) | (prev & 0x003f03e0) | (last_bit << 10) | dst
		} else if start <= end && prev & 0x40000000 != 0 {
			// A shorter unsigned field already has zeros above its top bit.
			g.text_words[last - 1] = (prev & ~u32(31)) | dst
		} else {
			return
		}
	} else {
		if g.fold_unsigned_load(last - 1, ext) {
			g.text_words.delete_last()
			return
		}
		// An unshifted MOVZ fits either word extension but may overflow smaller widths.
		word := op in [u32(0x93407c00), 0xd3407c00]
		low_mask := prev & 0xffff8000 == 0x92400000
		if !(word && prev & 0xffe00000 == 0xd2800000)
			&& !(op == 0xd3407c00 && low_mask) {
			return
		}
		g.text_words[last - 1] = (prev & ~u32(31)) | dst
	}
	g.text_words.delete_last()
}

// Fold a single-use producer into a test of its low bits.
fn (mut g Gen) fold_mask_test(id int, reg int, mask u64, imm u32) bool {
	if g.current_instr_start == 0 || g.text_words.len != g.current_instr_start { return false }
	word := g.text_words.last()
	if int(word & 31) != reg { return false }
	index := g.regalloc_interval_index(id)
	if index < 0 { return false }
	iv := g.ra_list[index]
	if iv.crosses || iv.uses != 1 || iv.end != iv.start + 1 { return false }
	value := g.m.values[id]
	if value.kind != .instruction { return false }
	op := g.m.instrs[value.index].op
	if op == .xor && mask == 0xffffffff && word & 0xffe0fc00 == 0xca000000 {
		// Comparing the low words is equivalent to testing an unshifted XOR.
		g.text_words[g.current_instr_start - 1] = asm_cmp_reg_w(Reg((word >> 5) & 31), Reg((word >> 16) & 31))
		return true
	}
	// SBFM/UBFM with immr=0 preserves the low imms+1 bits.
	if g.last_extension == id && word & 0xbfff0000 == 0x93400000
		&& (mask >> ((word >> 10) & 63)) <= 1 {
		g.text_words[g.current_instr_start - 1] = 0xf200001f | imm | (word & 0x3e0)
		return true
	}
	return false
}

// The preceding instruction must define the operand exclusively for this access.
fn (g &Gen) single_use_memory_operand(value int, id int, reg u32, operand int) bool {
	index := g.regalloc_interval_index(value)
	if index < 0 { return false }
	iv := g.ra_list[index]
	if iv.crosses || iv.uses != 1 { return false }
	access := g.m.instrs[g.m.values[id].index]
	if iv.end != iv.start + 1 && !(access.op == .store && operand == 0
		&& iv.end == iv.start + 2 && access.operands.len == 2
		&& g.value_home_reg(access.operands[1]) == folded_address_home) {
		return false
	}
	if access.operands.len <= operand || access.operands[operand] != value { return false }
	home := g.value_home_reg(value)
	return home > 0 && home <= 28 && int(reg) == if home <= 8 { home - 1 } else { home }
}

// Pair adjacent accesses within a block, fold address arithmetic, or
// bypass a redundant conversion of the value being stored.
fn (mut g Gen) fold_adjacent_memory(block_start int, producer int, id int) {
	i := g.current_instr_start
	if i <= block_start || g.text_words.len != i + 1 { return }
	previous := g.text_words[i - 1]
	current := g.text_words[i]
	op := current & 0xffc00000
	if previous & 0xffc00000 == op {
		// Only unsigned-offset integer accesses with the same width and extension.
		pair := match op {
			0xf9400000 { u32(0xa9400000) } // LDP X
			0xf9000000 { u32(0xa9000000) } // STP X
			0xb9400000 { u32(0x29400000) } // LDP W
			0xb9000000 { u32(0x29000000) } // STP W
			0xb9800000 { u32(0x69400000) } // LDPSW
			else { return }
		}
		// A GOT load must retain the relocation on its immediate field.
		if g.macho.relocs.len != 0 && g.macho.relocs.last().addr >= (i - 1) * 4 { return }
		base := (current >> 5) & 31
		first := previous & 31
		second := current & 31
		if base != (previous >> 5) & 31 { return }
		// Only loads write a register. Stores may repeat a source (including XZR).
		if op !in [0xf9000000, 0xb9000000] && (base == first || first == second) { return }
		a := (previous >> 10) & 4095
		b := (current >> 10) & 4095
		// Both forms scale by the element width. The pair has a signed imm7.
		if a < 64 && b == a + 1 {
			g.text_words[i - 1] = pair | (a << 15) | (second << 10) | (base << 5) | first
		} else if b < 64 && a == b + 1 {
			g.text_words[i - 1] = pair | (b << 15) | (first << 10) | (base << 5) | second
		} else {
			return
		}
		g.text_words.delete_last()
		return
	}
	if g.macho.relocs.len != 0 && g.macho.relocs.last().addr >= (i - 1) * 4 { return }
	if current & 0x3f000000 != 0x39000000 { return }
	dst := previous & 31
	if dst == 31 { return }
	kind := (current >> 22) & 3
	if kind == 0 && current & 31 == dst && (current >> 5) & 31 != dst {
		// STRB/H/W can read the original register when SBFM/UBFM with
		// immr=0 preserves every stored bit. MOV preserves the full word.
		mut src := (previous >> 5) & 31
		if previous & 0xffe0ffe0 == 0xaa0003e0 {
			src = (previous >> 16) & 31
		} else if previous & 0xbfff0000 != 0x93400000
			|| ((previous >> 10) & 63) + 1 < (u32(8) << (current >> 30)) {
			return
		}
		if !g.single_use_memory_operand(producer, id, dst, 0) { return }
		g.text_words[i - 1] = (current & ~u32(31)) | src
		g.text_words.delete_last()
		return
	}
	if (current >> 5) & 31 != dst { return }
	if kind == 3 || (kind == 2 && current >> 30 == 3) { return } // Exclude PRFM.
	if kind == 0 || current & 31 != dst {
		// A store must still have its original data register.
		if current & 31 == dst || !g.single_use_memory_operand(producer, id, dst, int(kind == 0)) {
			return
		}
	}
	if previous & 0xffe0ffe0 == 0xaa0003e0 {
		// MOV Xd, Xm uses register 31 as zero, whereas memory accesses use SP.
		src := (previous >> 16) & 31
		if src == 31 { return }
		g.text_words[i - 1] = (current & ~u32(0x3e0)) | (src << 5)
		g.text_words.delete_last()
		return
	}
	if previous & 0xbfc00000 == 0x91000000 {
		// ADD/SUB immediates are in bytes. LDR and STR scale by the access width.
		size := 1 << (current >> 30)
		delta := int((previous >> 10) & 4095)
		offset := int((current >> 10) & 4095) * size + if previous & 0x40000000 != 0 {
			-delta
		} else {
			delta
		}
		if offset < -256 || offset >= 4096 * size || offset % size != 0 { return }
		word := (current & 0xffc0001f) | (previous & 0x3e0)
		g.text_words[i - 1] = memory_offset(word, size, offset / size)
		g.text_words.delete_last()
		return
	}
	add := previous
	if add & 0xffe00000 != 0x8b000000 || current & 0x003ffc00 != 0 || (add >> 5) & 31 == 31 {
		return
	}
	shift := (add >> 10) & 63
	if shift != 0 && shift != current >> 30 { return }
	// Keep the access width and opcode, and use Xm with UXTX.
	scale := if shift == 0 { u32(0) } else { u32(0x1000) }
	g.text_words[i - 1] = (current & 0xc0c0001f) | 0x38206800 | (add & 0x001f03e0) | scale
	g.text_words.delete_last()
}

// Reuse both operands of a full-width product. In particular a 64-bit
// multiplier may take four instructions to materialize.
fn (mut g Gen) gen_product_pair(lo int, hi int) bool {
	v := g.m.values[lo]
	if v.kind != .instruction || g.m.instrs[v.index].op != .mul { return false }
	w := g.m.values[hi]
	if w.kind != .instruction || g.m.instrs[w.index].op != .umulh
		|| g.m.type_size(v.typ) != 8 || g.is_float_type(v.typ) {
		return false
	}
	args := g.m.instrs[v.index].operands
	home := g.value_home_reg(lo)
	// Argument registers x0-x7 are encoded as homes 1-8. Both inputs stay
	// live through UMULH, so the low product has a distinct register.
	if home <= 0 || (home > 8 && home < 14) || home > last_allocatable_reg
		|| args != g.m.instrs[w.index].operands {
		return false
	}
	dst := if home <= 8 { home - 1 } else { home }
	a := g.load_val(args[0], 8)
	b := g.load_val(args[1], 9)
	g.emit32(asm_mul(Reg(dst), Reg(a), Reg(b)))
	g.emit32(asm_umulh(Reg(8), Reg(a), Reg(b)))
	g.store_val(8, hi)
	return true
}

// Share an existing spill when the local cannot modify its source.
fn (g &Gen) initial_local_slot(f &ssa.Function, block ssa.BlockID, i int, typ ssa.TypeID, alignment int) ?int {
	ids := g.m.blocks[block].instrs
	local := ids[i]
	next := ids[i + 1]
	val := g.m.values[next]
	if val.kind != .instruction {
		return none
	}
	store := g.m.instrs[val.index]
	if store.op != .store || store.operands.len != 2 || store.operands[1] != local {
		return none
	}
	id := store.operands[0]
	src := g.m.values[id]
	if src.typ != typ || store.atomic_ord != .not_atomic { return none }
	off := g.stack_slot(id) or { return none }
	if alignment > 16 || (alignment > 1 && off % alignment != 0) {
		return none
	}
	// Count operands, including a duplicate key passed as the fallback.
	index := g.regalloc_interval_index(local)
	if index >= 0 && g.ra_list[index].folded_home == lookup_key_home && g.ra_list[index].uses == 2
		&& g.value_home_reg(id) == 0
		&& (src.kind == .argument || (src.kind == .instruction && g.descriptor_words(typ) == 3)) {
		return off
	}
	if block != f.blocks[0] || src.kind != .argument || src.index < 0 || src.index >= g.param_uses.len
		|| src.index >= f.params.len || f.params[src.index] != id {
		return none
	}
	if g.param_uses[src.index].count != 1 && (!g.descriptor_args || g.descriptor_words(typ) == 0
		|| !g.read_only_descriptor(f, id, local, next)) {
		return none
	}
	return off
}

// reserve_value_stack_slot allocates one result slot, preserving an existing
// slot when several predecessor copies define the same lowered phi result.
fn (mut g Gen) reserve_value_stack_slot(val_id int, current_offset int) int {
	if _ := g.stack_slot(val_id) {
		return current_offset
	}
	if val_id <= 0 || val_id >= g.m.values.len {
		return current_offset
	}
	val := g.m.values[val_id]
	result_size := g.m.type_size(val.typ)
	alloc_size := if result_size > 8 && g.is_value_aggregate_type(val.typ) {
		(result_size + 7) & ~7
	} else {
		8
	}
	new_offset := current_offset + alloc_size
	g.set_stack_slot(val_id, -new_offset)
	return new_offset
}

// is_large_struct_type reports whether an aggregate uses indirect argument/return passing.
fn (g &Gen) is_large_struct_type(typ_id ssa.TypeID) bool {
	return g.is_value_aggregate_type(typ_id) && g.m.type_size(typ_id) > 16
}

// is_aggregate_type reports whether an aggregate needs more than one register/word.
fn (g &Gen) is_aggregate_type(typ_id ssa.TypeID) bool {
	return g.is_value_aggregate_type(typ_id) && g.m.type_size(typ_id) > 8
}

fn (g &Gen) is_value_aggregate_type(typ_id ssa.TypeID) bool {
	if typ_id <= 0 || typ_id >= g.m.type_store.types.len {
		return false
	}
	typ := g.m.type_store.types[typ_id]
	return typ.kind in [.struct_t, .array_t]
}

fn (g &Gen) c_homogeneous_float_aggregate(typ_id ssa.TypeID) ?Arm64HfaLayout {
	if !g.is_value_aggregate_type(typ_id) {
		return none
	}
	mut elements := []Arm64HfaElement{cap: 4}
	if !g.collect_homogeneous_float_elements(typ_id, 0, 0, mut elements) || elements.len == 0
		|| elements.len > 4 {
		return none
	}
	element_type := elements[0].typ
	element_size := g.m.type_size(element_type)
	for i, element in elements {
		if element.typ != element_type {
			return none
		}
		if element.offset != i * element_size {
			return none
		}
	}
	if g.m.type_size(typ_id) != elements.len * element_size {
		return none
	}
	return Arm64HfaLayout{
		elements: elements
	}
}

fn (g &Gen) collect_homogeneous_float_elements(typ_id ssa.TypeID, base_offset int, depth int, mut elements []Arm64HfaElement) bool {
	if typ_id <= 0 || typ_id >= g.m.type_store.types.len || depth > 8 || elements.len > 4 {
		return false
	}
	typ := g.m.type_store.types[typ_id]
	if typ.kind == .float_t {
		elements << Arm64HfaElement{
			typ:    typ_id
			offset: base_offset
		}
		return elements.len <= 4
	}
	if typ.kind == .array_t {
		stride := g.m.type_size(typ.elem_type)
		for i in 0 .. typ.len {
			if !g.collect_homogeneous_float_elements(typ.elem_type, base_offset + i * stride, depth + 1, mut elements) {
				return false
			}
		}
		return true
	}
	if typ.kind != .struct_t || typ.is_union || typ.fields.len == 0 {
		return false
	}
	for i, field_type in typ.fields {
		if !g.collect_homogeneous_float_elements(field_type, base_offset + g.m.struct_field_offset(typ_id, i), depth + 1, mut elements) {
			return false
		}
	}
	return true
}

fn (g &Gen) unsigned_imm12(id int) ?u32 {
	val := g.m.values[id] or { return none }
	if val.kind != .constant || g.is_float_type(val.typ) {
		return none
	}
	n := parse_arm64_int(val.name)
	if n < 0 || n > 4095 {
		return none
	}
	return u32(n)
}

// Encode the immediate fields common to ADD, SUB and CMP. A negative
// constant flips bit 30 (ADD/SUB or CMP/CMN). Bit 22 shifts imm12 by 12.
fn (g &Gen) arithmetic_immediate(id int) ?u32 {
	val := g.m.values[id] or { return none }
	if val.kind != .constant || g.is_float_type(val.typ) { return none }
	n := parse_arm64_int(val.name)
	if n < -0xfff000 || n > 0xfff000 { return none }
	magnitude := u32(if n < 0 { -n } else { n })
	flip := u32(n < 0) << 30
	if magnitude < 4096 { return flip | (magnitude << 10) }
	if magnitude & 4095 != 0 { return none }
	return flip | (u32(1) << 22) | ((magnitude >> 12) << 10)
}

// is_zero_const reports whether is zero const applies in arm64.
fn (g &Gen) is_zero_const(val_id int) bool {
	if val_id <= 0 || val_id >= g.m.values.len {
		return false
	}
	val := g.m.values[val_id]
	return val.kind == .constant && parse_arm64_int(val.name) == 0
}

// emit_zero_aggregate clears at most the destination size.
fn (mut g Gen) emit_zero_aggregate(ptr_reg int, typ_id ssa.TypeID, max_size int) {
	mut size := g.m.type_size(typ_id)
	if max_size > 0 && max_size < size {
		size = max_size
	}
	mut base := Reg(ptr_reg)
	mut wi := 0
	// Three pairs amortize the instruction that clears the vector.
	if size >= 96 && !g.freestanding {
		g.emit32(0x4f00e410) // movi v16.16b, #0
		// Beyond the vector pair displacement range, loop over 512-byte
		// chunks. Keep the original pointer intact and use the advanced
		// scratch pointer for the remaining bytes.
		if size > 1024 {
			base = Reg(12)
			g.emit32(asm_mov_reg(base, Reg(ptr_reg)))
			g.emit_mov_imm(13, i64(size / 512))
			start := g.text_words.len
			for i in 0 .. 16 {
				g.emit32(asm_stp_q_offset(16, 16, base, i32(i * 2)))
			}
			g.emit32(asm_add_imm(base, base, 512))
			g.emit32(asm_sub_imm(Reg(13), Reg(13), 1))
			g.emit32(asm_cbnz(Reg(13), i32(start - g.text_words.len)))
			size %= 512
		}
		for wi + 3 < size / 8 {
			g.emit32(asm_stp_q_offset(16, 16, base, i32(wi / 2)))
			wi += 4
		}
	}
	for wi + 1 < size / 8 && wi < 64 {
		g.emit32(asm_stp_offset(xzr, xzr, base, i32(wi)))
		wi += 2
	}
	for ; wi < size / 8; wi++ {
		g.emit_store_reg_offset(xzr, base, wi * 8)
	}
	if size % 8 != 0 {
		g.emit_store_partial(xzr, base, size / 8 * 8, size % 8)
	}
}

// emit_store_partial writes the low `count` bytes (1 to 7) of `src` to
// `base + offset`. Aggregates whose size is not a multiple of 8 end with such a
// tail; a full-word store there would overwrite the bytes that follow them.
// `src` is clobbered.
fn (mut g Gen) emit_store_partial(src Reg, base Reg, offset int, count int) {
	addr := if int(src) != 11 && int(base) != 11 {
		Reg(11)
	} else if int(src) != 12 && int(base) != 12 {
		Reg(12)
	} else {
		Reg(13)
	}
	g.emit_mov_imm(int(addr), i64(offset))
	g.emit32(asm_add_reg(addr, base, addr))
	mut left := count
	if left >= 4 {
		g.emit32(asm_str_w(src, addr))
		left -= 4
		if left > 0 {
			g.emit32(asm_lsr_imm(src, src, 32))
			g.emit32(asm_add_imm(addr, addr, 4))
		}
	}
	if left >= 2 {
		g.emit32(asm_str_h(src, addr))
		left -= 2
		if left > 0 {
			g.emit32(asm_lsr_imm(src, src, 16))
			g.emit32(asm_add_imm(addr, addr, 2))
		}
	}
	if left == 1 {
		g.emit32(asm_str_b(src, addr))
	}
}

// aggregate_store_size supports aggregate store size handling for Gen.
fn (g &Gen) aggregate_store_size(ptr_id int, typ_id ssa.TypeID) int {
	mut size := g.m.type_size(typ_id)
	if slot_size := g.stack_slot_size(ptr_id) {
		if slot_size > 0 && slot_size < size {
			size = slot_size
		}
		return size
	}
	if remaining := g.stack_alloca_remaining(ptr_id) {
		if remaining > 0 && remaining < size {
			size = remaining
		}
	}
	return size
}

// aggregate_load_size supports aggregate load size handling for Gen.
fn (g &Gen) aggregate_load_size(ptr_id int, typ_id ssa.TypeID) int {
	return g.aggregate_store_size(ptr_id, typ_id)
}

// stack_slot_size supports stack slot size handling for Gen.
fn (g &Gen) stack_slot_size(ptr_id int) ?int {
	mut cur := ptr_id
	mut slot_size := 0
	for _ in 0 .. 8 {
		if cur <= 0 || cur >= g.m.values.len {
			return none
		}
		val := g.m.values[cur]
		if val.kind != .instruction {
			return none
		}
		instr := g.m.instrs[val.index]
		match instr.op {
			.alloca {
				if slot_size > 0 {
					return slot_size
				}
				return g.alloca_byte_size(cur)
			}
			.get_element_ptr {
				if instr.operands.len < 2 {
					return none
				}
				if slot_size == 0 {
					base_id := int(instr.operands[0])
					base_type := g.ptr_elem_type(base_id)
					// A pointer of the base's own type steps over whole elements
					// (`&arr[i]` in an `alloca T, n`); only a narrower pointer
					// projects a field. Taking `&arr[0]` for its first field made
					// stores to it copy one word.
					if base_type > 0 && base_type < g.m.type_store.types.len
						&& g.ptr_elem_type(cur) != base_type {
						base := g.m.type_store.types[base_type]
						if base.kind == .struct_t {
							off_id := instr.operands[1]
							if off_id > 0 && off_id < g.m.values.len {
								off_val := g.m.values[off_id]
								if off_val.kind == .constant {
									field_off := int(parse_arm64_int(off_val.name))
									for fi in 0 .. base.fields.len {
										// Union members overlap; the typed projection selects their extent.
										if base.is_union && base.fields[fi] != g.ptr_elem_type(cur) {
											continue
										}
										if g.m.struct_field_offset(base_type, fi) == field_off {
											field_size := g.m.struct_field_size(base_type, fi)
											if field_size > 0 {
												slot_size = field_size
											}
											break
										}
									}
								}
							}
						}
					}
				}
				cur = int(instr.operands[0])
			}
			.bitcast {
				if instr.operands.len == 0 {
					return none
				}
				cur = int(instr.operands[0])
			}
			else {
				return none
			}
		}
	}
	return none
}

// stack_alloca_remaining supports stack alloca remaining handling for Gen.
fn (g &Gen) stack_alloca_remaining(ptr_id int) ?int {
	mut cur := ptr_id
	mut total_offset := 0
	for _ in 0 .. 8 {
		if cur <= 0 || cur >= g.m.values.len {
			return none
		}
		val := g.m.values[cur]
		if val.kind != .instruction {
			return none
		}
		instr := g.m.instrs[val.index]
		match instr.op {
			.alloca {
				size := g.alloca_byte_size(cur) or { return none }
				remaining := size - total_offset
				if remaining > 0 {
					return remaining
				}
				return none
			}
			.get_element_ptr {
				if instr.operands.len < 2 {
					return none
				}
				off_id := instr.operands[1]
				if off_id > 0 && off_id < g.m.values.len {
					off_val := g.m.values[off_id]
					if off_val.kind == .constant {
						total_offset += int(parse_arm64_int(off_val.name))
					}
				}
				cur = int(instr.operands[0])
			}
			.bitcast {
				if instr.operands.len == 0 {
					return none
				}
				cur = int(instr.operands[0])
			}
			else {
				return none
			}
		}
	}
	return none
}

// A right shift followed by a low-bit mask extracts a contiguous field.
// Keep sign-fill bits out of the field for arithmetic shifts.
fn (g &Gen) extract_width(shift ssa.Instruction, mask_id int) u32 {
	if shift.op !in [.lshr, .ashr] { return 0 }
	mask := g.m.values[mask_id]
	if mask.kind != .constant || g.is_float_type(mask.typ) { return 0 }
	bits := u64(parse_arm64_int(mask.name))
	if bits == 0 || bits == ~u64(0) || bits & (bits + 1) != 0 { return 0 }
	width := u32(mathbits.trailing_zeros_64(bits + 1))
	offset := g.unsigned_imm12(shift.operands[1]) or { return 0 }
	return if offset <= 64 - width { width } else { 0 }
}

// LSLV, LSRV and ASRV on X registers already use only the low six bits.
// Removing an in-place AND Xn, Xn, #63 keeps the count in its assigned register.
fn (mut g Gen) fold_shift_count_mask(id int) {
	if g.current_instr_start == 0 || g.text_words.len != g.current_instr_start { return }
	reg := g.value_home_reg(id)
	if reg < 14 || reg > last_allocatable_reg { return }
	if g.text_words.last() != (u32(0x92401400) | (u32(reg) << 5) | u32(reg)) { return }
	index := g.regalloc_interval_index(id)
	if index < 0 { return }
	iv := g.ra_list[index]
	if iv.crosses || iv.uses != 1 || iv.end != iv.start + 1 { return }
	g.text_words.delete_last()
	g.current_instr_start--
}

// AND with a nonnegative mask bounds the count even when the input is negative.
fn (g &Gen) shift_count_in_range(count ssa.Value, width int) bool {
	if count.kind != .instruction { return false }
	producer := g.m.instrs[count.index]
	if producer.op != .and_ || producer.operands.len != 2 { return false }
	mask := g.unsigned_imm12(producer.operands[1]) or {
		g.unsigned_imm12(producer.operands[0]) or { return false }
	}
	return mask < u32(width)
}

fn (mut g Gen) gen_constant_shift(op ssa.OpCode, lhs_id int, count u64, width int, result_id int) {
	if count >= u64(width) {
		g.emit_mov_imm(8, 0)
	} else {
		lhs := Reg(g.load_val(lhs_id, 8))
		amount := u32(count)
		if op == .shl && width == 32 && !g.is_signed_int_type(g.m.values[result_id].typ) {
			g.emit32(asm_lsl_imm_w(8, lhs, amount))
			g.store_val(8, result_id)
			return
		}
		inst := match op {
			.shl { asm_lsl_imm(8, lhs, amount) }
			.ashr { asm_asr_imm(8, lhs, amount) }
			.lshr { asm_lsr_imm(8, lhs, amount) }
			else { panic('arm64: invalid integer shift ${op}') }
		}
		g.emit32(inst)
		if op == .shl {
			g.emit_wrap_to_width(8, g.m.values[result_id].typ)
		}
	}
	g.store_val(8, result_id)
}

// ADD/SUB extended register uses option bits 15:13 for UXTB/H/W or SXTB/H/W.
// CMP is the flag-setting SUB with its result discarded.
fn (mut g Gen) emit_extended_operand(instr ssa.Instruction) bool {
	left := g.value_home_reg(instr.operands[0]) == extended_operand_home
	if !left && g.value_home_reg(instr.operands[1]) != extended_operand_home { return false }
	id := instr.operands[if left { 0 } else { 1 }]
	other := instr.operands[if left { 1 } else { 0 }]
	ext := g.m.instrs[g.m.values[id].index]
	src := ext.operands[0]
	width := g.narrow_int_width(g.m.values[src].typ)
	if instr.op in [.eq, .ne] && width == 32 && g.is_zero_const(other) {
		g.emit32(asm_cmp_imm_w(Reg(g.load_val(src, 8)), 0))
		return true
	}
	rn := g.load_val(other, 8)
	rm := g.load_val(src, 9)
	option := u32(match width {
		8 { 0 }
		16 { 1 }
		else { 2 }
	}) | (u32(ext.op == .sext) << 2)
	opcode := match instr.op {
		.add { u32(0x8b200008) }
		.sub { u32(0xcb200008) }
		else { u32(0xeb20001f) }
	}
	g.emit32(opcode | (u32(rm) << 16) | (option << 13) | (u32(rn) << 5))
	return true
}

// gen_instr emits instr output for arm64.
fn (mut g Gen) gen_instr(val_id int) {
	g.current_instr_start = g.text_words.len
	if val_id <= 0 || val_id >= g.m.values.len {
		return
	}
	val := g.m.values[val_id]
	if val.kind != .instruction {
		return
	}
	instr := g.m.instrs[val.index]

	match instr.op {
		.inline_string_init {
			// Native strings have three full-width fields. Load all operands
			// before writing to either the local slot or the return buffer.
			data := instr.operands[0]
			data_reg := if g.m.values[data].kind == .string_literal {
				g.emit_string_address(data, 8)
				8
			} else {
				g.load_val(data, 8)
			}
			len_reg, flag_reg := g.string_length_and_flag(instr, 9)
			if g.value_home_reg(val_id) == return_buffer_home {
				dst := Reg(g.result_pointer(11))
				g.emit32(asm_stp_offset(Reg(data_reg), Reg(len_reg), dst, 0))
				g.emit32(asm_str_imm(Reg(flag_reg), dst, 2))
			} else if off := g.stack_slot(val_id) {
				g.emit_store_pair_fp(data_reg, len_reg, off)
				g.emit_store_fp(flag_reg, off + 16)
			}
		}
		.alloca {
			// The frame already reserves the storage. load_val rematerializes
			// its address at each use, so there is no pointer slot to fill.
			return
		}
		.atomic_load, .atomic_store, .atomic_xchg, .atomic_add, .atomic_sub, .cmpxchg, .fence {
			g.gen_atomic(val_id, instr)
		}
		.store {
			if instr.operands.len < 2 {
				return
			}
			src_id := instr.operands[0]
			ptr_id := instr.operands[1]

			src_val := g.m.values[src_id]
			if g.value_home_reg(src_id) == literal_home {
				if off := g.copy_slot(ptr_id) {
					g.store_local_string_literal(src_id, off)
					return
				}
				base := g.load_val(ptr_id, 9)
				g.store_string_literal(src_id, base)
				return
			}
			if src_val.kind == .argument {
				if off := g.alloca_slot(ptr_id) {
					if off == (g.stack_slot(src_id) or { 0 }) {
						return
					}
				}
			}
			if src_val.kind == .string_literal {
				g.materialize_string(src_id, 8)
				ptr_reg := g.load_val(ptr_id, 9)
				dest_type := g.ptr_elem_type(ptr_id)
				if g.is_string_struct_type(dest_type) {
					g.emit32(asm_str(Reg(8), Reg(ptr_reg)))
					g.emit32(asm_str_imm(Reg(10), Reg(ptr_reg), 1))
				} else {
					g.emit_store_typed(8, ptr_reg, dest_type)
				}
			} else {
				dest_type := g.ptr_elem_type(ptr_id)
				is_zero := g.is_zero_const(src_id)
				if is_zero && g.is_aggregate_type(dest_type) {
					ptr_reg := g.load_val(ptr_id, 9)
					g.emit_zero_aggregate(ptr_reg, dest_type, g.aggregate_store_size(ptr_id, dest_type))
					return
				}
				src_size := g.m.type_size(src_val.typ)
				if src_size > 8 && g.is_value_aggregate_type(src_val.typ) {
					if src_off := g.stack_slot(src_id) {
						copy_size := g.aggregate_store_size(ptr_id, src_val.typ)
						if dst_off := g.copy_slot(ptr_id) {
							if g.emit_slot_copy(src_off, dst_off, copy_size) { return }
						}
						ptr_reg := g.load_val(ptr_id, 9)
						g.emit_aggregate_words(ptr_reg, src_off, copy_size / 8, false)
						if copy_size % 8 != 0 {
							// The stack slot is a whole number of words, so the
							// last word can be read in full.
							g.emit_load_fp(8, src_off + copy_size / 8 * 8)
							g.emit_store_partial(Reg(8), Reg(ptr_reg), copy_size / 8 * 8,
								copy_size % 8)
						}
					} else {
						ptr_reg := g.load_val(ptr_id, 9)
						src_reg := g.load_val(src_id, 8)
						g.emit32(asm_str(Reg(src_reg), Reg(ptr_reg)))
					}
				} else {
					store_typ := if int(dest_type) > 0 { dest_type } else { src_val.typ }
					ptr_reg, offset := g.memory_address(ptr_id, g.m.type_size(store_typ))
					// Float constants need their IEEE bits, including the sign of -0.0.
					src_reg := if is_zero && !g.is_float_type(src_val.typ) {
						int(xzr)
					} else {
						g.load_val(src_id, 8)
					}
					size := g.m.type_size(store_typ)
					if size in [3, 5, 6, 7] {
						// No single instruction stores such a small struct, and a
						// whole word would overwrite the fields that follow it.
						// The source may live in a register that is read again.
						if src_reg != 8 && src_reg != int(xzr) {
							g.emit32(asm_mov_reg(Reg(8), Reg(src_reg)))
						}
						g.emit_store_partial(if src_reg == int(xzr) { xzr } else { Reg(8) }, Reg(ptr_reg), 0, size)
						return
					}
					g.emit_store_offset(src_reg, ptr_reg, store_typ, offset)
				}
			}
		}
		.load {
			if g.value_home_reg(val_id) == return_buffer_home { return }
			if instr.operands.len < 1 {
				return
			}
			ptr_id := instr.operands[0]
			ptr_val := g.m.values[ptr_id]

			if ptr_val.kind == .string_literal && g.is_string_struct_type(val.typ) {
				g.materialize_string(ptr_id, 8)
				g.store_val(8, val_id)
				if off := g.stack_slot(val_id) {
					g.emit_store_fp(10, off + 8)
				}
			} else {
				result_size := g.m.type_size(val.typ)
				if result_size > 8 && g.is_value_aggregate_type(val.typ) {
					if val.typ > 0 && val.typ < g.m.type_store.types.len {
						if off := g.stack_slot(val_id) {
							copy_size := g.aggregate_load_size(ptr_id, val.typ)
							copy_words := (copy_size + 7) / 8
							total_words := (result_size + 7) / 8
							if copy_size == result_size {
								if src_off := g.copy_slot(ptr_id) {
									if g.emit_slot_copy(src_off, off, copy_size) { return }
								}
							}
							g.emit_aggregate_words(g.load_val(ptr_id, 9), off, copy_words, true)
							for wi in copy_words .. total_words {
								g.emit_store_fp(int(xzr), off + wi * 8)
							}
						}
						return
					}
				}
				ptr_reg, offset := g.memory_address(ptr_id, result_size)
				g.emit_load_offset(8, ptr_reg, val.typ, offset)
				g.store_val(8, val_id)
			}
		}
		.get_element_ptr {
			if g.value_home_reg(val_id) == folded_address_home || instr.operands.len < 2 {
				return
			}
			base := instr.operands[0]
			if imm := g.arithmetic_immediate(instr.operands[1]) {
				if imm == 0 {
					g.store_val(g.load_val(base, 8), val_id)
					return
				}
				// Only plain imm12 fields can be folded into a frame offset here.
				// Over-aligned locals require runtime rounding first.
				off := g.alloca_slot(base) or { 0 }
				if off < 0 && imm < (u32(1) << 22) && (g.alloca_alignment(base) or { 0 }) <= 16 {
					g.emit_lea_fp(8, off + int(imm >> 10))
				} else {
					base_reg := g.load_val(base, 8)
					g.emit32(asm_add_imm(Reg(8), Reg(base_reg), 0) ^ imm)
				}
			} else {
				base_reg := g.load_val(base, 8)
				off_reg := g.load_val(instr.operands[1], 9)
				g.emit32(asm_add_reg(Reg(8), Reg(base_reg), Reg(off_reg)))
			}
			g.store_val(8, val_id)
		}
		.add, .sub, .mul, .umulh, .sdiv, .srem, .udiv, .urem, .and_, .or_, .xor, .shl, .ashr,
		.lshr {
			// Float-typed arithmetic reaches here only via the builder's unary
			// minus lowering (`0 - x`), which emits an integer `.sub` over a
			// float value. Redirect any float-typed arithmetic to the FP path so
			// the bit pattern is negated/operated on as a real IEEE-754 value.
			if g.is_float_type(val.typ)
				&& instr.op in [.add, .sub, .mul, .sdiv, .udiv, .srem, .urem] {
				fop := match instr.op {
					.add { ssa.OpCode.fadd }
					.sub { ssa.OpCode.fsub }
					.mul { ssa.OpCode.fmul }
					.sdiv, .udiv { ssa.OpCode.fdiv }
					else { ssa.OpCode.frem }
				}

				g.gen_float_binop(fop, instr.operands[0], instr.operands[1], val_id)
				return
			}
			if g.value_home_reg(val_id) == folded_product_home {
				return
			}
			left_folded := g.value_home_reg(instr.operands[0]) == folded_product_home
			if left_folded || g.value_home_reg(instr.operands[1]) == folded_product_home {
				// Only commutative operations may swap their operands.
				id := instr.operands[if left_folded { 0 } else { 1 }]
				other := instr.operands[if left_folded { 1 } else { 0 }]
				producer := g.m.instrs[g.m.values[id].index]
				scale := g.unsigned_imm12(producer.operands[1]) or { 0 }
				if left_folded && instr.op == .and_ && g.m.values[other].kind == .constant {
					width := g.extract_width(producer, other)
					src := Reg(g.load_val(producer.operands[0], 8))
					if g.value_home_reg(val_id) == flags_home_base + int(cond_ne) {
						// UBFX leaves flags unchanged. Test the field in the original
						// register by rotating a low mask left by the shift count.
						immr := (64 - scale) & 63
						g.emit32(0xf240001f | (immr << 16) | ((width - 1) << 10) | (u32(src) << 5))
						return
					}
					// UBFX uses immr = offset and imms = offset + width - 1.
					g.emit32(asm_ubfx_lower(8, src, scale + width) | (scale << 16))
					g.emit_wrap_to_width(8, val.typ)
					g.store_val(8, val_id)
					return
				}
				rn := Reg(g.load_val(other, 8))
				rm := Reg(g.load_val(producer.operands[0], 9))
				if producer.op == .mul {
					if scale != 0 && scale & (scale - 1) == 0 {
						g.emit32(asm_add_reg_lsl(8, rn, rm, u32(mathbits.trailing_zeros_64(scale))))
					} else {
						right := g.load_val(producer.operands[1], 10)
						g.emit32(asm_madd(8, rm, Reg(right), rn))
					}
				} else {
					// ADD/SUB and logical operations share shift bits 23:22 and imm6.
					kind := match producer.op {
						.lshr { u32(1) }
						.ashr { u32(2) }
						else { u32(0) }
					}
					op := match instr.op {
						.add { asm_add_reg(8, rn, rm) }
						.sub { asm_sub_reg(8, rn, rm) }
						.and_ { asm_and(8, rn, rm) }
						.or_ { asm_orr(8, rn, rm) }
						.xor { asm_eor(8, rn, rm) }
						else { panic('arm64: invalid shifted operation ${instr.op}') }
					}
					g.emit32(op | (kind << 22) | (scale << 10))
				}
				// Match the unfused logical operation for narrow right shifts.
				if g.narrow_int_width(g.m.values[id].typ) == 0 {
					g.emit_wrap_to_width(8, val.typ)
				}
				g.store_val(8, val_id)
				return
			}
			if instr.op in [.add, .sub] && g.emit_extended_operand(instr) {
				g.emit_wrap_to_width(8, val.typ)
				g.store_val(8, val_id)
				return
			}
			mut check_shift_count := false
			mut shift_width := 64
			if instr.op in [.shl, .ashr, .lshr] {
				narrow_width := g.narrow_int_width(val.typ)
				if narrow_width != 0 {
					shift_width = narrow_width
				}
				count := g.m.values[instr.operands[1]]
				if count.kind == .constant {
					g.gen_constant_shift(instr.op, instr.operands[0],
						u64(parse_arm64_int(count.name)), shift_width, val_id)
					return
				}
				check_shift_count = !g.shift_count_in_range(count, shift_width)
				if !check_shift_count && shift_width == 64 {
					g.fold_shift_count_mask(instr.operands[1])
				}
			}
			lhs_reg := g.load_val(instr.operands[0], 8)
			if instr.op in [.add, .sub] {
				if imm := g.arithmetic_immediate(instr.operands[1]) {
					if imm == 0 && g.narrow_int_width(val.typ) == 0 {
						g.store_val(lhs_reg, val_id)
						return
					}
					base := if instr.op == .add {
						asm_add_imm(Reg(8), Reg(lhs_reg), 0)
					} else {
						asm_sub_imm(Reg(8), Reg(lhs_reg), 0)
					}
					g.emit_wrapping_arithmetic(base ^ imm, val.typ)
					g.store_val(8, val_id)
					return
				}
			}
			if instr.op in [.and_, .or_, .xor] {
				rhs := g.m.values[instr.operands[1]]
				if rhs.kind == .constant && !g.is_float_type(rhs.typ) {
					mask := parse_arm64_int(rhs.name)
					if instr.op == .xor && mask == -1 {
						word := asm_mvn(Reg(8), Reg(lhs_reg))
						if g.is_signed_int_type(val.typ) {
							// Inverting a sign-extended value preserves its sign extension.
							g.emit32(word)
						} else {
							g.emit_wrapping_arithmetic(word, val.typ)
						}
						g.store_val(8, val_id)
						return
					}
					if imm := logical_imm_bits(u64(mask)) {
						if instr.op == .and_ && g.value_home_reg(val_id) == flags_home_base + int(cond_ne) {
							if g.fold_mask_test(instr.operands[0], lhs_reg, u64(mask), imm) {
								return
							}
							g.emit32(0xf200001f | imm | (u32(lhs_reg) << 5)) // TST Xn, #mask
							return
						}
						opcode := match instr.op {
							.and_ { u32(0x92000000) }
							.or_ { u32(0xb2000000) }
							else { u32(0xd2000000) }
						}
						g.emit32(opcode | imm | (u32(lhs_reg) << 5) | 8)
						g.store_val(8, val_id)
						return
					}
				}
			}
			rhs_reg := g.load_val(instr.operands[1], 9)
			if check_shift_count {
				// ARM64 masks the count. An unsigned comparison also rejects negative counts.
				g.emit32(asm_cmp_imm(Reg(rhs_reg), u32(shift_width)))
			}
			match instr.op {
				.add {
					g.emit_wrapping_arithmetic(asm_add_reg(Reg(8), Reg(lhs_reg), Reg(rhs_reg)), val.typ)
				}
				.sub {
					g.emit_wrapping_arithmetic(asm_sub_reg(Reg(8), Reg(lhs_reg), Reg(rhs_reg)), val.typ)
				}
				.mul {
					g.emit_wrapping_arithmetic(asm_mul(Reg(8), Reg(lhs_reg), Reg(rhs_reg)), val.typ)
				}
				.umulh {
					g.emit32(asm_umulh(Reg(8), Reg(lhs_reg), Reg(rhs_reg)))
				}
				.sdiv {
					g.emit32(asm_sdiv(Reg(8), Reg(lhs_reg), Reg(rhs_reg)))
				}
				.srem {
					g.emit32(asm_sdiv(Reg(10), Reg(lhs_reg), Reg(rhs_reg)))
					g.emit32(asm_msub(Reg(8), Reg(10), Reg(rhs_reg), Reg(lhs_reg)))
				}
				.udiv {
					g.emit32(asm_udiv(Reg(8), Reg(lhs_reg), Reg(rhs_reg)))
				}
				.urem {
					g.emit32(asm_udiv(Reg(10), Reg(lhs_reg), Reg(rhs_reg)))
					g.emit32(asm_msub(Reg(8), Reg(10), Reg(rhs_reg), Reg(lhs_reg)))
				}
				.and_ {
					g.emit32(asm_and(Reg(8), Reg(lhs_reg), Reg(rhs_reg)))
				}
				.or_ {
					g.emit32(asm_orr(Reg(8), Reg(lhs_reg), Reg(rhs_reg)))
				}
				.xor {
					g.emit32(asm_eor(Reg(8), Reg(lhs_reg), Reg(rhs_reg)))
				}
				.shl {
					g.emit32(asm_lslv(Reg(8), Reg(lhs_reg), Reg(rhs_reg)))
				}
				.ashr {
					g.emit32(asm_asrv(Reg(8), Reg(lhs_reg), Reg(rhs_reg)))
				}
				.lshr {
					g.emit32(asm_lsrv(Reg(8), Reg(lhs_reg), Reg(rhs_reg)))
				}
				else {}
			}
			if check_shift_count {
				g.emit32(asm_csel_lo_or_zero(Reg(8), Reg(8)))
			}
			if instr.op == .shl {
				// The ops run on the full x register; a narrower integer has to
				// wrap at its own width before a shift, compare or index reads
				// the bits above it (bits.trailing_zeros_32's de Bruijn index
				// ran past its table and crashed dlmalloc on macOS arm64).
				g.emit_wrap_to_width(8, val.typ)
			}

			g.store_val(8, val_id)
		}
		.fadd, .fsub, .fmul, .fdiv, .frem {
			g.gen_float_binop(instr.op, instr.operands[0], instr.operands[1], val_id)
		}
		.fptosi {
			g.load_float_operand(instr.operands[0], 0)
			g.emit32(asm_fcvtzs_x_d(Reg(8), 0))
			g.store_val(8, val_id)
		}
		.fptoui {
			g.load_float_operand(instr.operands[0], 0)
			g.emit32(asm_fcvtzu_x_d(Reg(8), 0))
			g.store_val(8, val_id)
		}
		.sitofp {
			src_reg := g.load_val(instr.operands[0], 8)
			g.emit32(asm_scvtf_d_x(0, Reg(src_reg)))
			g.store_float_result(val_id)
		}
		.uitofp {
			src_reg := g.load_val(instr.operands[0], 8)
			g.emit32(asm_ucvtf_d_x(0, Reg(src_reg)))
			g.store_float_result(val_id)
		}
		.eq, .ne, .lt, .gt, .le, .ge, .ult, .ugt, .ule, .uge {
			lhs_typ := g.m.values[instr.operands[0]].typ
			is_float := g.is_float_type(lhs_typ)
			if is_float {
				// Comparing at the operands' own width avoids
				// widening two f32 values to f64 just to throw the difference away.
				lhs_reg, rhs_reg := float_operand_regs(instr.operands[0], instr.operands[1])
				if g.is_f32_type(lhs_typ) {
					g.load_f32_operand(instr.operands[0], lhs_reg)
					if rhs_reg != lhs_reg {
						g.load_f32_operand(instr.operands[1], rhs_reg)
					}
					g.emit32(asm_fcmp_s(Reg(lhs_reg), Reg(rhs_reg)))
				} else {
					g.load_float_operand(instr.operands[0], lhs_reg)
					if rhs_reg != lhs_reg {
						g.load_float_operand(instr.operands[1], rhs_reg)
					}
					g.emit32(asm_fcmp_d(Reg(lhs_reg), Reg(rhs_reg)))
				}
			} else if instr.op in [.eq, .ne]
				&& g.value_home_reg(instr.operands[0]) == flags_home_base + int(cond_ne) {
				// TST already set Z for the comparison with zero.
			} else if !g.emit_extended_operand(instr) {
				lhs_reg := g.load_val(instr.operands[0], 8)
				if imm := g.arithmetic_immediate(instr.operands[1]) {
					g.emit32(asm_cmp_imm(Reg(lhs_reg), 0) ^ imm)
				} else {
					rhs_reg := g.load_val(instr.operands[1], 9)
					g.emit32(asm_cmp_reg(Reg(lhs_reg), Reg(rhs_reg)))
				}
			}
			if g.value_home_reg(val_id) >= flags_home_base {
				return
			}
			// FCMP sets C and V for unordered operands. LO and LS exclude
			// that case, whereas the signed integer conditions LT and LE include it.
			match instr.op {
				.eq { g.emit32(asm_cset_eq(Reg(8))) }
				.ne { g.emit32(asm_cset_ne(Reg(8))) }
				.lt { g.emit32(if is_float { asm_cset_lo(Reg(8)) } else { asm_cset_lt(Reg(8)) }) }
				.gt { g.emit32(asm_cset_gt(Reg(8))) }
				.le { g.emit32(if is_float { asm_cset_ls(Reg(8)) } else { asm_cset_le(Reg(8)) }) }
				.ge { g.emit32(asm_cset_ge(Reg(8))) }
				.ult { g.emit32(asm_cset_lo(Reg(8))) }
				.ugt { g.emit32(asm_cset_hi(Reg(8))) }
				.ule { g.emit32(asm_cset_ls(Reg(8))) }
				.uge { g.emit32(asm_cset_hs(Reg(8))) }
				else {}
			}

			g.store_val(8, val_id)
		}
		.neg {
			src_reg := g.load_val(instr.operands[0], 8)
			g.emit_wrapping_arithmetic(asm_sub_reg(Reg(8), xzr, Reg(src_reg)), val.typ)
			g.store_val(8, val_id)
		}
		.zext {
			if instr.operands.len > 0 {
				src_id := instr.operands[0]
				src_reg := g.load_val(src_id, 8)
				src_typ := g.m.values[src_id].typ
				// Typed loads and calls already extend narrow results.
				src := g.m.values[src_id]
				if src.kind == .instruction && g.m.instrs[src.index].op in [.load, .call,
					.call_indirect]
					&& g.narrow_int_width(src_typ) != 0 && !g.is_signed_int_type(src_typ) {
					g.store_val(src_reg, val_id)
					return
				}
				src_width := if src_typ > 0 && src_typ < g.m.type_store.types.len {
					g.m.type_store.types[src_typ].width
				} else {
					64
				}
				if src_width > 0 && src_width < 64 {
					g.emit32(asm_ubfx_lower(Reg(8), Reg(src_reg), u32(src_width)))
				} else if src_reg != 8 {
					g.emit32(asm_mov_reg(Reg(8), Reg(src_reg)))
				}
				g.store_val(8, val_id)
			}
		}
		.sext {
			if instr.operands.len > 0 {
				src_id := instr.operands[0]
				src_reg := g.load_val(src_id, 8)
				src_typ := g.m.values[src_id].typ
				// Typed loads and calls already extend narrow results.
				src := g.m.values[src_id]
				if src.kind == .instruction && g.m.instrs[src.index].op in [.load, .call,
					.call_indirect]
					&& g.narrow_int_width(src_typ) != 0 && g.is_signed_int_type(src_typ) {
					g.store_sign_extended(src_reg, val_id)
					return
				}
				src_width := if src_typ > 0 && src_typ < g.m.type_store.types.len {
					g.m.type_store.types[src_typ].width
				} else {
					64
				}
				match src_width {
					8 {
						g.emit32(asm_sxtb(Reg(8), Reg(src_reg)))
					}
					16 {
						g.emit32(asm_sxth(Reg(8), Reg(src_reg)))
					}
					32 {
						g.emit32(asm_sxtw(Reg(8), Reg(src_reg)))
					}
					else {
						if src_reg != 8 {
							g.emit32(asm_mov_reg(Reg(8), Reg(src_reg)))
						}
					}
				}

				g.store_sign_extended(8, val_id)
			}
		}
		.trunc {
			if instr.operands.len > 0 {
				src_reg := g.load_val(instr.operands[0], 8)
				dst_width := if val.typ > 0 && val.typ < g.m.type_store.types.len {
					g.m.type_store.types[val.typ].width
				} else {
					64
				}
				if dst_width > 0 && dst_width < 64 {
					if g.is_signed_int_type(val.typ) {
						match dst_width {
							8 {
								g.emit32(asm_sxtb(Reg(8), Reg(src_reg)))
							}
							16 {
								g.emit32(asm_sxth(Reg(8), Reg(src_reg)))
							}
							32 {
								g.emit32(asm_sxtw(Reg(8), Reg(src_reg)))
							}
							else {
								g.emit32(asm_ubfx_lower(Reg(8), Reg(src_reg), u32(dst_width)))
							}
						}
					} else {
						g.emit32(asm_ubfx_lower(Reg(8), Reg(src_reg), u32(dst_width)))
					}
				} else if src_reg != 8 {
					g.emit32(asm_mov_reg(Reg(8), Reg(src_reg)))
				}
				g.store_val(8, val_id)
			}
		}
		.bitcast {
			if instr.operands.len > 0 {
				src_id := instr.operands[0]
				src_typ := g.m.values[src_id].typ
				if g.is_aggregate_type(val.typ) {
					g.emit_phi_copy_value(src_id, val_id)
					return
				}
				// The builder lowers f32<->f64 casts as a bitcast. Those need a
				// real representation conversion, not a bit copy: widen the source
				// into a `d` register and narrow back per the result type.
				if g.is_float_type(src_typ) && g.is_float_type(val.typ)
					&& g.is_f32_type(src_typ) != g.is_f32_type(val.typ) {
					g.load_float_operand(src_id, 0)
					g.store_float_result(val_id)
					return
				}
				src_reg := g.load_val(src_id, 8)
				if g.narrow_int_width(src_typ) > 0
					&& g.is_signed_int_type(src_typ) != g.is_signed_int_type(val.typ) {
					// A same-width integer cast such as i32 -> u32 (the operand of
					// `>>>`) keeps the low bits, but the register has to re-extend
					// from them per the result's signedness.
					if src_reg != 8 {
						g.emit32(asm_mov_reg(Reg(8), Reg(src_reg)))
					}
					g.emit_wrap_to_width(8, val.typ)
					g.store_val(8, val_id)
				} else {
					g.store_val(src_reg, val_id)
				}
			}
		}
		.call {
			g.gen_call(val_id, instr)
		}
		.call_indirect {
			g.gen_call(val_id, instr)
		}
		.ret {
			if g.cur_func_sret_offset != 0 || g.cur_func_sret_reg != 0 {
				ret_size := g.m.type_size(g.cur_func_ret_type)
				n_words := (ret_size + 7) / 8
				ret_id := instr.operands[0] or { ssa.ValueID(0) }
				if g.value_home_reg(ret_id) == return_buffer_home {
					g.emit_function_return()
					return
				}
				dst := g.result_pointer(9)
				if g.value_home_reg(ret_id) == literal_home {
					g.store_string_literal(ret_id, dst)
				} else if off := g.stack_slot(ret_id) {
					g.emit_aggregate_words(dst, off, n_words, false)
				} else {
					for wi in 0 .. n_words {
						g.emit_store_reg_offset(xzr, Reg(dst), wi * 8)
					}
				}
				g.emit_function_return()
				return
			}
			// Float returns go in d0 (s0 for f32). Load the return value as a
			// double — load_float_operand widens an f32 source automatically, so
			// an implicit f32->f64 widening on `return` is handled here — then
			// narrow to s0 when the function itself returns f32.
			if g.is_float_type(g.cur_func_ret_type) && instr.operands.len > 0
				&& instr.operands[0] > 0 {
				g.load_float_operand(instr.operands[0], 0)
				if g.is_f32_type(g.cur_func_ret_type) {
					g.emit32(asm_fcvt_s_d(0, 0))
				}
				g.emit_function_return()
				return
			}
			if instr.operands.len > 0 && instr.operands[0] > 0 {
				ret_id := instr.operands[0]
				ret_val := g.m.values[ret_id]
				if ret_val.kind == .string_literal {
					g.materialize_string(ret_id, 0)
					if g.is_string_struct_type(ret_val.typ) {
						g.emit32(asm_mov_reg(Reg(1), Reg(10)))
					}
				} else {
					ret_size := g.m.type_size(ret_val.typ)
					if ret_size > 8 && g.is_value_aggregate_type(ret_val.typ) {
						if off := g.stack_slot(ret_id) {
							if g.is_string_struct_type(ret_val.typ) {
								g.emit_load_string_regs_from_fp(off, 0, 1, ret_val.typ)
							} else {
								n_words := (ret_size + 7) / 8
								g.emit_load_argument_words(off, 0, arm64_min_int(n_words, 8))
							}
						}
					} else {
						src_reg := g.load_val(ret_id, 0)
						if src_reg != 0 {
							g.emit32(asm_mov_reg(Reg(0), Reg(src_reg)))
						}
					}
				}
			} else if !g.cur_func_void {
				g.emit_mov_imm(0, 0)
			}
			// Epilogue
			g.emit_function_return()
		}
		.br {
			if instr.operands.len < 3 {
				return
			}
			then_blk := int(instr.operands[1])
			else_blk := int(instr.operands[2])
			// With neither successor next, branch conditionally to a block
			// already placed (a loop's back edge) and jump to the other.
			// A rotated loop test branches back into the body and jumps out.
			backward_then := then_blk != g.fallthrough_block && else_blk != g.fallthrough_block
				&& (g.rotated_body[int(instr.block)] or { -1 }) == then_blk
			branch_true := else_blk == g.fallthrough_block || backward_then
			target := if branch_true { then_blk } else { else_blk }
			// In the long form, invert the condition to skip the unconditional B.
			test_true := branch_true != g.long_branches
			skip := if g.long_branches { i32(2) } else { i32(0) }
			home := g.value_home_reg(instr.operands[0])
			if home == 1 && g.text_words.len > 0 && g.text_words.last() == asm_cset_eq(Reg(0))
				&& g.m.values[instr.operands[0]].kind == .instruction {
				// String equality shortcuts all converge on this CSET.
				g.text_words[g.text_words.len - 1] = asm_b_cond(if test_true {
					cond_eq
				} else {
					cond_ne
				}, skip)
			} else if home == 1 && g.text_words.len >= 2 && g.text_words.last() == asm_cset_ne(Reg(0))
				&& g.text_words[g.text_words.len - 2] == asm_cmp_imm_w(Reg(0), 0)
				&& g.m.values[instr.operands[0]].kind == .instruction {
				// Only the low 32 bits of a C boolean result are defined.
				// Test w0 directly when this branch is its only consumer.
				g.text_words.delete_last()
				op := if test_true { asm_cbnz(Reg(0), skip) } else { asm_cbz(Reg(0), skip) }
				g.text_words[g.text_words.len - 1] = op & 0x7fffffff
			} else if home >= flags_home_base && home < float_home_base {
				cond := u32(home - flags_home_base) ^ u32(!test_true)
				// A flags home guarantees the preceding comparison has no
				// other consumer. Fuse CMP Xn, #0 and B.EQ/NE into CBZ/CBNZ.
				last := g.text_words.len - 1
				cmp := g.text_words[last]
				reg := Reg((cmp >> 5) & 31)
				if cond in [cond_eq, cond_ne] && reg != sp && cmp in [
					asm_cmp_imm(reg, 0),
					asm_cmp_imm_w(reg, 0),
				] {
					g.text_words[last] = if cond == cond_eq {
						asm_cbz(reg, skip)
					} else {
						asm_cbnz(reg, skip)
					}
					if cmp == asm_cmp_imm_w(reg, 0) { g.text_words[last] &= 0x7fffffff }
				} else if !g.wide_bit_tests && cond in [cond_eq, cond_ne] && reg != sp && cmp & 0xffc0fc1f == 0xf240001f {
					// TST with N=1 and imms=0 rotates a single set bit right by immr.
					bit := (64 - ((cmp >> 16) & 63)) & 63
					g.text_words[last] = asm_test_bit(reg, bit, cond == cond_ne, skip)
				} else if !g.wide_bit_tests && cond in [cond_lt, cond_ge] && reg != sp && cmp == asm_cmp_imm(reg, 0) {
					// Signed comparisons with zero depend only on bit 63.
					g.text_words[last] = asm_test_bit(reg, 63, cond == cond_lt, skip)
				} else {
					g.emit32(asm_b_cond(cond, skip))
				}
			} else {
				reg := Reg(g.load_val(instr.operands[0], 8))
				g.emit32(if test_true { asm_cbnz(reg, skip) } else { asm_cbz(reg, skip) })
			}
			if g.long_branches {
				g.emit_branch_to_block(target)
			} else {
				g.pending_jmps << PendingJmp{
					conditional: true
					text_pos:    g.text_offset() - 4
					block_id:    target
				}
			}
			if !branch_true && then_blk != g.fallthrough_block {
				g.emit_branch_to_block(then_blk)
			} else if backward_then {
				g.emit_branch_to_block(else_blk)
			}
		}
		.jmp {
			if instr.operands.len < 1 {
				return
			}
			target_blk := int(instr.operands[0])
			g.emit_phi_edge_copies(instr.block, target_blk)
			if target_blk != g.fallthrough_block {
				if dest := g.constant_phi_target(instr.block, target_blk) {
					if dest != g.fallthrough_block {
						g.emit_branch_to_block(dest)
					}
				} else if g.can_copy_jump_target(target_blk) {
					// Enter a rotated loop through a copy of its test, as LLVM
					// guards a rotated loop, and copy a small join that only
					// branches (LLVM's tail duplication): branch on instead
					// of jumping to the block.
					g.gen_block_body(target_blk)
				} else {
					g.emit_branch_to_block(target_blk)
				}
			}
		}
		.unreachable {
			g.emit32(asm_udf())
		}
		.select {
			if instr.operands.len < 3 {
				return
			}
			if g.scalar_select(instr) {
				home := g.value_home_reg(instr.operands[0])
				mut cond := cond_ne
				if home >= flags_home_base && home < float_home_base {
					cond = u32(home - flags_home_base)
				} else {
					reg := g.load_val(instr.operands[0], 8)
					g.emit32(asm_cmp_imm(Reg(reg), 0))
				}
				// Loading scalar operands preserves NZCV.
				yes := if g.is_zero_const(instr.operands[1]) {
					int(xzr)
				} else {
					g.load_val(instr.operands[1], 8)
				}
				no := if g.is_zero_const(instr.operands[2]) {
					int(xzr)
				} else {
					g.load_val(instr.operands[2], 9)
				}
				g.emit32(asm_csel(Reg(8), Reg(yes), Reg(no), cond))
				g.store_val(8, val_id)
				return
			}
			cond_reg := g.load_val(instr.operands[0], 8)
			g.emit32(asm_cbnz(Reg(cond_reg), 2))
			false_jump := g.text_offset()
			g.emit32(asm_b(0))
			// Copy the selected value's full representation, including aggregates.
			g.emit_phi_copy_value(instr.operands[1], val_id)
			end_jump := g.text_offset()
			g.emit32(asm_b(0))
			g.patch_branch(false_jump, (g.text_offset() - false_jump) / 4)
			g.emit_phi_copy_value(instr.operands[2], val_id)
			g.patch_branch(end_jump, (g.text_offset() - end_jump) / 4)
			// The last spill only ran on the false edge.
			g.last_spill_end = 0
		}
		.phi {}
		.assign {
			// Phi-elimination copy: assign dest, src  ->  dest_slot = src.
			// A copy into a phi that nothing reads emits nothing.
			if instr.operands.len >= 2 && !g.is_dead_copy(instr) {
				g.emit_phi_copy_value(instr.operands[1], instr.operands[0])
			}
		}
		.struct_init {}
		.inline_asm {
			g.gen_inline_asm(val_id)
		}
		else {}
	}
}

// ==================== SIMD intrinsics ====================
//
// Four f32 lanes are the one case where one instruction does the work of four,
// and `vlib/simd` is where a V program asks for it: its `F32x4` is exactly four
// f32 values. The module's helpers carry portable scalar bodies so that every
// backend can compile them; here the call is replaced by the NEON instruction
// that operates on all four lanes at once. Any shape the vector path cannot
// serve falls through to the ordinary call, so the helper's own body stays the
// safety net rather than dead weight that was assumed away.

// SimdIntrinsicOp names the four-lane operation a recognized callee lowers to.
enum SimdIntrinsicOp {
	vadd
	vsub
	vmul
	vdiv
	vsqrt
}

// simd_intrinsics maps an SSA callee name to the four-lane operation it means.
// The same operation can arrive under several names. The four-lane helpers are
// what the operators call on non-C backends; the SSA builder qualifies each
// helper with its defining module. The operator
// methods themselves (`simd.F32x4.+` and the `add`/`sub`/`mul`/`div`
// convenience wrappers the generator emits beside them) are listed too,
// because they always reach this backend as calls even when the helper bodies
// inside them have been expanded away before codegen. The layout guard on the
// call verifies its representation; the module prefix preserves callee identity.
const simd_intrinsics = {
	'simd.add_native':  SimdIntrinsicOp.vadd
	'simd.F32x4.+':     SimdIntrinsicOp.vadd
	'simd.F32x4.add':   SimdIntrinsicOp.vadd
	'simd.sub_native':  SimdIntrinsicOp.vsub
	'simd.F32x4.-':     SimdIntrinsicOp.vsub
	'simd.F32x4.sub':   SimdIntrinsicOp.vsub
	'simd.mul_native':  SimdIntrinsicOp.vmul
	'simd.F32x4.*':     SimdIntrinsicOp.vmul
	'simd.F32x4.mul':   SimdIntrinsicOp.vmul
	'simd.div_native':  SimdIntrinsicOp.vdiv
	'simd.F32x4./':     SimdIntrinsicOp.vdiv
	'simd.F32x4.div':   SimdIntrinsicOp.vdiv
	'simd.sqrt_native': SimdIntrinsicOp.vsqrt
	'simd.F32x4.sqrt':  SimdIntrinsicOp.vsqrt
}

// simd_intrinsic_op looks up the four-lane operation a callee means, or none.
// A call built from source can carry either spelling of a module-qualified
// name — `a.b` or `a__b` — and the SSA builder picks one per call site, so both
// have to resolve. The lookup must be an existence test: indexing a map with a
// missing key yields the zero value, which here is `vadd`, so `map[name] or {}`
// would quietly return it for every unrelated callee.
fn simd_intrinsic_op(fn_name string) ?SimdIntrinsicOp {
	if op := simd_intrinsics[fn_name] {
		return op
	}
	normalized := fn_name.replace('__', '.')
	if normalized != fn_name {
		if op := simd_intrinsics[normalized] {
			return op
		}
	}
	return none
}

// is_f32x4_layout reports whether a homogeneous float aggregate is exactly four
// f32 lanes at four-byte strides, which is the shape one `q` register holds.
fn (g &Gen) is_f32x4_layout(layout Arm64HfaLayout) bool {
	if layout.elements.len != 4 {
		return false
	}
	for i, element in layout.elements {
		if !g.is_f32_type(element.typ) {
			return false
		}
		if element.offset != i * 4 {
			return false
		}
	}
	return true
}

// simd_intrinsic_operand_count reads simd intrinsic operand count input for arm64.
fn (op SimdIntrinsicOp) operand_count() int {
	return if op == .vsqrt {
		1
	} else {
		2
	}
}

// gen_simd_intrinsic emits one NEON instruction for a call to a vlib/simd
// four-lane helper and reports whether it did. Both the operands and the result
// must be four-lane f32 values with stack slots; anything else is left to the
// ordinary call path.
fn (mut g Gen) gen_simd_intrinsic(val_id int, instr ssa.Instruction, fn_name string) bool {
	op := simd_intrinsic_op(fn_name) or { return false }
	operand_count := op.operand_count()
	if instr.operands.len < operand_count + 1 {
		return false
	}
	layout := g.c_homogeneous_float_aggregate(instr.typ) or { return false }
	if !g.is_f32x4_layout(layout) {
		return false
	}
	mut operand_offsets := []int{cap: operand_count}
	for i in 0 .. operand_count {
		arg_id := instr.operands[i + 1]
		arg_layout := g.c_homogeneous_float_aggregate(g.m.values[arg_id].typ) or { return false }
		if !g.is_f32x4_layout(arg_layout) {
			return false
		}
		operand_offsets << g.stack_slot(arg_id) or { return false }
	}
	result_offset := g.stack_slot(val_id) or { return false }

	for i, offset in operand_offsets {
		g.emit_lea_fp(8, offset)
		g.emit32(asm_ldr_q_imm(i, Reg(8), 0))
	}
	match op {
		.vadd { g.emit32(asm_fadd_v4s(0, 0, 1)) }
		.vsub { g.emit32(asm_fsub_v4s(0, 0, 1)) }
		.vmul { g.emit32(asm_fmul_v4s(0, 0, 1)) }
		.vdiv { g.emit32(asm_fdiv_v4s(0, 0, 1)) }
		.vsqrt { g.emit32(asm_fsqrt_v4s(0, 0)) }
	}
	g.emit_lea_fp(8, result_offset)
	g.emit32(asm_str_q_imm(0, Reg(8), 0))
	return true
}

// gen_sqrt_intrinsic emits FSQRT for a call to libm's square root, and reports
// whether it did. `vlib/math` reaches libm through C declarations, so such a
// call otherwise survives as a `bl _sqrt` with the argument marshalled around
// it. IEEE-754 square root is correctly rounded either way, so the instruction
// and the library call agree bit for bit.
fn (mut g Gen) gen_sqrt_intrinsic(val_id int, instr ssa.Instruction, fn_name string,
	is_c_extern bool) bool {
	if !is_c_extern || fn_name !in ['sqrt', 'sqrtf'] || instr.operands.len != 2 {
		return false
	}
	arg_id := instr.operands[1]
	if !g.is_float_type(g.m.values[arg_id].typ) {
		return false
	}
	if g.is_f32_type(g.m.values[arg_id].typ) {
		if !g.is_f32_type(instr.typ) {
			return false
		}
		g.load_f32_operand(arg_id, 0)
		g.emit32(asm_fsqrt_s(0, 0))
		g.store_f32_result(val_id)
		return true
	}
	g.load_float_operand(arg_id, 0)
	g.emit32(asm_fsqrt_d(0, 0))
	g.store_float_result(val_id)
	return true
}

// Indirect descriptors are read from their source pointer. Only the
// stack-backed path consumes the offset.
fn (g &Gen) descriptor_slot(id int) ?int {
	if g.value_home_reg(id) == indirect_arg_home { return 0 }
	return g.stack_slot(id)
}

// Load the length for equality and report whether the data pointer still
// needs a separate load after the length checks.
fn (mut g Gen) load_eq_length(id int, off int, data int, length int) bool {
	if g.value_home_reg(id) == indirect_arg_home {
		src := g.m.instrs[g.m.values[id].index].operands[0]
		base := g.load_val(src, 9)
		g.emit32(asm_ldp_offset(Reg(data), Reg(length), Reg(base), 0))
		return false
	}
	if base, index := g.pair_slot(off) {
		g.emit32(asm_ldp_offset(Reg(data), Reg(length), base, index))
		return false
	}
	g.emit_load_fp(length, off + 8)
	return true
}

fn (g &Gen) scalar_select(instr ssa.Instruction) bool {
	if instr.operands.len != 3 || instr.typ <= 0 || g.is_float_type(instr.typ) { return false }
	for i in 1 .. 3 {
		id := instr.operands[i]
		if !g.regalloc_scalar(id) || g.m.values[id].typ != instr.typ { return false }
	}
	return true
}

// An immediately branched-on equality has no other use of its x0 result.
// Send known outcomes straight to the successor, bypassing the shared CSET
// and its replacement branch. Keep local skips for the long-branch retry.
fn (mut g Gen) redirect_eq_shortcut(val_id int, pos int, equal bool) bool {
	if g.long_branches || g.value_home_reg(val_id) != 1 { return false }
	call := g.m.instrs[g.m.values[val_id].index]
	ids := g.m.blocks[call.block].instrs
	if ids.len < 2 || ids[ids.len - 2] != val_id { return false }
	last := g.m.values[ids.last()]
	if last.kind != .instruction { return false }
	br := g.m.instrs[last.index]
	if br.op != .br || br.operands.len != 3 || br.operands[0] != val_id { return false }
	// Both B.cond and CBZ use imm19 in bits 5..23.
	g.text_words[pos] &= ~u32(0x00ffffe0)
	g.pending_jmps << PendingJmp{
		conditional: true
		text_pos:    pos * 4
		block_id:    int(br.operands[if equal { 1 } else { 2 }])
	}
	return true
}

// Use the largest power-of-two load that fits. A second load ending at
// the last byte can overlap the first without reading outside the string.
fn (mut g Gen) compare_short_literal(val_id int, literal string) {
	width := if literal.len >= 8 {
		8
	} else if literal.len >= 4 {
		4
	} else if literal.len >= 2 {
		2
	} else {
		1
	}
	tail := literal.len - width
	// Keep the pointer in x0 until the first word matches.
	g.emit_integer_load(2, 0, width, 0, false)
	mut first := u64(0)
	mut last := u64(0)
	for i in 0 .. width {
		first |= u64(literal[i]) << (8 * i)
		last |= u64(literal[tail + i]) << (8 * i)
	}
	if first < 4096 {
		g.emit32(asm_cmp_imm(Reg(2), u32(first)))
	} else {
		g.emit_mov_imm(1, i64(first))
		g.emit32(asm_cmp_reg(Reg(2), Reg(1)))
	}
	if tail > 0 {
		mismatch := g.text_words.len
		g.emit32(0)
		g.emit32(match width {
			2 { asm_ldur_h(Reg(2), Reg(0), i32(tail)) }
			4 { asm_ldur_w(Reg(2), Reg(0), i32(tail)) }
			else { asm_ldur(Reg(2), Reg(0), i32(tail)) }
		})
		g.emit_mov_imm(3, i64(last))
		g.emit32(asm_cmp_reg(Reg(2), Reg(3)))
		g.text_words[mismatch] = asm_b_cond(cond_ne, i32(g.text_words.len - mismatch))
		g.redirect_eq_shortcut(val_id, mismatch, false)
	}
}

// A loaded native string has a stack slot or an address retained through
// the call. Comparing it with an empty literal only needs its length.
fn (g &Gen) empty_string_operand(instr ssa.Instruction) ?int {
	if instr.op != .call || instr.operands.len != 3 || g.freestanding { return none }
	ref := g.m.values[instr.operands[0]]
	if ref.kind != .func_ref || ref.name !in ['string__eq', 'fast_string_eq']
		|| ref.index < 0 || ref.index >= g.m.funcs.len || g.m.funcs[ref.index].is_c_extern
		|| 'memcmp' in g.m.export_c_names {
		return none
	}
	for i in 1 .. 3 {
		id := instr.operands[i]
		value := g.m.values[id]
		if value.kind != .instruction || g.m.instrs[value.index].op != .load { continue }
		literal := g.m.values[instr.operands[3 - i]]
		if value.typ != literal.typ || !g.native_string_eq_layout(value.typ) { return none }
		if literal.kind == .string_literal && literal.name.len == 0 { return id }
		if literal.kind != .instruction { return none }
		init := g.m.instrs[literal.index]
		if init.op == .inline_string_init && init.operands.len == 3
			&& g.m.values[init.operands[0]].kind == .string_literal
			&& g.is_zero_const(init.operands[1]) {
			return id
		}
	}
	return none
}

fn (g &Gen) native_string_eq_layout(typ ssa.TypeID) bool {
	if typ <= 0 || typ >= g.m.type_store.types.len { return false }
	layout := g.m.type_store.types[typ]
	return layout.kind == .struct_t && layout.fields.len == 3
		&& layout.field_names == ['str', 'len', 'is_lit'] && g.m.struct_field_size(typ, 1) == 8
}

// gen_string_eq compares native string descriptors in place. Keep the normal
// runtime call when the target supplies its own memory comparison.
fn (mut g Gen) gen_string_eq(val_id int, instr ssa.Instruction) bool {
	if instr.operands.len != 3 || g.freestanding || 'memcmp' in g.m.export_c_names {
		return false
	}
	a := instr.operands[1]
	b := instr.operands[2]
	typ := g.m.values[a].typ
	if typ != g.m.values[b].typ || !g.native_string_eq_layout(typ) { return false }
	left := g.descriptor_slot(a) or { return false }
	right := g.descriptor_slot(b) or { return false }
	if g.value_home_reg(a) == literal_home || g.value_home_reg(b) == literal_home {
		// Load a constant directly and avoid accessing its data on a length mismatch.
		lit := if g.value_home_reg(b) == literal_home { b } else { a }
		other := if lit == a { b } else { a }
		init := g.m.instrs[g.m.values[lit].index]
		if g.value_home_reg(other) == literal_home {
			g.gen_instr(other)
		}
		off := if lit == a { right } else { left }
		load_data := g.load_eq_length(other, off, 0, 2)
		length := parse_arm64_int(g.m.values[init.operands[1]].name)
		if length >= 0 && length <= 4095 {
			g.emit32(asm_cmp_imm(Reg(2), u32(length)))
		} else {
			g.emit_mov_imm(3, length)
			g.emit32(asm_cmp_reg(Reg(2), Reg(3)))
		}
		literal := g.m.values[init.operands[0]].name
		if length != 0 {
			mismatch := g.text_words.len
			g.emit32(0)
			if load_data { g.emit_load_fp(0, off) }
			if length > 0 && length <= 16 && length == literal.len {
				g.compare_short_literal(val_id, literal)
			} else {
				g.emit_string_address(init.operands[0], 1)
				g.compare_bytes_libc()
			}
			g.text_words[mismatch] = asm_b_cond(cond_ne, i32(g.text_words.len - mismatch))
			g.redirect_eq_shortcut(val_id, mismatch, false)
		}
		g.emit32(asm_cset_eq(Reg(8)))
		g.store_val(8, val_id)
		return true
	}
	load_left := g.load_eq_length(a, left, 0, 2)
	load_right := g.load_eq_length(b, right, 1, 3)
	g.emit32(asm_cmp_reg(Reg(2), Reg(3)))
	mismatch := g.text_words.len
	g.emit32(0)
	g.emit32(0)
	if load_left { g.emit_load_fp(0, left) }
	if load_right { g.emit_load_fp(1, right) }
	// The local CSET follows the pointer comparison and two-instruction
	// libc comparison. Only redirected branches can expand the latter.
	done := g.text_words.len + 4
	g.text_words[mismatch] = asm_b_cond(cond_ne, i32(done - mismatch))
	g.text_words[mismatch + 1] = asm_cbz(Reg(2), i32(done - mismatch - 1))
	g.redirect_eq_shortcut(val_id, mismatch, false)
	g.redirect_eq_shortcut(val_id, mismatch + 1, true)
	g.emit_bytes_equal(val_id, true)
	return true
}

// emit_bytes_equal leaves the equality flag for CSET or its replacement branch.
fn (mut g Gen) emit_bytes_equal(val_id int, nonempty bool) {
	g.emit32(asm_cmp_reg(Reg(0), Reg(1)))
	g.emit32(asm_b_cond(cond_eq, 3))
	redirected := g.redirect_eq_shortcut(val_id, g.text_words.len - 1, true)
	// Only expand a branched-on string comparison. All three shortcuts now
	// target successor blocks directly, so their local skips need no fixups.
	if nonempty && redirected {
		g.compare_short_strings(val_id)
	} else {
		g.compare_bytes_libc()
	}
	g.emit32(asm_cset_eq(Reg(8)))
	g.store_val(8, val_id)
}

fn (mut g Gen) compare_bytes_libc() {
	sym := g.macho.add_undefined('_' + g.c_symbol_name('memcmp', true))
	g.macho.add_reloc(g.text_offset(), sym, arm64_reloc_branch26, true)
	g.emit32(asm_bl(0))
	g.emit32(asm_cmp_imm_w(Reg(0), 0))
}

// Both strings have the same nonzero length in x2. Compare the first
// and last words, overlapping when needed without reading past either end.
fn (mut g Gen) compare_short_strings(val_id int) {
	g.emit32(asm_cmp_imm(Reg(2), 16))
	g.emit32(asm_b_cond(cond_ls, 4))
	g.compare_bytes_libc()
	mut done := [4]int{}
	done[0] = g.text_words.len
	g.emit32(0)
	// SUBS handles the inclusive 8..16 range and computes its tail offset.
	// Below 8, test length bits and defer the offset until the prefix matches.
	g.emit32(asm_subs_imm(Reg(5), Reg(2), 8))
	for i, bit in [3, 2, 1] {
		width := 1 << bit
		smaller := g.text_words.len
		g.emit32(0)
		g.emit_integer_load(3, 0, width, 0, false)
		g.emit_integer_load(4, 1, width, 0, false)
		g.emit32(asm_cmp_reg(Reg(3), Reg(4)))
		// Skip both tail loads and the comparison on a prefix mismatch.
		mismatch := g.text_words.len
		g.emit32(0)
		if width < 8 {
			g.emit32(asm_sub_imm(Reg(5), Reg(2), u32(width)))
		}
		// LDR X/W/H with an unscaled byte index in x5.
		load := match width {
			8 { u32(0xf8656800) }
			4 { u32(0xb8656800) }
			else { u32(0x78656800) }
		}
		g.emit32(load | 3) // [x0, x5]
		g.emit32(load | (1 << 5) | 4) // [x1, x5]
		g.emit32(asm_cmp_reg(Reg(3), Reg(4)))
		g.text_words[mismatch] = asm_b_cond(cond_ne, i32(g.text_words.len - mismatch))
		g.redirect_eq_shortcut(val_id, mismatch, false)
		done[i + 1] = g.text_words.len
		g.emit32(0)
		skip := i32(g.text_words.len - smaller)
		g.text_words[smaller] = if width == 8 {
			asm_b_cond(cond_lo, skip)
		} else {
			asm_test_bit(Reg(2), u32(bit), false, skip)
		}
	}
	g.emit32(asm_ldr_b(Reg(3), Reg(0)))
	g.emit32(asm_ldr_b(Reg(4), Reg(1)))
	g.emit32(asm_cmp_reg(Reg(3), Reg(4)))
	for pos in done {
		g.text_words[pos] = asm_b(i32(g.text_words.len - pos))
	}
}

// Empty arrays have no backing allocation. Initialize the native 64-bit
// descriptor in the result slot just as generate_array_new_body does.
fn (mut g Gen) gen_empty_array(val_id int, instr ssa.Instruction, name string) bool {
	if instr.operands.len != 4 || g.freestanding || instr.typ <= 0 { return false }
	first := if name == 'array_new' { 2 } else { 1 }
	if !g.is_zero_const(instr.operands[first]) || !g.is_zero_const(instr.operands[first + 1]) {
		return false
	}
	typ := g.m.type_store.types[instr.typ]
	if typ.kind != .struct_t || typ.field_names != ['data', 'offset', 'len', 'cap', 'flags',
		'element_size']
		|| g.m.type_size(instr.typ) != 48 || g.m.struct_field_offset(instr.typ, 4) != 32
		|| g.m.struct_field_offset(instr.typ, 5) != 40 {
		return false
	}
	off := g.stack_slot(val_id) or { return false }
	size := g.load_val(instr.operands[if first == 2 { 1 } else { 3 }], 9)
	g.emit_store_pair_fp(int(xzr), int(xzr), off)
	g.emit_store_pair_fp(int(xzr), int(xzr), off + 16)
	g.emit_mov_imm(8, 16) // managed storage
	g.emit_store_pair_fp(8, size, off + 32)
	return true
}

// Handle common append widths before creating the frame for growth, slice
// cloning and memcpy. Keep x0 (array) and x1 (source) intact for fallback.
fn (mut g Gen) emit_array_push_leaf(func &ssa.Function) bool {
	if func.params.len != 2 || func.typ != 0 { return false }
	typ := g.ptr_elem_type(func.params[0])
	if typ <= 0 || g.m.type_store.types[typ].fields.len != 6 || g.m.type_size(typ) != 48
		|| g.m.struct_field_offset(typ, 2) != 16 || g.m.struct_field_size(typ, 2) != 8
		|| g.m.struct_field_size(typ, 3) != 8 || g.m.struct_field_size(typ, 5) != 8
		|| g.m.struct_field_offset(typ, 3) != 24 || g.m.struct_field_offset(typ, 4) != 32
		|| g.m.struct_field_offset(typ, 5) != 40 {
		return false
	}
	g.emit32(asm_ldp_offset(Reg(2), Reg(3), Reg(0), 2))
	g.emit32(asm_cmp_reg(Reg(2), Reg(3)))
	full := g.text_words.len
	g.emit32(0)
	// Load the flags (low word) and element size together.
	g.emit32(asm_ldp_offset(Reg(4), Reg(3), Reg(0), 4))
	slice := g.text_words.len
	g.emit32(0)
	g.emit32(asm_ldr(Reg(4), Reg(0)))
	g.emit32(asm_madd(Reg(4), Reg(2), Reg(3), Reg(4)))
	g.emit32(asm_add_imm(Reg(2), Reg(2), 1))
	for width in [8, 1, 4, 24, 16, 32, 48, 2] {
		g.emit32(asm_cmp_imm(Reg(3), u32(width)))
		next := g.text_words.len
		g.emit32(0)
		if width < 16 {
			g.emit_integer_load(5, 1, width, 0, false)
			g.emit32(match width {
				1 { asm_str_imm_b(Reg(5), Reg(4), 0) }
				2 { asm_str_imm_h(Reg(5), Reg(4), 0) }
				4 { asm_str_imm_w(Reg(5), Reg(4), 0) }
				else { asm_str(Reg(5), Reg(4)) }
			})
		} else if width == 16 {
			g.emit32(asm_ldr_q_imm(16, Reg(1), 0))
			g.emit32(asm_str_q_imm(16, Reg(4), 0))
		} else if width == 32 {
			g.emit32(asm_ldp_q_offset(16, 17, Reg(1), 0))
			g.emit32(asm_stp_q_offset(16, 17, Reg(4), 0))
		} else {
			g.emit32(asm_vector_group(Reg(1), width, true))
			g.emit32(asm_vector_group(Reg(4), width, false))
		}
		g.emit32(asm_str_imm(Reg(2), Reg(0), 2))
		g.emit32(asm_ret())
		g.text_words[next] = asm_b_cond(cond_ne, i32(g.text_words.len - next))
	}
	// An unsigned range check admits 64..512 bytes. Keep x1 intact
	// until the last fallback branch, then advance it with each load.
	g.emit32(asm_sub_imm(Reg(5), Reg(3), 64))
	g.emit32(asm_cmp_imm(Reg(5), 512 - 64))
	outside := g.text_words.len
	g.emit32(0)
	exact := g.text_words.len
	g.emit32(0)
	start := g.text_words.len
	g.emit32(asm_vector_group_post(Reg(1), 16, true))
	g.emit32(asm_vector_group_post(Reg(4), 16, false))
	g.emit32(asm_sub_imm(Reg(5), Reg(5), 64) | u32(0x20000000)) // SUBS
	g.emit32(asm_b_cond(cond_gt, i32(start - g.text_words.len)))
	// x5 is now in [-63, 0]. End the last group exactly at the element
	// boundary, overlapping the previous group for nonmultiples of 64.
	g.emit32(asm_add_reg(Reg(1), Reg(1), Reg(5)))
	g.emit32(asm_add_reg(Reg(4), Reg(4), Reg(5)))
	g.text_words[exact] = asm_cbz(Reg(5), i32(g.text_words.len - exact))
	g.emit32(asm_vector_group(Reg(1), 64, true))
	g.emit32(asm_vector_group(Reg(4), 64, false))
	g.emit32(asm_str_imm(Reg(2), Reg(0), 2))
	g.emit32(asm_ret())
	g.text_words[outside] = asm_b_cond(cond_hi, i32(g.text_words.len - outside))
	g.text_words[full] = asm_b_cond(cond_ge, i32(g.text_words.len - full))
	// TBNZ w4, #6, fallback tests ArrayFlags.is_slice.
	g.text_words[slice] = u32(0x37300004) | (u32(g.text_words.len - slice) << 5)
	return true
}

fn (mut g Gen) gen_bit_count(val_id int, arg int, op string) {
	src := Reg(g.load_val(arg, 8))
	width := if op.ends_with('_32') { 32 } else { 64 }
	if op.starts_with('ones_count_') {
		// Scalar FMOV clears the upper lanes. The byte sum fits even for all ones.
		g.emit32(if width == 32 { asm_fmov_s_w(0, src) } else { asm_fmov_d_x(0, src) })
		g.emit32(0x0e205800) // CNT v0.8b, v0.8b
		g.emit32(0x0e31b800) // ADDV b0, v0.8b
		g.emit32(asm_fmov_w_s(8, 0))
	} else if op.starts_with('trailing_zeros_') {
		g.emit32(asm_rbit(8, src, width))
		g.emit32(asm_clz(8, 8, width))
	} else {
		g.emit32(asm_clz(8, src, width))
	}
	g.store_val(8, val_id)
}

fn (g &Gen) call_is_inline(instr ssa.Instruction) bool {
	if _ := g.m.arm64_bit_count(instr) { return true }
	if _ := g.empty_string_operand(instr) { return true }
	return g.array_get_is_inline(instr)
}

// array_get_is_inline lets allocation account for the same descriptor
// layout as emission. Only loaded descriptors are guaranteed a home here.
fn (g &Gen) array_get_is_inline(instr ssa.Instruction) bool {
	if instr.op != .call || instr.operands.len != 3 { return false }
	ref := g.m.values[instr.operands[0]]
	if ref.kind != .func_ref || ref.name != 'array_get' || ref.index < 0
		|| ref.index >= g.m.funcs.len || g.m.funcs[ref.index].is_c_extern {
		return false
	}
	arr := g.m.values[instr.operands[1]]
	return arr.kind == .instruction && g.m.instrs[arr.index].op == .load && g.array_get_layout(instr)
}

fn (g &Gen) array_get_layout(instr ssa.Instruction) bool {
	if instr.operands.len != 3 {
		return false
	}
	arr := instr.operands[1]
	typ := g.m.values[arr].typ
	if typ <= 0 || typ >= g.m.type_store.types.len {
		return false
	}
	layout := g.m.type_store.types[typ]
	if layout.kind != .struct_t || layout.field_names.len != 6
		|| layout.field_names[0] != 'data' || layout.field_names[5] != 'element_size' {
		return false
	}
	size_width := g.m.struct_field_size(typ, 5)
	if size_width !in [4, 8] || g.m.struct_field_offset(typ, 5) % size_width != 0 {
		return false
	}
	return true
}

// gen_array_get lowers the runtime address calculation. The caller already
// emitted the bounds check. Read the descriptor in place, avoiding an ABI copy.
fn (mut g Gen) gen_array_get(val_id int, instr ssa.Instruction) bool {
	if !g.array_get_layout(instr) { return false }
	arr := instr.operands[1]
	typ := g.m.values[arr].typ
	size_width := g.m.struct_field_size(typ, 5)
	off := g.descriptor_slot(arr) or { return false }
	size_off := off + g.m.struct_field_offset(typ, 5)
	sp_off := g.stack_size + g.transient_stack_size + size_off
	index := g.m.values[instr.operands[2]]
	mut shift := -1
	if index.kind == .constant && g.m.type_store.types[index.typ].kind == .int_t {
		n := parse_arm64_int(index.name)
		if n == 0 {
			// The caller checked bounds. Element zero needs only the data pointer.
			if g.value_home_reg(arr) == indirect_arg_home {
				src := g.m.instrs[g.m.values[arr].index].operands[0]
				base := g.load_val(src, 9)
				g.emit32(asm_ldr(Reg(8), Reg(base)))
			} else {
				g.emit_load_fp(8, off)
			}
			g.store_val(8, val_id)
			return true
		}
		if n > 0 && n & (n - 1) == 0 {
			shift = mathbits.trailing_zeros_64(u64(n))
		}
	}
	idx := if shift < 0 { g.load_val(instr.operands[2], 8) } else { 0 }
	if g.value_home_reg(arr) == indirect_arg_home {
		src := g.m.instrs[g.m.values[arr].index].operands[0]
		base := g.load_val(src, 9)
		offset := u32(g.m.struct_field_offset(typ, 5) / size_width)
		g.emit32(if size_width == 8 {
			asm_ldr_imm(Reg(10), Reg(base), offset)
		} else {
			asm_ldr_imm_w(Reg(10), Reg(base), offset)
		})
		g.emit32(asm_ldr(Reg(9), Reg(base)))
	} else {
		g.emit_load_fp(9, off)
		if size_width == 8 {
			g.emit_load_fp(10, size_off)
		} else if sp_off >= 0 && sp_off < 16384 && sp_off % 4 == 0 {
			g.emit32(asm_ldr_imm_w(Reg(10), sp, u32(sp_off / 4)))
		} else {
			g.emit_lea_fp(10, size_off)
			g.emit32(asm_ldr_w(Reg(10), Reg(10)))
		}
	}
	if shift >= 0 {
		g.emit32(asm_add_reg_lsl(8, 9, 10, u32(shift)))
	} else {
		g.emit32(asm_madd(Reg(8), Reg(idx), Reg(10), Reg(9)))
	}
	g.store_val(8, val_id)
	return true
}

// gen_small_memory_call lowers fixed-size copies and zero fills without
// setting up a libc call. Access exactly the requested bytes and preserve
// the destination pointer for callers that use the return value.
fn (mut g Gen) gen_small_memory_call(val_id int, instr ssa.Instruction, zero_fill bool) bool {
	if instr.operands.len != 4 || g.freestanding {
		return false
	}
	count := g.m.values[instr.operands[3]]
	if count.kind != .constant || g.m.type_store.types[count.typ].kind != .int_t {
		return false
	}
	bytes := parse_arm64_int(count.name)
	if bytes !in [1, 2, 4, 8, 16, 24, 32, 48, 64]
		&& (zero_fill || bytes <= 64 || bytes > 128 || bytes % 8 != 0) {
		return false
	}
	if g.m.type_store.types[g.m.values[instr.operands[1]].typ].kind != .ptr_t
		|| (instr.typ != 0 && g.m.type_store.types[instr.typ].kind !in [.void_t, .ptr_t]) {
		return false
	}
	arg := g.m.values[instr.operands[2]]
	if zero_fill {
		if arg.kind != .constant || arg.name != '0' || g.m.type_store.types[arg.typ].kind != .int_t {
			return false
		}
	} else if g.m.type_store.types[arg.typ].kind != .ptr_t {
		return false
	}
	size := int(bytes)
	dst := g.load_val(instr.operands[1], 0)
	if zero_fill {
		if size <= 8 {
			g.emit_integer_store(int(xzr), dst, size, 0)
		} else if size == 64 {
			g.emit32(0x4f00e410) // movi v16.16b, #0
			g.emit32(asm_stp_q_offset(16, 16, Reg(dst), 0))
			g.emit32(asm_stp_q_offset(16, 16, Reg(dst), 2))
		} else {
			for i in 0 .. size / 16 {
				g.emit32(asm_stp_offset(xzr, xzr, Reg(dst), i32(i * 2)))
			}
			if size == 24 { g.emit32(asm_str_imm(xzr, Reg(dst), 2)) }
		}
	} else {
		src := g.load_val(instr.operands[2], 1)
		if size <= 8 {
			g.emit_integer_load(9, src, size, 0, false)
			g.emit_integer_store(9, dst, size, 0)
		} else if size == 16 {
			g.emit32(asm_ldr_q_imm(16, Reg(src), 0))
			g.emit32(asm_str_q_imm(16, Reg(dst), 0))
		} else if size == 32 {
			g.emit32(asm_ldp_q_offset(16, 17, Reg(src), 0))
			g.emit32(asm_stp_q_offset(16, 17, Reg(dst), 0))
		} else {
			// Read the entire source first so overlapping moves remain safe.
			g.emit_grouped_copy(Reg(src), size, true)
			g.emit_grouped_copy(Reg(dst), size, false)
		}
	}
	if instr.typ != 0 && g.m.type_store.types[instr.typ].kind == .ptr_t {
		g.store_val(dst, val_id)
	}
	return true
}

// emit_small_copy_prefix copies up to 32 bytes inline, with the destination
// in x0, the source in x1 and the byte count in x2, as set up for memcpy or
// memmove. Each size class loads the first and last bytes before it stores,
// so overlapping ranges work too. Larger counts fall through to the call.
// It returns the branches that must skip the call.
fn (mut g Gen) emit_small_copy_prefix() []int {
	mut done := []int{cap: 6}
	// Copies below 16 bytes can skip the libc cutoff check. Keep x2
	// unchanged for larger copies and use x5 for the tail offset.
	g.emit32(asm_subs_imm(Reg(5), Reg(2), 16))
	small := g.text_words.len
	g.emit32(0)
	g.emit32(asm_cmp_imm(Reg(2), 32))
	to_call := g.text_words.len
	g.emit32(0)
	g.emit32(asm_ldr_q_imm(16, Reg(1), 0))
	g.emit32(0x3ce06800 | (5 << 16) | (1 << 5) | 17) // ldr q17, [x1, x5]
	g.emit32(asm_str_q_imm(16, Reg(0), 0))
	g.emit32(0x3ca06800 | (5 << 16) | 17) // str q17, [x0, x5]
	done << g.text_words.len
	g.emit32(0)
	g.text_words[small] = asm_b_cond(cond_lo, i32(g.text_words.len - small))
	// Below 16, the highest set bit selects the copy width. Only
	// compute the tail offset once we know which width to use.
	for bit in [3, 2, 1] {
		width := 1 << bit
		smaller := g.text_words.len
		g.emit32(0)
		g.emit32(asm_sub_imm(Reg(5), Reg(2), u32(width)))
		load, store := match width {
			8 { u32(0xf8606800), u32(0xf8206800) }
			4 { u32(0xb8606800), u32(0xb8206800) }
			else { u32(0x78606800), u32(0x78206800) }
		}
		g.emit_integer_load(3, 1, width, 0, false)
		g.emit32(load | (5 << 16) | (1 << 5) | 4) // [x1, x5]
		g.emit_integer_store(3, 0, width, 0)
		g.emit32(store | (5 << 16) | 4) // [x0, x5]
		done << g.text_words.len
		g.emit32(0)
		g.text_words[smaller] = asm_test_bit(Reg(2), u32(bit), false, i32(g.text_words.len - smaller))
	}
	empty := g.text_words.len
	g.emit32(0)
	g.emit32(asm_ldr_b(Reg(3), Reg(1)))
	g.emit32(asm_str_b(Reg(3), Reg(0)))
	done << g.text_words.len
	g.emit32(0)
	g.text_words[to_call] = asm_b_cond(cond_hi, i32(g.text_words.len - to_call))
	// The zero-byte test is a CBZ; mark it for patch_small_copy_exits.
	done << -empty - 1
	return done
}

// patch_small_copy_exits points the inline copy paths past the call.
fn (mut g Gen) patch_small_copy_exits(exits []int) {
	for pos in exits {
		if pos < 0 {
			at := -pos - 1
			g.text_words[at] = asm_cbz(Reg(2), i32(g.text_words.len - at))
		} else {
			g.text_words[pos] = asm_b(i32(g.text_words.len - pos))
		}
	}
}

// Deferred literals are rebuilt at each call. Only descriptors used by
// the same call need distinct slots. Stores and returns write directly to
// their destinations. Use the same layout when sizing and emitting the call.
fn (mut g Gen) call_literal_slots(instr ssa.Instruction, assign bool) int {
	if _ := g.empty_string_operand(instr) { return 0 }
	mut bytes := 0
	for i in 1 .. instr.operands.len {
		arg := instr.operands[i]
		if g.value_home_reg(arg) != literal_home { continue }
		if assign {
			g.set_stack_slot(arg, g.literal_slot_base + bytes)
		}
		bytes += 24
	}
	return bytes
}

// gen_call emits call output for arm64.
fn (mut g Gen) gen_call(val_id int, instr ssa.Instruction) {
	if instr.operands.len < 1 {
		return
	}
	if id := g.empty_string_operand(instr) {
		if g.value_home_reg(id) == indirect_arg_home {
			src := g.m.instrs[g.m.values[id].index].operands[0]
			base := g.load_val(src, 9)
			g.emit32(asm_ldr_imm(8, Reg(base), 1))
		} else {
			off := g.stack_slot(id) or { panic('missing string slot') }
			g.emit_load_fp(8, off + 8)
		}
		g.emit32(asm_cmp_imm(8, 0))
		if g.value_home_reg(val_id) != flags_home_base + int(cond_eq) {
			g.emit32(asm_cset_eq(8))
			g.store_val(8, val_id)
		}
		return
	}
	if op := g.m.arm64_bit_count(instr) {
		g.gen_bit_count(val_id, instr.operands[1], op)
		return
	}
	fn_ref_id := instr.operands[0]
	is_indirect := instr.op == .call_indirect
	mut is_c_extern := !is_indirect && fn_ref_id >= 0 && fn_ref_id < g.m.values.len
		&& g.m.values[fn_ref_id].kind == .func_ref && g.m.values[fn_ref_id].index >= 0
		&& g.m.values[fn_ref_id].index < g.m.funcs.len
		&& g.m.funcs[g.m.values[fn_ref_id].index].is_c_extern
	plan := g.direct_descriptor_plan(instr)
	if !is_indirect {
		g.call_literal_slots(instr, true)
		name := g.m.values[fn_ref_id].name
		if name in ['string__eq', 'fast_string_eq'] && !is_c_extern && g.gen_string_eq(val_id, instr) {
			return
		}
		for i in 1 .. instr.operands.len {
			arg := instr.operands[i]
			if g.value_home_reg(arg) == literal_home && plan.for_param(i - 1).words == 0 {
				g.gen_instr(arg)
			}
		}
	}
	if g.gen_simd_intrinsic(val_id, instr, g.m.values[fn_ref_id].name) {
		return
	}
	if g.gen_sqrt_intrinsic(val_id, instr, g.m.values[fn_ref_id].name, is_c_extern) {
		return
	}
	fn_ref := g.m.values[fn_ref_id]
	mut fn_name := ''
	if !is_indirect {
		fn_name = fn_ref.name
		if fn_name in ['array_new', '__new_array_noscan'] && !is_c_extern && g.gen_empty_array(val_id, instr, fn_name) {
			return
		}
		if fn_name == 'array_get' && !is_c_extern && g.gen_array_get(val_id, instr) {
			return
		}
		// A libc-shaped name the freestanding runtime defines calls that body.
		if mapped := g.m.export_c_names[fn_name] {
			fn_name = mapped
			is_c_extern = false
		}
	}
	if is_c_extern && fn_name in ['memcpy', 'memmove', 'memset']
		&& g.gen_small_memory_call(val_id, instr, fn_name == 'memset') {
		return
	}
	mut c_return_hfa := Arm64HfaLayout{}
	if is_c_extern {
		c_return_hfa = g.c_homogeneous_float_aggregate(instr.typ) or { Arm64HfaLayout{} }
	}
	ret_indirect := c_return_hfa.elements.len == 0 && g.is_large_struct_type(instr.typ)

	out_stack_size := g.call_stack_arg_size(instr)
	if out_stack_size > 0 {
		g.emit_sub_sp(out_stack_size)
		g.transient_stack_size = out_stack_size
	}

	mut arg_reg := 0
	mut float_reg := 0
	mut stack_off := 0
	pack_c_args := is_c_extern && g.m.target.os == 'macos'
	c_variadic_start := g.c_variadic_start(instr) or { -1 }
	for ai in 1 .. instr.operands.len {
		arg_id := instr.operands[ai]
		arg_val := g.m.values[arg_id]
		descriptor := plan.for_param(ai - 1)
		if descriptor.words != 0 {
			g.pass_descriptor(arg_id, descriptor)
			arg_reg++
			continue
		}
		if c_variadic_start >= 0 && ai - 1 >= c_variadic_start {
			stack_off = (stack_off + 7) & ~7
			if g.is_float_type(arg_val.typ) {
				if g.is_f32_type(arg_val.typ) {
					// C promotes an unnamed float argument to double before passing it.
					g.load_float_operand(arg_id, 16)
					g.emit32(asm_fmov_x_d(Reg(8), 16))
				} else {
					g.load_float_bits_to_reg(arg_id, 8)
				}
				g.emit_store_sp(8, stack_off)
				stack_off += 8
			} else {
				if g.is_large_struct_type(arg_val.typ) {
					if !g.emit_value_address(arg_id, 8) {
						g.emit_mov_imm(8, 0)
					}
					g.emit_store_sp(8, stack_off)
					stack_off += 8
					continue
				}
				n_words := g.call_arg_word_count(arg_val)
				if n_words > 1 {
					if off := g.stack_slot(arg_id) {
						for wi in 0 .. n_words {
							g.emit_load_fp(8, off + wi * 8)
							g.emit_store_sp(8, stack_off + wi * 8)
						}
					} else {
						src_reg := g.load_val(arg_id, 8)
						g.emit_store_sp(src_reg, stack_off)
						if arg_val.kind == .string_literal {
							g.emit_store_sp(10, stack_off + 8)
						}
					}
				} else {
					src_reg := g.load_val(arg_id, 8)
					g.emit_store_sp(src_reg, stack_off)
				}
				stack_off += n_words * 8
			}
			continue
		}
		if is_c_extern {
			if hfa := g.c_homogeneous_float_aggregate(arg_val.typ) {
				if float_reg + hfa.elements.len <= 8 {
					g.emit_homogeneous_float_aggregate(arg_id, hfa, float_reg)
					float_reg += hfa.elements.len
				} else {
					stack_off = (stack_off + 7) & ~7
					n_words := (g.m.type_size(arg_val.typ) + 7) / 8
					if off := g.stack_slot(arg_id) {
						for wi in 0 .. n_words {
							g.emit_load_fp(8, off + wi * 8)
							g.emit_store_sp(8, stack_off + wi * 8)
						}
					} else if g.emit_value_address(arg_id, 9) {
						for wi in 0 .. n_words {
							g.emit_load_reg_offset(Reg(8), Reg(9), wi * 8)
							g.emit_store_sp(8, stack_off + wi * 8)
						}
					}
					stack_off += n_words * 8
					float_reg = 8
				}
				continue
			}
		}

		if arg_val.kind == .string_literal && g.is_string_struct_type(arg_val.typ) {
			if arg_reg + 2 <= 8 {
				g.materialize_string(arg_id, arg_reg)
				g.emit32(asm_mov_reg(Reg(arg_reg + 1), Reg(10)))
				arg_reg += 2
			} else {
				stack_off = (stack_off + 7) & ~7
				g.materialize_string(arg_id, 8)
				g.emit_store_sp(8, stack_off)
				g.emit_store_sp(10, stack_off + 8)
				stack_off += 16
			}
		} else if g.is_float_type(arg_val.typ) {
			// Float args go in d0-d7 (separate from x0-x7). Move the bit pattern
			// into an x register then fmov into the float arg register.
			if float_reg < 8 {
				g.load_float_bits_to_reg(arg_id, 9)
				g.emit32(asm_fmov_d_x(float_reg, Reg(9)))
				float_reg++
			} else {
				g.load_float_bits_to_reg(arg_id, 8)
				stack_off = g.store_stack_scalar(8, stack_off, arg_val.typ, pack_c_args)
			}
		} else {
			arg_type_id := arg_val.typ
			arg_size := g.m.type_size(arg_type_id)
			if arg_size > 8 && g.is_value_aggregate_type(arg_type_id) {
				if arg_type_id > 0 && arg_type_id < g.m.type_store.types.len {
					if g.is_large_struct_type(arg_type_id) {
						if arg_reg < 8 {
							if !g.emit_value_address(arg_id, arg_reg) {
								g.emit_mov_imm(arg_reg, 0)
							}
							arg_reg += 1
						} else {
							stack_off = (stack_off + 7) & ~7
							if !g.emit_value_address(arg_id, 8) {
								g.emit_mov_imm(8, 0)
							}
							g.emit_store_sp(8, stack_off)
							stack_off += 8
						}
						continue
					}
					if g.value_home_reg(arg_id) == indirect_arg_home {
						// The allocator kept the original address live through call setup.
						src := g.m.instrs[arg_val.index].operands[0]
						if arg_reg + 2 <= 8 {
							g.emit_pair_load(src, arg_reg)
							arg_reg += 2
						} else {
							g.emit_pair_load(src, 8)
							if stack_off < 512 {
								g.emit32(asm_stp_offset(Reg(8), Reg(9), sp, i32(stack_off / 8)))
							} else {
								g.emit_store_sp(8, stack_off)
								g.emit_store_sp(9, stack_off + 8)
							}
							stack_off += 16
						}
						continue
					}
					if g.is_string_struct_type(arg_type_id) {
						if arg_reg + 2 <= 8 {
							if off := g.stack_slot(arg_id) {
								g.emit_load_string_regs_from_fp(off, arg_reg, arg_reg + 1, arg_type_id)
							} else {
								src_reg := g.load_val(arg_id, arg_reg)
								if src_reg != arg_reg {
									g.emit32(asm_mov_reg(Reg(arg_reg), Reg(src_reg)))
								}
								g.emit_mov_imm(arg_reg + 1, 0)
							}
							arg_reg += 2
						} else {
							stack_off = (stack_off + 7) & ~7
							if off := g.stack_slot(arg_id) {
								g.emit_load_string_regs_from_fp(off, 8, 10, arg_type_id)
								g.emit_store_sp(8, stack_off)
								g.emit_store_sp(10, stack_off + 8)
							} else {
								src_reg := g.load_val(arg_id, 8)
								g.emit_store_sp(src_reg, stack_off)
								g.emit_store_sp(int(xzr), stack_off + 8)
							}
							stack_off += 16
						}
						continue
					}
					n_words := (arg_size + 7) / 8
					if arg_reg + n_words <= 8 {
						if off := g.stack_slot(arg_id) {
							g.emit_load_argument_words(off, arg_reg, n_words)
						} else {
							src_reg := g.load_val(arg_id, arg_reg)
							if src_reg != arg_reg {
								g.emit32(asm_mov_reg(Reg(arg_reg), Reg(src_reg)))
							}
						}
						arg_reg += n_words
					} else {
						stack_off = (stack_off + 7) & ~7
						if off := g.stack_slot(arg_id) {
							for wi in 0 .. n_words {
								g.emit_load_fp(8, off + wi * 8)
								g.emit_store_sp(8, stack_off + wi * 8)
							}
						} else {
							src_reg := g.load_val(arg_id, 8)
							g.emit_store_sp(src_reg, stack_off)
						}
						stack_off += n_words * 8
					}
					continue
				}
			}

			if arg_val.kind == .instruction {
				arg_instr := g.m.instrs[arg_val.index]
				if arg_instr.op == .alloca {
					if _ := g.alloca_slot(arg_id) {
						if arg_reg < 8 {
							g.emit_alloca_address(arg_reg, arg_id)
							arg_reg += 1
						} else {
							stack_off = (stack_off + 7) & ~7
							g.emit_alloca_address(8, arg_id)
							g.emit_store_sp(8, stack_off)
							stack_off += 8
						}
						continue
					}
				}
			}

			if arg_reg < 8 {
				src_reg := g.load_val(arg_id, arg_reg)
				if src_reg != arg_reg {
					g.emit32(asm_mov_reg(Reg(arg_reg), Reg(src_reg)))
				}
				arg_reg += 1
			} else {
				src_reg := g.load_val(arg_id, 8)
				stack_off = g.store_stack_scalar(src_reg, stack_off, arg_val.typ, pack_c_args)
			}
		}
	}

	if ret_indirect {
		if g.value_home_reg(val_id) == return_buffer_home {
			src := g.result_pointer(8)
			if src != 8 { g.emit32(asm_mov_reg(Reg(8), Reg(src))) }
		} else if off := g.stack_slot(val_id) {
			g.emit_lea_fp(8, off)
		}
	}

	if fn_name == 'string_bytes_equal' && !is_indirect && !is_c_extern && !g.freestanding
		&& 'memcmp' !in g.m.export_c_names && instr.operands.len == 4 && g.is_bool_type(instr.typ)
		&& out_stack_size == 0 {
		g.emit_bytes_equal(val_id, false)
		return
	}
	if is_indirect {
		target_reg := g.load_val(fn_ref_id, 16)
		g.emit32(asm_blr(Reg(target_reg)))
	} else if plan.count != 0 {
		sym := g.macho.add_undefined(descriptor_entry(fn_ref.index))
		g.macho.add_reloc(g.text_offset(), sym, arm64_reloc_branch26, true)
		g.emit32(asm_bl(0))
	} else {
		// Short variable-length copies skip the libc call, as compilers inline
		// memcpy for small sizes. The arguments are already in x0-x2.
		mut copied := []int{}
		if is_c_extern && fn_name in ['memcpy', 'memmove'] && !g.freestanding
			&& instr.operands.len == 4 && out_stack_size == 0 && fn_name !in g.m.export_c_names {
			count := g.m.values[instr.operands[3]]
			if count.kind != .constant || parse_arm64_int(count.name) <= 32 {
				copied = g.emit_small_copy_prefix()
			}
		}
		target := if is_c_extern { -1 } else { g.fn_offsets[fn_name] or { -1 } }
		if target >= 0 {
			offset := (target - g.text_offset()) / 4
			g.emit32(asm_bl(i32(offset)))
		} else {
			sym_idx := g.macho.add_undefined('_' + g.c_symbol_name(fn_name, is_c_extern))
			g.macho.add_reloc(g.text_offset(), sym_idx, arm64_reloc_branch26, true)
			g.emit32(asm_bl(0))
		}
		g.patch_small_copy_exits(copied)
	}

	if out_stack_size > 0 {
		g.emit_add_sp(out_stack_size)
		g.transient_stack_size = 0
	}

	if c_return_hfa.elements.len > 0 {
		g.store_homogeneous_float_aggregate_result(val_id, c_return_hfa)
		return
	}
	// A forwarded two-word result stays in x0/x1 through the epilogue.
	if ret_indirect || g.value_home_reg(val_id) == return_buffer_home {
		return
	}

	if instr.typ != 0 {
		ret_size := g.m.type_size(instr.typ)
		if ret_size > 8 && g.is_value_aggregate_type(instr.typ) {
			if instr.typ > 0 && instr.typ < g.m.type_store.types.len {
				if off := g.stack_slot(val_id) {
					if ret_size <= 16 {
						g.emit_store_pair_fp(0, 1, off)
						return
					}
					n_words := (ret_size + 7) / 8
					for wi in 0 .. n_words {
						if wi < 8 {
							g.emit_store_fp(wi, off + wi * 8)
						}
					}
				}
				return
			}
		}
		conversion := g.text_words.len
		// Float results are returned in d0: move the bit pattern into x0.
		if g.is_float_type(instr.typ) || g.call_returns_float(fn_ref) {
			g.emit32(asm_fmov_x_d(Reg(0), 0))
		} else if g.is_bool_type(instr.typ) {
			// A C callee declared `bool` returns a C `bool` or an `int` (glibc's
			// isdigit gives 2048), and AAPCS64 leaves the upper half of x0
			// unspecified. C converts the int to bool, so test w0 for nonzero.
			// A V function generated here returns its bool as 0 or 1.
			if !g.calls_native_body(instr) {
				g.emit32(asm_cmp_imm_w(Reg(0), 0))
				g.emit32(asm_cset_ne(Reg(0)))
			}
		} else {
			// AAPCS64 leaves the bits above a narrow integer result
			// unspecified; a C callee's `int` (kern_return_t, u32 ports, CF
			// Boolean) must not compare as nonzero through them.
			g.emit_wrap_to_width(0, instr.typ)
		}
		// FMOV, CSET and integer extensions all write x0 through Rd.
		// Send the conversion directly to the allocated integer register.
		if g.text_words.len > conversion {
			home := g.value_home_reg(val_id)
			if home > 1 && home <= last_allocatable_reg {
				dst := if home <= 8 { home - 1 } else { home }
				g.text_words[g.text_words.len - 1] |= u32(dst)
				return
			}
		}
		g.store_val(0, val_id)
	}
}

fn (mut g Gen) emit_homogeneous_float_aggregate(arg_id int, layout Arm64HfaLayout, first_reg int) {
	if !g.emit_value_address(arg_id, 8) {
		return
	}
	if g.is_f32x4_layout(layout) && first_reg + layout.elements.len <= 8 {
		// A four-lane f32 aggregate is one member per consecutive FP register, so
		// it takes four single-register loads rather than one 128-bit load: `ldr q0`
		// fills the lanes of V0, and the callee reads V0..V3.
		for i, element in layout.elements {
			g.emit32(asm_ldr_s_imm(first_reg + i, Reg(8), u32(element.offset / 4)))
		}
		return
	}
	for i, element in layout.elements {
		mut address_reg := 8
		if element.offset > 0 {
			g.emit_mov_imm(10, i64(element.offset))
			g.emit32(asm_add_reg(Reg(10), Reg(8), Reg(10)))
			address_reg = 10
		}
		g.emit_load_typed(9, address_reg, element.typ)
		if g.is_f32_type(element.typ) {
			g.emit32(asm_fmov_s_w(first_reg + i, Reg(9)))
		} else {
			g.emit32(asm_fmov_d_x(first_reg + i, Reg(9)))
		}
	}
}

fn (mut g Gen) store_homogeneous_float_aggregate_result(val_id int, layout Arm64HfaLayout) {
	offset := g.stack_slot(val_id) or { return }
	for i, element in layout.elements {
		if g.is_f32_type(element.typ) {
			g.emit32(asm_fmov_w_s(Reg(8), i))
		} else {
			g.emit32(asm_fmov_x_d(Reg(8), i))
		}
		g.emit_lea_fp(9, offset + element.offset)
		g.emit_store_typed(8, 9, element.typ)
	}
}

// call_returns_float updates call returns float state for Gen.
fn (g &Gen) call_returns_float(fn_ref ssa.Value) bool {
	if fn_ref.kind == .func_ref && fn_ref.index >= 0 && fn_ref.index < g.m.funcs.len {
		return g.is_float_type(g.m.funcs[fn_ref.index].typ)
	}
	return false
}

// load_float_bits_to_reg loads the raw IEEE-754 bit pattern of a float value
// into integer register `reg` (handling float constants, which `load_val`
// cannot parse).
fn (mut g Gen) load_float_bits_to_reg(val_id int, reg int) {
	if val_id > 0 && val_id < g.m.values.len {
		val := g.m.values[val_id]
		if val.kind == .constant {
			if g.is_f32_type(val.typ) {
				f_val := f32(val.name.f64())
				bits := *unsafe { &u32(&f_val) }
				g.emit_mov_imm(reg, i64(bits))
			} else {
				f_val := val.name.f64()
				bits := *unsafe { &u64(&f_val) }
				g.emit_mov_imm(reg, i64(bits))
			}
			return
		}
	}
	home := g.load_val(val_id, reg)
	if home != reg {
		g.emit32(asm_mov_reg(Reg(reg), Reg(home)))
	}
}

// Darwin packs fixed C scalars at their natural alignment. The word-based
// reservation remains an upper bound, including padding before wider values.
fn (mut g Gen) store_stack_scalar(reg int, offset int, typ ssa.TypeID, packed bool) int {
	if packed {
		size := g.m.type_size(typ)
		if size in [1, 2, 4] {
			start := (offset + size - 1) & -size
			g.emit_integer_store(reg, int(sp), size, start / size)
			return start + size
		}
	}
	start := (offset + 7) & ~7
	g.emit_store_sp(reg, start)
	return start + 8
}

// call_stack_arg_size updates call stack arg size state for Gen.
fn (g &Gen) call_stack_arg_size(instr ssa.Instruction) int {
	mut arg_reg := 0
	mut float_reg := 0
	mut stack_words := 0
	fn_ref_id := instr.operands[0]
	fn_ref := g.m.values[fn_ref_id]
	is_c_extern := fn_ref.kind == .func_ref && fn_ref.index >= 0 && fn_ref.index < g.m.funcs.len
		&& g.m.funcs[fn_ref.index].is_c_extern
	c_variadic_start := g.c_variadic_start(instr) or { -1 }
	for ai in 1 .. instr.operands.len {
		arg_id := instr.operands[ai]
		if arg_id <= 0 || arg_id >= g.m.values.len {
			continue
		}
		arg_val := g.m.values[arg_id]
		if c_variadic_start >= 0 && ai - 1 >= c_variadic_start {
			stack_words += g.call_arg_word_count(arg_val)
			continue
		}
		if is_c_extern {
			if hfa := g.c_homogeneous_float_aggregate(arg_val.typ) {
				if float_reg + hfa.elements.len <= 8 {
					float_reg += hfa.elements.len
				} else {
					stack_words += (g.m.type_size(arg_val.typ) + 7) / 8
					float_reg = 8
				}
				continue
			}
		}
		if g.is_float_type(arg_val.typ) {
			if float_reg < 8 {
				float_reg++
			} else {
				stack_words += 1
			}
			continue
		}
		mut n_words := 1
		if arg_val.kind == .string_literal && g.is_string_struct_type(arg_val.typ) {
			n_words = 2
		} else {
			arg_size := g.m.type_size(arg_val.typ)
			if arg_size > 8 && g.is_value_aggregate_type(arg_val.typ) {
				n_words = if g.is_large_struct_type(arg_val.typ) { 1 } else { (arg_size + 7) / 8 }
			}
		}
		if arg_reg + n_words <= 8 {
			arg_reg += n_words
		} else {
			stack_words += n_words
		}
	}
	if stack_words == 0 {
		return 0
	}
	return (stack_words * 8 + 15) & ~0xF
}

fn (g &Gen) c_variadic_start(instr ssa.Instruction) ?int {
	// Darwin places unnamed arguments on the stack; Linux uses the usual
	// AAPCS64 integer and floating-point argument registers first.
	if g.m.target.is_linux() {
		return none
	}
	if instr.operands.len == 0 {
		return none
	}
	fn_ref_id := instr.operands[0]
	if fn_ref_id <= 0 || fn_ref_id >= g.m.values.len {
		return none
	}
	fn_ref := g.m.values[fn_ref_id]
	if fn_ref.kind != .func_ref || fn_ref.index < 0 || fn_ref.index >= g.m.funcs.len {
		return none
	}
	function := g.m.funcs[fn_ref.index]
	if !function.is_c_extern || !function.is_variadic {
		return none
	}
	return function.variadic_start
}

fn (g &Gen) call_arg_word_count(value ssa.Value) int {
	if value.kind == .string_literal && g.is_string_struct_type(value.typ) {
		return 2
	}
	size := g.m.type_size(value.typ)
	if size > 8 && g.is_value_aggregate_type(value.typ) {
		return if g.is_large_struct_type(value.typ) { 1 } else { (size + 7) / 8 }
	}
	return 1
}

// emit_value_address emits emit value address output for arm64.
fn (mut g Gen) emit_value_address(val_id int, reg int) bool {
	if val_id <= 0 || val_id >= g.m.values.len {
		return false
	}
	if g.value_home_reg(val_id) == indirect_arg_home {
		src := g.m.instrs[g.m.values[val_id].index].operands[0]
		base := g.load_val(src, reg)
		if base != reg { g.emit32(asm_mov_reg(Reg(reg), Reg(base))) }
		return true
	}
	val := g.m.values[val_id]
	match val.kind {
		.global {
			g.emit_global_addr(reg, val.name)
			return true
		}
		.instruction {
			instr := g.m.instrs[val.index]
			if instr.op == .alloca {
				if _ := g.alloca_slot(val_id) {
					g.emit_alloca_address(reg, val_id)
					return true
				}
			}
			if off := g.stack_slot(val_id) {
				g.emit_lea_fp(reg, off)
				return true
			}
		}
		.phi_result {
			if off := g.stack_slot(val_id) {
				g.emit_lea_fp(reg, off)
				return true
			}
		}
		.argument {
			if off := g.stack_slot(val_id) {
				g.emit_lea_fp(reg, off)
				return true
			}
		}
		else {}
	}

	return false
}

fn (g &Gen) can_copy_directly(id int, next int) bool {
	value := g.m.values[id]
	src := g.m.instrs[value.index].operands[0]
	consumer := g.m.instrs[g.m.values[next].index]
	size := g.m.type_size(value.typ)
	if g.aggregate_load_size(src, value.typ) != size { return false }
	if consumer.op == .ret {
		return size == 16 || g.cur_func_sret_offset != 0 || g.cur_func_sret_reg != 0
	}
	return g.aggregate_store_size(consumer.operands[1], value.typ) == size
}

// Up to 256 bytes fit in v16-v31, so a direct copy can load the entire
// source before storing.
fn (mut g Gen) emit_grouped_copy(base Reg, size int, load bool) {
	mut i := 4
	// Three or more groups pay for a scratch pointer. ADD also accepts SP.
	// Keep the original base for the offset tail and any partial word.
	if size >= 192 && base != Reg(13) {
		g.emit32(asm_add_imm(Reg(13), base, 0))
		i = 0
		for i + 4 <= size / 16 {
			g.emit32(asm_vector_group_post(Reg(13), 16 + i, load))
			i += 4
		}
	} else {
		g.emit32(asm_vector_group(base, arm64_min_int(size, 64), load))
		if size <= 64 { return }
	}
	for i + 1 < size / 16 {
		g.emit32(if load {
			asm_ldp_q_offset(16 + i, 17 + i, base, i32(i))
		} else {
			asm_stp_q_offset(16 + i, 17 + i, base, i32(i))
		})
		i += 2
	}
	if i < size / 16 {
		g.emit32(if load {
			asm_ldr_q_imm(16 + i, base, u32(i))
		} else {
			asm_str_q_imm(16 + i, base, u32(i))
		})
		i++
	}
	if size & 8 != 0 {
		g.emit32(if load {
			asm_ldr_d_imm(16 + i, base, u32(i * 2))
		} else {
			asm_str_d_imm(16 + i, base, u32(i * 2))
		})
	}
}

// emit_direct_copy reads the entire value before writing any bytes to a
// possibly overlapping destination.
fn (mut g Gen) emit_direct_copy(id int, next int) {
	value := g.m.values[id]
	src := g.m.instrs[value.index].operands[0]
	consumer := g.m.instrs[g.m.values[next].index]
	returning := consumer.op == .ret
	size := g.m.type_size(value.typ)
	// A complete two-word load can target the ABI result registers directly.
	if returning && size == 16 {
		g.emit_pair_load(src, 0)
		g.emit_function_return()
		return
	}
	if !returning {
		if src_off := g.copy_slot(src) {
			if dst_off := g.copy_slot(consumer.operands[1]) {
				if g.emit_slot_copy(src_off, dst_off, size) { return }
			}
		}
	}
	from := Reg(g.load_val(src, 9))
	if !g.freestanding && (size in [24, 48] || (size >= 64 && size <= 256)) {
		// Finish all loads before reusing x9 or writing overlapping data.
		g.emit_grouped_copy(from, size, true)
		to := if returning { g.result_pointer(9) } else { g.load_val(consumer.operands[1], 9) }
		g.emit_grouped_copy(Reg(to), size, false)
		if returning { g.emit_function_return() }
		return
	}
	for i := 0; i < size / 16 - 1; i += 2 {
		g.emit32(asm_ldp_q_offset(16 + i, 17 + i, from, i32(i)))
	}
	if size & 16 != 0 {
		i := size / 16 - 1
		g.emit32(asm_ldr_q_imm(16 + i, from, u32(i)))
	}
	if size & 8 != 0 {
		g.emit32(asm_ldr_imm(Reg(10), from, u32(size / 8 - 1)))
	}
	mut to := Reg(9)
	if returning {
		to = Reg(g.result_pointer(9))
	} else {
		to = Reg(g.load_val(consumer.operands[1], 9))
	}
	for i := 0; i < size / 16 - 1; i += 2 {
		g.emit32(asm_stp_q_offset(16 + i, 17 + i, to, i32(i)))
	}
	if size & 16 != 0 {
		i := size / 16 - 1
		g.emit32(asm_str_q_imm(16 + i, to, u32(i)))
	}
	if size & 8 != 0 {
		g.emit32(asm_str_imm(Reg(10), to, u32(size / 8 - 1)))
	}
	if returning { g.emit_function_return() }
}

// Advance scratch pointers so callers can still copy a partial word.
fn (mut g Gen) emit_large_copy(ptr int, off int, words int, to_stack bool) {
	g.emit_lea_fp(12, off)
	g.emit32(asm_mov_reg(Reg(13), Reg(ptr)))
	src := if to_stack { Reg(13) } else { Reg(12) }
	dst := if to_stack { Reg(12) } else { Reg(13) }
	// Unroll a single chunk and its tail without setting up a loop.
	mut remaining := words
	if words >= 64 {
		g.emit_mov_imm(10, i64(words / 32))
		start := g.text_words.len
		for _ in 0 .. 4 {
			g.emit32(asm_vector_group_post(src, 16, true))
			g.emit32(asm_vector_group_post(dst, 16, false))
		}
		g.emit32(asm_sub_imm(Reg(10), Reg(10), 1))
		g.emit32(asm_cbnz(Reg(10), i32(start - g.text_words.len)))
		remaining %= 32
	}
	for remaining >= 8 {
		g.emit32(asm_vector_group_post(src, 16, true))
		g.emit32(asm_vector_group_post(dst, 16, false))
		remaining -= 8
	}
	mut wi := 0
	for wi + 3 < remaining {
		g.emit32(asm_ldp_q_offset(16, 17, src, i32(wi / 2)))
		g.emit32(asm_stp_q_offset(16, 17, dst, i32(wi / 2)))
		wi += 4
	}
	if wi + 1 < remaining {
		g.emit32(asm_ldp_offset(Reg(10), Reg(11), src, i32(wi)))
		g.emit32(asm_stp_offset(Reg(10), Reg(11), dst, i32(wi)))
		wi += 2
	}
	if wi < remaining {
		g.emit32(asm_ldr_imm(Reg(10), src, u32(wi)))
		g.emit32(asm_str_imm(Reg(10), dst, u32(wi)))
	}
}

// emit_aggregate_words copies whole words between an SSA slot and a pointer.
// Use caller-saved v16-v31 outside the argument and allocated float registers.
// Integer pairs and individual words handle the tail and freestanding targets.
fn (mut g Gen) emit_aggregate_words(ptr int, off int, words int, to_stack bool) {
	// Beyond v16-v31 capacity, stream 64 bytes at a time.
	if !g.freestanding && words > 32 {
		g.emit_large_copy(ptr, off, words, to_stack)
		return
	}
	if !g.freestanding && (words in [3, 6] || words >= 8) && ptr != 12 {
		// LD1/ST1 have no displacement. Use SP directly for the bottom slot.
		mut slot := sp
		if g.stack_size + g.transient_stack_size + off != 0 {
			slot = Reg(12)
			g.emit_lea_fp(12, off)
		}
		src := if to_stack { Reg(ptr) } else { slot }
		dst := if to_stack { slot } else { Reg(ptr) }
		g.emit_grouped_copy(src, words * 8, true)
		g.emit_grouped_copy(dst, words * 8, false)
		return
	}
	mut wi := 0
	if words >= 2 {
		mut base := sp
		from_sp := g.stack_size + g.transient_stack_size + off
		mut start := from_sp / 8
		if off >= -512 && off < 0 && off % 8 == 0 && off / 8 + words <= 64 {
			base = g.local_base()
			start = off / 8
		} else if !g.freestanding && words in [2, 3] && start + words > 64
			&& from_sp >= 0 && from_sp < 65536 && from_sp % 16 == 0 {
			// A single Q access reaches beyond the signed integer pair range.
			// Leave the third word to the scalar tail for 24-byte strings.
			index := u32(from_sp / 16)
			if to_stack {
				g.emit32(asm_ldr_q_imm(16, Reg(ptr), 0))
				g.emit32(asm_str_q_imm(16, sp, index))
			} else {
				g.emit32(asm_ldr_q_imm(16, sp, index))
				g.emit32(asm_str_q_imm(16, Reg(ptr), 0))
			}
			wi = 2
		} else if off % 8 != 0 || start < 0 || start + words > 64 {
			base = Reg(12)
			start = 0
			g.emit_lea_fp(12, off)
		}
		// Rebase an eight-byte-aligned slot when multiple pairs can
		// amortize the address calculation.
		if !g.freestanding && words >= 6 && start % 2 != 0 {
			base = Reg(12)
			start = 0
			g.emit_lea_fp(12, off)
		}
		if !g.freestanding && start % 2 == 0 {
			for wi + 3 < words && wi < 128 && start + wi < 128 {
				ptr_off := i32(wi / 2)
				slot_off := i32((start + wi) / 2)
				if to_stack {
					g.emit32(asm_ldp_q_offset(16, 17, Reg(ptr), ptr_off))
					g.emit32(asm_stp_q_offset(16, 17, base, slot_off))
				} else {
					g.emit32(asm_ldp_q_offset(16, 17, base, slot_off))
					g.emit32(asm_stp_q_offset(16, 17, Reg(ptr), ptr_off))
				}
				wi += 4
			}
		}
		for wi + 1 < words && wi < 64 {
			if to_stack {
				g.emit32(asm_ldp_offset(Reg(10), Reg(11), Reg(ptr), i32(wi)))
				g.emit32(asm_stp_offset(Reg(10), Reg(11), base, i32(start + wi)))
			} else {
				g.emit32(asm_ldp_offset(Reg(10), Reg(11), base, i32(start + wi)))
				g.emit32(asm_stp_offset(Reg(10), Reg(11), Reg(ptr), i32(wi)))
			}
			wi += 2
		}
	}
	for ; wi < words; wi++ {
		if to_stack {
			g.emit_load_reg_offset(Reg(10), Reg(ptr), wi * 8)
			g.emit_store_fp(10, off + wi * 8)
		} else {
			g.emit_load_fp(10, off + wi * 8)
			g.emit_store_reg_offset(Reg(10), Reg(ptr), wi * 8)
		}
	}
}

// ==================== Value loading/storing ====================

// load_val reads load val input for arm64.
fn (mut g Gen) load_val(val_id int, reg int) int {
	if val_id <= 0 || val_id >= g.m.values.len {
		g.emit_mov_imm(reg, 0)
		return reg
	}
	home := g.value_home_reg(val_id)
	if home != 0 {
		if home == return_buffer_home { return g.result_pointer(reg) }
		if home <= 8 {
			return home - 1
		}
		if is_float_home(home) {
			g.emit32(asm_fmov_x_d(Reg(reg), float_home_reg(home)))
			return reg
		}
		return home
	}
	val := g.m.values[val_id]
	match val.kind {
		.constant {
			// A float constant's register value is its IEEE-754 bit pattern, not
			// the integer parse of its textual name.
			if g.is_float_type(val.typ) {
				g.load_float_bits_to_reg(val_id, reg)
				return reg
			}
			n := parse_arm64_int(val.name)
			g.emit_mov_imm(reg, n)
			return reg
		}
		.string_literal {
			g.materialize_string(val_id, reg)
			return reg
		}
		.global {
			g.emit_global_addr(reg, val.name)
			return reg
		}
		.func_ref {
			name := if val.index >= 0 && val.index < g.m.funcs.len
				&& g.m.funcs[val.index].is_c_extern {
				g.c_symbol_name(val.name.trim_string_left('C.'), true)
			} else {
				val.name
			}
			g.emit_global_addr(reg, name)
			return reg
		}
		.instruction {
			instr := g.m.instrs[val.index]
			if instr.op == .alloca {
				if _ := g.alloca_slot(val_id) {
					g.emit_alloca_address(reg, val_id)
					return reg
				}
			}
			if off := g.stack_slot(val_id) {
				g.emit_load_fp(reg, off)
				return reg
			}
			g.emit_mov_imm(reg, 0)
			return reg
		}
		.phi_result {
			if off := g.stack_slot(val_id) {
				g.emit_load_fp(reg, off)
				return reg
			}
			g.emit_mov_imm(reg, 0)
			return reg
		}
		.argument {
			if off := g.stack_slot(val_id) {
				g.emit_load_fp(reg, off)
				return reg
			}
			g.emit_mov_imm(reg, 0)
			return reg
		}
		else {
			g.emit_mov_imm(reg, 0)
			return reg
		}
	}
}

// store_val supports store val handling for Gen.
fn (mut g Gen) store_val(reg int, val_id int) {
	home := g.value_home_reg(val_id)
	if home != 0 {
		if is_float_home(home) {
			g.emit32(asm_fmov_d_x(float_home_reg(home), Reg(reg)))
			return
		}
		// A source in an allocated register can still have other users.
		// Only redirect writes to the scratch result register.
		dst := if home <= 8 { home - 1 } else { home }
		if reg != dst && (reg != 8 || !g.retarget_last_instruction(reg, dst)) {
			g.emit32(asm_mov_reg(Reg(dst), Reg(reg)))
		}
		return
	}
	if off := g.stack_slot(val_id) {
		g.emit_store_fp(reg, off)
		g.last_spill_end = g.text_words.len
	}
}

// ==================== String materialization ====================

// string_symbol returns the symbol of a string literal, adding the literal the
// first time it is seen.
fn (mut g Gen) string_symbol(content string) int {
	if cached := g.string_cache[content] {
		return cached
	}
	offset := g.macho.str_data.len
	if content.len > 0 {
		unsafe { g.macho.str_data.push_many(content.str, content.len) }
	}
	g.macho.str_data << 0
	symbol := g.macho.add_symbol('L_str_${offset}', u64(offset), false, 2)
	g.string_cache[content] = symbol
	g.chunk_strings << content
	return symbol
}

// Both descriptor fields are full words. Use XZR for zero and share a
// register when the length and literal flag have the same constant value.
fn (mut g Gen) string_length_and_flag(init ssa.Instruction, scratch int) (int, int) {
	length := init.operands[1]
	flag := init.operands[2]
	len_reg := if g.is_zero_const(length) { int(xzr) } else { g.load_val(length, scratch) }
	if g.is_zero_const(flag) { return len_reg, int(xzr) }
	if g.m.values[length].kind == .constant && g.m.values[flag].kind == .constant
		&& g.m.values[length].name == g.m.values[flag].name {
		return len_reg, len_reg
	}
	return len_reg, g.load_val(flag, scratch + 1)
}

// Store through the frame directly when the pair fits its signed offset.
fn (mut g Gen) store_local_string_literal(id int, off int) {
	if base, index := g.pair_slot(off) {
		init := g.m.instrs[g.m.values[id].index]
		g.emit_string_address(init.operands[0], 8)
		length, flag := g.string_length_and_flag(init, 9)
		g.emit32(asm_stp_offset(Reg(8), Reg(length), base, index))
		g.emit_store_fp(flag, off + 16)
		return
	}
	g.emit_lea_fp(9, off)
	g.store_string_literal(id, 9)
}

// Write a constant native string directly into its final descriptor.
// The base is held in x9 or an allocated register.
fn (mut g Gen) store_string_literal(id int, base int) {
	init := g.m.instrs[g.m.values[id].index]
	g.emit_string_address(init.operands[0], 8)
	length, flag := g.string_length_and_flag(init, 10)
	g.emit32(asm_stp_offset(Reg(8), Reg(length), Reg(base), 0))
	g.emit32(asm_str_imm(Reg(flag), Reg(base), 2))
}

fn (mut g Gen) emit_string_address(val_id int, reg int) {
	str_sym_idx := g.string_symbol(g.m.values[val_id].name)

	// ADRP + ADD to load address
	g.macho.add_reloc(g.text_offset(), str_sym_idx, arm64_reloc_page21, true)
	g.emit32(asm_adrp(Reg(reg)))
	g.macho.add_reloc(g.text_offset(), str_sym_idx, arm64_reloc_pageoff12, false)
	g.emit32(asm_add_pageoff(Reg(reg)))
}

fn (mut g Gen) materialize_string(val_id int, reg int) {
	g.emit_string_address(val_id, reg)
	str_len := g.m.values[val_id].name.len

	// x10 holds the string struct's second 8-byte word: `len` in the low 32 bits and
	// `is_lit` in the high 32 bits (matching `string{ str, len int, is_lit int }`).
	// Every caller stores/moves x10 as that whole word, so set is_lit=1 here: string
	// literals point at static data and must NOT be passed to free() (`string.free`
	// returns early only when is_lit==1). Without this, freeing a literal (e.g. the
	// `mut res := ''` in os.real_path) aborts with a libmalloc "pointer not allocated".
	g.emit_mov_imm(10, i64(str_len) | i64(u64(1) << 32))
}

// ==================== Global access ====================

// emit_global_addr emits emit global addr output for arm64.
fn (mut g Gen) emit_global_addr(reg int, name string) {
	sym_name := '_' + name
	mut sym_idx := 0
	if existing := g.macho.sym_by_name[sym_name] {
		sym_idx = existing
	} else {
		sym_idx = g.macho.add_undefined(sym_name)
	}
	if g.is_external_global(name) {
		g.macho.add_reloc(g.text_offset(), sym_idx, arm64_reloc_got_load_page21, true)
		g.emit32(asm_adrp(Reg(reg)))
		g.macho.add_reloc(g.text_offset(), sym_idx, arm64_reloc_got_load_pageoff12, false)
		g.emit32(asm_ldr_pageoff(Reg(reg)))
		return
	}
	g.macho.add_reloc(g.text_offset(), sym_idx, arm64_reloc_page21, true)
	g.emit32(asm_adrp(Reg(reg)))
	g.macho.add_reloc(g.text_offset(), sym_idx, arm64_reloc_pageoff12, false)
	g.emit32(asm_add_pageoff(Reg(reg)))
}

fn (g &Gen) is_external_global(name string) bool {
	index := g.find_global_idx_by_name(name)
	return index >= 0 && g.m.globals[index].linkage == .external
}

// find_global_idx_by_name resolves find global idx by name information for arm64.
fn (g &Gen) find_global_idx_by_name(name string) int {
	if g.global_index_ready {
		return g.global_index[name] or { -1 }
	}
	for i, global in g.m.globals {
		if global.name == name {
			return i
		}
	}
	return -1
}

// Sign extension fills the register, but an unsigned destination keeps only
// its own low bits. Use scratch x8 so other users still see the signed source.
fn (mut g Gen) store_sign_extended(reg int, val_id int) {
	typ := g.m.values[val_id].typ
	width := g.narrow_int_width(typ)
	if width != 0 && !g.is_signed_int_type(typ) {
		g.emit32(asm_ubfx_lower(Reg(8), Reg(reg), u32(width)))
		g.store_val(8, val_id)
	} else {
		g.store_val(reg, val_id)
	}
}

// ADD, SUB, MUL and MVN produce the same low 32 bits at either width.
// Clearing sf selects a W destination, which also zeroes the high half.
fn (mut g Gen) emit_wrapping_arithmetic(word u32, typ ssa.TypeID) {
	if g.narrow_int_width(typ) == 32 && !g.is_signed_int_type(typ) {
		g.emit32(word & 0x7fffffff)
		return
	}
	g.emit32(word)
	g.emit_wrap_to_width(8, typ)
}

// emit_wrap_to_width wraps `reg` to the width of the 8, 16 or 32-bit integer
// type `typ` in place, sign- or zero-extending as the type's signedness says
// (the `.trunc` lowering's encoding). Wider and non-integer types pass as is.
fn (mut g Gen) emit_wrap_to_width(reg int, typ ssa.TypeID) {
	width := g.narrow_int_width(typ)
	if width == 0 {
		return
	}
	if g.is_signed_int_type(typ) {
		match width {
			8 { g.emit32(asm_sxtb(Reg(reg), Reg(reg))) }
			16 { g.emit32(asm_sxth(Reg(reg), Reg(reg))) }
			else { g.emit32(asm_sxtw(Reg(reg), Reg(reg))) }
		}
	} else {
		g.emit32(asm_ubfx_lower(Reg(reg), Reg(reg), u32(width)))
	}
}

// narrow_int_width returns the width of an 8, 16 or 32-bit integer type, and 0
// for every other type.
fn (g &Gen) narrow_int_width(typ ssa.TypeID) int {
	if typ <= 0 || typ >= g.m.type_store.types.len {
		return 0
	}
	t := g.m.type_store.types[typ]
	if t.kind != .int_t || t.width !in [8, 16, 32] {
		return 0
	}
	return t.width
}

// is_bool_type reports whether `typ` is the 1-bit integer that holds a V bool.
fn (g &Gen) is_bool_type(typ ssa.TypeID) bool {
	if typ <= 0 || typ >= g.m.type_store.types.len {
		return false
	}
	t := g.m.type_store.types[typ]
	return t.kind == .int_t && t.width == 1
}

// store_entry_arg_to_global converts store entry arg to global data for arm64.
fn (mut g Gen) store_entry_arg_to_global(reg int, global_name string) {
	global_idx := g.find_global_idx_by_name(global_name)
	if global_idx < 0 {
		return
	}
	g.emit_global_addr(9, global_name)
	g.emit_store_typed(reg, 9, g.m.globals[global_idx].typ)
}

// ==================== Branch handling ====================

// emit_branch_to_block converts emit branch to block data for arm64.
fn (mut g Gen) emit_branch_to_block(blk_id int) {
	// Keep backward edges for jump threading too. Their destinations may
	// start with forward branches that have not been patched yet.
	g.pending_jmps << PendingJmp{
		text_pos: g.text_offset()
		block_id: blk_id
	}
	g.emit32(asm_b(0))
}

// emit_phi_edge_copies emits emit phi edge copies output for arm64.
fn (mut g Gen) emit_phi_edge_copies(from_blk int, to_blk int) {
	if to_blk < 0 || to_blk >= g.m.blocks.len {
		return
	}
	for val_id in g.m.blocks[to_blk].instrs {
		if val_id <= 0 || val_id >= g.m.values.len {
			continue
		}
		val := g.m.values[val_id]
		if val.kind != .instruction {
			continue
		}
		instr := g.m.instrs[val.index]
		if instr.op != .phi {
			break
		}
		for oi := 0; oi + 1 < instr.operands.len; oi += 2 {
			if int(instr.operands[oi + 1]) != from_blk {
				continue
			}
			src_id := instr.operands[oi]
			g.emit_phi_copy_value(src_id, val_id)
			break
		}
	}
}

// emit_phi_copy_value emits emit phi copy value output for arm64.
fn (mut g Gen) emit_phi_copy_value(src_id int, dst_id int) {
	if dst_id <= 0 || dst_id >= g.m.values.len {
		return
	}
	dst := g.m.values[dst_id]
	if dst.typ > 0 && dst.typ < g.m.type_store.types.len && g.is_aggregate_type(dst.typ) {
		dst_off := g.stack_slot(dst_id) or { return }
		if g.value_home_reg(src_id) == literal_home {
			g.store_local_string_literal(src_id, dst_off)
			return
		}
		size := g.m.type_size(dst.typ)
		n_words := (size + 7) / 8
		src := g.m.values[src_id]
		if src.kind == .string_literal {
			g.materialize_string(src_id, 8)
			g.emit_store_fp(8, dst_off)
			if n_words > 1 {
				g.emit_store_fp(10, dst_off + 8)
			}
			return
		}
		if src_off := g.stack_slot(src_id) {
			if src_off == dst_off { return }
			if g.emit_slot_copy(src_off, dst_off, size) { return }
			if n_words >= 4 && !g.freestanding {
				g.emit_lea_fp(9, src_off)
				g.emit_aggregate_words(9, dst_off, n_words, true)
				return
			}
			if n_words in [2, 3] {
				if base, index := g.pair_slot(src_off) {
					g.emit32(asm_ldp_offset(Reg(8), Reg(9), base, index))
					g.emit_store_pair_fp(8, 9, dst_off)
					if n_words == 3 {
						g.emit_load_fp(8, src_off + 16)
						g.emit_store_fp(8, dst_off + 16)
					}
					return
				}
			}
			for wi in 0 .. n_words {
				g.emit_load_fp(8, src_off + wi * 8)
				g.emit_store_fp(8, dst_off + wi * 8)
			}
			return
		}
		src_reg := g.load_val(src_id, 8)
		if src_reg != 8 {
			g.emit32(asm_mov_reg(Reg(8), Reg(src_reg)))
		}
		g.emit_store_fp(8, dst_off)
		for wi in 1 .. n_words {
			g.emit_store_fp(int(xzr), dst_off + wi * 8)
		}
		return
	}
	// A spilled integer zero needs no scratch register. Preserve the
	// representation of floating-point constants, including negative zero.
	if g.value_home_reg(dst_id) == 0 && g.is_zero_const(src_id)
		&& !g.is_float_type(g.m.values[src_id].typ) {
		g.store_val(int(xzr), dst_id)
		return
	}
	src_reg := g.load_val(src_id, 8)
	g.store_val(src_reg, dst_id)
}

// resolve_all_pending patches forward edges once all block offsets are known.
fn (mut g Gen) resolve_all_pending() bool {
	// Resolve unconditional jumps first so branches can skip empty blocks,
	// including phi edges whose register copies disappeared.
	for pj in g.pending_jmps {
		if !pj.conditional {
			if target := g.block_offset(pj.block_id) {
				g.patch_branch(pj.text_pos, (target - pj.text_pos) / 4)
			}
		}
	}
	for pj in g.pending_jmps {
		target := g.block_offset(pj.block_id) or { continue }
		pos := pj.text_pos / 4
		// B has imm26, TBZ/TBNZ have imm14, and B.cond and CBZ/CBNZ have imm19.
		bit_test := g.text_words[pos] & 0x7e000000 == 0x36000000
		limit := if !pj.conditional {
			1 << 25
		} else if bit_test {
			8192
		} else {
			262144
		}
		mut offset := target / 4 - pos
		// Bound the walk even for cyclic control flow.
		for _ in 0 .. 4 {
			word := g.text_words[pos + offset] or { break }
			if word >> 26 != 5 { break }
			next := offset + (int(i32(word << 6) >> 6))
			if next < -limit || next >= limit { break }
			offset = next
		}
		if offset < -limit || offset >= limit { return false }
		if pj.conditional {
			g.text_words[pos] |= (u32(offset) & u32(2 * limit - 1)) << 5
		} else if pos + offset != target / 4 {
			g.patch_branch(pj.text_pos, offset)
		}
	}
	g.pending_jmps.clear()
	return true
}

// patch_branch supports patch branch handling for Gen.
fn (mut g Gen) patch_branch(text_pos int, offset int) {
	word_index := text_pos / 4
	existing := g.text_words[word_index]
	opcode := existing & 0xFC000000
	imm26 := u32(offset) & 0x03FFFFFF
	g.text_words[word_index] = opcode | imm26
}

// ==================== Low-level emission helpers ====================

// emit32 supports emit32 handling for Gen.
fn (mut g Gen) emit32(instr u32) {
	g.text_words << instr
}

struct LiteralUse {
	word   int
	bits   u64
	narrow bool
}

// Place wide constants after the function so they move with its code. Retry
// with move instructions if execution could fall through or LDR cannot reach.
fn (mut g Gen) emit_literal_pool() bool {
	if g.literal_uses.len == 0 {
		return true
	}
	last := g.text_words.last()
	if last != asm_ret() && last != asm_udf() && last >> 26 != 5 {
		return false
	}
	// Emit doublewords first so only the start of the pool needs padding.
	mut offsets := map[u64]int{}
	for narrow in [false, true] {
		for use in g.literal_uses {
			if use.narrow != narrow { continue }
			offset := offsets[use.bits] or {
				if !narrow && g.text_words.len % 2 != 0 {
					g.emit32(asm_udf())
				}
				pos := g.text_words.len
				g.emit32(u32(use.bits))
				if !narrow { g.emit32(u32(use.bits >> 32)) }
				offsets[use.bits] = pos
				pos
			}
			delta := offset - use.word
			if delta >= 1 << 18 {
				return false
			}
			g.text_words[use.word] |= u32(delta) << 5
		}
	}
	return true
}

// emit_mov_imm materializes a 64-bit constant.
fn (mut g Gen) emit_mov_imm(reg int, val i64) {
	if val >= 0 && val < 65536 {
		g.emit32(asm_movz(Reg(reg), u32(val)))
		return
	}
	if val < 0 && val >= -65536 {
		g.emit32(asm_movn(Reg(reg), u32(~val)))
		return
	}
	bits := u64(val)
	if imm := logical_imm_bits(bits) {
		// ORR Xd, XZR, #mask
		g.emit32(u32(0xb2000000) | imm | (u32(xzr) << 5) | u32(reg))
		return
	}
	// MOVZ supplies zero halfwords for free, MOVN supplies all-ones halfwords.
	mut zeros := 0
	mut ones := 0
	for hw in 0 .. 4 {
		part := (bits >> (16 * hw)) & 0xffff
		if part == 0 {
			zeros++
		} else if part == 0xffff {
			ones++
		}
	}
	// A word literal costs one load and one data word, the same space as
	// two moves before deduplication. LDR W zero extends, LDRSW sign extends.
	narrow := g.pool_word_constants && val >= -2147483648 && val <= 0xffffffff
	if g.collect_literals && zeros < 3 && ones < 3 && (narrow || (zeros < 2 && ones < 2)) {
		g.literal_uses << LiteralUse{
			word:   g.text_words.len
			bits:   bits
			narrow: narrow
		}
		op := if !narrow {
			u32(0x58000000)
		} else if val < 0 {
			u32(0x98000000)
		} else {
			u32(0x18000000)
		}
		g.emit32(op | u32(reg))
		return
	}
	invert := ones > zeros
	fill := if invert { u32(0xffff) } else { u32(0) }
	mut first := true
	for hw in 0 .. 4 {
		part := u32(bits >> (16 * hw)) & 0xffff
		if part == fill {
			continue
		}
		if first {
			word := if invert {
				asm_movn(Reg(reg), part ^ 0xffff)
			} else {
				asm_movz(Reg(reg), part)
			}
			g.emit32(word | (u32(hw) << 21))
			first = false
		} else {
			g.emit32(asm_movk(Reg(reg), part, hw))
		}
	}
}

// Over-aligned locals require a runtime address adjustment.
fn (g &Gen) copy_slot(id int) ?int {
	off := g.alloca_slot(id) or { return none }
	if (g.alloca_alignment(id) or { 0 }) > 16 { return none }
	return off
}

// Copy small descriptors directly between frame offsets. Read the complete
// source before writing anything, including the third word of a string.
fn (mut g Gen) emit_slot_copy(src int, dst int, size int) bool {
	if size !in [16, 24, 32] { return false }
	if src == dst { return true }
	if size != 32 {
		if from, a := g.pair_slot(src) {
			if to, b := g.pair_slot(dst) {
				g.emit32(asm_ldp_offset(Reg(8), Reg(9), from, a))
				if size == 24 { g.emit_load_fp(10, src + 16) }
				g.emit32(asm_stp_offset(Reg(8), Reg(9), to, b))
				if size == 24 { g.emit_store_fp(10, dst + 16) }
				return true
			}
		}
	}
	if g.freestanding { return false }
	// Scaled Q accesses reach distant slots without materializing either address.
	frame := g.stack_size + g.transient_stack_size
	from_sp := frame + src
	to_sp := frame + dst
	if from_sp < 0 || to_sp < 0 || from_sp % 16 != 0 || to_sp % 16 != 0
		|| from_sp + size > 65536 || to_sp + size > 65536 {
		return false
	}
	a := u32(from_sp / 16)
	b := u32(to_sp / 16)
	if size == 32 && a < 64 {
		g.emit32(asm_ldp_q_offset(16, 17, sp, i32(a)))
	} else {
		g.emit32(asm_ldr_q_imm(16, sp, a))
		if size == 32 { g.emit32(asm_ldr_q_imm(17, sp, a + 1)) }
	}
	if size == 24 { g.emit_load_fp(10, src + 16) }
	if size == 32 && b < 64 {
		g.emit32(asm_stp_q_offset(16, 17, sp, i32(b)))
	} else {
		g.emit32(asm_str_q_imm(16, sp, b))
		if size == 32 { g.emit32(asm_str_q_imm(17, sp, b + 1)) }
	}
	if size == 24 { g.emit_store_fp(10, dst + 16) }
	return true
}

// pair_slot selects an address encodable by LDP/STP without a scratch register.
fn (g &Gen) pair_slot(off int) ?(Reg, i32) {
	if off % 8 != 0 {
		return none
	}
	if off >= -512 && off < 512 {
		return g.local_base(), i32(off / 8)
	}
	from_sp := g.stack_size + g.transient_stack_size + off
	if from_sp >= 0 && from_sp < 512 {
		return sp, i32(from_sp / 8)
	}
	return none
}

// Load consecutive argument or result registers in pairs where the frame
// displacement fits. Keep the scalar path for odd tails and distant slots.
fn (mut g Gen) emit_load_argument_words(off int, first int, count int) {
	mut i := 0
	for i < count {
		if i + 1 < count {
			if base, index := g.pair_slot(off + i * 8) {
				g.emit32(asm_ldp_offset(Reg(first + i), Reg(first + i + 1), base, index))
				i += 2
				continue
			}
		}
		g.emit_load_fp(first + i, off + i * 8)
		i++
	}
}

fn (mut g Gen) emit_store_pair_fp(first int, second int, off int) {
	if base, index := g.pair_slot(off) {
		g.emit32(asm_stp_offset(Reg(first), Reg(second), base, index))
	} else {
		g.emit_store_fp(first, off)
		g.emit_store_fp(second, off + 8)
	}
}

// emit_frame_page reuses a page address across consecutive scalar accesses
// in one instruction. Stop at any other operation or a load into the base.
fn (mut g Gen) emit_frame_page(base Reg, page u32) {
	add := asm_add_imm_lsl12(base, sp, page)
	end := g.text_words.len
	for i := end - 1; i >= g.current_instr_start && i >= end - 8; i-- {
		word := g.text_words[i]
		if word == add { return }
		if word & 0xff8003e0 != (u32(0xf9000000) | (u32(base) << 5))
			|| (word & (1 << 22) != 0 && word & 31 == u32(base)) {
			break
		}
	}
	g.emit32(add)
}

// emit_store_fp emits emit store fp output for arm64.
fn (mut g Gen) emit_store_fp(reg int, offset int) {
	// Locals live below fp but above the adjusted sp. Address them from sp when
	// the unsigned scaled form fits; large self-host functions otherwise need a
	// materialized negative offset plus an add for almost every spill.
	sp_offset := g.stack_size + g.transient_stack_size + offset
	if offset < 0 && sp_offset >= 0 && sp_offset < 32768 && sp_offset % 8 == 0 {
		g.emit32(asm_str_imm(Reg(reg), sp, u32(sp_offset / 8)))
		return
	}
	if offset < -256 && sp_offset >= 32768 && sp_offset < 0x1000000 && sp_offset % 8 == 0 {
		scratch := if reg == 11 { Reg(12) } else { Reg(11) }
		g.emit_frame_page(scratch, u32(sp_offset >> 12))
		g.emit32(asm_str_imm(Reg(reg), scratch, u32((sp_offset & 0xFFF) / 8)))
		return
	}
	if offset >= -256 && offset < 0 {
		g.emit32(asm_stur(Reg(reg), g.local_base(), i32(offset)))
	} else if offset < -256 {
		g.emit_mov_imm(11, i64(offset))
		g.emit32(asm_add_reg(Reg(11), fp, Reg(11)))
		g.emit32(asm_str(Reg(reg), Reg(11)))
	} else {
		g.emit_store_reg_offset(Reg(reg), fp, offset)
	}
}

// emit_store_sp emits emit store sp output for arm64.
fn (mut g Gen) emit_store_sp(reg int, offset int) {
	g.emit_store_reg_offset(Reg(reg), sp, offset)
}

// emit_load_fp emits emit load fp output for arm64.
fn (mut g Gen) emit_load_fp(reg int, offset int) {
	sp_offset := g.stack_size + g.transient_stack_size + offset
	if offset < 0 && sp_offset >= 0 && sp_offset < 32768 && sp_offset % 8 == 0 {
		// Forward an immediately preceding scalar spill within this block.
		// Keep the store for later users and only skip the matching reload.
		if g.last_spill_end > 0 && g.last_spill_end == g.text_words.len
			&& g.current_instr_start == g.last_spill_end {
			store := g.text_words.last()
			src := Reg(store & 31)
			if store == asm_str_imm(src, sp, u32(sp_offset / 8)) {
				if src != Reg(reg) { g.emit32(asm_mov_reg(Reg(reg), src)) }
				return
			}
		}
		g.emit32(asm_ldr_imm(Reg(reg), sp, u32(sp_offset / 8)))
		return
	}
	if offset < -256 && sp_offset >= 32768 && sp_offset < 0x1000000 && sp_offset % 8 == 0 {
		scratch := if reg == 11 { Reg(12) } else { Reg(11) }
		g.emit_frame_page(scratch, u32(sp_offset >> 12))
		g.emit32(asm_ldr_imm(Reg(reg), scratch, u32((sp_offset & 0xFFF) / 8)))
		return
	}
	if offset >= -256 && offset < 0 {
		g.emit32(asm_ldur(Reg(reg), g.local_base(), i32(offset)))
	} else if offset < -256 {
		g.emit_mov_imm(11, i64(offset))
		g.emit32(asm_add_reg(Reg(11), fp, Reg(11)))
		g.emit32(asm_ldr(Reg(reg), Reg(11)))
	} else {
		g.emit_load_reg_offset(Reg(reg), fp, offset)
	}
}

fn (mut g Gen) emit_store_reg_offset(src Reg, base Reg, offset int) {
	if offset >= 0 && offset < 32768 && offset % 8 == 0 {
		g.emit32(asm_str_imm(src, base, u32(offset / 8)))
		return
	}
	scratch := if int(src) != 11 && int(base) != 11 {
		Reg(11)
	} else if int(src) != 12 && int(base) != 12 {
		Reg(12)
	} else {
		Reg(13)
	}
	g.emit_mov_imm(int(scratch), i64(offset))
	g.emit32(asm_add_reg(scratch, base, scratch))
	g.emit32(asm_str(src, scratch))
}

fn (mut g Gen) emit_load_reg_offset(dst Reg, base Reg, offset int) {
	if offset >= 0 && offset < 32768 && offset % 8 == 0 {
		g.emit32(asm_ldr_imm(dst, base, u32(offset / 8)))
		return
	}
	scratch := if int(dst) != 11 && int(base) != 11 {
		Reg(11)
	} else if int(dst) != 12 && int(base) != 12 {
		Reg(12)
	} else {
		Reg(13)
	}
	g.emit_mov_imm(int(scratch), i64(offset))
	g.emit32(asm_add_reg(scratch, base, scratch))
	g.emit32(asm_ldr(dst, scratch))
}

// emit_lea_fp emits emit lea fp output for arm64.
fn (mut g Gen) emit_lea_fp(reg int, offset int) {
	sp_offset := g.stack_size + g.transient_stack_size + offset
	// A local near FP can be far from SP in a large frame. Prefer a single
	// subtraction when the SP-relative address would need two additions.
	if offset < 0 && offset > -4096 {
		g.emit32(asm_sub_imm(Reg(reg), g.local_base(), u32(-offset)))
		return
	}
	if offset < 0 && offset > -0x1000000 && offset % 4096 == 0 {
		g.emit32(asm_sub_imm_lsl12(Reg(reg), fp, u32(-offset >> 12)))
		return
	}
	if offset < 0 && sp_offset >= 0 && sp_offset < 0x1000000 {
		hi := sp_offset >> 12
		lo := sp_offset & 0xFFF
		if hi == 0 {
			g.emit32(asm_add_imm(Reg(reg), sp, u32(lo)))
		} else {
			g.emit32(asm_add_imm_lsl12(Reg(reg), sp, u32(hi)))
			if lo != 0 {
				g.emit32(asm_add_imm(Reg(reg), Reg(reg), u32(lo)))
			}
		}
		return
	}
	if offset >= 0 && offset < 4096 {
		g.emit32(asm_add_imm(Reg(reg), fp, u32(offset)))
	} else {
		g.emit_mov_imm(reg, i64(offset))
		g.emit32(asm_add_reg(Reg(reg), fp, Reg(reg)))
	}
}

fn (mut g Gen) emit_alloca_address(reg int, val_id int) {
	offset := g.alloca_slot(val_id) or { return }
	g.emit_lea_fp(reg, offset)
	alignment := g.alloca_alignment(val_id) or { return }
	if alignment <= 16 {
		return
	}
	scratch := if reg == 11 { 12 } else { 11 }
	g.emit_mov_imm(scratch, i64(alignment - 1))
	g.emit32(asm_add_reg(Reg(reg), Reg(reg), Reg(scratch)))
	g.emit_mov_imm(scratch, i64(-alignment))
	g.emit32(asm_and(Reg(reg), Reg(reg), Reg(scratch)))
}

// ptr_elem_type supports ptr elem type handling for Gen.
fn (g &Gen) ptr_elem_type(val_id int) ssa.TypeID {
	if val_id <= 0 || val_id >= g.m.values.len {
		return 0
	}
	typ_id := g.m.values[val_id].typ
	if typ_id > 0 && typ_id < g.m.type_store.types.len {
		typ := g.m.type_store.types[typ_id]
		if typ.kind == .ptr_t {
			return typ.elem_type
		}
	}
	return 0
}

// is_string_struct_type reports whether is string struct type applies in arm64.
fn (g &Gen) is_string_struct_type(typ_id ssa.TypeID) bool {
	if typ_id <= 0 || typ_id >= g.m.type_store.types.len {
		return false
	}
	typ := g.m.type_store.types[typ_id]
	if typ.kind != .struct_t || typ.fields.len < 2 || typ.fields.len > 3
		|| g.m.type_size(typ_id) != 16 {
		return false
	}
	first := g.m.type_store.types[typ.fields[0]]
	second := g.m.type_store.types[typ.fields[1]]
	if first.kind != .ptr_t || second.kind != .int_t || second.width != 32 {
		return false
	}
	if typ.fields.len == 3 {
		third := g.m.type_store.types[typ.fields[2]]
		return third.kind == .int_t && third.width == 32
	}
	return true
}

// emit_load_string_regs_from_ptr converts emit load string regs from ptr data for arm64.
fn (mut g Gen) emit_load_string_regs_from_ptr(ptr_reg int, data_reg int, len_reg int, typ_id ssa.TypeID) {
	typ := g.m.type_store.types[typ_id]
	g.emit_load_typed(data_reg, ptr_reg, typ.fields[0])
	g.emit32(asm_add_imm(Reg(11), Reg(ptr_reg), 8))
	if typ.fields.len == 3 {
		g.emit32(asm_ldr(Reg(len_reg), Reg(11)))
	} else {
		g.emit_load_typed(len_reg, 11, typ.fields[1])
	}
}

// emit_load_string_regs_from_fp converts emit load string regs from fp data for arm64.
fn (mut g Gen) emit_load_string_regs_from_fp(off int, data_reg int, len_reg int, typ_id ssa.TypeID) {
	typ := g.m.type_store.types[typ_id]
	if typ.fields.len == 3 {
		if base, index := g.pair_slot(off) {
			g.emit32(asm_ldp_offset(Reg(data_reg), Reg(len_reg), base, index))
			return
		}
		g.emit_load_fp(data_reg, off)
		g.emit_load_fp(len_reg, off + 8)
	} else {
		g.emit_load_fp(data_reg, off)
		g.emit_lea_fp(11, off + 8)
		g.emit_load_typed(len_reg, 11, typ.fields[1])
	}
}

fn (g &Gen) address_parts(ptr int) (int, int) {
	if g.value_home_reg(ptr) != folded_address_home { return ptr, 0 }
	mut addr := g.m.instrs[g.m.values[ptr].index]
	if addr.op == .bitcast { addr = g.m.instrs[g.m.values[addr.operands[0]].index] }
	return int(addr.operands[0]), int(parse_arm64_int(g.m.values[addr.operands[1]].name))
}

fn (mut g Gen) emit_pair_load(ptr int, dst int) {
	base, bytes := g.address_parts(ptr)
	if off := g.copy_slot(base) {
		g.emit_load_argument_words(off + bytes, dst, 2)
		return
	}
	from := g.load_val(base, 9)
	g.emit32(asm_ldp_offset(Reg(dst), Reg(dst + 1), Reg(from), i32(bytes / 8)))
}

// memory_address returns the base register and the offset in units of
// the access width. A stack slot can often be addressed directly from SP.
fn (mut g Gen) memory_address(ptr int, size int) (int, int) {
	base, bytes := g.address_parts(ptr)
	if size in [1, 2, 4, 8] {
		if slot := g.alloca_slot(base) {
			from_fp := slot + bytes
			from_sp := g.stack_size + g.transient_stack_size + from_fp
			if from_sp % size == 0 && (g.alloca_alignment(base) or { 0 }) <= 16 {
				if (from_sp >= 0 || (g.frameless && from_sp >= -128)) && from_sp < size * 4096 {
					return int(sp), from_sp / size
				}
				if !g.frameless && from_fp >= -256 && from_fp < 0 {
					return int(fp), from_fp / size
				}
				// Split a large stack displacement between ADD and the scaled
				// memory operand, avoiding a second ADD for the low 12 bits.
				if from_sp >= size * 4096 && from_sp < 0x1000000 {
					g.emit32(asm_add_imm_lsl12(Reg(9), sp, u32(from_sp >> 12)))
					return 9, (from_sp & 0xfff) / size
				}
			}
		}
	}
	return g.load_val(base, 9), if bytes == 0 { 0 } else { bytes / size }
}

// emit_store_typed emits emit store typed output for arm64.
fn (mut g Gen) emit_store_typed(src_reg int, ptr_reg int, typ ssa.TypeID) {
	g.emit_store_offset(src_reg, ptr_reg, typ, 0)
}

fn (mut g Gen) emit_store_offset(src_reg int, ptr_reg int, typ ssa.TypeID, offset int) {
	g.emit_integer_store(src_reg, ptr_reg, g.m.type_size(typ), offset)
}

fn (mut g Gen) emit_integer_store(src_reg int, ptr_reg int, size int, offset int) {
	word := match size {
		1 { asm_str_imm_b(Reg(src_reg), Reg(ptr_reg), 0) }
		2 { asm_str_imm_h(Reg(src_reg), Reg(ptr_reg), 0) }
		4 { asm_str_imm_w(Reg(src_reg), Reg(ptr_reg), 0) }
		else { asm_str_imm(Reg(src_reg), Reg(ptr_reg), 0) }
	}
	g.emit32(memory_offset(word, size, offset))
}

// emit_load_typed emits emit load typed output for arm64.
fn (mut g Gen) emit_load_typed(dst_reg int, ptr_reg int, typ ssa.TypeID) {
	g.emit_load_offset(dst_reg, ptr_reg, typ, 0)
}

fn (mut g Gen) emit_load_offset(dst_reg int, ptr_reg int, typ ssa.TypeID, offset int) {
	g.emit_integer_load(dst_reg, ptr_reg, g.m.type_size(typ), offset, g.is_signed_int_type(typ))
}

fn (mut g Gen) emit_integer_load(dst_reg int, ptr_reg int, size int, offset int, signed bool) {
	dst := Reg(dst_reg)
	base := Reg(ptr_reg)
	word := match size {
		1 {
			if signed { asm_ldrsb_imm(dst, base, 0) } else { asm_ldr_imm_b(dst, base, 0) }
		}
		2 {
			if signed { asm_ldrsh_imm(dst, base, 0) } else { asm_ldr_imm_h(dst, base, 0) }
		}
		4 {
			if signed { asm_ldrsw_imm(dst, base, 0) } else { asm_ldr_imm_w(dst, base, 0) }
		}
		else { asm_ldr_imm(dst, base, 0) }
	}
	g.emit32(memory_offset(word, size, offset))
}

// For a red-zone slot, switch the zero-offset LDR/STR to LDUR/STUR
// (bit 24 clear) and encode the signed displacement in bytes.
fn memory_offset(word u32, size int, offset int) u32 {
	if offset < 0 {
		return (word & ~u32(1 << 24)) | ((u32(offset * size) & 0x1ff) << 12)
	}
	return word | (u32(offset) << 10)
}

// is_signed_int_type reports whether is signed int type applies in arm64.
fn (g &Gen) is_signed_int_type(typ_id ssa.TypeID) bool {
	if typ_id <= 0 || typ_id >= g.m.type_store.types.len {
		return false
	}
	typ := g.m.type_store.types[typ_id]
	return typ.kind == .int_t && !typ.is_unsigned
}

// is_float_type reports whether is float type applies in arm64.
fn (g &Gen) is_float_type(typ_id ssa.TypeID) bool {
	if typ_id <= 0 || typ_id >= g.m.type_store.types.len {
		return false
	}
	return g.m.type_store.types[typ_id].kind == .float_t
}

// is_f32_type reports whether is f32 type applies in arm64.
fn (g &Gen) is_f32_type(typ_id ssa.TypeID) bool {
	if typ_id <= 0 || typ_id >= g.m.type_store.types.len {
		return false
	}
	typ := g.m.type_store.types[typ_id]
	return typ.kind == .float_t && typ.width == 32
}

// ==================== Floating point ====================
//
// Float values live as their raw IEEE-754 bit pattern in ordinary integer
// stack slots / x-registers, exactly like the v2 backend. They are only moved
// into the scalar SIMD `s`/`d` registers transiently for arithmetic, comparison
// and conversion. An f32 keeps its 32-bit width end to end: it is loaded into an
// `s` register, operated on by the single-precision instruction, and stored
// back. Widening it to f64 and narrowing the result again doubles the register
// traffic and rounds twice, so only the conversions that genuinely need f64 go
// through `fcvt`.

// load_d_from_slot loads value `val_id` out of its stack slot into the double
// register `dreg` with one SIMD&FP load, and reports whether it did. The
// addressing forms are emit_load_fp's, for the same reason: locals sit below fp,
// and a frame big enough to need the hi/lo split is not rare in the self-hosted
// compiler. A slot these forms do not cover falls back to an integer load plus
// an `fmov`, so the caller keeps one correct path for every frame size.
fn (mut g Gen) load_d_from_slot(val_id int, dreg int) bool {
	home := g.value_home_reg(val_id)
	if is_float_home(home) {
		if float_home_reg(home) != dreg {
			g.emit32(asm_fmov_d_d(dreg, float_home_reg(home)))
		}
		return true
	}
	off := g.stack_slot(val_id) or { return false }
	sp_offset := g.stack_size + g.transient_stack_size + off
	if off < 0 && sp_offset >= 0 && sp_offset < 32768 && sp_offset % 8 == 0 {
		g.emit32(asm_ldr_d_imm(dreg, sp, u32(sp_offset / 8)))
		return true
	}
	if off < 0 && sp_offset >= 32768 && sp_offset < 0x1000000 && sp_offset % 8 == 0 {
		g.emit32(asm_add_imm_lsl12(Reg(11), sp, u32(sp_offset >> 12)))
		g.emit32(asm_ldr_d_imm(dreg, Reg(11), u32((sp_offset & 0xFFF) / 8)))
		return true
	}
	if off >= -255 && off < 0 {
		g.emit32(asm_ldur_d(dreg, g.local_base(), i32(off)))
		return true
	}
	return false
}

// load_s_from_slot is load_d_from_slot at f32 width: the value's four bytes go
// into the `s` register the instruction names, with no widening.
fn (mut g Gen) load_s_from_slot(val_id int, sreg int) bool {
	home := g.value_home_reg(val_id)
	if is_float_home(home) {
		if float_home_reg(home) != sreg {
			g.emit32(asm_fmov_d_d(sreg, float_home_reg(home)))
		}
		return true
	}
	off := g.stack_slot(val_id) or { return false }
	sp_offset := g.stack_size + g.transient_stack_size + off
	if off < 0 && sp_offset >= 0 && sp_offset < 16384 && sp_offset % 8 == 0 {
		g.emit32(asm_ldr_s_imm(sreg, sp, u32(sp_offset / 4)))
		return true
	}
	if off < 0 && sp_offset >= 16384 && sp_offset < 0x1000000 && sp_offset % 8 == 0 {
		g.emit32(asm_add_imm_lsl12(Reg(11), sp, u32(sp_offset >> 12)))
		g.emit32(asm_ldr_s_imm(sreg, Reg(11), u32((sp_offset & 0xFFF) / 4)))
		return true
	}
	if off >= -255 && off < 0 {
		g.emit32(asm_ldur_s(sreg, g.local_base(), i32(off)))
		return true
	}
	return false
}

// store_d_to_slot writes the double in `dreg` into `val_id`'s slot with one
// SIMD&FP store, and reports whether it did. It covers emit_store_fp's forms
// and leaves the rest to that path, so the slot is written exactly as before,
// only without the `fmov` that copies the bits through x8 first.
fn (mut g Gen) store_d_to_slot(dreg int, val_id int) bool {
	home := g.value_home_reg(val_id)
	if is_float_home(home) {
		if float_home_reg(home) != dreg {
			g.emit32(asm_fmov_d_d(float_home_reg(home), dreg))
		}
		return true
	}
	off := g.stack_slot(val_id) or { return false }
	sp_offset := g.stack_size + g.transient_stack_size + off
	if off < 0 && sp_offset >= 0 && sp_offset < 32768 && sp_offset % 8 == 0 {
		g.emit32(asm_str_d_imm(dreg, sp, u32(sp_offset / 8)))
		return true
	}
	if off < 0 && sp_offset >= 32768 && sp_offset < 0x1000000 && sp_offset % 8 == 0 {
		g.emit32(asm_add_imm_lsl12(Reg(11), sp, u32(sp_offset >> 12)))
		g.emit32(asm_str_d_imm(dreg, Reg(11), u32((sp_offset & 0xFFF) / 8)))
		return true
	}
	if off >= -255 && off < 0 {
		g.emit32(asm_stur_d(dreg, g.local_base(), i32(off)))
		return true
	}
	return false
}

// load_float_operand materializes value `val_id` into the scalar float register
// `dreg` (as a double), using x8 as a scratch integer register.
fn (mut g Gen) load_float_operand(val_id int, dreg int) {
	if val_id <= 0 || val_id >= g.m.values.len {
		g.emit_mov_imm(8, 0)
		g.emit32(asm_fmov_d_x(dreg, Reg(8)))
		return
	}
	val := g.m.values[val_id]
	is_f32 := g.is_f32_type(val.typ)
	if val.kind == .constant {
		if is_f32 {
			f_val := f32(val.name.f64())
			bits := *unsafe { &u32(&f_val) }
			g.emit_mov_imm(8, i64(bits))
			g.emit32(asm_fmov_s_w(dreg, Reg(8)))
			g.emit32(asm_fcvt_d_s(dreg, dreg))
		} else {
			f_val := val.name.f64()
			bits := *unsafe { &u64(&f_val) }
			g.emit_mov_imm(8, i64(bits))
			g.emit32(asm_fmov_d_x(dreg, Reg(8)))
		}
		return
	}
	// A double already stored as eight bytes goes straight into the register
	// the instruction will name; only an f32 source still needs the round trip
	// through x8, because this load widens it.
	if !is_f32 && g.load_d_from_slot(val_id, dreg) {
		return
	}
	reg := g.load_val(val_id, 8)
	if is_f32 {
		g.emit32(asm_fmov_s_w(dreg, Reg(reg)))
		g.emit32(asm_fcvt_d_s(dreg, dreg))
	} else {
		g.emit32(asm_fmov_d_x(dreg, Reg(reg)))
	}
}

// store_float_result writes the double in d0 back to `val_id`'s slot as the
// appropriate bit pattern (narrowing to f32 first when the result is an f32).
fn (mut g Gen) store_float_result(val_id int) {
	if g.is_f32_type(g.m.values[val_id].typ) {
		g.emit32(asm_fcvt_s_d(0, 0))
		g.emit32(asm_fmov_w_s(Reg(8), 0))
	} else {
		if g.store_d_to_slot(0, val_id) {
			return
		}
		g.emit32(asm_fmov_x_d(Reg(8), 0))
	}
	g.store_val(8, val_id)
}

// load_f32_operand materializes value `val_id` into the scalar float register
// `sreg` as an f32, with no widening, using x8 as a scratch integer register.
fn (mut g Gen) load_f32_operand(val_id int, sreg int) {
	if val_id <= 0 || val_id >= g.m.values.len {
		g.emit_mov_imm(8, 0)
		g.emit32(asm_fmov_s_w(sreg, Reg(8)))
		return
	}
	val := g.m.values[val_id]
	if val.kind == .constant {
		f_val := f32(val.name.f64())
		bits := *unsafe { &u32(&f_val) }
		g.emit_mov_imm(8, i64(bits))
		g.emit32(asm_fmov_s_w(sreg, Reg(8)))
		return
	}
	if g.load_s_from_slot(val_id, sreg) {
		return
	}
	reg := g.load_val(val_id, 8)
	if reg != 8 {
		g.emit32(asm_mov_reg(Reg(8), Reg(reg)))
	}
	g.emit32(asm_fmov_s_w(sreg, Reg(8)))
}

// store_f32_result writes the f32 in s0 back to `val_id`'s slot.
// The store stays a whole-word one: readers of that slot move all eight bytes,
// not four — load_float_bits_to_reg for a C argument and emit_phi_copy_value for
// a phi both do — and a `str s` would leave the upper half undefined.
fn (mut g Gen) store_f32_result(val_id int) {
	g.emit32(asm_fmov_w_s(Reg(8), 0))
	g.store_val(8, val_id)
}

// float_operand_regs picks the two scalar float registers a float instruction
// names for `lhs_id` and `rhs_id`, so the loads fill exactly the registers the
// instruction reads. Both operands being the same SSA value yields one register:
// the value is loaded once and the three-register form reads it twice, which is
// what makes `x - x` and `x * x` one load cheaper than they were.
fn float_operand_regs(lhs_id int, rhs_id int) (int, int) {
	if lhs_id == rhs_id {
		return 0, 0
	}
	return 0, 1
}

// gen_float_binop emits a binary float op. The operands are loaded into the
// registers the instruction names at the width of the result, the instruction is
// the matching single- or double-precision one, and the result is stored to
// `val_id`. Nothing is funnelled through a fixed pair: `asm_fadd_d` and friends
// take the registers, so a value already in a register the instruction names is
// never moved first.
fn (mut g Gen) gen_float_binop(fop ssa.OpCode, lhs_id int, rhs_id int, val_id int) {
	is_f32 := g.is_f32_type(g.m.values[val_id].typ)
	if is_f32 {
		lhs_reg, rhs_reg := float_operand_regs(lhs_id, rhs_id)
		g.load_f32_operand(lhs_id, lhs_reg) // s0
		if rhs_reg != lhs_reg {
			g.load_f32_operand(rhs_id, rhs_reg) // s1
		}
		match fop {
			.fadd { g.emit32(asm_fadd_s(0, lhs_reg, rhs_reg)) }
			.fsub { g.emit32(asm_fsub_s(0, lhs_reg, rhs_reg)) }
			.fmul { g.emit32(asm_fmul_s(0, lhs_reg, rhs_reg)) }
			.fdiv { g.emit32(asm_fdiv_s(0, lhs_reg, rhs_reg)) }
			.frem {
				// No single frem instruction: s0 = s0 - trunc(s0/s1) * s1
				g.emit32(asm_fdiv_s(2, lhs_reg, rhs_reg))
				g.emit32(asm_frintz_s(2, 2))
				g.emit32(asm_fmsub_s(0, 2, rhs_reg, lhs_reg))
			}
			else {}
		}
		g.store_f32_result(val_id)
		return
	}

	if fop != .frem && g.gen_float_binop_in_registers(fop, lhs_id, rhs_id, val_id) {
		return
	}
	lhs_reg, rhs_reg := float_operand_regs(lhs_id, rhs_id)
	g.load_float_operand(lhs_id, lhs_reg) // d0
	if rhs_reg != lhs_reg {
		g.load_float_operand(rhs_id, rhs_reg) // d1
	}
	match fop {
		.fadd {
			g.emit32(asm_fadd_d(0, lhs_reg, rhs_reg))
		}
		.fsub {
			g.emit32(asm_fsub_d(0, lhs_reg, rhs_reg))
		}
		.fmul {
			g.emit32(asm_fmul_d(0, lhs_reg, rhs_reg))
		}
		.fdiv {
			g.emit32(asm_fdiv_d(0, lhs_reg, rhs_reg))
		}
		.frem {
			// No single frem instruction: d0 = d0 - trunc(d0/d1) * d1
			g.emit32(asm_fdiv_d(2, lhs_reg, rhs_reg))
			g.emit32(asm_frintz_d(2, 2))
			g.emit32(asm_fmsub_d(0, 2, rhs_reg, lhs_reg))
		}
		else {}
	}

	g.store_float_result(val_id)
}

// emit_sub_sp emits emit sub sp output for arm64.
fn (mut g Gen) emit_sub_sp(size int) {
	if size > 0 && size < 4096 {
		g.emit32(asm_sub_imm(sp, sp, u32(size)))
	} else if size >= 4096 {
		g.emit_mov_imm(11, i64(size))
		g.emit32(asm_sub_sp_reg(Reg(11)))
	}
}

// Touch every full page to avoid jumping over a stack guard. The frame
// size is known, so only large frames need a counted loop.
fn (mut g Gen) emit_frame_allocation(size int) {
	page := if g.m.target.os == 'linux' { 4096 } else { 16384 }
	pages := size / page
	step := asm_sub_imm_lsl12(sp, sp, u32(page >> 12))
	if pages <= 2 {
		for _ in 0 .. pages {
			g.emit32(step)
			g.emit32(asm_str(xzr, sp))
		}
	} else {
		g.emit_mov_imm(9, i64(pages))
		g.emit32(step)
		g.emit32(asm_str(xzr, sp))
		g.emit32(asm_subs_imm(Reg(9), Reg(9), 1))
		g.emit32(asm_b_cond(cond_ne, -3))
	}
	// A partial Darwin page can still exceed the unshifted immediate.
	tail := size % page
	if tail >= 4096 {
		g.emit32(asm_sub_imm_lsl12(sp, sp, u32(tail >> 12)))
	}
	if tail & 4095 != 0 {
		g.emit32(asm_sub_imm(sp, sp, u32(tail & 4095)))
	}
}

// emit_add_sp emits emit add sp output for arm64.
fn (mut g Gen) emit_add_sp(size int) {
	if size > 0 && size < 4096 {
		g.emit32(asm_add_imm(sp, sp, u32(size)))
	} else if size >= 4096 {
		g.emit_mov_imm(11, i64(size))
		g.emit32(asm_add_sp_reg(Reg(11)))
	}
}

// parse_arm64_int reads parse arm64 int input for arm64.
fn parse_arm64_int(s string) i64 {
	if s.len == 0 {
		return 0
	}
	mut neg := false
	mut start := 0
	if s[0] == `-` {
		neg = true
		start = 1
	}
	mut base := u64(10)
	mut digits_start := start
	if s.len > start + 2 && s[start] == `0` {
		if s[start + 1] == `x` || s[start + 1] == `X` {
			base = 16
			digits_start = start + 2
		} else if s[start + 1] == `b` || s[start + 1] == `B` {
			base = 2
			digits_start = start + 2
		} else if s[start + 1] == `o` || s[start + 1] == `O` {
			base = 8
			digits_start = start + 2
		}
	}
	mut n := u64(0)
	for i in digits_start .. s.len {
		c := s[i]
		mut digit := u64(base)
		if c >= `0` && c <= `9` {
			digit = u64(c - `0`)
		} else if c >= `a` && c <= `f` {
			digit = u64(c - `a` + 10)
		} else if c >= `A` && c <= `F` {
			digit = u64(c - `A` + 10)
		}
		if digit < base {
			n = n * base + digit
		}
	}
	wrapped := i64(n)
	return if neg { -wrapped } else { wrapped }
}

// calls_native_body reports whether a direct call reaches a function whose
// body this backend generates, so its results follow this backend's
// register conventions rather than only the C ABI's.
fn (g &Gen) calls_native_body(instr ssa.Instruction) bool {
	if instr.op != .call || instr.operands.len == 0 {
		return false
	}
	ref := g.m.values[instr.operands[0]]
	if ref.kind != .func_ref || ref.index < 0 || ref.index >= g.m.funcs.len {
		return false
	}
	callee := g.m.funcs[ref.index]
	return !callee.is_c_extern && !callee.is_prototype && callee.blocks.len > 0
}
