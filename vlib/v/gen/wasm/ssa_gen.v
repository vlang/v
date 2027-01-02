module wasm

import os
import v.flat
import v.ssa

const br_table_min_cases = 4
const br_table_max_span = 256
const freelist_class_count = 9
const freelist_max_size = 4096 // 16 << (freelist_class_count - 1)
const alloc_header_size = 16

// SSAGen lowers SSA to a WebAssembly binary with WASI output support.
// A dispatch loop represents arbitrary SSA control flow without requiring a
// reducible graph. Each invocation owns its locals and linear-memory frame.
@[heap]
pub struct SSAGen {
mut:
	m           &ssa.Module = unsafe { nil }
	mod         &Module     = unsafe { nil }
	configured  bool
	simd128     bool
	exports     map[string]string
	imports     map[string]WasmImport
	init_fns    []string
	main_fn     string
	fn_index    map[string]int
	fn_table    map[string]int
	global_addr map[string]int
	strings     map[int]int
	// literal_text_addr holds the address a literal's bytes occupy, keyed by kind
	// and text, so a repeat of a literal that has already been laid out reuses it.
	literal_text_addr   map[string]int
	data                []u8
	freelist_addr       int
	heap_start          int
	stack_global        int
	heap_global         int
	stack_bottom        int
	write_index         int
	exit_index          int
	alloc_index         int
	free_index          int
	cabi_realloc_index  int = -1
	cur                 Code
	locals              []u8
	value_local         map[int]int
	slots               map[int]int
	phi_snapshots       map[int]int
	frame_size          int
	frame_local         int
	pc_local            int
	sret_local          int = -1
	nparams             int
	cur_ret             ssa.TypeID
	cur_overflow_policy ssa.OverflowPolicy
	warnings            []string
	bits_intrinsics     map[string]u8
	// wasm_cabi enables canonical-ABI wrappers for exported string params.
	wasm_cabi bool
	// cabi_scratch is the linear-memory address of the 16-byte slot used by
	// canonical-ABI string wrappers to materialize V strings. Reserved from
	// module data before the stack area; -1 when cabi mode is off.
	// Nested host -> guest -> host -> guest calls are safe: the inner function
	// copies its string params into its own frame on entry, and writes a string
	// result to its slot only when it returns. The (ptr, len) pair returned to
	// the host stays in the slot, so the next call to a wrapped export
	// overwrites it: the host must read the pair before it calls again.
	cabi_scratch int = -1
	// explicit_exports holds the names that `@[export]` attributes request.
	explicit_exports map[string]bool
	// start_on_instantiation runs the entry point without a call of `_start`.
	start_on_instantiation bool
}

// set_wasm_cabi enables canonical-ABI wrappers for exported string params.
pub fn (mut g SSAGen) set_wasm_cabi(v bool) {
	g.wasm_cabi = v
}

// set_start_on_instantiation makes the module run its `init` functions and `main` when it is
// instantiated, for hosts that cannot call `_start`.
pub fn (mut g SSAGen) set_start_on_instantiation(v bool) {
	g.start_on_instantiation = v
}

// declare_explicit_exports records the export names that `@[export]` attributes
// request. Only these are reported when they have no canonical-ABI signature:
// every main-module function is exported, so internal helpers would be too.
pub fn (mut g SSAGen) declare_explicit_exports(names []string) {
	for name in names {
		g.explicit_exports[name] = true
	}
}

// new creates a WebAssembly generator for an SSA module.
pub fn SSAGen.new(m &ssa.Module) &SSAGen {
	return &SSAGen{ m: m, mod: Module.new() }
}

// configure supplies entry points and export names collected by the frontend.
pub fn (mut g SSAGen) configure(exports map[string]string, init_fns []string, main_fn string) {
	g.configured = true
	g.exports = exports.clone()
	g.init_fns = init_fns.clone()
	g.main_fn = main_fn
}

// declare_imports supplies the host functions the frontend resolved from
// `@[wasm_import_namespace]` declarations. gen() emits only the ones the
// reachable functions actually call, so an unused declaration does not force the
// host to provide it.
pub fn (mut g SSAGen) declare_imports(imports []WasmImport) {
	for imp in imports {
		g.imports[imp.qualified] = imp
	}
}

// declare_bits_intrinsics supplies the verified stdlib math SSA function
// names that lower directly to single WebAssembly MVP unary instructions.
pub fn (mut g SSAGen) declare_bits_intrinsics(intrinsics map[string]u8) {
	g.bits_intrinsics = intrinsics.clone()
}

// set_simd128 toggles opt-in SIMD128 (0xfd) target feature support.
// Default is false to preserve baseline WebAssembly MVP compatibility.
pub fn (mut g SSAGen) set_simd128(enabled bool) {
	g.simd128 = enabled
}

// gen emits only functions reachable from the selected SSA entry points.
pub fn (mut g SSAGen) gen() ! {
	functions := g.reachable_functions()!
	g.collect_data(functions, g.reachable_values(functions))
	g.freelist_addr = g.reserve_data(freelist_class_count * 4, 4)
	if g.wasm_cabi {
		// Reserve one 16-byte scratch slot per simultaneously-live string
		// param before the stack area so wrapper materializations never
		// overlap stack frames.
		mut max_strs := 0
		for fid in functions {
			f := g.m.funcs[fid]
			if g.configured && f.name !in g.exports {
				continue
			}
			if !g.cabi_wrappable(fid) {
				continue
			}
			mut n := 0
			for pid in f.params {
				if g.cabi_string_param(g.m.values[pid].typ) {
					n++
				}
			}
			if g.cabi_string_param(f.typ) {
				n++
			}
			if n > max_strs {
				max_strs = n
			}
		}
		if max_strs > 0 {
			aligned := (data_base + g.data.len + 3) & ~3
			for g.data.len < aligned - data_base {
				g.data << u8(0)
			}
			g.cabi_scratch = data_base + g.data.len
			g.data << []u8{len: 16 * max_strs}
		}
	}
	mut init := Code{}
	g.stack_bottom = (data_base + g.data.len + 15) & ~15
	stack_top := g.stack_bottom + 1024 * 1024
	g.heap_start = stack_top
	init.i32_const(stack_top)
	init.end()
	g.stack_global = g.mod.add_global(valtype_i32, init.bytes)
	g.heap_global = g.mod.add_global(valtype_i32, init.bytes)
	g.mod.set_mem_min((stack_top + 65535) / 65536 + 1)
	mut uses_write := false
	mut uses_exit := false
	mut used_imports := []WasmImport{}
	for fid in functions {
		for bid in g.m.funcs[fid].blocks {
			for vid in g.m.blocks[bid].instrs {
				instr := g.m.instrs[g.m.values[vid].index]
				if instr.op != .call || instr.operands.len == 0 {
					continue
				}
				callee := g.m.values[instr.operands[0]]
				if name := g.intrinsic_name(callee) {
					uses_write = uses_write || name == 'write'
					uses_exit = uses_exit || name in ['exit', 'abort']
					continue
				}
				if imp := g.declared_import(callee) {
					if !used_imports.any(it.qualified == imp.qualified) {
						used_imports << imp
					}
				}
			}
		}
	}
	mut helper_count := 2
	mut fd_write := -1
	if uses_write {
		write_type := g.mod.add_type([valtype_i32, valtype_i32, valtype_i32, valtype_i32], [valtype_i32])
		fd_write = g.mod.add_import_func('wasi_snapshot_preview1', 'fd_write', write_type)
	}
	if uses_exit {
		exit_type := g.mod.add_type([valtype_i32], [])
		g.exit_index = g.mod.add_import_func('wasi_snapshot_preview1', 'proc_exit', exit_type)
	}
	// Declared imports occupy function indices too, so every import has to be
	// registered before the first one is reserved below.
	for imp in used_imports {
		type_idx := g.mod.add_type(imp.params, imp.results)
		g.fn_index[imp.qualified] = g.mod.add_import_func(imp.namespace, imp.name, type_idx)
	}
	if uses_write {
		g.write_index = g.mod.reserve_func_index(0)
		mut runtime := &Gen{ mod: g.mod }
		runtime.emit_write_helper(fd_write)
		helper_count++
	}
	g.alloc_index = g.mod.reserve_func_index(helper_count - 2)
	g.free_index = g.mod.reserve_func_index(helper_count - 1)
	g.emit_allocator()
	if g.wasm_cabi {
		// The canonical ABI realloc is (old, old_size, align, new_size) -> ptr.
		// The adapter below implements the 4-argument contract on top of the
		// freelist allocator above.
		g.cabi_realloc_index = g.mod.reserve_func_index(helper_count)
		g.emit_cabi_realloc_adapter()
		helper_count++
	}
	mut table := []int{}
	for i, fid in functions {
		f := g.m.funcs[fid]
		g.fn_index[f.name] = g.mod.reserve_func_index(helper_count + i)
		g.fn_table[f.name] = i + 1
		table << g.fn_index[f.name]
	}
	g.mod.set_table(table)
	for fid in functions {
		g.emit_function(fid)!
	}
	g.mod.add_export('memory', export_mem, 0)
	// Hosts reserve buffers through the same allocator as generated code, so
	// their storage cannot overlap the stack, literals, or runtime allocations.
	g.mod.add_export('__v_alloc', export_func, g.alloc_index)
	g.mod.add_export('__v_free', export_func, g.free_index)
	if g.wasm_cabi {
		g.mod.add_export('cabi_realloc', export_func, g.cabi_realloc_index)
	}
	mut used_exports := map[string]bool{}
	used_exports['memory'] = true
	used_exports['_start'] = true
	used_exports['__v_alloc'] = true
	used_exports['__v_free'] = true
	if g.wasm_cabi {
		used_exports['cabi_realloc'] = true
	}
	// cabi_wrapped collects exports that get a canonical-ABI string wrapper
	// instead of a direct export: the inner function keeps its index but is
	// not exported; the wrapper is exported under the original name.
	mut cabi_wrapped := []CabiWrap{}
	for fid in functions {
		f := g.m.funcs[fid]
		if g.configured && f.name !in g.exports {
			continue
		}
		name := if g.configured {
			g.exports[f.name]
		} else {
			f.name.trim_string_left('main__').replace('.', '__')
		}
		if name in used_exports {
			g.warnings << 'not exporting ${f.name.all_after_last('.')}: export name `${name}` is already in use'
			continue
		}
		if g.wasm_cabi && g.cabi_wrappable(fid) {
			cabi_wrapped << CabiWrap{
				export_name: name
				fid:         fid
			}
			used_exports[name] = true
			continue
		}
		if g.wasm_cabi && g.explicit_exports[name] && !g.cabi_supported(fid) {
			g.warnings << 'export `${name}` has no canonical-ABI signature and keeps its internal one: only scalars and strings, in at most ${cabi_max_flat_params} flat parameters, are supported'
		}
		used_exports[name] = true
		g.mod.add_export(name, export_func, g.fn_index[f.name])
	}
	for w in cabi_wrapped {
		f := g.m.funcs[w.fid]
		inner := g.fn_index[f.name]
		idx := g.emit_cabi_wrapper(inner, w.fid)
		g.mod.add_export(w.export_name, export_func, idx)
	}
	mut entry := Code{}
	for name in g.init_fns {
		idx := g.fn_index[name] or { return error('wasm: missing init function `${name}`') }
		entry.call(idx)
	}
	if g.main_fn.len > 0 {
		idx := g.fn_index[g.main_fn] or { return error('wasm: missing main function `${g.main_fn}`') }
		entry.call(idx)
	}
	entry.end()
	entry_type := g.mod.add_type([], [])
	entry_index := g.mod.add_func(entry_type, [], entry.bytes)
	if g.main_fn.len > 0 {
		g.mod.add_export('_start', export_func, entry_index)
	}
	if g.start_on_instantiation || (g.main_fn.len == 0 && g.init_fns.len > 0) {
		g.mod.set_start(entry_index)
	}
	if g.data.len > 0 {
		g.mod.add_data(data_base, g.data)
	}
	g.mod.add_data(nl_ptr, [u8(10)])
}

// cabi_max_flat_params is MAX_FLAT_PARAMS of the canonical ABI. Longer parameter
// lists travel through linear memory, which the wrappers do not implement.
const cabi_max_flat_params = 16

// CabiWrap describes an export that gets a canonical-ABI string wrapper.
struct CabiWrap {
	export_name string
	fid         int
}

// cabi_string_param reports whether an SSA type is a V string struct
// (fields str, len, is_lit as laid out by the SSA builder).
fn (g &SSAGen) cabi_string_param(typ ssa.TypeID) bool {
	if typ <= 0 || typ >= g.m.type_store.types.len {
		return false
	}
	t := g.m.type_store.types[typ]
	if t.kind != .struct_t {
		return false
	}
	return t.field_names == ['str', 'len', 'is_lit']
}

// cabi_supported reports whether an exported function has a canonical-ABI
// signature here: every param and the result is a string or a scalar, and the
// flattened params (two per string) fit in core params.
fn (g &SSAGen) cabi_supported(fid int) bool {
	f := g.m.funcs[fid]
	mut flat_params := 0
	for pid in f.params {
		typ := g.m.values[pid].typ
		if g.cabi_string_param(typ) {
			flat_params += 2
		} else if g.aggregate(typ) {
			return false
		} else {
			flat_params++
		}
	}
	return flat_params <= cabi_max_flat_params && (!g.aggregate(f.typ)
		|| g.cabi_string_param(f.typ))
}

// cabi_wrappable reports whether an exported function gets a canonical-ABI
// string wrapper: its signature is supported and mentions a string. A scalar
// signature is already canonical.
fn (g &SSAGen) cabi_wrappable(fid int) bool {
	f := g.m.funcs[fid]
	return g.cabi_supported(fid) && (g.cabi_string_param(f.typ)
		|| f.params.any(g.cabi_string_param(g.m.values[it].typ)))
}

// emit_cabi_wrapper emits a canonical-ABI wrapper for an exported function
// with string params: each V string param becomes (i32 ptr, i32 len), other
// params are forwarded unchanged, and a V string result uses the canonical
// indirect single-pointer result (MAX_FLAT_RESULTS = 1 for sync lifts): the
// wrapper returns an i32 pointing to an 8-byte (ptr, len) pair in linear
// memory. String params are materialized as
// string{str, len, is_lit: false} structs in the module scratch slots;
// a string result uses the backend's hidden sret slot convention
// (caller-provided struct pointer, void core return). Wrappers need no
// locals and leave the value stack balanced.
// See the cabi_scratch field docs for the lifetime of a returned pair.
// Lists, records, variants, options/results, tuples, and maps have no canonical
// lowering here yet; cabi_supported leaves functions that use them unwrapped.
fn (mut g SSAGen) emit_cabi_wrapper(inner_idx int, fid int) int {
	f := g.m.funcs[fid]
	mut wparams := []u8{}
	for pid in f.params {
		pt := g.m.values[pid].typ
		if g.cabi_string_param(pt) {
			wparams << valtype_i32
			wparams << valtype_i32
		} else {
			wparams << wt_valtype(g.wtype(pt))
		}
	}
	str_ret := g.cabi_string_param(f.typ)
	mut results := []u8{}
	if str_ret {
		// Canonical indirect result: a single i32 pointer to the 8-byte
		// (ptr, len) pair. A flat (i32, i32) pair would exceed
		// MAX_FLAT_RESULTS = 1 for synchronous lifts.
		results << valtype_i32
	} else if g.wtype(f.typ) != .void {
		results << wt_valtype(g.wtype(f.typ))
	}
	// sret slot for a string result: the inner function fills a V string
	// struct there (SSAGen passes aggregates by hidden caller slot).
	mut nstr := 0
	for pid in f.params {
		if g.cabi_string_param(g.m.values[pid].typ) {
			nstr++
		}
	}
	sret_slot := g.cabi_scratch + 16 * nstr
	mut locals := []u8{}
	mut c := Code{}
	// materialize each string param into its scratch slot
	mut si := 0
	mut wi := 0
	for pid in f.params {
		pt := g.m.values[pid].typ
		if g.cabi_string_param(pt) {
			slot := g.cabi_scratch + 16 * si
			off0 := g.m.struct_field_offset(pt, 0)
			off1 := g.m.struct_field_offset(pt, 1)
			has_lit := g.m.type_store.types[pt].fields.len > 2
			off2 := g.m.struct_field_offset(pt, 2)
			c.i32_const(i64(slot))
			c.local_get(wi)
			c.i32_store(off0)
			c.i32_const(i64(slot))
			c.local_get(wi + 1)
			c.i32_store(off1)
			if has_lit {
				c.i32_const(i64(slot))
				c.i32_const(0)
				c.i32_store8(off2)
			}
			si++
			wi += 2
		} else {
			wi += 1
		}
	}
	// call the inner function with args in the original order
	si = 0
	wi = 0
	for pid in f.params {
		pt := g.m.values[pid].typ
		if g.cabi_string_param(pt) {
			c.i32_const(i64(g.cabi_scratch + 16 * si))
			si++
			wi += 2
		} else {
			c.local_get(wi)
			wi += 1
		}
	}
	if str_ret {
		// string results use the hidden sret slot: pass it, then normalize
		// the V string struct there into the canonical 8-byte (ptr, len)
		// layout at the same address and return its pointer.
		c.i32_const(i64(sret_slot))
	}
	c.call(inner_idx)
	if str_ret {
		off0 := g.m.struct_field_offset(f.typ, 0)
		off1 := g.m.struct_field_offset(f.typ, 1)
		// *(sret+0) = *(sret+off0); *(sret+4) = *(sret+off1)
		c.i32_const(i64(sret_slot))
		c.i32_const(i64(sret_slot))
		c.i32_load(off0)
		c.i32_store(0)
		c.i32_const(i64(sret_slot))
		c.i32_const(i64(sret_slot))
		c.i32_load(off1)
		c.i32_store(4)
		c.i32_const(i64(sret_slot))
	}
	c.end()
	ti := g.mod.add_type(wparams, results)
	return g.mod.add_func(ti, locals, c.bytes)
}

// compile returns the bytes of the generated module.
pub fn (g &SSAGen) compile() []u8 {
	return g.mod.compile()
}

// write writes the generated module to path.
pub fn (g &SSAGen) write(path string) ! {
	os.write_file_array(path, g.compile())!
}

// warnings_list returns non-fatal export diagnostics.
pub fn (g &SSAGen) warnings_list() []string {
	return g.warnings
}

fn (mut g SSAGen) reachable_functions() ![]int {
	mut names := map[string]int{}
	for i, f in g.m.funcs {
		names[f.name] = i
	}
	mut roots := []string{}
	if g.configured {
		for name, _ in g.exports {
			roots << name
		}
		roots << g.init_fns
		if g.main_fn.len > 0 {
			roots << g.main_fn
		}
	} else {
		for f in g.m.funcs {
			if !f.is_c_extern && f.blocks.len > 0 {
				roots << f.name
			}
			if f.name in ['main', 'main__main'] {
				g.main_fn = f.name
			}
		}
	}
	mut reached := map[int]bool{}
	for roots.len > 0 {
		name := roots.pop()
		fid := names[name] or { return error('wasm: unknown SSA function `${name}`') }
		if fid in reached {
			continue
		}
		f := g.m.funcs[fid]
		if f.is_c_extern || f.blocks.len == 0 {
			// A declared import's body is the host's: it is neither a root to
			// lower nor an unsupported extern.
			if f.name in g.imports {
				continue
			}
			return error('wasm: unsupported external function `${name}`')
		}
		reached[fid] = true
		for bid in f.blocks {
			for vid in g.m.blocks[bid].instrs {
				instr := g.m.instrs[g.m.values[vid].index]
				for oi, operand in instr.operands {
					if instr.is_value_operand(oi) && operand > 0 && g.m.values[operand].kind == .func_ref {
						value := g.m.values[operand]
						if _ := g.intrinsic_name(value) { continue }
						if oi == 0 && instr.op == .call {
							_, is_bits_intr := g.bits_intrinsic_op(instr)
							if is_bits_intr {
								continue
							}
						}
						roots << g.function_name(value)
					}
				}
			}
		}
	}
	mut functions := []int{}
	for i in 0 .. g.m.funcs.len {
		if i in reached {
			functions << i
		}
	}
	return functions
}

fn (mut g SSAGen) reserve_data(size int, alignment int) int {
	for (data_base + g.data.len) % alignment != 0 {
		g.data << 0
	}
	addr := data_base + g.data.len
	g.data << []u8{len: size}
	return addr
}

// reachable_values returns the value IDs the emitted functions can reach. It is the
// same worklist shape as reachable_functions, but over values rather than functions:
// a block references its instructions, an instruction references the operands it
// reads, and a constant is a leaf. Anything outside this set is unreachable from
// every function that will actually be lowered.
fn (g &SSAGen) reachable_values(functions []int) map[int]bool {
	mut reached := map[int]bool{}
	mut pending := []int{}
	for fid in functions {
		for bid in g.m.funcs[fid].blocks {
			for vid in g.m.blocks[bid].instrs {
				pending << vid
			}
		}
	}
	for pending.len > 0 {
		vid := pending.pop()
		if vid <= 0 || vid >= g.m.values.len || vid in reached {
			continue
		}
		reached[vid] = true
		if g.m.values[vid].kind != .instruction {
			continue
		}
		instr := g.m.instrs[g.m.values[vid].index]
		for oi, operand in instr.operands {
			if instr.is_value_operand(oi) && operand > 0 {
				pending << operand
			}
		}
	}
	return reached
}

fn (mut g SSAGen) collect_data(functions []int, reachable map[int]bool) {
	for global in g.m.globals {
		size := g.m.type_size(global.typ)
		addr := g.reserve_data(if size > 0 { size } else { 8 }, 8)
		g.global_addr[global.name] = addr
		for i in 0 .. size {
			g.data[addr - data_base + i] = if i < global.initial_data.len {
				global.initial_data[i]
			} else if i < 8 {
				u8(u64(global.initial_value) >> (i * 8))
			} else {
				u8(0)
			}
		}
	}
	for i, value in g.m.values {
		if value.kind !in [.string_literal, .c_string_literal] {
			continue
		}
		// Only constants the emitted functions can reach are laid out. The SSA
		// builder registers literals for every stub it creates on a 32-bit target,
		// so most of them have no referrer at all, and each one cost bytes for its
		// text plus a whole string struct.
		if functions.len > 0 && i !in reachable {
			continue
		}
		// Identical literals share one copy. The SSA module holds several
		// separately-created values with the same text, and each used to reserve
		// its own text and its own struct.
		key := value.kind.str() + ':' + value.name
		if text := g.literal_text_addr[key] {
			g.strings[i] = text
			continue
		}
		text := g.reserve_data(value.name.len + 1, 1)
		for j, byte in value.name.bytes() {
			g.data[text - data_base + j] = byte
		}
		if value.kind == .c_string_literal {
			g.strings[i] = text
			g.literal_text_addr[key] = text
			continue
		}
		size := g.m.type_size(value.typ)
		addr := g.reserve_data(size, 8)
		g.strings[i] = addr
		g.literal_text_addr[key] = addr
		for j in 0 .. g.m.target.ptr_size {
			g.data[addr - data_base + j] = u8(u64(text) >> (j * 8))
		}
		len_offset := g.m.struct_field_offset(value.typ, 1)
		lit_offset := g.m.struct_field_offset(value.typ, 2)
		for j in 0 .. 4 {
			g.data[addr - data_base + len_offset + j] = u8(u32(value.name.len) >> (j * 8))
		}
		if lit_offset > 0 && lit_offset < size {
			g.data[addr - data_base + lit_offset] = 1
		}
	}
}

fn (g &SSAGen) aggregate(typ ssa.TypeID) bool {
	return typ > 0 && g.m.type_store.types[typ].kind in [.struct_t, .array_t]
}

fn (g &SSAGen) wtype(typ ssa.TypeID) WType {
	if typ <= 0 { return .void }
	t := g.m.type_store.types[typ]
	return match t.kind {
		.void_t { .void }
		.float_t {
			if t.width == 32 { WType.f32 } else { WType.f64 }
		}
		.int_t {
			if t.width > 32 { WType.i64 } else { WType.i32 }
		}
		else { .i32 }
	}
}

fn (mut g SSAGen) temp(w WType) int {
	idx := g.nparams + g.locals.len
	g.locals << wt_valtype(w)
	return idx
}

fn (mut g SSAGen) reserve_value(id int) {
	if id <= 0 || id in g.value_local { return }
	value := g.m.values[id]
	w := g.wtype(value.typ)
	if w == .void { return }
	g.value_local[id] = g.temp(w)
	if g.aggregate(value.typ) {
		g.frame_size = (g.frame_size + 7) & ~7
		g.slots[id] = g.frame_size
		g.frame_size += g.m.type_size(value.typ)
	}
}

fn (mut g SSAGen) frame_addr(offset int) {
	g.cur.local_get(g.frame_local)
	if offset > 0 {
		g.cur.i32_const(offset)
		g.cur.raw(0x6a)
	}
}

fn (mut g SSAGen) emit_function(fid int) ! {
	f := g.m.funcs[fid]
	g.cur = Code{}
	g.locals = []u8{}
	g.value_local = map[int]int{}
	g.slots = map[int]int{}
	g.phi_snapshots = map[int]int{}
	g.frame_size = 0
	g.frame_local = -1
	g.pc_local = -1
	g.cur_ret = f.typ
	g.cur_overflow_policy = g.m.overflow_fns[f.name] or { ssa.OverflowPolicy.default_ }
	g.nparams = f.params.len + if g.aggregate(f.typ) { 1 } else { 0 }
	g.sret_local = if g.aggregate(f.typ) { f.params.len } else { -1 }
	mut params := []u8{}
	for i, param in f.params {
		params << wt_valtype(g.wtype(g.m.values[param].typ))
		g.value_local[param] = i
		if g.aggregate(g.m.values[param].typ) {
			g.frame_size = (g.frame_size + 7) & ~7
			g.slots[param] = g.frame_size
			g.frame_size += g.m.type_size(g.m.values[param].typ)
		}
	}
	if g.sret_local >= 0 { params << valtype_i32 }
	for bid in f.blocks {
		for vid in g.m.blocks[bid].instrs {
			instr := g.m.instrs[g.m.values[vid].index]
			g.reserve_value(vid)
			if instr.op == .phi && g.aggregate(instr.typ) {
				g.frame_size = (g.frame_size + 7) & ~7
				g.phi_snapshots[vid] = g.frame_size
				g.frame_size += g.m.type_size(instr.typ)
			}
			if instr.op == .assign && instr.operands.len > 0 {
				g.reserve_value(instr.operands[0])
			}
			if instr.op == .alloca {
				elem := g.m.type_store.types[instr.typ].elem_type
				mut count := 1
				if instr.operands.len > 0 {
					value := g.m.values[instr.operands[0]]
					if value.kind != .constant {
						return error('wasm: dynamic alloca in `${f.name}`')
					}
					count = int(parse_int_literal(value.name))
				}
				align := g.m.type_align(elem)
				g.frame_size = (g.frame_size + align - 1) / align * align
				g.slots[vid] = g.frame_size
				g.frame_size += g.m.type_size(elem) * if count > 0 { count } else { 1 }
			}
		}
	}
	g.frame_size = (g.frame_size + 15) & ~15
	needs_frame := g.frame_size > 0 || g.slots.len > 0 || g.phi_snapshots.len > 0
	if needs_frame {
		g.frame_local = g.temp(.i32)
	}
	mut single_block := f.blocks.len == 1
	if single_block {
		instrs := g.m.blocks[f.blocks[0]].instrs
		if instrs.len == 0 {
			single_block = false
		} else {
			last_op := g.m.instrs[g.m.values[instrs.last()].index].op
			if last_op !in [.ret, .unreachable] {
				single_block = false
			} else {
				for vid in instrs {
					if g.m.instrs[g.m.values[vid].index].op in [.jmp, .br, .switch_] {
						single_block = false
						break
					}
				}
			}
		}
	}
	if !single_block {
		g.pc_local = g.temp(.i32)
	}
	if needs_frame {
		g.cur.global_get(g.stack_global)
		g.cur.i32_const(g.frame_size)
		g.cur.raw(0x6b)
		g.cur.local_tee(g.frame_local)
		g.cur.i32_const(g.stack_bottom)
		g.cur.raw(0x49)
		g.cur.if_void()
		g.cur.raw(0x00)
		g.cur.end()
		g.cur.local_get(g.frame_local)
		g.cur.global_set(g.stack_global)
		for id, offset in g.slots {
			if g.aggregate(g.m.values[id].typ) {
				g.frame_addr(offset)
				if id in f.params {
					g.cur.local_get(g.value_local[id])
					g.cur.i32_const(g.m.type_size(g.m.values[id].typ))
					g.memory_copy()
					g.frame_addr(offset)
				}
				g.cur.local_set(g.value_local[id])
			}
		}
	}
	if single_block {
		for vid in g.m.blocks[f.blocks[0]].instrs {
			g.emit_instruction(vid)!
		}
		g.cur.end()
	} else {
		g.cur.i32_const(f.blocks[0])
		g.cur.local_set(g.pc_local)
		g.cur.loop_void()
		for bid in f.blocks {
			g.cur.local_get(g.pc_local)
			g.cur.i32_const(bid)
			g.cur.raw(0x46)
			g.cur.if_void()
			for vid in g.m.blocks[bid].instrs {
				g.emit_instruction(vid)!
			}
			g.cur.raw(0x00) // A block must end in an SSA terminator.
			g.cur.end()
		}
		g.cur.raw(0x00) // Invalid dispatch target.
		g.cur.end()
		g.cur.raw(0x00)
		g.cur.end()
	}
	mut results := []u8{}
	if g.wtype(f.typ) != .void && !g.aggregate(f.typ) { results << wt_valtype(g.wtype(f.typ)) }
	ti := g.mod.add_type(params, results)
	g.mod.add_func(ti, g.locals, g.cur.bytes)
}

fn (mut g SSAGen) value(id int) ! {
	if id <= 0 || id >= g.m.values.len { return error('wasm: invalid SSA value ${id}') }
	value := g.m.values[id]
	match value.kind {
		.constant {
			match g.wtype(value.typ) {
				.i64 { g.cur.i64_const(parse_int_literal(value.name)) }
				.f32 { g.cur.f32_const(f32(value.name.f64())) }
				.f64 { g.cur.f64_const(value.name.f64()) }
				else { g.cur.i32_const(parse_int_literal(value.name)) }
			}
			g.narrow(value.typ)
		}
		.string_literal, .c_string_literal {
			// A literal that was laid out has an address; one that was dropped as
			// unreachable must never silently become a null pointer here, so the
			// lookup fails loudly instead. That is the guard that makes the
			// reachability filter safe to trust.
			addr := g.strings[id] or {
				name := g.m.values[id].name
				return error('wasm: string literal `${name}` was dropped as unreachable but is referenced')
			}
			g.cur.i32_const(addr)
		}
		.global {
			addr := g.global_addr[value.name] or { return error('wasm: unknown global `${value.name}`') }
			g.cur.i32_const(addr)
		}
		.func_ref {
			index := g.fn_table[g.function_name(value)] or { return error('wasm: unknown function reference `${value.name}`') }
			if g.wtype(value.typ) == .i64 {
				g.cur.i64_const(index)
			} else {
				g.cur.i32_const(index)
			}
		}
		else {
			idx := g.value_local[id] or { return error('wasm: missing local for SSA value ${id}') }
			g.cur.local_get(idx)
		}
	}
}

fn (mut g SSAGen) value_as(id int, typ ssa.TypeID) ! {
	g.value(id)!
	from := g.wtype(g.m.values[id].typ)
	to := g.wtype(typ)
	signed := !g.m.type_store.types[g.m.values[id].typ].is_unsigned
	g.convert(from, to, signed)
}

fn (mut g SSAGen) convert(from WType, to WType, signed bool) {
	mut runtime := &Gen{ cur: g.cur }
	runtime.coerce(from, to, signed)
	g.cur = runtime.cur
}

fn (mut g SSAGen) narrow(typ ssa.TypeID) {
	if typ <= 0 { return }
	t := g.m.type_store.types[typ]
	if t.kind != .int_t || t.width >= 32 { return }
	if t.width == 1 {
		g.cur.i32_const(1)
		g.cur.raw(0x71)
	} else {
		mut runtime := &Gen{ cur: g.cur }
		runtime.emit_narrow(t.width, t.is_unsigned)
		g.cur = runtime.cur
	}
}

fn (mut g SSAGen) result(id int) {
	g.narrow(g.m.values[id].typ)
	g.cur.local_set(g.value_local[id])
}

fn (mut g SSAGen) memory_copy() {
	g.cur.raw(0xfc)
	g.cur.raw(0x0a)
	g.cur.raw(0x00)
	g.cur.raw(0x00)
}

fn (mut g SSAGen) memory_fill() {
	g.cur.raw(0xfc)
	g.cur.raw(0x0b)
	g.cur.raw(0x00)
}

fn (mut g SSAGen) copy_value(dest int, src int) ! {
	if g.aggregate(g.m.values[dest].typ) {
		g.value(dest)!
		g.copy_aggregate_source(src, g.m.values[dest].typ)!
	} else {
		g.value_as(src, g.m.values[dest].typ)!
		g.result(dest)
	}
}

fn (mut g SSAGen) copy_aggregate_source(src int, typ ssa.TypeID) ! {
	if g.m.values[src].kind == .constant {
		g.cur.i32_const(0)
		g.cur.i32_const(g.m.type_size(typ))
		g.memory_fill()
	} else {
		g.value(src)!
		g.cur.i32_const(g.m.type_size(typ))
		g.memory_copy()
	}
}

fn (mut g SSAGen) edge(from int, to int, depth int) ! {
	mut destinations := []int{}
	mut temporaries := []int{}
	for vid in g.m.blocks[to].instrs {
		instr := g.m.instrs[g.m.values[vid].index]
		if instr.op != .phi { continue }
		for oi := 0; oi + 1 < instr.operands.len; oi += 2 {
			if int(instr.operands[oi + 1]) != from { continue }
			tmp := g.temp(g.wtype(instr.typ))
			if g.aggregate(instr.typ) {
				g.frame_addr(g.phi_snapshots[vid])
				g.copy_aggregate_source(instr.operands[oi], instr.typ)!
				g.frame_addr(g.phi_snapshots[vid])
			} else {
				g.value_as(instr.operands[oi], instr.typ)!
			}
			g.cur.local_set(tmp)
			destinations << vid
			temporaries << tmp
		}
	}
	for i, dest in destinations {
		if g.aggregate(g.m.values[dest].typ) {
			g.value(dest)!
			g.cur.local_get(temporaries[i])
			g.cur.i32_const(g.m.type_size(g.m.values[dest].typ))
			g.memory_copy()
		} else {
			g.cur.local_get(temporaries[i])
			g.result(dest)
		}
	}
	g.cur.i32_const(to)
	g.cur.local_set(g.pc_local)
	g.cur.br(depth)
}

fn parse_nonneg_gep_offset(s_ string) ?int {
	mut s := s_.replace('_', '')
	if s.len == 0 || s.starts_with('-') {
		return none
	}
	mut val := u64(0)
	if s.starts_with('0x') || s.starts_with('0X') {
		val = s[2..].parse_uint(16, 64) or { return none }
	} else if s.starts_with('0o') || s.starts_with('0O') {
		val = s[2..].parse_uint(8, 64) or { return none }
	} else if s.starts_with('0b') || s.starts_with('0B') {
		val = s[2..].parse_uint(2, 64) or { return none }
	} else {
		val = s.parse_uint(10, 64) or { return none }
	}
	if val > 65535 {
		return none
	}
	return int(val)
}

fn (g &SSAGen) fold_gep_offset(ptr_id int) (int, int) {
	mut cur := ptr_id
	mut total := 0
	for _ in 0 .. 16 {
		if cur <= 0 || cur >= g.m.values.len {
			break
		}
		val := g.m.values[cur]
		if val.kind != .instruction {
			break
		}
		instr := g.m.instrs[val.index]
		if instr.op != .get_element_ptr || instr.operands.len != 2 {
			break
		}
		off_val := g.m.values[instr.operands[1]]
		if off_val.kind != .constant {
			break
		}
		off_typ := g.m.type_store.types[off_val.typ]
		if off_typ.kind != .int_t || off_typ.width < 32 {
			break
		}
		off := parse_nonneg_gep_offset(off_val.name) or { break }
		if total + off > 65535 {
			break
		}
		total += off
		cur = instr.operands[0]
	}
	return cur, total
}

fn (mut g SSAGen) load_scalar(typ ssa.TypeID, offset int) {
	t := g.m.type_store.types[typ]
	if t.kind in [.ptr_t, .func_t] && g.m.target.ptr_size == 8 {
		g.cur.load(0x29, 3, offset)
		g.cur.raw(0xa7)
		return
	}
	mut align := 2
	op := match g.wtype(typ) {
		.i64 {
			align = 3
			u8(0x29)
		}
		.f32 {
			align = 2
			u8(0x2a)
		}
		.f64 {
			align = 3
			u8(0x2b)
		}
		else {
			if t.kind == .int_t && t.width <= 8 {
				align = 0
				if t.is_unsigned || t.width == 1 { u8(0x2d) } else { u8(0x2c) }
			} else if t.kind == .int_t && t.width <= 16 {
				align = 1
				if t.is_unsigned { u8(0x2f) } else { u8(0x2e) }
			} else {
				align = 2
				u8(0x28)
			}
		}
	}
	g.cur.load(op, align, offset)
}

fn (mut g SSAGen) store_scalar(typ ssa.TypeID, offset int) {
	t := g.m.type_store.types[typ]
	if t.kind in [.ptr_t, .func_t] && g.m.target.ptr_size == 8 {
		g.cur.raw(0xad)
		g.cur.store(0x37, 3, offset)
		return
	}
	mut align := 2
	op := match g.wtype(typ) {
		.i64 {
			align = 3
			u8(0x37)
		}
		.f32 {
			align = 2
			u8(0x38)
		}
		.f64 {
			align = 3
			u8(0x39)
		}
		else {
			if t.kind == .int_t && t.width <= 8 {
				align = 0
				u8(0x3a)
			} else if t.kind == .int_t && t.width <= 16 {
				align = 1
				u8(0x3b)
			} else {
				align = 2
				u8(0x36)
			}
		}
	}
	g.cur.store(op, align, offset)
}

fn (mut g SSAGen) emit_instruction(id int) ! {
	instr := g.m.instrs[g.m.values[id].index]
	ops := instr.operands
	match instr.op {
		.alloca {
			g.frame_addr(g.slots[id])
			g.result(id)
			// V aggregate and local storage starts zeroed.
			g.value(id)!
			g.cur.i32_const(0)
			elem := g.m.type_store.types[instr.typ].elem_type
			mut count := 1
			if ops.len > 0 { count = int(parse_int_literal(g.m.values[ops[0]].name)) }
			g.cur.i32_const(g.m.type_size(elem) * if count > 0 { count } else { 1 })
			g.memory_fill()
		}
		.heap_alloc {
			elem := g.m.type_store.types[instr.typ].elem_type
			g.cur.i32_const(g.m.type_size(elem))
			g.cur.call(g.alloc_index)
			g.result(id)
		}
		.get_element_ptr {
			g.value(ops[0])!
			g.value(ops[1])!
			g.convert(g.wtype(g.m.values[ops[1]].typ), .i32, false)
			g.cur.raw(0x6a)
			g.result(id)
		}
		.load {
			if g.aggregate(instr.typ) {
				g.value(id)!
				g.value(ops[0])!
				g.cur.i32_const(g.m.type_size(instr.typ))
				g.memory_copy()
			} else {
				base, offset := g.fold_gep_offset(ops[0])
				g.value(base)!
				g.load_scalar(instr.typ, offset)
				g.result(id)
			}
		}
		.store {
			ptr_type := g.m.type_store.types[g.m.values[ops[1]].typ]
			typ := if ptr_type.kind == .ptr_t { ptr_type.elem_type } else { g.m.values[ops[0]].typ }
			if g.aggregate(typ) {
				g.value(ops[1])!
				if g.m.values[ops[0]].kind == .constant {
					g.cur.i32_const(0)
					g.cur.i32_const(g.m.type_size(typ))
					g.memory_fill()
				} else {
					g.value(ops[0])!
					g.cur.i32_const(g.m.type_size(typ))
					g.memory_copy()
				}
			} else {
				base, offset := g.fold_gep_offset(ops[1])
				g.value(base)!
				g.value_as(ops[0], typ)!
				g.store_scalar(typ, offset)
			}
		}
		.shl, .ashr, .lshr {
			w := g.wtype(instr.typ)
			count_w := g.wtype(g.m.values[ops[1]].typ)
			count := g.temp(count_w)
			g.value_as(ops[0], instr.typ)!
			if instr.op == .lshr && w == .i32 {
				lhs := g.m.type_store.types[g.m.values[ops[0]].typ]
				if lhs.kind == .int_t && lhs.width > 0 && lhs.width < 32 {
					g.cur.i32_const((i64(1) << lhs.width) - 1)
					g.cur.raw(0x71)
				}
			}
			g.value(ops[1])!
			g.cur.local_tee(count)
			g.convert(count_w, w, false)
			g.cur.raw(ssa_wasm_binary(instr.op, w)!)
			init_push_zero(w, mut g.cur)
			g.cur.local_get(count)
			width := g.m.type_store.types[instr.typ].width
			if count_w == .i64 {
				g.cur.i64_const(width)
				g.cur.raw(0x54)
			} else {
				g.cur.i32_const(width)
				g.cur.raw(0x49)
			}
			g.cur.raw(0x1b)
			g.result(id)
		}
		.add, .sub, .mul, .sdiv, .srem, .udiv, .urem, .and_, .or_, .xor,
		.fadd, .fsub, .fmul, .fdiv {
			if g.cur_overflow_policy == .trap && instr.op in [.add, .sub, .mul] {
				t := g.m.type_store.types[instr.typ]
				if t.kind == .int_t && t.width > 1 {
					g.emit_checked_int_arith(id, instr)!
					return
				}
			}
			g.value_as(ops[0], instr.typ)!
			g.value_as(ops[1], instr.typ)!
			g.cur.raw(ssa_wasm_binary(instr.op, g.wtype(instr.typ))!)
			g.result(id)
		}
		.frem {
			// WebAssembly has no float remainder instruction. Synthesize
			// x - trunc(x / y) * y, the same sequence the arm64 and amd64
			// backends emit. y == 0 yields NaN through the 0/0 and inf*0 steps,
			// matching C fmod.
			w := g.wtype(instr.typ)
			lhs := g.temp(w)
			rhs := g.temp(w)
			g.value_as(ops[0], instr.typ)!
			g.cur.local_set(lhs)
			g.value_as(ops[1], instr.typ)!
			g.cur.local_set(rhs)
			g.cur.local_get(lhs)
			g.cur.local_get(lhs)
			g.cur.local_get(rhs)
			g.cur.raw(if w == .f32 { u8(0x95) } else { u8(0xa3) }) // fdiv
			g.cur.raw(if w == .f32 { u8(0x8f) } else { u8(0x9d) }) // trunc
			g.cur.local_get(rhs)
			g.cur.raw(if w == .f32 { u8(0x94) } else { u8(0xa2) }) // fmul
			g.cur.raw(if w == .f32 { u8(0x93) } else { u8(0xa1) }) // fsub
			g.result(id)
		}
		.lt, .gt, .le, .ge, .ult, .ugt, .ule, .uge, .eq, .ne {
			typ := g.m.values[ops[0]].typ
			g.value(ops[0])!
			g.value_as(ops[1], typ)!
			g.cur.raw(ssa_wasm_compare(instr.op, g.wtype(typ)))
			g.result(id)
		}
		.neg {
			w := g.wtype(instr.typ)
			if w in [.f32, .f64] {
				g.value(ops[0])!
				g.cur.raw(if w == .f32 { u8(0x8c) } else { u8(0x9a) })
			} else {
				init_push_zero(w, mut g.cur)
				g.value(ops[0])!
				g.cur.raw(if w == .i64 { u8(0x7d) } else { u8(0x6b) })
			}
			g.result(id)
		}
		.trunc, .sext, .zext, .fptoui, .fptosi, .uitofp, .sitofp, .bitcast {
			if g.aggregate(instr.typ) {
				g.copy_value(id, ops[0])!
				return
			}
			g.value(ops[0])!
			from := g.wtype(g.m.values[ops[0]].typ)
			to := g.wtype(instr.typ)
			if instr.op in [.zext, .sext] && from == .i32 {
				source_width := g.m.type_store.types[g.m.values[ops[0]].typ].width
				if source_width > 0 && source_width < 32 {
					if instr.op == .zext || source_width == 1 {
						g.cur.i32_const((i64(1) << source_width) - 1)
						g.cur.raw(0x71)
					} else if source_width == 8 {
						g.cur.raw(0xc0)
					} else if source_width == 16 {
						g.cur.raw(0xc1)
					}
				}
			}
			float_width_cast := from in [.f32, .f64] && to in [.f32, .f64]
			if instr.op == .bitcast && from != to && !float_width_cast && ((from in [
				.f32,
				.f64,
			]) || (to in [
				.f32,
				.f64,
			])) {
				op := if from == .f32 && to == .i32 {
					u8(0xbc)
				} else if from == .f64 && to == .i64 {
					u8(0xbd)
				} else if from == .i32 && to == .f32 {
					u8(0xbe)
				} else if from == .i64 && to == .f64 {
					u8(0xbf)
				} else {
					return error('wasm: incompatible bitcast ${from} to ${to}')
				}
				g.cur.raw(op)
			} else {
				source := g.m.type_store.types[g.m.values[ops[0]].typ]
				signed := if instr.op == .bitcast {
					source.kind !in [.ptr_t, .func_t] && !source.is_unsigned
				} else {
					instr.op !in [.zext, .fptoui, .uitofp]
				}
				g.convert(from, to, signed)
			}
			g.result(id)
		}
		.select {
			if g.aggregate(instr.typ) {
				g.value(ops[0])!
				g.cur.if_void()
				g.copy_value(id, ops[1])!
				g.cur.else_()
				g.copy_value(id, ops[2])!
				g.cur.end()
				return
			}
			g.value_as(ops[1], instr.typ)!
			g.value_as(ops[2], instr.typ)!
			g.value(ops[0])!
			g.cur.raw(0x1b)
			g.result(id)
		}
		.assign { g.copy_value(ops[0], ops[1])! }
		.phi {}
		.call, .call_indirect, .call_sret { g.emit_call(id, instr)! }
		.ret {
			if g.sret_local >= 0 {
				g.cur.local_get(g.sret_local)
				g.copy_aggregate_source(ops[0], g.cur_ret)!
			} else if g.wtype(g.cur_ret) != .void {
				g.value_as(ops[0], g.cur_ret)!
				g.narrow(g.cur_ret)
			}
			if g.frame_local >= 0 {
				g.cur.local_get(g.frame_local)
				g.cur.i32_const(g.frame_size)
				g.cur.raw(0x6a)
				g.cur.global_set(g.stack_global)
			}
			g.cur.ret()
		}
		.jmp { g.edge(instr.block, ops[0], 1)! }
		.br {
			g.value(ops[0])!
			g.cur.if_void()
			g.edge(instr.block, ops[1], 2)!
			g.cur.else_()
			g.edge(instr.block, ops[2], 2)!
			g.cur.end()
		}
		.switch_ {
			g.emit_switch(instr)!
		}
		.unreachable { g.cur.raw(0x00) }
		.fence {}
		else { return error('wasm: unsupported SSA opcode `${instr.op}`') }
	}
}

struct BrTableCase {
	value  i64
	target int
}

fn parse_switch_case_key(s_ string) ?i64 {
	mut s := s_.replace('_', '')
	if s.len == 0 {
		return none
	}
	neg := s.starts_with('-')
	if neg {
		s = s[1..]
		if s.len == 0 {
			return none
		}
	}
	mut val := u64(0)
	if s.starts_with('0x') || s.starts_with('0X') {
		val = s[2..].parse_uint(16, 64) or { return none }
	} else if s.starts_with('0o') || s.starts_with('0O') {
		val = s[2..].parse_uint(8, 64) or { return none }
	} else if s.starts_with('0b') || s.starts_with('0B') {
		val = s[2..].parse_uint(2, 64) or { return none }
	} else {
		val = s.parse_uint(10, 64) or { return none }
	}
	if neg {
		if val > u64(0x8000_0000_0000_0000) {
			return none
		}
		return i64(0 - val)
	}
	if val > u64(0x7fff_ffff_ffff_ffff) {
		return none
	}
	return i64(val)
}

fn (mut g SSAGen) try_emit_br_table(instr ssa.Instruction) !bool {
	ops := instr.operands
	n_cases := (ops.len - 2) / 2
	if n_cases < br_table_min_cases {
		return false
	}
	cond_typ := g.m.values[ops[0]].typ
	cond_w := g.wtype(cond_typ)
	if cond_w !in [.i32, .i64] {
		return false
	}
	default_blk := int(ops[1])
	mut cases := []BrTableCase{cap: n_cases}
	mut seen := map[i64]bool{}
	mut min_val := i64(0)
	mut max_val := i64(0)
	for oi := 2; oi + 1 < ops.len; oi += 2 {
		kv := g.m.values[ops[oi]]
		if kv.kind != .constant {
			return false
		}
		key := parse_switch_case_key(kv.name) or { return false }
		if key in seen {
			continue
		}
		seen[key] = true
		if cases.len == 0 {
			min_val = key
			max_val = key
		} else {
			if key < min_val {
				min_val = key
			}
			if key > max_val {
				max_val = key
			}
		}
		cases << BrTableCase{
			value:  key
			target: int(ops[oi + 1])
		}
	}
	if cases.len < br_table_min_cases {
		return false
	}
	if cond_w == .i32 && (min_val < i64(-2147483648) || max_val > i64(2147483647)) {
		return false
	}
	range_diff := u64(max_val) - u64(min_val)
	if range_diff >= u64(br_table_max_span) {
		return false
	}
	span := int(range_diff) + 1
	if cases.len * 2 < span {
		return false
	}
	mut unique_targets := []int{}
	mut target_label := map[int]int{}
	for c in cases {
		if c.target == default_blk || c.target in target_label {
			continue
		}
		target_label[c.target] = unique_targets.len
		unique_targets << c.target
	}
	default_label := unique_targets.len
	if default_label == 0 {
		g.edge(instr.block, default_blk, 1)!
		return true
	}
	mut labels := []int{len: span, init: default_label}
	for c in cases {
		idx := int(u64(c.value) - u64(min_val))
		labels[idx] = target_label[c.target] or { default_label }
	}
	// For i64 selectors, guard against upper-32-bit values wrapping into [0, span)
	// after i32.wrap_i64. For i32, subtraction mod 2^32 is bijective so out-of-range
	// values always produce unsigned indices >= span and hit default_label.
	mut idx_local := -1
	if cond_w == .i64 {
		idx_local = g.temp(.i64)
		g.value(ops[0])!
		if min_val != 0 {
			g.cur.i64_const(min_val)
			g.cur.raw(0x7d) // i64.sub
		}
		g.cur.local_tee(idx_local)
		g.cur.i64_const(i64(span))
		g.cur.raw(0x5a) // i64.ge_u
		g.cur.if_void()
		g.edge(instr.block, default_blk, 2)!
		g.cur.end()
	}
	for _ in 0 .. default_label + 1 {
		g.cur.block_void()
	}
	if cond_w == .i64 {
		g.cur.local_get(idx_local)
		g.cur.raw(0xa7) // i32.wrap_i64
	} else {
		g.value(ops[0])!
		if min_val != 0 {
			g.cur.i32_const(min_val)
			g.cur.raw(0x6b) // i32.sub
		}
	}
	g.cur.br_table(labels, default_label)
	for i in 0 .. default_label {
		g.cur.end()
		g.edge(instr.block, unique_targets[i], default_label - i + 1)!
	}
	g.cur.end()
	g.edge(instr.block, default_blk, 1)!
	return true
}

fn (mut g SSAGen) emit_switch(instr ssa.Instruction) ! {
	if g.try_emit_br_table(instr)! {
		return
	}
	ops := instr.operands
	for oi := 2; oi + 1 < ops.len; oi += 2 {
		g.value(ops[0])!
		g.value_as(ops[oi], g.m.values[ops[0]].typ)!
		g.cur.raw(if g.wtype(g.m.values[ops[0]].typ) == .i64 { u8(0x51) } else { u8(0x46) })
		g.cur.if_void()
		g.edge(instr.block, ops[oi + 1], 2)!
		g.cur.end()
	}
	g.edge(instr.block, ops[1], 1)!
}

fn (g &SSAGen) function_name(value ssa.Value) string {
	if value.index >= 0 && value.index < g.m.funcs.len {
		return g.m.funcs[value.index].name
	}
	return value.name
}

fn (g &SSAGen) intrinsic_name(value ssa.Value) ?string {
	if value.kind != .func_ref || value.index < 0 || value.index >= g.m.funcs.len || !g.m.funcs[value.index].is_c_extern {
		return none
	}
	name := g.function_name(value).trim_string_left('C.')
	if name in ['write', 'malloc', 'calloc', 'realloc', 'memcmp', 'free', 'memcpy', 'memmove',
		'memset', 'exit', 'abort', 'strlen'] {
		return name
	}
	return none
}

// declared_import resolves a call target to the host function that a
// `@[wasm_import_namespace]` declaration named, or none for anything else.
fn (g &SSAGen) declared_import(value ssa.Value) ?WasmImport {
	if value.kind != .func_ref || value.index < 0 || value.index >= g.m.funcs.len {
		return none
	}
	return g.imports[g.function_name(value)] or { return none }
}

// emit_import_call calls a host function. The declared signature is the ABI the
// host sees, so every argument is coerced to it: an SSA call records no parameter
// types for an extern, and emitting the argument at the caller's own width would
// leave a malformed stack whenever the two disagree.
fn (mut g SSAGen) emit_import_call(id int, instr ssa.Instruction, imp WasmImport) ! {
	ops := instr.operands
	for oi in 1 .. ops.len {
		g.value(ops[oi])!
		if oi - 1 >= imp.params.len {
			continue
		}
		from := g.wtype(g.m.values[ops[oi]].typ)
		signed := !g.m.type_store.types[g.m.values[ops[oi]].typ].is_unsigned
		g.convert(from, valtype_wtype(imp.params[oi - 1]), signed)
	}
	index := g.fn_index[imp.qualified] or { return error('wasm: missing import `${imp.name}`') }
	g.cur.call(index)
	if imp.results.len == 0 {
		return
	}
	to := g.wtype(instr.typ)
	if to == .void {
		g.cur.drop()
		return
	}
	g.convert(valtype_wtype(imp.results[0]), to, !g.m.type_store.types[instr.typ].is_unsigned)
	g.result(id)
}

// emit_inlined_array_get lowers `array_get(a, i)` to a direct address
// computation. The generic SSA helper spills the array into a stack frame and
// copies its header with memory.copy, which dominates hot element loops.
fn (mut g SSAGen) emit_inlined_array_get(id int, instr ssa.Instruction, ops []int) !bool {
	arr_id := ops[1]
	idx_id := ops[2]
	arr_typ := g.m.type_store.types[g.m.values[arr_id].typ]
	mut array_type_id := g.m.values[arr_id].typ
	if arr_typ.kind == .ptr_t {
		array_type_id = arr_typ.elem_type
	} else if arr_typ.kind != .struct_t {
		return false
	}
	if array_type_id <= 0 || array_type_id >= g.m.type_store.types.len {
		return false
	}
	arr := g.m.type_store.types[array_type_id]
	if arr.kind != .struct_t || arr.fields.len < 6 {
		return false
	}
	data_offset := g.m.struct_field_offset(array_type_id, 0)
	elem_size_offset := g.m.struct_field_offset(array_type_id, 5)
	idx_w := g.wtype(g.m.values[idx_id].typ)
	if idx_w != .i32 && idx_w != .i64 {
		return false
	}
	g.value(arr_id)!
	g.cur.i32_load(data_offset) // data pointer
	g.value(idx_id)!
	if idx_w == .i64 {
		g.convert(.i64, .i32, false)
	}
	g.value(arr_id)!
	// element_size is declared `int`: read it at the field's own width, the way
	// a generic SSA `.load` does. An i64.load here would read past the header.
	elem_size_typ := arr.fields[5]
	g.load_scalar(elem_size_typ, elem_size_offset)
	g.convert(g.wtype(elem_size_typ), .i32, false)
	g.cur.raw(0x6c) // i32.mul
	g.cur.raw(0x6a) // i32.add
	if g.wtype(instr.typ) != .void {
		g.result(id)
	}
	return true
}

// emit_bits_intrinsic lowers bit counts and square roots to single-instruction
// WebAssembly MVP unary opcodes.
fn (mut g SSAGen) emit_bits_intrinsic(id int, instr ssa.Instruction, ops []int) !bool {
	op, ok := g.bits_intrinsic_op(instr)
	if !ok {
		return false
	}
	float_w := float_unary_opcode_width(op)
	if float_w != 0 {
		g.value_as(ops[1], g.m.type_store.get_float(float_w))!
		g.cur.raw(op)
		if g.wtype(instr.typ) == .void {
			g.cur.drop()
		} else {
			g.result(id)
		}
		return true
	}
	is_64 := op in [u8(0x79), 0x7a, 0x7b]
	arg_t := if is_64 { g.m.type_store.get_uint(64) } else { g.m.type_store.get_uint(32) }
	g.value_as(ops[1], arg_t)!
	g.cur.raw(op)
	from_w := if is_64 { WType.i64 } else { WType.i32 }
	to_w := g.wtype(instr.typ)
	if to_w == .void {
		g.cur.drop()
		return true
	}
	g.convert(from_w, to_w, false)
	g.result(id)
	return true
}

fn (mut g SSAGen) emit_call(id int, instr ssa.Instruction) ! {
	ops := instr.operands
	callee := g.m.values[ops[0]]
	if instr.op != .call_indirect {
		call_name := g.function_name(callee)
		if call_name == 'array_get' && ops.len >= 3 && g.emit_inlined_array_get(id, instr, ops)! {
			return
		}
		if g.emit_bits_intrinsic(id, instr, ops)! {
			return
		}
		if name := g.intrinsic_name(callee) {
			g.emit_intrinsic(id, instr, name)!
			return
		}
		if imp := g.declared_import(callee) {
			g.emit_import_call(id, instr, imp)!
			return
		}
	}
	mut params := []u8{}
	for oi in 1 .. ops.len {
		mut typ := g.m.values[ops[oi]].typ
		if instr.op != .call_indirect && callee.index >= 0 && callee.index < g.m.funcs.len {
			f := g.m.funcs[callee.index]
			if oi - 1 < f.params.len { typ = g.m.values[f.params[oi - 1]].typ }
		}
		g.value_as(ops[oi], typ)!
		params << wt_valtype(g.wtype(typ))
	}
	if g.aggregate(instr.typ) {
		g.value(id)!
		params << valtype_i32
	}
	if instr.op == .call_indirect {
		mut results := []u8{}
		if g.wtype(instr.typ) != .void && !g.aggregate(instr.typ) {
			results << wt_valtype(g.wtype(instr.typ))
		}
		ti := g.mod.add_type(params, results)
		g.value(ops[0])!
		g.convert(g.wtype(callee.typ), .i32, false)
		g.cur.raw(0x11)
		leb_u(mut g.cur.bytes, u64(ti))
		g.cur.raw(0x00)
	} else {
		index := g.fn_index[g.function_name(callee)] or { return error('wasm: missing callee `${callee.name}`') }
		g.cur.call(index)
	}
	if g.wtype(instr.typ) != .void && !g.aggregate(instr.typ) { g.result(id) }
}

fn (mut g SSAGen) intrinsic_arg(id int) ! {
	g.value(id)!
	g.convert(g.wtype(g.m.values[id].typ), .i32, false)
}

fn (mut g SSAGen) emit_intrinsic(id int, instr ssa.Instruction, name string) ! {
	ops := instr.operands
	match name {
		'write' {
			g.intrinsic_arg(ops[2])!
			g.intrinsic_arg(ops[3])!
			g.intrinsic_arg(ops[1])!
			g.cur.call(g.write_index)
			if g.wtype(instr.typ) != .void {
				g.value_as(ops[3], instr.typ)!
				g.result(id)
			}
		}
		'malloc', 'calloc' {
			g.intrinsic_arg(ops[1])!
			if name == 'calloc' {
				g.intrinsic_arg(ops[2])!
				g.cur.raw(0x6c)
			}
			g.cur.call(g.alloc_index)
			g.result(id)
		}
		'free' {
			g.intrinsic_arg(ops[1])!
			g.cur.call(g.free_index)
		}
		'memcpy', 'memmove' {
			g.intrinsic_arg(ops[1])!
			g.intrinsic_arg(ops[2])!
			g.intrinsic_arg(ops[3])!
			g.memory_copy()
			if g.wtype(instr.typ) != .void {
				g.value_as(ops[1], instr.typ)!
				g.result(id)
			}
		}
		'memset' {
			g.intrinsic_arg(ops[1])!
			g.intrinsic_arg(ops[2])!
			g.intrinsic_arg(ops[3])!
			g.memory_fill()
			if g.wtype(instr.typ) != .void {
				g.value_as(ops[1], instr.typ)!
				g.result(id)
			}
		}
		'realloc' {
			// realloc(ptr, size): allocate new buffer, copy min(old_size, size)
			// from the block header when ptr != 0, then return old block to the
			// freelist.
			ptr_l := g.temp(.i32)
			size_l := g.temp(.i32)
			new_l := g.temp(.i32)
			old_sz_l := g.temp(.i32)
			copy_l := g.temp(.i32)
			g.intrinsic_arg(ops[1])!
			g.cur.local_set(ptr_l)
			g.intrinsic_arg(ops[2])!
			g.cur.local_set(size_l)
			g.cur.local_get(size_l)
			g.cur.call(g.alloc_index)
			g.cur.local_set(new_l)
			g.cur.local_get(ptr_l)
			g.cur.if_void()
			g.cur.local_get(ptr_l)
			g.cur.i32_const(alloc_header_size)
			g.cur.raw(0x6b) // i32.sub -> hdr
			g.cur.i32_load(0) // usable_size
			g.cur.local_set(old_sz_l)
			g.cur.local_get(old_sz_l)
			g.cur.local_get(size_l)
			g.cur.local_get(old_sz_l)
			g.cur.local_get(size_l)
			g.cur.raw(0x49) // i32.lt_u
			g.cur.raw(0x1b) // select min(old_sz, size)
			g.cur.local_set(copy_l)
			g.cur.local_get(new_l)
			g.cur.local_get(ptr_l)
			g.cur.local_get(copy_l)
			g.memory_copy()
			g.cur.local_get(ptr_l)
			g.cur.call(g.free_index)
			g.cur.end()
			g.cur.local_get(new_l)
			g.result(id)
		}
		'memcmp' {
			// memcmp(a, b, n) as a byte loop: the result is 0 when the ranges
			// are equal, otherwise the sign of the first differing byte. The
			// loop condition carries both stopping rules at once -- past the
			// end, and a difference already found -- so there is no early
			// break and the branch depth stays at zero.
			a_l := g.temp(.i32)
			b_l := g.temp(.i32)
			n_l := g.temp(.i32)
			i_l := g.temp(.i32)
			ca_l := g.temp(.i32)
			cb_l := g.temp(.i32)
			diff_l := g.temp(.i32)
			g.intrinsic_arg(ops[1])!
			g.cur.local_set(a_l)
			g.intrinsic_arg(ops[2])!
			g.cur.local_set(b_l)
			g.intrinsic_arg(ops[3])!
			g.cur.local_set(n_l)
			g.cur.i32_const(0)
			g.cur.local_set(i_l)
			g.cur.i32_const(0)
			g.cur.local_set(diff_l)
			g.cur.loop_void()
			g.cur.local_get(i_l)
			g.cur.local_get(n_l)
			g.cur.raw(0x49) // i32.lt_u
			g.cur.if_void()
			g.cur.local_get(a_l)
			g.cur.local_get(i_l)
			g.cur.raw(0x6a) // i32.add
			g.cur.load(0x2d, 0, 0) // i32.load8_u
			g.cur.local_set(ca_l)
			g.cur.local_get(b_l)
			g.cur.local_get(i_l)
			g.cur.raw(0x6a)
			g.cur.load(0x2d, 0, 0)
			g.cur.local_set(cb_l)
			g.cur.local_get(ca_l)
			g.cur.local_get(cb_l)
			g.cur.raw(0x47) // i32.ne
			g.cur.if_void()
			g.cur.local_get(ca_l)
			g.cur.local_get(cb_l)
			g.cur.raw(0x49)
			g.cur.if_void()
			g.cur.i32_const(-1)
			g.cur.local_set(diff_l)
			g.cur.else_()
			g.cur.i32_const(1)
			g.cur.local_set(diff_l)
			g.cur.end()
			g.cur.end()
			g.cur.i32_const(1)
			g.cur.local_get(i_l)
			g.cur.raw(0x6a)
			g.cur.local_set(i_l)
			g.cur.end()
			// Still in range, and no difference seen yet: both predicates are
			// 0 or 1, so their product is the loop condition.
			g.cur.local_get(i_l)
			g.cur.local_get(n_l)
			g.cur.raw(0x49)
			g.cur.local_get(diff_l)
			g.cur.i32_const(0)
			g.cur.raw(0x46) // i32.eq
			g.cur.raw(0x6c) // i32.mul
			g.cur.br_if(0)
			g.cur.end()
			g.cur.local_get(diff_l)
			// memcmp is registered with an i64 return shadowing C's `int`,
			// whose upper bits are outside the ABI result. A wasm caller
			// reads only the low 32 bits, but the value still has to carry
			// the declared width or the local.set that stores it rejects an
			// i32 against an i64 local.
			if g.wtype(g.m.values[id].typ) == .i64 {
				g.cur.raw(0xac) // i64.extend_i32_s, as coerce emits
			}
			g.result(id)
		}
		'strlen' {
			// strlen(s) as a byte loop: the length up to the first NUL byte.
			// SSA registers the C declaration with an i64 result on every
			// target, so the i32 count is widened when the caller wants i64.
			ptr := g.temp(.i32)
			count := g.temp(.i32)
			g.intrinsic_arg(ops[1])!
			g.cur.local_set(ptr)
			g.cur.i32_const(0)
			g.cur.local_set(count)
			g.cur.block_void()
			g.cur.loop_void()
			g.cur.local_get(ptr)
			g.cur.local_get(count)
			g.cur.raw(0x6a) // i32.add
			g.cur.load(0x2d, 0, 0) // i32.load8_u
			g.cur.raw(0x45) // i32.eqz
			g.cur.br_if(1)
			g.cur.local_get(count)
			g.cur.i32_const(1)
			g.cur.raw(0x6a)
			g.cur.local_set(count)
			g.cur.br(0)
			g.cur.end()
			g.cur.end()
			g.cur.local_get(count)
			if g.wtype(instr.typ) == .i64 {
				g.cur.raw(0xad) // i64.extend_i32_u
			}
			g.result(id)
		}
		'exit', 'abort' {
			if name == 'exit' {
				g.intrinsic_arg(ops[1])!
			} else {
				g.cur.i32_const(1)
			}
			g.cur.call(g.exit_index)
			g.cur.raw(0x00)
		}
		else { return error('wasm: unsupported intrinsic `${name}`') }
	}
}

fn (mut g SSAGen) emit_checked_int_arith(id int, instr ssa.Instruction) ! {
	ops := instr.operands
	t := g.m.type_store.types[instr.typ]
	w := g.wtype(instr.typ)
	bin_op := ssa_wasm_binary(instr.op, w)!
	if t.width < 32 {
		// Operands are already narrowed to <= 16 bits, so the i32 operation
		// cannot wrap. Compare raw result against narrowed result.
		raw_l := g.temp(.i32)
		g.value_as(ops[0], instr.typ)!
		g.value_as(ops[1], instr.typ)!
		g.cur.raw(bin_op)
		g.cur.local_tee(raw_l)
		g.cur.local_get(raw_l)
		g.narrow(instr.typ)
		g.cur.raw(0x47) // i32.ne
		g.cur.if_void()
		g.cur.raw(0x00) // unreachable
		g.cur.end()
		g.cur.local_get(raw_l)
		g.result(id)
		return
	}
	a_l := g.temp(w)
	b_l := g.temp(w)
	r_l := g.temp(w)
	g.value_as(ops[0], instr.typ)!
	g.cur.local_set(a_l)
	g.value_as(ops[1], instr.typ)!
	g.cur.local_set(b_l)
	g.cur.local_get(a_l)
	g.cur.local_get(b_l)
	g.cur.raw(bin_op)
	g.cur.local_set(r_l)
	if w == .i32 {
		if t.is_unsigned {
			match instr.op {
				.add {
					g.cur.local_get(r_l)
					g.cur.local_get(a_l)
					g.cur.raw(0x49) // i32.lt_u
				}
				.sub {
					g.cur.local_get(a_l)
					g.cur.local_get(b_l)
					g.cur.raw(0x49) // i32.lt_u
				}
				.mul {
					g.cur.local_get(a_l)
					g.cur.raw(0xad) // i64.extend_i32_u
					g.cur.local_get(b_l)
					g.cur.raw(0xad) // i64.extend_i32_u
					g.cur.raw(0x7e) // i64.mul
					g.cur.i64_const(32)
					g.cur.raw(0x88) // i64.shr_u
					g.cur.i64_const(0)
					g.cur.raw(0x52) // i64.ne
				}
				else {
					return error('wasm: unexpected checked op `${instr.op}`')
				}
			}
		} else {
			match instr.op {
				.add {
					// ((r ^ a) & (r ^ b)) < 0
					g.cur.local_get(r_l)
					g.cur.local_get(a_l)
					g.cur.raw(0x73) // i32.xor
					g.cur.local_get(r_l)
					g.cur.local_get(b_l)
					g.cur.raw(0x73) // i32.xor
					g.cur.raw(0x71) // i32.and
					g.cur.i32_const(0)
					g.cur.raw(0x48) // i32.lt_s
				}
				.sub {
					// ((a ^ b) & (a ^ r)) < 0
					g.cur.local_get(a_l)
					g.cur.local_get(b_l)
					g.cur.raw(0x73) // i32.xor
					g.cur.local_get(a_l)
					g.cur.local_get(r_l)
					g.cur.raw(0x73) // i32.xor
					g.cur.raw(0x71) // i32.and
					g.cur.i32_const(0)
					g.cur.raw(0x48) // i32.lt_s
				}
				.mul {
					p_l := g.temp(.i64)
					g.cur.local_get(a_l)
					g.cur.raw(0xac) // i64.extend_i32_s
					g.cur.local_get(b_l)
					g.cur.raw(0xac) // i64.extend_i32_s
					g.cur.raw(0x7e) // i64.mul
					g.cur.local_tee(p_l)
					g.cur.local_get(p_l)
					g.cur.raw(0xa7) // i32.wrap_i64
					g.cur.raw(0xac) // i64.extend_i32_s
					g.cur.raw(0x52) // i64.ne
				}
				else {
					return error('wasm: unexpected checked op `${instr.op}`')
				}
			}
		}
		g.cur.if_void()
		g.cur.raw(0x00) // unreachable
		g.cur.end()
	} else {
		// w == .i64
		if t.is_unsigned {
			match instr.op {
				.add {
					g.cur.local_get(r_l)
					g.cur.local_get(a_l)
					g.cur.raw(0x54) // i64.lt_u
					g.cur.if_void()
					g.cur.raw(0x00)
					g.cur.end()
				}
				.sub {
					g.cur.local_get(a_l)
					g.cur.local_get(b_l)
					g.cur.raw(0x54) // i64.lt_u
					g.cur.if_void()
					g.cur.raw(0x00)
					g.cur.end()
				}
				.mul {
					g.cur.local_get(a_l)
					g.cur.i64_const(0)
					g.cur.raw(0x52) // i64.ne
					g.cur.if_void()
					g.cur.local_get(r_l)
					g.cur.local_get(a_l)
					g.cur.raw(0x80) // i64.div_u
					g.cur.local_get(b_l)
					g.cur.raw(0x52) // i64.ne
					g.cur.if_void()
					g.cur.raw(0x00)
					g.cur.end()
					g.cur.end()
				}
				else {
					return error('wasm: unexpected checked op `${instr.op}`')
				}
			}
		} else {
			match instr.op {
				.add {
					g.cur.local_get(r_l)
					g.cur.local_get(a_l)
					g.cur.raw(0x85) // i64.xor
					g.cur.local_get(r_l)
					g.cur.local_get(b_l)
					g.cur.raw(0x85) // i64.xor
					g.cur.raw(0x83) // i64.and
					g.cur.i64_const(0)
					g.cur.raw(0x53) // i64.lt_s
					g.cur.if_void()
					g.cur.raw(0x00)
					g.cur.end()
				}
				.sub {
					g.cur.local_get(a_l)
					g.cur.local_get(b_l)
					g.cur.raw(0x85) // i64.xor
					g.cur.local_get(a_l)
					g.cur.local_get(r_l)
					g.cur.raw(0x85) // i64.xor
					g.cur.raw(0x83) // i64.and
					g.cur.i64_const(0)
					g.cur.raw(0x53) // i64.lt_s
					g.cur.if_void()
					g.cur.raw(0x00)
					g.cur.end()
				}
				.mul {
					// If a == -1 and b == min_i64, i64.div_s traps directly.
					g.cur.local_get(a_l)
					g.cur.i64_const(0)
					g.cur.raw(0x52) // i64.ne
					g.cur.if_void()
					g.cur.local_get(r_l)
					g.cur.local_get(a_l)
					g.cur.raw(0x7f) // i64.div_s
					g.cur.local_get(b_l)
					g.cur.raw(0x52) // i64.ne
					g.cur.if_void()
					g.cur.raw(0x00)
					g.cur.end()
					g.cur.end()
				}
				else {
					return error('wasm: unexpected checked op `${instr.op}`')
				}
			}
		}
	}
	g.cur.local_get(r_l)
	g.result(id)
}

fn (mut g SSAGen) emit_allocator() {
	// Segregated power-of-two size-class freelist allocator (16..4096 B, 9 classes)
	// with a 16-byte header immediately before each returned payload pointer:
	//   [hdr + 0]  usable_size (i32)
	//   [hdr + 4]  class_idx   (i32, 0..8 or -1 for oversized blocks)
	//   [hdr + 8]  next_free   (i32, payload ptr of next free block or 0)
	//   [hdr + 12] in_use      (i32, 1 when allocated, 0 when free)
	mut c := Code{}
	// Locals: 0=size(param), 1=hdr, 2=end, 3=tmp, 4=class_idx, 5=alloc_size, 6=slot, 7=head, 8=req_size
	// req_size = size == 0 ? 1 : size
	c.i32_const(1)
	c.local_get(0)
	c.local_get(0)
	c.raw(0x45) // i32.eqz
	c.raw(0x1b) // select
	c.local_set(8)

	// Branch on req_size >u freelist_max_size (4096)
	c.local_get(8)
	c.i32_const(freelist_max_size)
	c.raw(0x4b) // i32.gt_u
	c.if_void()
	// Oversized block: class_idx = -1, guard wrap before rounding.
	c.i32_const(-1)
	c.local_set(4)
	c.local_get(8)
	c.i32_const(-48) // 0xffff_ffd0
	c.raw(0x4b) // i32.gt_u
	c.if_void()
	c.raw(0x00) // unreachable
	c.end()
	c.local_get(8)
	c.i32_const(15)
	c.raw(0x6a) // i32.add
	c.i32_const(-16)
	c.raw(0x71) // i32.and
	c.local_set(5)
	c.else_()
	// Small block: tmp = max(req_size, 16); class_idx = 28 - clz(tmp - 1)
	c.i32_const(16)
	c.local_get(8)
	c.local_get(8)
	c.i32_const(16)
	c.raw(0x49) // i32.lt_u
	c.raw(0x1b) // select
	c.i32_const(1)
	c.raw(0x6b) // i32.sub
	c.raw(0x67) // i32.clz
	c.local_set(3)
	c.i32_const(28)
	c.local_get(3)
	c.raw(0x6b) // i32.sub
	c.local_set(4)
	// alloc_size = 16 << class_idx
	c.i32_const(16)
	c.local_get(4)
	c.raw(0x74) // i32.shl
	c.local_set(5)
	// slot = freelist_addr + (class_idx << 2)
	c.i32_const(g.freelist_addr)
	c.local_get(4)
	c.i32_const(2)
	c.raw(0x74) // i32.shl
	c.raw(0x6a) // i32.add
	c.local_tee(6)
	c.i32_load(0)
	c.local_tee(7)
	// If freelist head != 0, pop and reuse zeroed block.
	c.if_void()
	c.local_get(7)
	c.i32_const(alloc_header_size)
	c.raw(0x6b) // i32.sub -> hdr
	c.local_set(1)
	// *slot = hdr.next_free
	c.local_get(6)
	c.local_get(1)
	c.i32_load(8)
	c.i32_store(0)
	// hdr.next_free = 0; hdr.in_use = 1
	c.local_get(1)
	c.i32_const(0)
	c.i32_store(8)
	c.local_get(1)
	c.i32_const(1)
	c.i32_store(12)
	// Zero reused payload.
	c.local_get(7)
	c.i32_const(0)
	c.local_get(5)
	c.raw(0xfc)
	c.raw(0x0b)
	c.raw(0x00)
	c.local_get(7)
	c.ret()
	c.end()
	c.end()

	// Bump-allocate fallback: hdr = heap_global, ptr = hdr + 16, end = ptr + alloc_size.
	c.global_get(g.heap_global)
	c.local_tee(1)
	c.i32_const(-16) // 0xffff_fff0
	c.raw(0x4b) // i32.gt_u
	c.if_void()
	c.raw(0x00)
	c.end()
	c.local_get(1)
	c.i32_const(alloc_header_size)
	c.raw(0x6a) // i32.add
	c.local_set(7) // payload ptr
	// Guard ptr + alloc_size overflow.
	c.local_get(5)
	c.i32_const(-1)
	c.local_get(7)
	c.raw(0x6b) // i32.sub
	c.raw(0x4b) // i32.gt_u
	c.if_void()
	c.raw(0x00)
	c.end()
	c.local_get(7)
	c.local_get(5)
	c.raw(0x6a) // i32.add
	c.local_set(2) // end
	// ceil(end / 65536), without overflowing near the wasm32 address limit.
	c.local_get(2)
	c.i32_const(1)
	c.raw(0x6b)
	c.i32_const(16)
	c.raw(0x76) // i32.shr_u
	c.i32_const(1)
	c.raw(0x6a)
	c.raw(0x3f) // memory.size
	c.raw(0x00)
	c.local_tee(3)
	c.raw(0x4b) // i32.gt_u
	c.if_void()
	c.local_get(2)
	c.i32_const(1)
	c.raw(0x6b)
	c.i32_const(16)
	c.raw(0x76)
	c.i32_const(1)
	c.raw(0x6a)
	c.local_get(3)
	c.raw(0x6b)
	c.raw(0x40) // memory.grow
	c.raw(0x00)
	c.i32_const(-1)
	c.raw(0x46) // i32.eq
	c.if_void()
	c.raw(0x00)
	c.end()
	c.end()
	c.local_get(2)
	c.global_set(g.heap_global)
	// Write header: usable_size, class_idx, next_free=0, in_use=1.
	c.local_get(1)
	c.local_get(5)
	c.i32_store(0)
	c.local_get(1)
	c.local_get(4)
	c.i32_store(4)
	c.local_get(1)
	c.i32_const(0)
	c.i32_store(8)
	c.local_get(1)
	c.i32_const(1)
	c.i32_store(12)
	c.local_get(7)
	c.end()
	ti := g.mod.add_type([valtype_i32], [valtype_i32])
	g.mod.add_func(ti, [valtype_i32, valtype_i32, valtype_i32, valtype_i32, valtype_i32, valtype_i32,
		valtype_i32, valtype_i32], c.bytes)

	// free(ptr): safely ignores null, non-heap pointers, double frees, and oversized blocks.
	// Pushes freed size-class blocks onto the class freelist head.
	mut fc := Code{}
	// Locals: 0=ptr(param), 1=hdr, 2=class_idx, 3=slot
	fc.local_get(0)
	fc.raw(0x45) // i32.eqz
	fc.if_void()
	fc.ret()
	fc.end()
	fc.local_get(0)
	fc.i32_const(g.heap_start + alloc_header_size)
	fc.raw(0x49) // i32.lt_u
	fc.if_void()
	fc.ret()
	fc.end()
	fc.local_get(0)
	fc.i32_const(alloc_header_size)
	fc.raw(0x6b) // i32.sub -> hdr
	fc.local_tee(1)
	fc.i32_load(12) // in_use
	fc.raw(0x45) // i32.eqz (already freed)
	fc.if_void()
	fc.ret()
	fc.end()
	fc.local_get(1)
	fc.i32_const(0)
	fc.i32_store(12) // in_use = 0
	fc.local_get(1)
	fc.i32_load(4) // class_idx
	fc.local_tee(2)
	fc.i32_const(freelist_class_count)
	fc.raw(0x4f) // i32.ge_u (rejects -1 and >= 9)
	fc.if_void()
	fc.ret()
	fc.end()
	fc.i32_const(g.freelist_addr)
	fc.local_get(2)
	fc.i32_const(2)
	fc.raw(0x74) // i32.shl
	fc.raw(0x6a) // i32.add
	fc.local_tee(3) // slot
	// hdr.next_free = *slot
	fc.local_get(1)
	fc.local_get(3)
	fc.i32_load(0)
	fc.i32_store(8)
	// *slot = ptr
	fc.local_get(0)
	fc.i32_store(0)
	fc.end()
	fti := g.mod.add_type([valtype_i32], [])
	g.mod.add_func(fti, [valtype_i32, valtype_i32, valtype_i32], fc.bytes)
}

// emit_cabi_realloc_adapter emits the canonical-ABI realloc:
// (old: i32, old_size: i32, align: i32, new_size: i32) -> i32.
// It allocates new_size bytes, copies min(old_size, new_size) bytes from old,
// returns old to the freelist, and returns the new pointer. A new_size of 0
// only frees old and returns 0. The allocator aligns every block to 16 bytes,
// which covers the canonical align values (1, 2, 4, 8).
fn (mut g SSAGen) emit_cabi_realloc_adapter() {
	mut c := Code{}
	// if new_size == 0 { free(old); return 0 }; free ignores a null pointer
	c.local_get(3)
	c.raw(0x45) // i32.eqz
	c.if_void()
	c.local_get(0)
	c.call(g.free_index)
	c.i32_const(0)
	c.ret()
	c.end()
	// new_ptr = malloc(new_size)
	c.local_get(3)
	c.call(g.alloc_index)
	c.local_set(4)
	// if old != 0 { memory.copy(new_ptr, old, min(old_size, new_size)); free(old) }
	c.local_get(0)
	c.if_void()
	c.local_get(4)
	c.local_get(0)
	c.local_get(1)
	c.local_get(3)
	c.local_get(1)
	c.local_get(3)
	c.raw(0x49) // i32.lt_u: old_size < new_size ?
	c.raw(0x1b) // select: old_size if lt else new_size
	c.raw(0xfc)
	c.raw(0x0a)
	c.raw(0x00)
	c.raw(0x00)
	c.local_get(0)
	c.call(g.free_index)
	c.end()
	c.local_get(4)
	c.end()
	ti := g.mod.add_type([valtype_i32, valtype_i32, valtype_i32, valtype_i32], [
		valtype_i32,
	])
	g.mod.add_func(ti, [valtype_i32], c.bytes)
}

fn ssa_wasm_binary(op ssa.OpCode, w WType) !u8 {
	if w in [.f32, .f64] {
		base := if w == .f32 { u8(0x92) } else { u8(0xa0) }
		return match op {
			.add, .fadd { base }
			.sub, .fsub { base + 1 }
			.mul, .fmul { base + 2 }
			.sdiv, .udiv, .fdiv { base + 3 }
			else { return error('wasm: unsupported floating operation `${op}`') }
		}
	}
	base := if w == .i64 { u8(0x7c) } else { u8(0x6a) }
	return match op {
		.add { base }
		.sub { base + 1 }
		.mul { base + 2 }
		.sdiv { base + 3 }
		.udiv { base + 4 }
		.srem { base + 5 }
		.urem { base + 6 }
		.and_ { base + 7 }
		.or_ { base + 8 }
		.xor { base + 9 }
		.shl { base + 10 }
		.ashr { base + 11 }
		.lshr { base + 12 }
		else { return error('wasm: unsupported integer operation `${op}`') }
	}
}

fn ssa_wasm_compare(op ssa.OpCode, w WType) u8 {
	flat_op := match op {
		.eq { flat.Op.eq }
		.ne { flat.Op.ne }
		.lt, .ult { flat.Op.lt }
		.gt, .ugt { flat.Op.gt }
		.le, .ule { flat.Op.le }
		else { flat.Op.ge }
	}
	return cmp_op(flat_op, w, op !in [.ult, .ugt, .ule, .uge])
}
