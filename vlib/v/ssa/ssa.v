module ssa

import v.token

// ValueID aliases value id values used by ssa.
pub type ValueID = int

// ir_version is the version of the SSA text format described in
// vlib/v/ssa/ir_spec.md and implemented in vlib/v/ssa/ir_text.v.
// Bump it on any incompatible format change; module_from_text
// rejects versions it does not understand.
pub const ir_version = 1

// TypeID aliases type id values used by ssa.
pub type TypeID = int

// BlockID aliases block id values used by ssa.
pub type BlockID = int

// OpCode lists op code values used by ssa.
pub enum OpCode {
	// Terminators
	ret
	br
	jmp
	switch_ // Multi-way branch: switch_ %val, default_block, [case_val, block]...
	unreachable
	// Binary (integer)
	add
	sub
	mul
	umulh // High 64 bits of an unsigned 64 × 64 bit product
	sdiv
	srem
	udiv
	urem
	// Binary (float)
	fadd
	fsub
	fmul
	fdiv
	frem
	// Bitwise
	shl
	ashr
	lshr
	and_
	or_
	xor
	// Memory
	alloca
	load
	store
	get_element_ptr
	heap_alloc // Heap allocate memory for a type (malloc+zero): returns ptr
	fence      // Memory ordering barrier
	// Sequentially consistent atomics. Every one but atomic_store and fence
	// yields the value that memory held before it.
	atomic_load  // atomic_load ptr
	atomic_store // atomic_store value, ptr
	atomic_xchg  // atomic_xchg ptr, value
	atomic_add   // atomic_add ptr, delta
	atomic_sub   // atomic_sub ptr, delta
	cmpxchg      // cmpxchg ptr, expected, desired
	// Comparisons
	lt
	gt
	le
	ge
	ult
	ugt
	ule
	uge
	eq
	ne
	// Other
	call
	call_indirect // Indirect call through function pointer
	call_sret     // Call with struct return (x8 indirect return on ARM64)
	neg
	trunc
	sext
	zext
	fptoui
	fptosi
	uitofp
	sitofp
	bitcast
	phi
	select
	inline_asm         // Inline assembly block for the target ISA
	assign             // Copy op used during phi elimination
	inline_string_init // Build a string struct by value: (string){str, len}
	// Concurrency
	go_call    // Launch goroutine: go_call fn_ref, args...
	spawn_call // Launch OS thread: spawn_call fn_ref, args...
	// Aggregate (struct/tuple) operations
	extractvalue
	insertvalue
	struct_init
}

// AtomicOrdering lists atomic ordering values used by ssa.
pub enum AtomicOrdering {
	not_atomic
	unordered
	monotonic
	acquire
	release
	acq_rel
	seq_cst
}

// InlineHint lists inline hint values used by ssa.
pub enum InlineHint {
	none_  // No hint, let optimizer decide
	always // Always inline (e.g. V's [inline] attribute)
	never  // Never inline (e.g. V's [noinline] attribute)
	hint   // Suggest inlining (optimizer may ignore)
}

// TypeKind lists type kind values used by ssa.
pub enum TypeKind {
	void_t
	int_t
	float_t
	ptr_t
	array_t
	struct_t
	func_t
	label_t
	metadata_t
}

// Type represents type data used by ssa.
pub struct Type {
pub:
	kind         TypeKind
	width        int
	is_unsigned  bool
	integer_bits u16    // Precision of a compact integer held in a wider register.
	elem_type    TypeID // For Ptr, Array
	len          int    // For Array
	fields       []TypeID
	field_names  []string
	params       []TypeID
	ret_type     TypeID
	is_c_struct  bool // True for C interop structs (raw field names, typedef to C struct)
	is_union     bool // True for union types (all fields overlap at offset 0)
	is_packed    bool // True when struct fields have byte alignment
	alignment    int  // Explicit aggregate alignment in bytes; 0 uses the natural alignment
	// A C struct laid out by the C compiler (cgo-style probe): its size and the
	// offset of each field, -1 for a field the probe did not find.
	size          int
	field_offsets []int
}

// TypeStore represents type store data used by ssa.
pub struct TypeStore {
pub mut:
	types                []Type
	cache                map[string]TypeID
	has_compact_integers bool
}

const recursive_type_slot_size = 256

// new creates a TypeStore value for ssa.
pub fn TypeStore.new() TypeStore {
	mut ts := TypeStore{
		cache: map[string]TypeID{}
	}
	ts.types << Type{
		kind: .void_t
	}
	return ts
}

// get_int returns get int data for TypeStore.
pub fn (mut ts TypeStore) get_int(width int) TypeID {
	key := 'i${width}'
	if id := ts.cache[key] {
		if id > 0 {
			return id
		}
	}
	id := ts.register(Type{ kind: .int_t, width: width })
	ts.cache[key] = id
	return id
}

// get_uint returns get uint data for TypeStore.
pub fn (mut ts TypeStore) get_uint(width int) TypeID {
	key := 'u${width}'
	if id := ts.cache[key] {
		if id > 0 {
			return id
		}
	}
	id := ts.register(Type{ kind: .int_t, width: width, is_unsigned: true })
	ts.cache[key] = id
	return id
}

// get_float returns get float data for TypeStore.
pub fn (mut ts TypeStore) get_float(width int) TypeID {
	key := 'f${width}'
	if id := ts.cache[key] {
		if id > 0 {
			return id
		}
	}
	id := ts.register(Type{ kind: .float_t, width: width })
	ts.cache[key] = id
	return id
}

// get_ptr returns get ptr data for TypeStore.
pub fn (mut ts TypeStore) get_ptr(elem TypeID) TypeID {
	key := 'p${elem}'
	if id := ts.cache[key] {
		if id > 0 {
			return id
		}
	}
	id := ts.register(Type{ kind: .ptr_t, elem_type: elem })
	ts.cache[key] = id
	return id
}

// get_array returns the cached fixed-array type for (elem, length).
pub fn (mut ts TypeStore) get_array(elem TypeID, length int) TypeID {
	key := 'a${elem}_${length}'
	if id := ts.cache[key] {
		if id > 0 {
			return id
		}
	}
	id := ts.register(Type{ kind: .array_t, elem_type: elem, len: length })
	ts.cache[key] = id
	return id
}

// get_tuple returns a cached anonymous struct type holding the given element types.
pub fn (mut ts TypeStore) get_tuple(elem_types []TypeID) TypeID {
	mut key := 'tuple'
	for t in elem_types {
		key += '_${t}'
	}
	if id := ts.cache[key] {
		if id > 0 {
			return id
		}
	}
	id := ts.register(Type{
		kind:   .struct_t
		fields: elem_types
	})
	ts.cache[key] = id
	return id
}

// register supports register handling for TypeStore.
pub fn (mut ts TypeStore) register(t Type) TypeID {
	id := TypeID(ts.types.len)
	ts.types << t
	return id
}

// ValueKind lists value kind values used by ssa.
pub enum ValueKind {
	unknown
	constant
	argument
	global
	instruction
	phi_result
	basic_block
	string_literal   // V string struct literal (by value)
	c_string_literal // C string literal (raw char pointer)
	func_ref
}

// Value represents value data used by ssa.
// has_use_list reports whether a value keeps its users. Constants and symbols
// have too many (a single `0` is used all over a large program) and nothing asks
// for them; their lists made building and pruning quadratic.
@[inline]
pub fn (v &Value) has_use_list() bool {
	return v.kind !in [.constant, .global, .func_ref, .string_literal]
}

pub struct Value {
pub mut:
	id    ValueID
	kind  ValueKind
	typ   TypeID
	name  string
	index int
	uses  []ValueID
}

// ConstantData carries the typed payload of a constant value. It mirrors v2's
// representation so backends can recover the original int/float/string value
// instead of re-parsing Value.name.
pub struct ConstantData {
pub:
	int_val   i64
	float_val f64
	str_val   string
}

// Instruction represents instruction data used by ssa.
pub struct Instruction {
pub mut:
	op         OpCode
	operands   []ValueID
	block      BlockID
	typ        TypeID
	pos        token.Pos
	atomic_ord AtomicOrdering
	inline     InlineHint // Inline hint for call instructions
	asm_id     int        // Inline-asm spec: 1-based index into Module.asm_specs, 0 = none
}

// InlineAsmIO describes one inline-asm input or output operand: the constraint
// string as written (for example `=r`, `0`, `D`, `g`) and the block template
// alias that instructions reference. `child_index` names the .asm_stmt's
// parsed expression child in source order (outputs first, then inputs).
pub struct InlineAsmIO {
pub:
	alias       string
	constraint  string
	child_index int
}

// InlineAsmSpec lowers one `asm` block into a target-neutral description the
// native emitters can consume. Instructions stay as written in the V source,
// so the structured "destination-first" operand syntax survives; every operand
// reference names an InlineAsmIO by its alias.
pub struct InlineAsmSpec {
pub:
	arch        string // canonical arch of the block as named in the source
	is_volatile bool
	is_intel    bool
	is_raw      bool
	insts       []string      // template lines, one per instruction
	ios         []InlineAsmIO // outputs then inputs, in source order
	clobbered   []string
}

// arm64_bit_count returns the math.bits operation lowered without a call or memory access.
pub fn (m &Module) arm64_bit_count(instr &Instruction) ?string {
	if instr.op != .call || instr.operands.len != 2 { return none }
	ref := m.values[instr.operands[0]]
	if ref.kind != .func_ref || ref.index < 0 || ref.index >= m.funcs.len
		|| m.funcs[ref.index].is_c_extern {
		return none
	}
	return m.arm64_bit_counts[ref.name] or { return none }
}

// asm_spec resolves the spec an inline_asm instruction points at. The id is
// 1-based so the zero value means "no spec" without a lookup.
pub fn (m &Module) asm_spec(instr &Instruction) ?&InlineAsmSpec {
	if instr.op != .inline_asm || instr.asm_id <= 0 || instr.asm_id > m.asm_specs.len {
		return none
	}
	return m.asm_specs[instr.asm_id - 1]
}

// add_inline_asm_spec registers a parsed asm block and returns its 1-based id.
pub fn (mut m Module) add_inline_asm_spec(spec InlineAsmSpec) int {
	m.asm_specs << spec
	return m.asm_specs.len
}

// instruction_set_asm_id attaches an inline-asm spec id to the instruction that
// defines val_id. asm_id is 1-based; 0 leaves the spec unset.
pub fn (mut m Module) instruction_set_asm_id(val_id ValueID, spec_id int) {
	if val_id <= 0 || val_id >= m.values.len {
		return
	}
	index := m.values[val_id].index
	if index >= 0 && index < m.instrs.len {
		m.instrs[index].asm_id = spec_id
	}
}

// is_block_operand reports whether operand `idx` names a basic block rather
// than an SSA value. Keep all mixed-layout instruction knowledge here so CFG,
// optimizer, verifier, and worker code cannot disagree about operand roles.
pub fn (i &Instruction) is_block_operand(idx int) bool {
	if idx < 0 || idx >= i.operands.len {
		return false
	}
	return match i.op {
		.jmp { idx == 0 }
		.br { idx == 1 || idx == 2 }
		// switch_: cond, default_blk, [case_val, blk]...
		.switch_ { idx % 2 == 1 }
		// phi: [val, predecessor_blk]...
		.phi { idx % 2 == 1 }
		else { false }
	}
}

// is_value_operand reports whether operand `idx` names an SSA value.
pub fn (i &Instruction) is_value_operand(idx int) bool {
	return idx >= 0 && idx < i.operands.len && !i.is_block_operand(idx)
		&& !i.is_definition_operand(idx)
}

// is_definition_operand reports whether operand `idx` is defined by an
// instruction rather than read by it. Phi lowering represents copies as
// `assign destination, source`, so the destination must never participate in
// use lists or replacement walks.
pub fn (i &Instruction) is_definition_operand(idx int) bool {
	if idx < 0 || idx >= i.operands.len {
		return false
	}
	return i.op == .assign && idx == 0
}

// is_successor_operand reports whether operand `idx` is a CFG successor. Phi
// block operands are predecessors, so they intentionally do not match here.
pub fn (i &Instruction) is_successor_operand(idx int) bool {
	if idx < 0 || idx >= i.operands.len {
		return false
	}
	return match i.op {
		.jmp { idx == 0 }
		.br { idx == 1 || idx == 2 }
		.switch_ { idx % 2 == 1 }
		else { false }
	}
}

// BasicBlock represents basic block data used by ssa.
pub struct BasicBlock {
pub mut:
	id     BlockID
	val_id ValueID // SSA value representing the block (0 in v3's raw-block-id model)
	name   string
	parent int
	instrs []ValueID
	preds  []BlockID
	succs  []BlockID
	// Dominators
	idom     BlockID
	dom_tree []BlockID
}

// CallConv lists call conv values used by ssa.
pub enum CallConv {
	c_decl
	fast_call
	wasm_std
}

// Linkage lists linkage values used by ssa.
pub enum Linkage {
	external
	private
	internal
}

// OverflowPolicy selects integer arithmetic overflow behavior for a function.
pub enum OverflowPolicy {
	default_
	wrap
	trap
}

// Function represents function data used by ssa.
pub struct Function {
pub mut:
	id             int
	name           string
	typ            TypeID
	blocks         []BlockID
	params         []ValueID
	is_c_extern    bool // C-language extern function (no V body)
	is_variadic    bool
	variadic_start int
	is_prototype   bool // Registered declaration/signature whose body is not materialized yet
	linkage        Linkage
	call_conv      CallConv
}

// GlobalVar represents global var data used by ssa.
pub struct GlobalVar {
pub mut:
	name          string
	typ           TypeID
	linkage       Linkage
	alignment     int
	is_constant   bool
	initial_value i64  // For constants/enums, the initial integer value
	initial_data  []u8 // For constant arrays: serialized element data
}

// TargetData represents target data data used by ssa.
pub struct TargetData {
pub:
	ptr_size      int  = 8
	endian_little bool = true
	// os / arch are the target (pref.Target.os: 'linux', 'macos', ...;
	// .arch: 'amd64', 'arm64'); empty means the compiler host, for callers
	// that never cross-compile.
	os   string
	arch string
}

// is_linux reports whether the target OS is Linux. The native libc ABI
// overrides (struct stat/dirent/flock offsets, errno and stdio symbols)
// follow the target, so a Linux-hosted compiler emitting a macOS binary
// gets Darwin's layouts.
pub fn (t TargetData) is_linux() bool {
	if t.os.len > 0 {
		return t.os == 'linux'
	}
	$if linux {
		return true
	} $else {
		return false
	}
}

// is_wasm reports whether the target is WebAssembly (wasm32).
@[inline]
pub fn (t TargetData) is_wasm() bool {
	return t.arch == 'wasm32' || (t.arch == '' && t.ptr_size == 4)
}

// uses_native_ssa reports whether the target uses the direct native pipeline.
// An unspecified target keeps the generic pipeline, even on a native host.
@[inline]
pub fn (t TargetData) uses_native_ssa() bool {
	return t.arch in ['arm64', 'amd64', 'x64'] && t.ptr_size == 8
}

// uses_ssa_backend reports whether the target uses a direct SSA backend
// (native 64-bit or wasm32) where target-agnostic SSA optimizations apply.
@[inline]
pub fn (t TargetData) uses_ssa_backend() bool {
	return t.uses_native_ssa() || t.is_wasm()
}

// is_amd64 reports whether the target architecture is amd64. An empty arch means
// the compiler host, like an empty os in is_linux.
pub fn (t TargetData) is_amd64() bool {
	if t.arch.len > 0 {
		return t.arch in ['amd64', 'x64']
	}
	$if amd64 {
		return true
	} $else {
		return false
	}
}

// Module represents module data used by ssa.
@[heap]
pub struct Module {
pub mut:
	name string
	// errors contains unsupported source expressions encountered during SSA construction.
	errors []string
	// fallbacks collects the optimizer passes that declined to optimize
	// something, for the driver's -stats / -v report. Notes only: passes never
	// read it back.
	fallbacks  FallbackLog
	target     TargetData
	track_uses bool = true
	type_store TypeStore
	values     []Value
	instrs     []Instruction
	blocks     []BasicBlock
	funcs      []Function
	globals    []GlobalVar
	// C struct names: TypeID -> C struct name (e.g. for `struct stat`). Used by
	// codegen to emit `typedef struct <name> ...;` and preserve the C layout.
	c_struct_names map[int]string
	// C structs marked @[typedef] — already a C typedef, not a struct tag.
	c_typedef_structs map[int]bool
	// Constant cache: "type:name" -> ValueID for deduplication.
	const_cache map[string]ValueID
	// Inline-asm block specs lowered from V `asm` sources. The field is
	// separate so no instruction carries its whole spec; see asm_id.
	asm_specs []InlineAsmSpec
	// Freestanding `@[export]` shadow table: C name -> the internal V fn's
	// SSA name. Native codegen resolves libc-shaped calls against the binary's
	// own bodies with this instead of an undefined reference.
	export_c_names map[string]string
	// `@[c: 'symbol'] fn C.NAME` bindings: C name -> the linker symbol native
	// code calls (header macros such as Boehm's GC_MALLOC have no symbol).
	c_extern_symbols map[string]string
	// A linked object supplies each @[c_extern] function. Native bridges must
	// not export a second copy of an identically named local helper.
	linked_c_externs map[string]bool
	// `@[export: 'name']` functions: SSA function name -> exported C name.
	export_aliases map[string]string
	// `@[noinline]` functions, by SSA function name; the optimizer's inliner
	// leaves their calls alone.
	noinline_fns map[string]bool
	// Explicit inline hints can raise the budget for small accessors.
	inline_fns map[string]bool
	// `@[overflow: 'wrap'|'trap']` functions, by SSA function name.
	overflow_fns map[string]OverflowPolicy
	// SSA name -> math.bits operation for direct calls with native lowering.
	arm64_bit_counts map[string]string
	// Function name -> index, so registering a symbol does not scan funcs.
	func_index map[string]int
	// The synthesized array append helper, distinct from user functions.
	array_push_id int = -1
mut:
	// A function worker builds one body at a time: constants are interned per
	// function, and values of the worker's earlier functions are out of bounds.
	is_function_worker   bool
	function_consts      map[string]ValueID
	seed_value_end       int
	fragment_value_start int
	// Layout queries are hot in both SSA construction and native codegen. Keep
	// their scratch and completed sizes on the module instead of allocating two
	// type-table-sized arrays for every query.
	type_size_cache    []int
	type_size_visiting []bool
	type_align_cache   []int
	field_offset_cache map[u64]int
	field_size_cache   map[u64]int
	type_layout_frozen bool
}

// new creates a Module value for ssa.
pub fn Module.new() &Module {
	mut m := &Module{
		type_store:         TypeStore.new()
		c_struct_names:     map[int]string{}
		c_typedef_structs:  map[int]bool{}
		const_cache:        map[string]ValueID{}
		field_offset_cache: map[u64]int{}
		field_size_cache:   map[u64]int{}
	}
	m.values << Value{
		kind: .unknown
		id:   0
	}
	return m
}

// release_codegen_analysis_metadata drops SSA analysis data that direct backends do not read.
// Keeping a use-list allocation for every value through large native self-host emission can
// otherwise retain several gigabytes after the optimizer has finished.
pub fn (mut m Module) release_codegen_analysis_metadata() {
	unsafe {
		for mut value in m.values {
			value.uses.free()
			value.uses = []ValueID{}
		}
		for mut block in m.blocks {
			block.preds.free()
			block.preds = []BlockID{}
			block.succs.free()
			block.succs = []BlockID{}
			block.dom_tree.free()
			block.dom_tree = []BlockID{}
		}
	}
}

// add_value updates add value state for Module.
pub fn (mut m Module) add_value(kind ValueKind, typ TypeID, name string, index int) ValueID {
	id := ValueID(m.values.len)
	m.values << Value{
		id:    id
		kind:  kind
		typ:   typ
		name:  name
		index: index
	}
	return id
}

// add_instr appends an instruction and records its operands' uses.
pub fn (mut m Module) add_instr(op OpCode, block BlockID, typ TypeID, operands []ValueID) ValueID {
	if m.type_store.has_compact_integers && op in [.load, .store] {
		if result := m.compact_integer_access(op, block, typ, operands) { return result }
	}
	instr_idx := m.instrs.len
	m.instrs << Instruction{
		op:       op
		block:    block
		typ:      typ
		operands: operands
	}
	val_id := m.add_value(.instruction, typ, '', instr_idx)
	mut blk := m.blocks[block]
	blk.instrs << val_id
	m.blocks[block] = blk
	if m.track_uses {
		for oi, op_id in m.instrs[instr_idx].operands {
			if !m.instrs[instr_idx].is_value_operand(oi) {
				continue
			}
			m.add_value_user(op_id, val_id)
		}
	}
	return val_id
}

// add_instr_front creates an instruction and prepends it to the block (used for
// phi insertion by mem2reg, which requires phis at the top of a block).
pub fn (mut m Module) add_instr_front(op OpCode, block BlockID, typ TypeID, operands []ValueID) ValueID {
	instr_idx := m.instrs.len
	m.instrs << Instruction{
		op:       op
		block:    block
		typ:      typ
		operands: operands
	}
	val_id := m.add_value(.instruction, typ, '', instr_idx)
	mut blk := m.blocks[block]
	blk.instrs.prepend(val_id)
	m.blocks[block] = blk
	if m.track_uses {
		for oi, op_id in m.instrs[instr_idx].operands {
			if !m.instrs[instr_idx].is_value_operand(oi) {
				continue
			}
			m.add_value_user(op_id, val_id)
		}
	}
	return val_id
}

// append_phi_operands appends a (val, block_id) pair to a phi instruction.
pub fn (mut m Module) append_phi_operands(phi_val_id ValueID, val ValueID, block_id BlockID) {
	if phi_val_id <= 0 || phi_val_id >= m.values.len || m.values[phi_val_id].kind != .instruction {
		return
	}
	instr_idx := m.values[phi_val_id].index
	mut instr := m.instrs[instr_idx]
	instr.operands << val
	instr.operands << block_id
	m.instrs[instr_idx] = instr
	if m.track_uses {
		m.add_value_user(val, phi_val_id)
	}
}

// remove_value_user removes one instruction from a value's unique user list.
pub fn (mut m Module) remove_value_user(value_id ValueID, user_id ValueID) {
	if value_id <= 0 || value_id >= m.values.len || !m.values[value_id].has_use_list() {
		return
	}
	mut value := m.values[value_id]
	for idx := value.uses.len - 1; idx >= 0; idx-- {
		if value.uses[idx] == user_id {
			value.uses.delete(idx)
		}
	}
	m.values[value_id] = value
}

// add_value_user records one instruction in a value's unique user list.
pub fn (mut m Module) add_value_user(value_id ValueID, user_id ValueID) {
	if value_id <= 0 || value_id >= m.values.len || user_id <= 0 || user_id >= m.values.len
		|| !m.values[value_id].has_use_list() {
		return
	}
	if user_id in m.values[value_id].uses {
		return
	}
	mut value := m.values[value_id]
	value.uses << user_id
	m.values[value_id] = value
}

// rewrite_instruction changes an instruction while maintaining its value-use
// edges. CFG edges remain the responsibility of callers that change a
// terminator; they can rebuild or update the CFG once after batching edits.
pub fn (mut m Module) rewrite_instruction(value_id ValueID, op OpCode, operands []ValueID) {
	if value_id <= 0 || value_id >= m.values.len || m.values[value_id].kind != .instruction {
		return
	}
	instr_idx := m.values[value_id].index
	if instr_idx < 0 || instr_idx >= m.instrs.len {
		return
	}
	old := m.instrs[instr_idx]
	for operand_idx, operand in old.operands {
		if old.is_value_operand(operand_idx) {
			m.remove_value_user(operand, value_id)
		}
	}
	mut rewritten := old
	rewritten.op = op
	rewritten.operands = operands
	m.instrs[instr_idx] = rewritten
	for operand_idx, operand in operands {
		if rewritten.is_value_operand(operand_idx) {
			m.add_value_user(operand, value_id)
		}
	}
}

// detach_instruction_uses removes every use edge contributed by an
// instruction that is about to leave its block.
pub fn (mut m Module) detach_instruction_uses(value_id ValueID) {
	if value_id <= 0 || value_id >= m.values.len || m.values[value_id].kind != .instruction {
		return
	}
	instr_idx := m.values[value_id].index
	if instr_idx < 0 || instr_idx >= m.instrs.len {
		return
	}
	instr := m.instrs[instr_idx]
	for operand_idx, operand in instr.operands {
		if instr.is_value_operand(operand_idx) {
			m.remove_value_user(operand, value_id)
		}
	}
}

// discard_emission_since removes transient SSA emitted after the supplied
// module sizes while retaining type registrations performed during parsing.
pub fn (mut m Module) discard_emission_since(value_count int, instruction_count int, block_count int) {
	for value_index in value_count .. m.values.len {
		if m.values[value_index].kind == .instruction {
			m.detach_instruction_uses(ValueID(value_index))
		}
	}
	old_block_count := if block_count < m.blocks.len { block_count } else { m.blocks.len }
	for block_index in 0 .. old_block_count {
		mut block := m.blocks[block_index]
		for block.instrs.len > 0 && int(block.instrs[block.instrs.len - 1]) >= value_count {
			block.instrs.delete_last()
		}
		m.blocks[block_index] = block
	}
	if block_count < m.blocks.len {
		m.blocks.trim(block_count)
	}
	for function_index in 0 .. m.funcs.len {
		mut function := m.funcs[function_index]
		for function.blocks.len > 0 && int(function.blocks[function.blocks.len - 1]) >= block_count {
			function.blocks.delete_last()
		}
		m.funcs[function_index] = function
	}
	mut stale_constants := []string{}
	for key, value_id in m.const_cache {
		if int(value_id) >= value_count {
			stale_constants << key
		}
	}
	for key in stale_constants {
		m.const_cache.delete(key)
	}
	if instruction_count < m.instrs.len {
		m.instrs.trim(instruction_count)
	}
	if value_count < m.values.len {
		m.values.trim(value_count)
	}
}

// add_block updates add block state for Module.
pub fn (mut m Module) add_block(func_id int, name string) BlockID {
	id := BlockID(m.blocks.len)
	m.blocks << BasicBlock{
		id:     id
		name:   name
		parent: func_id
	}
	mut f := m.funcs[func_id]
	f.blocks << id
	f.is_prototype = false
	m.funcs[func_id] = f
	return id
}

// new_function supports new function handling for Module.
pub fn (mut m Module) new_function(name string, ret TypeID) int {
	if existing := m.func_index[name] {
		return existing
	}
	id := m.funcs.len
	m.func_index[name] = id
	m.funcs << Function{
		id:   id
		name: name
		typ:  ret
	}
	return id
}

// add_function appends a function when the caller already maintains a unique
// name index and therefore does not need new_function's linear duplicate scan.
pub fn (mut m Module) add_function(name string, ret TypeID) int {
	id := m.funcs.len
	m.func_index[name] = id
	m.funcs << Function{
		id:   id
		name: name
		typ:  ret
	}
	return id
}

// --- Safe mutation helpers (avoid chained struct-array mutations) ---

// func_add_param supports func add param handling for Module.
pub fn (mut m Module) func_add_param(func_id int, param_val ValueID) {
	mut f := m.funcs[func_id]
	f.params << param_val
	m.funcs[func_id] = f
}

// func_set_c_extern supports func set c extern handling for Module.
pub fn (mut m Module) func_set_c_extern(func_id int, val bool) {
	mut f := m.funcs[func_id]
	f.is_c_extern = val
	m.funcs[func_id] = f
}

// func_set_prototype supports func set prototype handling for Module.
pub fn (mut m Module) func_set_prototype(func_id int, val bool) {
	mut f := m.funcs[func_id]
	f.is_prototype = val
	m.funcs[func_id] = f
}

// block_add_succ supports block add succ handling for Module.
pub fn (mut m Module) block_add_succ(from BlockID, to BlockID) {
	mut blk := m.blocks[from]
	blk.succs << to
	m.blocks[from] = blk
}

// block_add_pred supports block add pred handling for Module.
pub fn (mut m Module) block_add_pred(to BlockID, from BlockID) {
	mut blk := m.blocks[to]
	blk.preds << from
	m.blocks[to] = blk
}

// add_global updates add global state for Module.
pub fn (mut m Module) add_global(name string, typ TypeID) ValueID {
	id := m.globals.len
	m.globals << GlobalVar{
		name:    name
		typ:     typ
		linkage: .private
	}
	ptr_typ := m.type_store.get_ptr(typ)
	return m.add_value(.global, ptr_typ, name, id)
}

// add_global_with_data registers a private global initialized from raw bytes
// (used for const arrays serialized to element data).
pub fn (mut m Module) add_global_with_data(name string, elem_type TypeID, is_const bool, data []u8) ValueID {
	id := m.globals.len
	m.globals << GlobalVar{
		name:         name
		typ:          elem_type
		linkage:      .private
		is_constant:  is_const
		initial_data: data
	}
	ptr_typ := m.type_store.get_ptr(elem_type)
	return m.add_value(.global, ptr_typ, name, id)
}

// add_external_global registers (or reuses) a global defined outside this module
// (e.g. C runtime globals such as __stdoutp). Returns the global pointer value.
pub fn (mut m Module) add_external_global(name string, typ TypeID) ValueID {
	for i := 0; i < m.values.len; i++ {
		if m.is_function_worker && i == m.seed_value_end {
			i = m.fragment_value_start
			if i >= m.values.len {
				break
			}
		}
		v := m.values[i]
		if v.kind == .global && v.name == name {
			return v.id
		}
	}
	id := m.globals.len
	m.globals << GlobalVar{
		name:    name
		typ:     typ
		linkage: .external
	}
	ptr_typ := m.type_store.get_ptr(typ)
	return m.add_value(.global, ptr_typ, name, id)
}

// get_or_add_const returns get or add const data for Module.
pub fn (mut m Module) get_or_add_const(typ TypeID, name string) ValueID {
	key := '${typ}:${name}'
	if existing := m.const_cache[key] {
		if existing > 0 {
			return existing
		}
	}
	if m.is_function_worker {
		if existing := m.function_consts[key] {
			return existing
		}
		id := m.add_value(.constant, typ, name, 0)
		m.function_consts[key] = id
		return id
	}
	id := m.add_value(.constant, typ, name, 0)
	m.const_cache[key] = id
	return id
}

// get_block_from_val converts a basic-block value operand to its block index.
pub fn (m &Module) get_block_from_val(val_id int) int {
	return m.values[val_id].index
}

// type_size returns the byte size for an SSA type on the current target.
pub fn (m &Module) type_size(typ_id TypeID) int {
	if typ_id <= 0 || typ_id >= m.type_store.types.len {
		return 0
	}
	if m.type_layout_frozen {
		return m.type_size_cache[typ_id]
	}
	mut mm := unsafe { &Module(voidptr(m)) }
	mm.ensure_type_layout_cache()
	return m.type_size_inner(typ_id, 0, mut mm.type_size_visiting, mut mm.type_size_cache)
}

// freeze_type_layouts precomputes layout data so concurrent code generators
// can query it without mutating the shared module.
pub fn (m &Module) freeze_type_layouts() {
	if m.type_layout_frozen {
		return
	}
	mut mm := unsafe { &Module(voidptr(m)) }
	mm.ensure_type_layout_cache()
	for typ in 1 .. m.type_store.types.len {
		_ = m.type_size(TypeID(typ))
		_ = m.type_align(TypeID(typ))
	}
	for typ in 1 .. m.type_store.types.len {
		layout := m.type_store.types[typ]
		if layout.kind == .struct_t {
			for field in 0 .. layout.fields.len {
				_ = m.struct_field_offset(TypeID(typ), field)
				_ = m.struct_field_size(TypeID(typ), field)
			}
		}
	}
	mm.type_layout_frozen = true
}

fn (mut m Module) ensure_type_layout_cache() {
	type_count := m.type_store.types.len
	if m.type_size_cache.len < type_count {
		m.type_size_cache << []int{len: type_count - m.type_size_cache.len}
		m.type_size_visiting << []bool{len: type_count - m.type_size_visiting.len}
		m.type_align_cache << []int{len: type_count - m.type_align_cache.len}
	}
}

// type_size_inner returns type size inner data for Module.
fn (m &Module) type_size_inner(typ_id TypeID, depth int, mut visiting []bool, mut cache []int) int {
	if typ_id <= 0 || typ_id >= m.type_store.types.len {
		return 0
	}
	if depth > 32 {
		return recursive_type_slot_size
	}
	if cache[typ_id] > 0 {
		return cache[typ_id]
	}
	typ := m.type_store.types[typ_id]
	if typ.kind in [.ptr_t, .func_t] {
		cache[typ_id] = m.target.ptr_size
		return m.target.ptr_size
	}
	if typ.kind == .struct_t && typ.size > 0 {
		cache[typ_id] = typ.size
		return typ.size
	}
	if typ.width > 0 {
		width := if typ.integer_bits > 0 { int(typ.integer_bits) } else { typ.width }
		size := (width + 7) / 8
		cache[typ_id] = size
		return size
	}
	if typ.kind == .array_t {
		if visiting[typ_id] {
			return recursive_type_slot_size
		}
		visiting[typ_id] = true
		elem := m.type_size_inner(typ.elem_type, depth + 1, mut visiting, mut cache)
		visiting[typ_id] = false
		mut total := elem * typ.len
		if total <= 0 {
			total = 0
		}
		cache[typ_id] = total
		return total
	}
	if typ.elem_type > 0 && typ.fields.len == 0 {
		cache[typ_id] = 8
		return 8
	}
	if typ.fields.len == 0 {
		if typ.params.len > 0 || typ.ret_type > 0 {
			cache[typ_id] = 8
			return 8
		}
		if typ.kind == .struct_t {
			// An empty struct takes one byte, as in C and V's C backend, so an
			// embedded `Error` or `Empty` does not share its offset with the next
			// field and storing its zero value cannot overwrite that field.
			cache[typ_id] = 1
			return 1
		}
		return 0
	}
	if visiting[typ_id] {
		return recursive_type_slot_size
	}
	visiting[typ_id] = true
	mut total := 0
	if typ.is_union {
		// Unions: all fields overlap at offset 0; size is the largest field,
		// rounded up to the largest field alignment.
		mut max_size := 0
		mut max_align := 1
		for i in 0 .. typ.fields.len {
			field_typ := typ.fields[i]
			s := m.type_size_inner(field_typ, depth + 1, mut visiting, mut cache)
			if s > max_size {
				max_size = s
			}
			a := if typ.is_packed { 1 } else { m.type_align_for_layout(field_typ) }
			if a > max_align {
				max_align = a
			}
		}
		aggregate_align := if typ.alignment > max_align { typ.alignment } else { max_align }
		total = if aggregate_align > 1 && max_size % aggregate_align != 0 {
			(max_size + aggregate_align - 1) & ~(aggregate_align - 1)
		} else {
			max_size
		}
	} else {
		mut offset := 0
		mut max_align := 1
		for i in 0 .. typ.fields.len {
			field_typ := typ.fields[i]
			align := if typ.is_packed { 1 } else { m.type_align_for_layout(field_typ) }
			if align > max_align {
				max_align = align
			}
			if align > 1 && offset % align != 0 {
				offset = (offset + align - 1) & ~(align - 1)
			}
			offset += m.type_size_inner(field_typ, depth + 1, mut visiting, mut cache)
		}
		aggregate_align := if typ.alignment > max_align { typ.alignment } else { max_align }
		total = if aggregate_align > 1 && offset % aggregate_align != 0 {
			(offset + aggregate_align - 1) & ~(aggregate_align - 1)
		} else {
			offset
		}
	}
	visiting[typ_id] = false
	if total <= 0 {
		total = 8
	}
	cache[typ_id] = total
	return total
}

// type_align returns the ABI alignment for an SSA type on the current target.
pub fn (m &Module) type_align(typ_id TypeID) int {
	return m.type_align_for_layout(typ_id)
}

// type_align_for_layout returns type align for layout data for Module.
fn (m &Module) type_align_for_layout(typ_id TypeID) int {
	if typ_id <= 0 || typ_id >= m.type_store.types.len {
		return 1
	}
	if m.type_layout_frozen {
		return m.type_align_cache[typ_id]
	}
	mut mm := unsafe { &Module(voidptr(m)) }
	mm.ensure_type_layout_cache()
	if mm.type_align_cache[typ_id] > 0 {
		return mm.type_align_cache[typ_id]
	}
	alignment := m.type_align_for_layout_inner(typ_id, 0)
	mm.type_align_cache[typ_id] = alignment
	return alignment
}

// type_align_for_layout_inner returns type align for layout inner data for Module.
fn (m &Module) type_align_for_layout_inner(typ_id TypeID, depth int) int {
	if typ_id <= 0 || typ_id >= m.type_store.types.len {
		return 1
	}
	if depth > 16 {
		return 8
	}
	typ := m.type_store.types[typ_id]
	if typ.kind in [.ptr_t, .func_t] {
		return m.target.ptr_size
	}
	if typ.alignment > 0 {
		return typ.alignment
	}
	if typ.is_packed {
		return 1
	}
	if typ.width > 0 {
		size := (typ.width + 7) / 8
		if size >= 8 {
			return 8
		}
		if size >= 4 {
			return 4
		}
		if size >= 2 {
			return 2
		}
		return 1
	}
	if typ.kind == .array_t {
		return m.type_align_for_layout_inner(typ.elem_type, depth + 1)
	}
	if typ.elem_type > 0 && typ.fields.len == 0 {
		return 8
	}
	if typ.fields.len > 0 {
		mut max_align := 1
		for field_typ in typ.fields {
			field_align := m.type_align_for_layout_inner(field_typ, depth + 1)
			if field_align > max_align {
				max_align = field_align
			}
		}
		return max_align
	}
	if typ.params.len > 0 || typ.ret_type > 0 {
		return 8
	}
	return 1
}

// replace_uses supports replace uses handling for Module.
pub fn (mut m Module) replace_uses(old_id ValueID, new_id ValueID) {
	if old_id == new_id || old_id <= 0 || old_id >= m.values.len || new_id <= 0
		|| new_id >= m.values.len {
		return
	}
	users := m.values[old_id].uses.clone()
	for user_id in users {
		if user_id <= 0 || user_id >= m.values.len {
			continue
		}
		val := m.values[user_id]
		if val.kind != .instruction {
			continue
		}
		mut instr := m.instrs[val.index]
		mut changed := false
		for i in 0 .. instr.operands.len {
			if instr.is_value_operand(i) && instr.operands[i] == old_id {
				instr.operands[i] = new_id
				changed = true
			}
		}
		if changed {
			m.instrs[val.index] = instr
			m.add_value_user(new_id, user_id)
		}
	}
	mut old_val := m.values[old_id]
	old_val.uses = []
	m.values[old_id] = old_val
}

// struct_field_offset returns the byte offset of a field in a struct type.
pub fn (m &Module) struct_field_offset(typ_id TypeID, field_idx int) int {
	if typ_id <= 0 || typ_id >= m.type_store.types.len {
		return 0
	}
	typ := m.type_store.types[typ_id]
	if typ.kind != .struct_t || field_idx < 0 || field_idx >= typ.fields.len {
		return 0
	}
	if field_idx < typ.field_offsets.len && typ.field_offsets[field_idx] >= 0 {
		return typ.field_offsets[field_idx]
	}
	key := (u64(typ_id) << 32) | u64(field_idx)
	if cached := m.field_offset_cache[key] {
		return cached - 1
	}
	if m.type_layout_frozen {
		return 0
	}
	if typ.is_union {
		mut mm := unsafe { &Module(voidptr(m)) }
		mm.field_offset_cache[key] = 1
		return 0
	}
	mut mm := unsafe { &Module(voidptr(m)) }
	mm.ensure_type_layout_cache()
	mm.type_size_visiting[typ_id] = true
	mut offset := 0
	for i in 0 .. field_idx {
		if i >= typ.fields.len {
			break
		}
		align := if typ.is_packed { 1 } else { m.type_align_for_layout(typ.fields[i]) }
		if align > 1 && offset % align != 0 {
			offset = (offset + align - 1) & ~(align - 1)
		}
		offset += m.type_size_inner(typ.fields[i], 1, mut mm.type_size_visiting, mut mm.type_size_cache)
	}
	if field_idx < typ.fields.len {
		align := if typ.is_packed { 1 } else { m.type_align_for_layout(typ.fields[field_idx]) }
		if align > 1 && offset % align != 0 {
			offset = (offset + align - 1) & ~(align - 1)
		}
	}
	mm.type_size_visiting[typ_id] = false
	mm.field_offset_cache[key] = offset + 1
	return offset
}

// struct_field_size returns the byte size of a field in a struct type.
pub fn (m &Module) struct_field_size(typ_id TypeID, field_idx int) int {
	if typ_id <= 0 || typ_id >= m.type_store.types.len {
		return 0
	}
	typ := m.type_store.types[typ_id]
	if typ.kind != .struct_t || field_idx < 0 || field_idx >= typ.fields.len {
		return 0
	}
	key := (u64(typ_id) << 32) | u64(field_idx)
	if cached := m.field_size_cache[key] {
		return cached - 1
	}
	if m.type_layout_frozen {
		return 0
	}
	mut mm := unsafe { &Module(voidptr(m)) }
	mm.ensure_type_layout_cache()
	mm.type_size_visiting[typ_id] = true
	size := m.type_size_inner(typ.fields[field_idx], 1, mut mm.type_size_visiting, mut mm.type_size_cache)
	mm.type_size_visiting[typ_id] = false
	mm.field_size_cache[key] = size + 1
	return size
}
