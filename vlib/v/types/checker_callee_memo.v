module types

import v.flat

// The checks of a call ask the signature tables the same questions about its
// callee for every call of that function, and the bodies of one chunk call the
// same functions again and again. CalleeMemo remembers the answers by callee
// name while check_fn_items_serial checks a chunk of bodies: it is nil outside,
// so a direct query always reads the tables. Only answers that depend on the
// name and on the declaration tables are kept, never one that the current
// file, module or scope decides, and all of them are dropped when one of those
// tables changes (see callee_memo_epoch and callee_memo_table_sizes).
const callee_memo_slots = 2048
// A shorter list of bodies does not repay clearing the slots.
const callee_memo_min_items = 8

struct CalleeFacts {
mut:
	generation u32
	hash       u64
	name       string
	// call_info(name, _), apart from has_receiver.
	has_info bool
	info     CallInfo
	// flat.source_type_id(name); 0: not asked yet.
	symbol u32
	// visible_mutation_fn_decl(name, fn_type_modules[name] or { '' }).
	// 0: not asked yet, 1: decl, 2: none.
	decl_state u8
	decl       VisibleMutationFnDecl
	// deciding_declaration_visibility(name). 0: not asked yet, 1: none, 2: visibility.
	visibility_state u8
	visibility       DeclarationVisibility
	// resolve_generic_compile_error_instantiation found no generic function.
	nongeneric bool
	// mut_receiver_methods[name]. 0: not asked yet, 1: false, 2: true.
	mut_receiver_state u8
	// prealloc_scope_call_class(name), or 0 when it was not asked for yet.
	scope_lint_class u8
	// The deprecation table has neither `name` nor its short name.
	not_deprecated bool
	// call_param_is_mut_hinted for the first 64 parameters: bit i of
	// mut_params is the answer for parameter i when bit i of
	// mut_params_known is set. mut_params_receiver says for which
	// CallInfo.has_receiver they were computed (1: false, 2: true).
	mut_params_receiver u8
	mut_params_known    u64
	mut_params          u64
}

// FieldPublicFact is visible_mutation_struct_field_is_public for one struct,
// field and declaring module. 0: not asked yet, 1: none, 2: false, 3: true.
struct FieldPublicFact {
mut:
	generation u32
	type_id    u32
	state      u8
	field      string
	decl_mod   string
}

const field_public_slots = 1024

@[heap]
struct CalleeMemo {
mut:
	epoch      u64
	sizes      u64
	generation u32          = 1
	last       &CalleeFacts = unsafe { nil }
	facts      []CalleeFacts
	// The struct declarations field_facts were read from.
	decl_sizes       u64
	field_generation u32 = 1
	// Whether every entry of tc.sum_type_short_names starts with a capital
	// letter (1 no, 2 yes), for the table of `sum_names_stamp` entries.
	sum_names_state u8
	sum_names_stamp int
	field_facts     []FieldPublicFact
}

fn new_callee_memo() &CalleeMemo {
	return &CalleeMemo{
		facts:       []CalleeFacts{len: callee_memo_slots}
		field_facts: []FieldPublicFact{len: field_public_slots}
	}
}

// field_fact returns the slot of a struct field, claimed for it when it held
// another one. `decl_sizes` changes when a declaration is added.
@[direct_array_access]
fn (mut memo CalleeMemo) field_fact(type_id u32, field string, decl_mod string, decl_sizes u64) &FieldPublicFact {
	if memo.decl_sizes != decl_sizes {
		memo.decl_sizes = decl_sizes
		memo.field_generation++
		if memo.field_generation == 0 {
			memo.field_facts = []FieldPublicFact{len: field_public_slots}
			memo.field_generation = 1
		}
	}
	hash := (callee_name_hash(field) ^ u64(type_id)) * u64(0x9e3779b97f4a7c15)
	slot := int(hash >> 54)
	if memo.field_facts[slot].generation != memo.field_generation
		|| memo.field_facts[slot].type_id != type_id || memo.field_facts[slot].field != field
		|| !same_string(memo.field_facts[slot].decl_mod, decl_mod) {
		memo.field_facts[slot] = FieldPublicFact{
			generation: memo.field_generation
			type_id:    type_id
			field:      field
			decl_mod:   decl_mod
		}
	}
	return &memo.field_facts[slot]
}

// callee_memo_epoch changes with every registration that replaces or removes
// an entry of a table the memo answers from.
@[inline]
fn (tc &TypeChecker) callee_memo_epoch() u64 {
	return tc.fn_table_epoch + tc.fn_ret_types_revision
}

// callee_memo_table_sizes changes when one of those tables gets a new entry,
// through a registration or not.
fn (tc &TypeChecker) callee_memo_table_sizes() u64 {
	return u64(tc.fn_ret_types.len) + u64(tc.fn_param_types.len) + u64(tc.fn_type_modules.len) +
		u64(tc.fn_generic_params.len) + u64(tc.enclosing_generic_params_by_node.len) +
		u64(tc.declaration_visibility.len) + u64(tc.mut_receiver_methods.len) +
		u64(tc.fn_shared_params.len) + u64(tc.fn_variadic.len) + u64(tc.c_variadic_fns.len) +
		u64(tc.fn_implicit_veb_ctx.len) + u64(tc.deprecated_symbols.len) +
		u64(tc.declaration_param_mutability.len) + u64(tc.qualify_table_fingerprint())
}

// callee_name_word reads the eight bytes of `name` from `at` as one word.
@[direct_array_access; inline]
fn callee_name_word(name string, at int) u64 {
	return u64(name[at]) | u64(name[at + 1]) << 8 | u64(name[at + 2]) << 16 | u64(name[at + 3]) << 24 | u64(name[at + 4]) << 32 | u64(name[at + 5]) << 40 | u64(name[at + 6]) << 48 | u64(name[at + 7]) << 56
}

// callee_name_hash mixes the length of `name` with its first, middle and last
// eight bytes: the names of a program differ there, and the slot's name is
// compared in full.
@[direct_array_access; inline]
fn callee_name_hash(name string) u64 {
	n := name.len
	if n < 8 {
		mut h := u64(n)
		for i in 0 .. n {
			h = (h ^ u64(name[i])) * u64(0x100000001b3)
		}
		return h * u64(0x9e3779b97f4a7c15)
	}
	mut h := (callee_name_word(name, n - 8) ^ u64(n)) * u64(0x9e3779b97f4a7c15)
	h = (h ^ (h >> 29) ^ callee_name_word(name, (n - 8) / 2)) * u64(0xbf58476d1ce4e5b9)
	h = (h ^ (h >> 31) ^ callee_name_word(name, 0)) * u64(0x94d049bb133111eb)
	return h ^ (h >> 32)
}

// callee_facts returns the memo slot of the callee `name`, claimed for it when
// it held another name. It is unsafe because it returns nil when no chunk of
// bodies is being checked or `name` is empty: every caller tests for that.
@[inline; unsafe]
fn (tc &TypeChecker) callee_facts(name string) &CalleeFacts {
	mut memo := tc.callee_memo
	if memo == unsafe { nil } || name.len == 0 {
		return unsafe { nil }
	}
	epoch := tc.callee_memo_epoch()
	last := memo.last
	// The checks of one call pass the same string, which nothing frees while
	// the chunk is checked.
	if last != unsafe { nil } && memo.epoch == epoch && last.name.str == name.str
		&& last.name.len == name.len {
		return last
	}
	return memo.facts_for(name, epoch, tc.callee_memo_table_sizes())
}

@[direct_array_access]
fn (mut memo CalleeMemo) facts_for(name string, epoch u64, sizes u64) &CalleeFacts {
	if memo.epoch != epoch || memo.sizes != sizes {
		memo.epoch = epoch
		memo.sizes = sizes
		memo.generation++
		if memo.generation == 0 {
			memo.facts = []CalleeFacts{len: callee_memo_slots}
			memo.generation = 1
		}
	}
	hash := callee_name_hash(name)
	slot := int(hash & u64(callee_memo_slots - 1))
	if memo.facts[slot].generation != memo.generation || memo.facts[slot].hash != hash
		|| memo.facts[slot].name != name {
		memo.facts[slot] = CalleeFacts{
			generation: memo.generation
			hash:       hash
			name:       name
		}
	}
	memo.last = &memo.facts[slot]
	return memo.last
}

// callee_name_is_c reports whether `name` starts with `C.`: what the tables say
// about a C declaration depends on the module that asks.
@[direct_array_access; inline]
fn callee_name_is_c(name string) bool {
	return name.len > 1 && name[0] == `C` && name[1] == `.`
}

// callee_symbol_id is flat.source_type_id(name) for the callee `name`.
fn (tc &TypeChecker) callee_symbol_id(name string) u32 {
	mut facts := unsafe { tc.callee_facts(name) }
	if facts == unsafe { nil } {
		return flat.source_type_id(name)
	}
	if facts.symbol == 0 {
		facts.symbol = flat.source_type_id(name)
	}
	return facts.symbol
}

// callee_visible_fn_decl is visible_mutation_fn_decl for the callee `name` in
// the module that registered it.
fn (tc &TypeChecker) callee_visible_fn_decl(name string) ?VisibleMutationFnDecl {
	mut facts := unsafe { tc.callee_facts(name) }
	if facts == unsafe { nil } {
		return tc.visible_mutation_fn_decl(name, tc.fn_type_modules[name] or { '' })
	}
	if facts.decl_state == 0 {
		if decl := tc.visible_mutation_fn_decl(name, tc.fn_type_modules[name] or { '' }) {
			facts.decl = decl
			facts.decl_state = 1
		} else {
			facts.decl_state = 2
		}
	}
	if facts.decl_state == 1 {
		return facts.decl
	}
	return none
}

// callee_private_declaration is private_declaration for `name`, the callee of
// a call or a declared type: the declaration that decides is the same one for
// every module and file, which only say whether it is private to them.
fn (tc &TypeChecker) callee_private_declaration(name string) ?DeclarationVisibility {
	mut facts := unsafe { tc.callee_facts(name) }
	if facts == unsafe { nil } || callee_name_is_c(name) {
		return tc.private_declaration(name)
	}
	if facts.visibility_state == 0 {
		if visibility := tc.deciding_declaration_visibility(name) {
			facts.visibility = visibility
			facts.visibility_state = 2
		} else {
			facts.visibility_state = 1
		}
	}
	if facts.visibility_state == 1
		|| !declaration_visibility_is_private(facts.visibility, tc.cur_module)
		|| is_regular_v_test_file(tc.cur_file) {
		return none
	}
	return facts.visibility
}

// callee_is_mut_receiver_method is tc.mut_receiver_methods[name] for the callee `name`.
fn (tc &TypeChecker) callee_is_mut_receiver_method(name string) bool {
	mut facts := unsafe { tc.callee_facts(name) }
	if facts == unsafe { nil } {
		return tc.mut_receiver_methods[name]
	}
	if facts.mut_receiver_state == 0 {
		facts.mut_receiver_state = if tc.mut_receiver_methods[name] { u8(2) } else { u8(1) }
	}
	return facts.mut_receiver_state == 2
}

// callee_facts_hinted is callee_facts for the callee of the call that `hint`
// belongs to. The slot found for an earlier argument is still the one of
// `name` when it holds that very string in the memo's current generation:
// checking an argument in between may have claimed it for another callee.
@[inline; unsafe]
fn (tc &TypeChecker) callee_facts_hinted(name string, mut hint CallParamHint) &CalleeFacts {
	memo := tc.callee_memo
	facts := hint.facts
	if memo != unsafe { nil } && facts != unsafe { nil } && facts.name.str == name.str
		&& facts.name.len == name.len && facts.generation == memo.generation
		&& memo.epoch == tc.callee_memo_epoch() {
		return facts
	}
	hint.facts = unsafe { tc.callee_facts(name) }
	return hint.facts
}

// callee_param_is_mut is call_param_is_mut_hinted, remembered per callee: the
// declaration decides it for every call, which only says whether it has a
// receiver. A C function, whose declaration depends on the calling module, and
// a callee with an implicit veb context parameter are asked each time.
fn (tc &TypeChecker) callee_param_is_mut(info CallInfo, param_idx int, mut hint CallParamHint) bool {
	if info.has_implicit_veb_ctx || param_idx < 0 || param_idx >= 64 || callee_name_is_c(info.name) {
		return tc.call_param_is_mut_hinted(info, param_idx, mut hint)
	}
	receiver := if info.has_receiver { u8(2) } else { u8(1) }
	bit := u64(1) << u32(param_idx)
	mut facts := unsafe { tc.callee_facts_hinted(info.name, mut hint) }
	if facts != unsafe { nil } && facts.mut_params_receiver == receiver
		&& facts.mut_params_known & bit != 0 {
		return facts.mut_params & bit != 0
	}
	is_mut := tc.call_param_is_mut_hinted(info, param_idx, mut hint)
	// The lookup above may have claimed the slot for another name.
	facts = unsafe { tc.callee_facts_hinted(info.name, mut hint) }
	if facts != unsafe { nil } {
		if facts.mut_params_receiver != receiver {
			facts.mut_params_receiver = receiver
			facts.mut_params_known = 0
			facts.mut_params = 0
		}
		facts.mut_params_known |= bit
		if is_mut {
			facts.mut_params |= bit
		}
	}
	return is_mut
}

// callee_known_nongeneric reports that the memo has seen the callee `name` to
// be no generic function (see remember_nongeneric_callee).
@[inline]
fn (tc &TypeChecker) callee_known_nongeneric(name string) bool {
	facts := unsafe { tc.callee_facts(name) }
	return facts != unsafe { nil } && facts.nongeneric
}

// callee_scope_lint_class is prealloc_scope_call_class for the callee `name`.
fn (tc &TypeChecker) callee_scope_lint_class(name string) u8 {
	mut facts := unsafe { tc.callee_facts(name) }
	if facts == unsafe { nil } {
		return prealloc_scope_call_class(name)
	}
	if facts.scope_lint_class == 0 {
		facts.scope_lint_class = prealloc_scope_call_class(name)
	}
	return facts.scope_lint_class
}

// sum_type_short_names_are_capitalized reports that each name in
// tc.sum_type_short_names starts with a capital ASCII letter, so that a name
// starting with another byte is not one of them. It reads the table once per
// memo and answers false while no chunk of bodies is being checked.
fn (tc &TypeChecker) sum_type_short_names_are_capitalized() bool {
	mut memo := tc.callee_memo
	if memo == unsafe { nil } {
		return false
	}
	stamp := tc.sum_type_short_names.len
	if memo.sum_names_state == 0 || memo.sum_names_stamp != stamp {
		mut capitalized := true
		for name_id, _ in tc.sum_type_short_names {
			name := flat.source_type_name(name_id)
			if name.len == 0 || name[0] < `A` || name[0] > `Z` {
				capitalized = false
				break
			}
		}
		memo.sum_names_state = if capitalized { u8(2) } else { u8(1) }
		memo.sum_names_stamp = stamp
	}
	return memo.sum_names_state == 2
}

// write_int_name_key spells `${n}\x00${name}` into the `cap` bytes at `buf`
// and returns its length, or -1 when it does not fit or `n` is negative. The
// caller probes a map with it, which needs no string of its own for that.
@[direct_array_access; unsafe]
fn write_int_name_key(buf &u8, cap int, n int, name string) int {
	if n < 0 {
		return -1
	}
	mut digits := 1
	for rest := n / 10; rest > 0; rest /= 10 {
		digits++
	}
	len := digits + 1 + name.len
	if len > cap {
		return -1
	}
	unsafe {
		mut rest := n
		for i := digits - 1; i >= 0; i-- {
			buf[i] = u8(`0` + rest % 10)
			rest /= 10
		}
		buf[digits] = 0
		if name.len > 0 {
			vmemcpy(buf + digits + 1, name.str, name.len)
		}
	}
	return len
}
